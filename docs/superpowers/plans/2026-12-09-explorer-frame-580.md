# The Explorer's Frame (rework unit 2) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The GUI's page gets its new arrangement (a bar, the sidebar
behind a button, Find and the open node as folding panels over the
canvas, three sizes, an address) with the present pick list and
inspector still inside it, and a driver that clicks through the real
page in a headless browser.

**Architecture:** The driver comes first and is made to pass on the
page as it is, so every function checked "by hand" has a check before
anything moves. Then the page changes under it: three new scripts
beside the present ones, each one concern (`prefs.js` what the browser
keeps, `frame.js` the sizes and what is folded, `address.js` the
fragment), with `main.js` still the only place state is wired. No
route and no Lisp under `gui/` changes.

**Tech Stack:** ES modules with no build step, cytoscape 3.34.2
(vendored), CSS custom properties; the driver is node 22 speaking the
DevTools protocol to a Chromium headless shell, against `start-gui` in
SBCL on a scratch graph; FiveAM for the suite's source-reading tests.

**Spec:** `docs/superpowers/specs/2026-12-09-gui-explorer-rework-design.md`,
sections 3.1, 3.2, 3.6, 3.7 and 8, and section 9's table. The look is
`docs/mockups/2026-12-09-explorer.html`; its class names are the
mockup's own, this plan's are the product's. Read both first; this
plan does not repeat their reasons. Issue: GH #580.

## Global Constraints

- **Files that may change:** `gui/static/index.html`,
  `gui/static/css/gui.css`, `gui/static/js/*.js`, `tests/gui/*`,
  `tests/README.md`, `docs/vivace-graph-v3-doc.org` (the GUI section),
  `docs/gui-explorer-functions.md` (its head only), `CHANGELOG.md`,
  `CLAUDE.md` (the test-file count). Nothing under `gui/static/vendor/`,
  no `gui/*.lisp`, no file of the core.
- **Every function of `docs/gui-explorer-functions.md` is kept,** as
  section 9 of the design places it. The three it changes in this
  unit: F1 (the columns), F5 (the address), C4 (a click on the canvas
  leaves a folded panel folded). P3 keeps today's behaviour inside
  the shell: a row seeds the canvas, centres the node and folds Find.
- **The sizes** are measured on `#app`'s own box, never the window: a
  page under 620 px wide is narrow; under 1,000 px the sidebar is a
  drawer; a main region under 1,000 px shows one panel at a time;
  under 480 px of height the page is short. The node panel is 280 px
  wide at the least, 360 by default; Find is 340.
- **The address** is `#graph=NAME&node=ID`, both parts optional, kept
  current with `history.replaceState` only. No `pushState`, no
  assignment to `location.hash`, `location.href` or `location.search`.
- **Kept in the browser:** one `localStorage` item, `vivace-gui`, a
  JSON object `{side, find, node, nodeWidth}`. Only `prefs.js` names
  `localStorage`, but for the workbench's splitter, which keeps its
  own item and is not part of the rework. The page works when it
  throws or holds junk.
- **Names on the page** (design 6): Find, Fit, and the present ones.
  No "Inspector".
- **Script style** as the present files: ES modules, nothing attached
  to `window`, double quotes, two spaces, 80 columns, every address
  the page asks for relative (`frontend-urls-are-prefix-relative`).
  Comments one or two lines that point at the design (`design 3.2`)
  or the issue (`GH #580`).
- **Lisp style** (`tests/gui/page/server.lisp`, the suite's tests):
  spaces only, 80 columns, terse comments.
- **Test data is domain-neutral; no host name appears anywhere.**
- **Names in the suite's package are unique:** before naming a test
  or helper, `grep -n "NAME" tests/gui/*.lisp`.
- **The driver clicks with the mouse** where the element is drawn
  (`Input.dispatchMouseEvent`), so a covered element fails. It waits
  on a condition with a time limit, never on a fixed sleep, for
  anything the server answers. It reaches the canvas through
  `document.getElementById("cy")._cyreg.cy`; the page exposes nothing
  for it.
- **Verify commands:** `tests/gui/run-page-drive.sh` (the driver;
  exits non-zero when a check fails or the page logs an error) and
  `tests/run-system-tests.sh graph-db/gui-test` (about two minutes;
  it must end with `Fail: 0`).
- **Never weaken a check to make it pass.**

## Review Focus

What the design implies and a person will meet; each has its check in
the task named.

1. **An address that names a closed graph, a graph not listed, or an
   id of no node.** The stats show the server's message with the
   sidebar open; the node's panel shows the server's message,
   unfolded; nothing throws (Task 5).
2. **No storage, or junk in it:** `localStorage` throws; the item is
   `{`; `nodeWidth` is `"wide"` or 99999. The page starts on the
   defaults and the width is clamped to what the page allows (Task 3).
3. **The page resized across a boundary with things open:** 1280,
   then 900, then 400, then 1280 wide, with Find and a node open. The
   node is still open, both panels are back, and a click still lands
   on its node on the canvas (Task 4).
4. **Two arrivals close together:** an address for one node, then
   another before the first answers. The panel ends on the second and
   never shows the first (Task 5).
5. **A name that needs encoding, and a fragment with parts the page
   does not know:** a graph named `a&b c#d`; `#tab=x&graph=a&graph=b`.
   The name survives the round trip; the first `graph` wins; an
   unknown part is ignored (Task 5).

---

## File Structure

| File | Holds |
|---|---|
| `tests/gui/page/server.lisp` | new: the driver's server: a scratch system directory, three graphs, the GUI at `/` on one port and mounted at `/gui/` on another |
| `tests/gui/page/drive.mjs` | new: the driver: the protocol plumbing, then the checks in the order of the functions list |
| `tests/gui/run-page-drive.sh` | new: starts the server and the browser, runs the driver, stops both |
| `gui/static/js/prefs.js` | new: what is kept in the browser (design 3.7) |
| `gui/static/js/frame.js` | new: the sizes, the sidebar, the two panels' folding, the narrow switch, the clear part of the canvas (design 3.1, 3.2) |
| `gui/static/js/address.js` | new: the fragment read, written and watched (design 3.6) |
| `gui/static/js/main.js` | the wiring; picks a graph, opens a node, keeps the address |
| `gui/static/js/explorer.js` | the canvas; the pick list now renders inside Find; Fit, the legend, `reveal` |
| `gui/static/js/inspector.js` | renders into the node panel's body and reports its title |
| `gui/static/index.html`, `css/gui.css` | the markup and the look, from the mockup |

## The page's elements

Ids the tasks share. Present ids not named here stay as they are.

| Id | What |
|---|---|
| `app` | the page's box; carries the state classes below |
| `graph-button`, `graph-name` | the bar's button and the picked graph's name inside it ("Graphs" with none) |
| `sidebar`, `scrim` | the roster and stats, and the shade behind the drawer |
| `seg`, `seg-find`, `seg-canvas`, `seg-node` | the narrow switch |
| `find-panel`, `find-tab`, `find-fold` | Find's shell, its tab ("Find ›"), its fold button |
| `node-panel`, `node-tab`, `node-fold`, `node-dismiss`, `node-grip` | the open node's shell |
| `node-title`, `node-kind`, `node-body` | its title, the type beside it, and where the inspector renders |
| `canvas-legend`, `canvas-fit` | new in the status line, between the counts and Clear |

Gone: `pick-list` (now `find-panel`), `pick-list-close` (now
`find-fold`), `inspector-dock` (now `node-panel`). `pick-list-title`,
`pick-list-notice` and `pick-list-items` stay, inside `find-panel`.

Classes on `#app`: `narrow`, `medium`, `drawer`, `short` (the sizes);
`side-off`, `find-off`, `node-off` (folded); `no-node` (nothing open);
`turn-find`, `turn-canvas`, `turn-node` (the narrow switch).

---

### Task 1: The driver, on the page as it is: the frame, the roster, the stats

**Files:**
- Create: `tests/gui/page/server.lisp`, `tests/gui/page/drive.mjs`,
  `tests/gui/run-page-drive.sh`

**Interfaces:**
- Produces: `tests/gui/run-page-drive.sh [SHOT-DIR]`, exit 0 when
  every check passed, 1 when one failed, 2 when node, SBCL or the
  browser is missing (it says which). `CHROME` names the browser;
  the default is the newest
  `~/.cache/ms-playwright/chromium_headless_shell-*/chrome-headless-shell-linux64/chrome-headless-shell`.
- Produces, in `drive.mjs`: `check(name, ok, detail)`,
  `until(expression, ms = 5000)`, `value(expression)`, `click(sel)`,
  `text(sel)`, `count(sel)`, `seen(sel)`, `size(w, h, dark)`,
  `shot(name)`, `requests` (every request's method and address since
  the last `requests.length = 0`), and `canvas` helpers `nodesDrawn()`,
  `at(id)` (where a node or edge is drawn, in page pixels), which the
  later tasks use.
- A check's name begins with the function numbers it covers
  (`"R2 R3 Open opens ..."`); a check of the new frame begins with the
  design's section (`"3.2 ..."`).

- [ ] **Step 1: `server.lisp`.** A script, in no ASDF system, loaded
  by the runner after `(ql:quickload :graph-db/gui)`. It makes a
  scratch directory from its first argument, binds the system
  directory and clock as `tests/gui/suite.lisp` does (globals, set
  not bound), and builds three graphs:
  - `drive-library`, left open: `shelf` (`name`), three of them, with
    "Central" holding all 120 volumes by `holds` edges (slot `since`)
    and "North" holding three; `volume` (`title`, `year`, `state`,
    `tags`), 120 of them titled "Volume 001" to "Volume 120", `state`
    a keyword, `tags` a list, one volume with `year` unset; `reader`
    (`name`), none stored; `cites` edges between the first three
    volumes; one view and one index, declared as the suite's find
    fixture declares its own;
  - `drive-annex`, two nodes of one type, closed cleanly;
  - `drive-damaged`, one node, closed, then a `.dirty` file written
    into its directory.
  It starts `start-gui` on a free port and a second listener with
  `make-gui-app` mounted at `/gui` as `with-mounted-gui` does, prints
  `READY root-port mounted-port`, and reads standard input to its
  end, then stops both and closes what is open.
- [ ] **Step 2: `run-page-drive.sh`.** `set -u`; the tree's own code
  through `CL_SOURCE_REGISTRY` as `tests/run-system-tests.sh` sets it;
  a scratch directory under `${TMPDIR:-/tmp}` named
  `graph-db-gui-page-*`, removed on exit with the browser's profile;
  SBCL's standard input held open by a FIFO and closed on exit; a
  wait for `READY` that also ends when SBCL has exited or 180 s have
  passed; the browser with `--remote-debugging-port=0`, its port read
  from the `DevTools listening` line. Its last line is the driver's
  count, `N checks, M failed`.
- [ ] **Step 3: `drive.mjs`, the plumbing,** in the manner of
  `docs/mockups/2026-12-09-explorer-drive.mjs`, with `until` in place
  of its sleeps and `Network.enable` feeding `requests`.
- [ ] **Step 4: The checks, on the present page at 1280 by 800.**
  One or more for each of F2, F3, F4, R1 to R7 and S1 to S9:
  - F2: the two tabs show one view each. F3: under an emulated light
    setting the page's background and the canvas's label colour both
    change. F4: the page at the mounted address lists the same three
    graphs and asked for nothing outside `/gui/`.
  - R1: three rows with their names, locations and badges. R5: with
    one graph open it is picked without a click. R2, R3: Open on
    `drive-annex` turns its badge; Close turns it back; Refresh asks
    for the roster again (in `requests`). R4: Open on `drive-damaged`
    shows a strip that contains "not closed properly", and the strip
    is dismissed. R6: the pick is still marked after Refresh. R7:
    with a node on the canvas, picking `drive-annex` empties the
    canvas and the inspector.
  - S1 to S7: the totals, the two kinds of rows with their note, a
    view, an index, the schema's slots. S3: a click on `volume` lists
    its nodes. S4: a click on `holds` changes nothing. S8: a closed
    graph picked shows "is not open". S9: one `stats` request for a
    pick, with the Workbench tab having been shown.
  - Last: "no error in the page", and "every function of the list
    has a check", which reads `docs/gui-explorer-functions.md` for
    its numbers; until Task 2 it is given the families `F R S`.
- [ ] **Step 5: Run** `tests/gui/run-page-drive.sh`. Expected: every
  check `ok`, exit 0.
- [ ] **Step 6: Commit** (`test(gui): a driver for the page ... (#580)`).

### Task 2: The driver: the list, the canvas, the inspector, the workbench's hand-over

**Files:**
- Modify: `tests/gui/page/drive.mjs`

**Interfaces:**
- Consumes: Task 1's helpers.
- Produces: `mouse(kind, x, y, options)`, `tap(id)`, `doubleTap(id)`,
  `rightTap(id)`, `hold(pattern)` and `release()` (pause requests
  whose address matches, through the protocol's `Fetch` domain).

- [ ] **Step 1: The checks,** each through the mouse on the canvas
  where the node or edge is drawn:
  - P1, P2: `volume` lists 50 rows and says "50 of more". P3: a row
    puts one node on the canvas and closes the list. P4: `reader`
    says "no nodes of this type"; with the graph closed behind the
    page's back (a `fetch` of `close` from the driver, the roster not
    refreshed) a type's row shows the server's message; the graph is
    opened again.
  - C1: two nodes of one type have one colour, two types two; a
    label is the type. C2: an edge has an arrow at its target. C3:
    the pointer over an edge shows its type. C4: a click on a node,
    then on an edge, shows each in the inspector. C5: a double click
    on "North" adds its three volumes and the node drawn before has
    not moved. C6: a double click on "Central" draws 100 edges and
    the status line says so. C7: a right click removes a node and its
    edges, then an edge alone. C8, C9: the counts follow; Clear
    empties. C10: a drag on a node moves it; a drag on the background
    moves every node; the wheel changes the zoom. C11: after an
    expansion no new node sits on another. C12: the empty canvas says
    how to begin. C13: an expansion held with `hold`, then Clear,
    then `release`: the canvas stays empty. C14: at the end, every
    request the page made but the driver's own Open and Close was a
    GET or a POST to `query`.
  - I1: a volume's type, whole id, edge counts and every slot. I2: an
    edge's type, id, its two ends' ids and its slot. I3: `tags` on
    one line as JSON; the unset `year` as "null". I4: Expand adds the
    neighbours. I5: Remove takes the node and closes the inspector.
    I6: the dismiss button; with the graph closed behind the page's
    back a click shows the server's message. I7: closed by a right
    click on its node, by Clear, by picking another graph.
  - W1: a builder query for every `volume`, limit 100, run; "Send 100
    nodes to canvas" shows the Explorer with 50 nodes; a cell's
    button adds that one node. W2: the status line says 50 of 100;
    an edge's id sent by its cell's button is said not to be a
    vertex.
- [ ] **Step 2:** "every function of the list has a check" now takes
  every family: `F R S P C I W`.
- [ ] **Step 3: Run** the driver. Expected: every check `ok`.
- [ ] **Step 4: Show three checks can fail.** With the tree
  committed, break one line of the page for each and watch the named
  check fail, then `git checkout` the file: the generation test in
  `expandNode` (C13), `ev.stopPropagation()` in the roster's verb
  (R2), `onCleared` in `clear` (I7).
- [ ] **Step 5: Commit.**

### Task 3: The bar, the sidebar behind its button, the status line

**Files:**
- Create: `gui/static/js/prefs.js`, `gui/static/js/frame.js`
- Modify: `gui/static/index.html`, `gui/static/css/gui.css`,
  `gui/static/js/main.js`, `gui/static/js/explorer.js`,
  `tests/gui/page/drive.mjs`, `tests/gui/gui-tests.lisp`

**Interfaces:**
- Produces, `prefs.js`: `createPrefs()` returning
  `{ get(key), set(key, value) }` over the keys `side` (true, false,
  or null for never chosen), `find` (true), `node` (true),
  `nodeWidth` (360). A value of the wrong type reads as its default.
- Produces, `frame.js`:
  `createFrame({ appEl, mainEl, els, prefs, onLayout })`, `els` the
  elements of the table above by camel-cased id, returning in this
  task `{ measure(), size(), setGraph(name, isOpen), closeDrawer() }`;
  and `export function sizeOf(pageWidth, mainWidth)` returning
  `"narrow"`, `"medium"` or `"wide"`. `onLayout()` is called whenever
  the canvas's box may have changed; `main.js` answers with
  `explorer.resize()`.
- Produces, `explorer.js`: `fit()`; the option `clearRect`, a function
  returning `{x, y, w, h}` in the canvas's own pixels (the whole
  canvas until Task 4).

**The sidebar's rule** (design 3.1, 10.1). It is open or folded for
the time being; `side` is what the person chose for the column.
- When no open graph is picked it opens, and may still be folded by
  hand.
- When an open graph is picked: as a column it is open only if `side`
  is true; as a drawer it folds.
- The button turns it; as a column with an open graph picked that
  also sets `side`. A click on the scrim, and `closeDrawer()`, fold a
  drawer and set nothing.
- Crossing from column to drawer folds it; crossing back applies the
  column's rule.
- Nothing is decided before the first roster answer, so a page with
  one open graph does not flash the sidebar.

- [ ] **Step 1: The driver's checks first** (they fail on the present
  page). At 1280 by 800:
  - `3.1 the bar has the graph's name and the two tabs`;
  - `3.1 the sidebar is folded with a graph picked` and the canvas is
    as wide as the page;
  - `3.1 the button unfolds it as a column` (the canvas narrows by
    the sidebar's width) and `3.7 the choice is kept` after a reload;
  - `3.1 with no open graph picked the sidebar is open` (after Close
    on the picked graph);
  - `3.1 the status line is under the canvas`: counts, a dot and a
    name for each type drawn, Fit, Clear, and the canvas's box ends
    where the line begins;
  - `3.1 Fit brings every node into view` after a zoom far in.
  At 900 by 520: `3.1 the sidebar comes over the page`, `3.1 a click
  outside it folds it`, `3.1 picking a graph in it folds it`, `S3 a
  type's row folds it and lists the type`.
  Review Focus 2: with `localStorage` made to throw by a script
  injected before the page's own, and again with the item set to `{`
  and to `{"nodeWidth":"wide","side":7}`, `3.7 the page starts on its
  defaults` and its button still works.
  Task 1's roster and stats checks now unfold the sidebar first.
- [ ] **Step 2: Run the driver:** the new checks fail, the old pass.
- [ ] **Step 3: `prefs.js`,** then **`frame.js`** with the sizes'
  classes from a `ResizeObserver` on `appEl` and the sidebar's rule.
- [ ] **Step 4: `index.html` and `gui.css`:** `#app` a column: the
  bar (38 px; 32 when short), then a row of scrim, sidebar and main
  region; the tabs move into the bar; the status line as the
  mockup's, with the canvas ending above it. `--shadow` joins both
  themes. The dark and light names stay matched
  (`frontend-sits-in-a-frame`).
- [ ] **Step 5: `main.js` and `explorer.js`:** the frame made and
  told of each pick (`setGraph(name, isOpen)` from `selectGraph` and
  from every roster answer); `closeDrawer()` when a type's row is
  clicked; the legend in `refreshStatus`; `fit()` on the button and
  wherever the canvas fitted itself before.
- [ ] **Step 6: The suite.** `static-frame-assets-serve` also asks
  for `/js/frame.js` and `/js/prefs.js`. A new test,
  `frontend-keeps-state-in-one-place`: among `js/*.js` only `prefs.js`
  and `wb-splitter.js` contain `localStorage`; `index.html` contains `id="graph-button"`
  and `id="sidebar"`.
- [ ] **Step 7: Run** both verify commands. Expected: all pass.
- [ ] **Step 8: Commit.**

### Task 4: Find and the open node as folding panels; the three sizes

**Files:**
- Modify: `gui/static/index.html`, `gui/static/css/gui.css`,
  `gui/static/js/frame.js`, `gui/static/js/main.js`,
  `gui/static/js/explorer.js`, `gui/static/js/inspector.js`,
  `tests/gui/page/drive.mjs`

**Interfaces:**
- Produces, `frame.js`, added to Task 3's: `setNode(label)` (a string,
  or null when nothing is open), `want(which)` (`"find"` or `"node"`:
  unfold it), `fold(which)`, `showCanvas()` (narrow: the canvas's
  turn; otherwise nothing), `clearRect()`.
- Produces, `inspector.js`:
  `createInspector({ bodyEl, titleEl, kindEl, onExpand, onRemove, onOpened, onClosed })`
  returning `{ show(graphName, id), showBody(body), showError(id, message), hide() }`.
  `onOpened({ id, label })` is called at once with the id's first
  eight digits and an ellipsis for a label, and again when the answer
  gives a name (a vertex's `name`, an edge's type). The title is that
  label; `kindEl` is the vertex's type, or "edge". The body is
  today's, without its own header.
- Produces, `explorer.js`: the options `onPicked()` (a row was
  clicked) in place of `pickPanel` and `pickClose`.
  `showTypeSample` no longer shows or hides anything.
- Produces, `main.js`: `openNode(id, how)`, `how` being `"canvas"` (a
  click on the canvas) or `"read"` (asked to read: Task 5's address;
  units 3 and 4 add rows and neighbours). Only `"read"` calls
  `frame.want("node")`.

**What is shown** (design 3.2). `find` and `node` are the person's
choices and no size changes them.
- Wide: Find is shown when `find`; the node's panel when `node` and a
  node is open. Each folded one leaves its tab; with no node open the
  node has neither panel nor tab.
- Medium: as wide, but when both would show, only the one asked for
  last does (`want` records which; at the start, the node).
- Narrow: the switch chooses. The node's turn needs an open node, and
  falls to the canvas when it closes. On the canvas's turn an open
  node leaves the line "Read: NAME" above the status line; a click on
  it is `want("node")`.
- `want(which)` sets the choice, records it as the last asked, and in
  narrow gives it the turn. `fold(which)` clears the choice.
- The node panel's left edge drags its width, in the two wider
  sizes, between 280 px and the page's width less 40; `nodeWidth` is
  kept when the drag ends and clamped the same way when read.
- `clearRect()` is the canvas less what Find and the node's panel
  cover, measured from their drawn boxes; when less than 160 px would
  be left it is the whole canvas. Centring a node and Fit use it.
- A row of the list (P3): the node on the canvas and centred, then
  `fold("find")`, or in narrow `showCanvas()`. The list stays inside
  Find for the next unfolding; Clear and a change of graph empty it,
  and Find then says "Click a vertex type in the stats to list its
  nodes."

- [ ] **Step 1: The driver's checks first.** Task 2's P and I checks
  move to the new ids. New, at 1280 by 800 with the sidebar folded:
  - `3.2 both panels may be open` and `3.2 the canvas keeps the whole
    main region` (its box is as wide as the main region with both
    open);
  - `3.2 a folded panel leaves its tab`: Find's says "Find", the
    node's has the node's name; each tab unfolds its panel;
  - `C4 3.2 a click on the canvas leaves a folded panel folded` and
    its tab takes the new name;
  - `3.2 centring uses the clear part`: a row's node lands between
    the panels' inner edges; `3.2 Fit uses the clear part`;
  - `3.4 3.7 the node panel's edge drags its width` and it is kept
    after a reload; it stops at 280;
  - `3.7 what was folded is kept` after a reload.
  With the sidebar unfolded at 1280 (a main region of 980) and at 900
  by 520: `3.2 one panel at a time`: opening each folds the other to
  its tab; `3.2 the canvas keeps 400 px clear` at 900.
  At 400 by 760: `3.2 the three take turns`; `3.2 a tap on a node
  leaves the canvas and offers to read it`; the line opens the node;
  `P3 a row gives the turn to the canvas`.
  At 600 by 420: `3.2 short and narrow still draws`.
  At each of the four sizes, on each tab: `nothing reaches past the
  page's edge` (every drawn element's visible part lies within
  `#app`'s box, and the document does not scroll sideways) and
  `nothing scrolls sideways` in the bar, the sidebar, the panels and
  the status line.
  Review Focus 3: 1280, 900, 400, 1280 with Find and a node open:
  `3.2 a resize loses nothing`: both panels back, the node still
  open, and a click at a node's drawn place selects that node.
- [ ] **Step 2: Run the driver:** the new checks fail.
- [ ] **Step 3: The markup and the look:** the two panels, their tabs
  and the switch from the mockup, under the ids above; the inspector
  dock's column and the pick list's box go.
- [ ] **Step 4: `frame.js`:** the rule above; **`inspector.js`** and
  **`explorer.js`** to their new interfaces; **`main.js`:**
  `openNode`, the node's dismiss and fold buttons, `setNode` from
  `onOpened` and `onClosed`.
- [ ] **Step 5: Run** both verify commands. Expected: all pass.
- [ ] **Step 6: Look at the screenshots** the driver leaves for each
  size, light and dark, beside the mockup's.
- [ ] **Step 7: Commit.**

### Task 5: The address

**Files:**
- Create: `gui/static/js/address.js`
- Modify: `gui/static/js/main.js`, `gui/static/js/explorer.js`,
  `tests/gui/page/drive.mjs`, `tests/gui/gui-tests.lisp`

**Interfaces:**
- Produces, `address.js`: `parseAddress(hash)` returning
  `{ graph, node }`, each a string or null (the first of a repeated
  part; an empty part is null; unknown parts ignored);
  `formatAddress({ graph, node })` returning `"#graph=NAME&node=ID"`,
  `"#graph=NAME"` or `""` (a node with no graph is `""`), values
  through `encodeURIComponent`; `createAddress({ onArrive })`
  returning `{ read(), write({ graph, node }) }`. `write` replaces
  the page's own address, fragment only, and does nothing when it
  would not change; with `""` it leaves the path and the query as
  they are. `onArrive(parsed)` is called on `hashchange`.
- Produces, `explorer.js`: `reveal(id)`, a promise of the node
  route's answer: a vertex is put on the canvas, selected and centred;
  an edge is put on the canvas with its two ends (`fromNode`,
  `toNode`) and selected. It rejects with the route's error and
  resolves to null when the canvas was cleared meanwhile.

**The rule** (design 3.6).
- The address read at the start is applied on the first roster
  answer, after the roster's own rules: a `graph` part picks that
  graph, listed or not, in place of the pick of a lone open graph. A
  `node` part then opens that node to be read in whatever graph is
  picked: `reveal`, then `inspector.showBody` and `frame.want("node")`;
  on an error, `inspector.showError` and `want("node")` too.
- A `hashchange` applies the same way; a part that is absent changes
  nothing, and a part that names what is already picked or open only
  unfolds.
- A later arrival, a click on the canvas or a dismissal makes an
  earlier answer stale: it is dropped.
- `main.js` writes the address whenever the picked graph or the open
  node changes: the node part is the id the panel is on, an edge's
  too, and is absent when nothing is open.

- [ ] **Step 1: The driver's checks first.**
  - `3.6 F5 an address opens the page on its graph and node`: loaded
    at `#graph=drive-library&node=ID`, the node is drawn, selected
    and its panel unfolded, though Find was the last asked and the
    panel had been folded;
  - `3.6 an edge's id opens the edge with its two ends`;
  - `3.6 the address follows the open node`: a click on another node
    on the canvas changes the node part; dismissing drops it; picking
    another graph changes the graph part;
  - `3.6 the page adds nothing to the history`: `history.length` is
    what it was after ten such steps;
  - `3.6 a fragment changed while the page is open is followed`;
  - `3.6 F4 under a prefix the address stays under it`: at the
    mounted address the same arrival works and the path is still
    `/gui/`;
  - `R5 3.6 the address's graph wins over the lone open one`: with
    `drive-annex` opened as well, then with only `drive-library` open
    and the address naming `drive-annex`;
  - Review Focus 1: an address naming `drive-annex` while closed
    (`"is not open"` in the stats, the sidebar open), naming
    `no-such-graph`, and naming an id of no node (the server's
    message in the panel, unfolded);
  - Review Focus 4: an arrival held with `hold`, a second arrival,
    then `release`: the panel is on the second node and its title was
    never the first's name;
  - Review Focus 5, through `import("./js/address.js")` in the page:
    `parseAddress(formatAddress({graph: "a&b c#d", node: null}))`
    gives the name back; `#tab=x&graph=a&graph=b` gives `a`;
    `#node=ID` alone gives a null graph and formats to `""`.
- [ ] **Step 2: Run the driver:** the new checks fail.
- [ ] **Step 3: `address.js`, `reveal`, and the rule in `main.js`.**
- [ ] **Step 4: The suite.** `static-frame-assets-serve` asks for
  `/js/address.js`. `frontend-keeps-state-in-one-place` gains: no
  script contains `pushState`; only `address.js` contains
  `replaceState`; none assigns to `location.hash`, `location.href` or
  `location.search`.
- [ ] **Step 5: Run** both verify commands. Expected: all pass.
- [ ] **Step 6: Commit.**

### Task 6: The checks checked, and the documents

**Files:**
- Modify: `docs/vivace-graph-v3-doc.org`, `CHANGELOG.md`,
  `tests/README.md`, `docs/gui-explorer-functions.md`, `CLAUDE.md`

- [ ] **Step 1: Show the new checks can fail.** With the tree
  committed, for each line break it, run the driver, see the named
  check fail, and `git checkout` the file:
  - the scrim's click handler (`a click outside it folds it`);
  - the medium rule's "last asked" (`one panel at a time`);
  - `want("node")` on an arrival (`an address opens the page ...`);
  - the stale test on an arrival (Review Focus 4);
  - `replaceState` swapped for an assignment to `location.hash`
    (`adds nothing to the history`, and the suite's test);
  - `clearRect` returning the whole canvas (`centring uses the clear
    part`);
  - the clamp on `nodeWidth` (Review Focus 2).
- [ ] **Step 2: The manual's GUI section:** the page as it now is
  (the bar, the sidebar's rule, the two panels and their tabs, the
  three sizes with their widths, the address and what an embedding
  page may rely on, what the browser keeps), and the driver: what it
  needs, how it is run, that CI does not run it yet.
- [ ] **Step 3: `CHANGELOG.md`** under Unreleased, Changed: what a
  person used to the page will notice (the sidebar starts folded; a
  click on the canvas leaves a folded panel folded; the page has an
  address). **`tests/README.md`:** the driver. **The functions list's
  head:** the page's behaviour now has the driver's checks, named by
  these numbers. **`CLAUDE.md`:** the count of test files, from
  `git ls-files tests | grep -c '\.lisp$'`.
- [ ] **Step 4: Run** both verify commands and
  `tests/check-build-warnings.sh`. Expected: all pass.
- [ ] **Step 5: Commit.**

## As built

- **The driver is five files,** not one: `tests/gui/page/lib.mjs` (the
  protocol and the mouse) and four groups of checks,
  `checks-sidebar.mjs`, `checks-explorer.mjs`, `checks-frame.mjs` and
  `checks-address.mjs`, run in that order by `drive.mjs`. 116 checks.
- **Who built what.** Task 1's first driver came from two worker
  rounds and passed on the old page. Task 2's worker stopped after
  three rounds with nine checks failing and one that asserted
  nothing, so the driver was rewritten in the session, against the
  new page; the page's own code (Tasks 3 to 5) was written in the
  session too, in one commit, before the driver was moved to it.
  So the new checks were not seen failing on the old page first;
  each was seen failing with its line broken instead (below).
- **Task 6's pass broke 21 lines** in five batches; every break
  failed a check that names it. It found four checks that could not
  fail and they were fixed: R6 read the row before the refresh had
  answered; centring and Fit differed from the whole canvas by ten
  pixels; the address's graph winning over a lone open one passed
  when the lone one was picked first; and nothing noticed a verb's
  click picking its row.
- **The branch's review** (a worker, reading only) found no defect in
  the page and three gaps in the driver's size checks, all real:
  nothing was measured with the sidebar open or on a narrow page's
  other turns, and the resize check fitted the view again before it
  clicked. They are closed; a roster row made wider than the sidebar
  now fails four checks.
- **Found on the way:** a type with no stored node has no row in the
  stats, so "no nodes of this type" (P4) is reached only by a type
  whose nodes are all deleted; the scratch system has one.

## Left out, on purpose

- **CI does not run the driver.** It needs node and a browser on the
  runners (design 8 leaves it to the build); an issue asks for it.
- **Names on the canvas, Find's search, edges by kind, walking back:**
  units 3 and 4 (#581, #582). The panels' insides are today's.
- **The tab is not in the address** (design 3.6 has two parts).
