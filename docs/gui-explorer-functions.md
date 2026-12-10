# What the explorer does today

Every function of the GUI's explorer and of the frame around it, read
from the code at 8cd7271 on 2026-12-09, for the rework (GH #553). A
rework keeps each one unless dropping it is decided; the design says
where each goes, and the build is checked against this list.

The workbench (the builder and the Prolog editor) is not part of the
rework. Only its hand-over to the canvas is listed.

**Since the rework's second unit (GH #580)** the page's own behaviour
has a check for every number below, in the page's driver
(`tests/gui/run-page-drive.sh`): a check's name begins with the
numbers it covers, and the driver fails when a number here has none.
The "Checked by" columns are as they stood before it; "by hand" there
is now the driver's check. The design's section 9 says where each
function went.

**Since its third unit (GH #581)** the list of a type's nodes is
Find's search: S3 sets Find's type; P1 and P2 are Find's list, with
names, a foot and More; P3's row puts the node on the canvas, selects
it and opens it to be read, and Find stays where there is room; P4 is
Find's fold button, "0 of N", and the server's message in the list's
place. W1 asks one `briefs` request. The table below is as the page
stood before the rework.

**Since its fourth and last unit (GH #582)** the inspector is the
open node: I1 has the name and type as the title, the id with Copy id
and Copy address, and under the slots the edges by kind and
direction, each neighbour by name; I2's ends are names, each a way to
that node, with eight digits of the id; I3 shows a list as its
elements and nothing as "none"; I5 offers "Show on canvas" for a node
not drawn; I7 closes the panel only when what it is on goes. Two
arrows walk back and forward through what was opened. On the canvas
C1's label is the node's name, C5 keeps the node expanded where it
was and draws the view back when its neighbours are not all in view,
and C6 says the true total. The table below is as the page stood
before the rework.

**What checks each.** The GUI suite (`tests/gui/gui-tests.lisp`)
drives the routes over HTTP, so a function's route is checked. The
page's own behaviour has no automated check: the suite reads the
sources for a few facts (`frontend-sits-in-a-frame`,
`frontend-urls-are-prefix-relative`) and the rest was checked by hand
in a browser. "By hand" below means that.

## The frame (`index.html`, `main.js`, `gui.css`)

| # | Function | Checked by |
|---|---|---|
| F1 | Three columns: a sidebar 280 to 340 px wide, the main region, and the inspector's column, 320 px, present only while a node is inspected | by hand |
| F2 | Two tabs in the main region, Explorer and Workbench | `frontend-sits-in-a-frame` |
| F3 | Light or dark by the system's setting, the canvas included | `frontend-sits-in-a-frame` |
| F4 | Every address the page asks for is relative, so it works under a host's prefix | `frontend-urls-are-prefix-relative`, `mounted-app-serves-under-the-prefix` |
| F5 | The page's address carries nothing: no graph, no node, no tab | none |

## The roster (`roster.js`, `GET api/graphs`)

| # | Function | Checked by |
|---|---|---|
| R1 | Lists every graph the image knows: name, location, an open or closed badge | `roster-lists-open-graph`, `roster-fallback-without-system-dir` |
| R2 | Open and Close on each graph; one at a time; hidden when the server is read-only | `close-then-reopen-cycle`, `read-only-refuses-the-management-verbs` |
| R3 | Refresh reloads the list; nothing polls | by hand |
| R4 | A strip shows an engine error word for word and can be dismissed | `dirty-store-open-409`, by hand |
| R5 | A click picks a graph; one open graph alone is picked without a click | `frontend-sits-in-a-frame` |
| R6 | The pick survives a refresh while the graph is still listed | by hand |
| R7 | Picking another graph, or the picked one closing, empties the canvas, the inspector and the builder | by hand |

## The stats pane (`stats.js`, `GET api/graphs/:name/stats`)

| # | Function | Checked by |
|---|---|---|
| S1 | Totals: vertices, edges, bytes on disk | `stats-against-known-fixture` |
| S2 | Counts by type, vertex and edge types marked V and E, with the note that deleted nodes are counted until the store is compacted | `stats-count-is-of-stored-nodes` |
| S3 | A click on a vertex type opens that type's list (P1) and shows the Explorer tab | by hand |
| S4 | An edge type's row does nothing | by hand |
| S5 | Views: each view's name and class | `stats-against-known-fixture` |
| S6 | Indexes: owner, slots and kind | `stats-against-known-fixture` |
| S7 | Schema: each type and its slots | `stats-against-known-fixture` |
| S8 | A closed or unknown graph shows the server's message, never a blank pane | by hand |
| S9 | One stats request per pick, shared with the builder | by hand (GH #546) |

## The list of a type's nodes (`explorer.js`, `GET .../nodes`)

| # | Function | Checked by |
|---|---|---|
| P1 | A panel over the canvas's top left lists up to 50 nodes of the type: each row an id and the type's name | `nodes-sample-with-limit` |
| P2 | Says how many are listed, and "of more" when the list was cut at the limit | `nodes-sample-with-limit` |
| P3 | A click on a row puts that node on the canvas, centres it and closes the panel | by hand |
| P4 | A close button; "no nodes of this type"; the server's message on an error | `nodes-unknown-type-404`, by hand |

## The canvas (`explorer.js`, `GET .../neighborhood/:id`)

| # | Function | Checked by |
|---|---|---|
| C1 | A node is a disc coloured by its type, the same colour every time, with the type's name under it | by hand |
| C2 | An edge is a line coloured by its type with an arrow at its target | by hand |
| C3 | Hovering an edge shows its type | by hand |
| C4 | A click on a node or an edge opens the inspector on it | by hand |
| C5 | A double click on a node adds its neighbourhood, both directions, up to 100 edges; what is already drawn stays where it is | `neighborhood-shape-both-directions`, by hand |
| C6 | A neighbourhood cut at the limit is said in the status line, with the number shown | `neighborhood-cap-sets-truncated` |
| C7 | A right click removes a node or an edge from the view only; a removed node takes its edges | by hand |
| C8 | Clear empties the view only | by hand |
| C9 | The status line counts the nodes and edges drawn | by hand |
| C10 | Pan by dragging, zoom by the wheel, drag a node | by hand |
| C11 | New nodes are placed around the node they came from, then one layout pass settles the picture without scattering it | by hand |
| C12 | An empty canvas says how to begin | by hand |
| C13 | An answer that arrives after the canvas was cleared or the graph changed is dropped | by hand |
| C14 | The explorer writes nothing to a graph | `read-only-is-a-dispatch-rail` for the routes |

## The inspector (`inspector.js`, `GET .../node/:id`)

| # | Function | Checked by |
|---|---|---|
| I1 | A vertex: its type, its whole id, how many edges come in and go out, and a table of every slot and its value | `node-inspection-alist-fidelity` |
| I2 | An edge: its type, its id, the ids it runs from and to, and its slots | `edge-inspection-after-neighborhood-fetch` |
| I3 | A value that is a list or an object is shown as JSON on one line; null as "null" | `node-inspection-renders-a-stored-object-as-an-object` |
| I4 | Expand does what a double click does | by hand |
| I5 | Remove takes the node off the canvas and closes the inspector | by hand |
| I6 | A dismiss button; the server's message on an error | `node-unknown-id-404`, by hand |
| I7 | Closes when its node is removed, the canvas is cleared or the graph changes | by hand |

## From the workbench (`wb-results.js`, `explorer.js`)

| # | Function | Checked by |
|---|---|---|
| W1 | "Send N nodes to canvas" adds a result's nodes, up to 50, and shows the Explorer tab; a cell that holds a node's id has a button for that one node | `query-selects-node-ids-for-canvas-handoff` |
| W2 | The status line says when more than 50 were sent, and when an id was not a vertex of this graph | by hand |

## What a person cannot do today

Not functions, but what the rework is for (GH #553):

- tell one node of a list from another: a row is an id and a type;
- filter or search a type's nodes, or see past the first 50;
- find a node by its id or by a value;
- read a node without giving up 320 px of the canvas;
- see what a neighbour is before or after expanding to it: a node
  on the canvas is labelled with its type only, and an edge's ends in
  the inspector are ids;
- expand along one type of edge or in one direction;
- point at a node with an address;
- use the page in a narrow space: the sidebar alone wants 280 px.
