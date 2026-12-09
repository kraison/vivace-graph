# How other graph tools let a person find, read and walk nodes

Research for the explorer's rework (GH #553), read on 2026-12-09. It
answers one question: what do other graph tools do where our explorer
is weak, and what should we take from them? The explorer's present
functions are listed in `docs/gui-explorer-functions.md`; the design
that follows from both will be in `docs/superpowers/specs/`.

**How it was done.** Each tool's own manual was read for seven
questions. Nothing here was learned by running a tool. Where a manual
does not say, this file says "not stated" and does not guess. The
pages read are listed at the end.

| Tool | What was read |
|---|---|
| Neo4j Browser | manual: visual tour, styling, result frames |
| Neo4j Bloom | user guide: twelve pages |
| Memgraph Lab | docs: querying, style script, schema, sharing |
| ArangoDB graph viewer | web interface manual, 3.12 |
| NebulaGraph Explorer | manual 3.4.3: six pages |
| TigerGraph GraphStudio | manual 4.3: three pages of "Explore Graph" |
| Linkurious Enterprise | user manual 4.3: nine pages |
| Cytoscape (desktop) | manual: five pages |
| Gephi | its FAQ and a filters tutorial; the manual was unreachable |

## 1. What a node is called

Every tool names a node by one of its own values, never by its id
alone, and the choice is made per type.

- **The tool picks a default, the person can change it.** Neo4j
  Browser "auto-selects a property from the property list to use as a
  caption" and lets the person set the caption per label. Bloom picks
  caption properties when it builds a perspective and lets the person
  change them per category. Neither manual gives the rule the default
  follows.
- **Several values can make one caption.** Linkurious keeps an ordered
  list of properties per type and joins them ("Quality Event Planner -
  United States"). Bloom and TigerGraph also allow several per type.
- **A missing value leaves a gap, not an error.** Linkurious: "If a
  node doesn't have a property, Linkurious Enterprise won't show a
  caption for that property for that node."
- **One setting for all types is the weak form.** ArangoDB has one
  "node label" attribute for the whole view, `_key` by default, with
  an option to add the collection's name.
- **Detail follows zoom.** NebulaGraph draws a vertex's properties
  only above 90% zoom. Cytoscape lowers detail on large networks
  unless told not to.

## 2. How a node is found

Three ways recur. A tool that is good at finding offers all three.

- **A sample of a type.** Neo4j Browser: selecting a label shows "a
  sample of the selected element as a graph or table". TigerGraph:
  "The explorer will pick this number of vertices for each vertex
  type". ArangoDB: with no start node, "the graph viewer picks a
  random node". This is what our explorer has now.
- **By id.** TigerGraph takes a type and an id. NebulaGraph takes a
  list of ids. ArangoDB takes ids as the start of a traversal.
- **By a value.** This is the one that matters on a large store, and
  the tools split on how honest they are about its cost:
  - Linkurious keeps a search index of its own over every property,
    so any value finds its node.
  - Bloom uses the database's full-text indexes; without one it
    "will fall back to searching in all available indexed string
    properties", and the guide warns that this can be slow. A
    setting bounds how long a search may run.
  - NebulaGraph's search by type asks for the type, an index of it,
    a filter and a limit.
  - TigerGraph filters on attributes without an index and says so:
    "searching vertices with attribute filters can be extremely
    slow."

**What a result row shows** is stated by only one manual, and it is
the model to follow. Linkurious lists each hit as "the caption of the
node" and "the property that matches our search, highlighted", sorted
by relevance, with the total count, a tick box per row and an "add
all" button.

**Searching what is already on the canvas** is a separate, cheap
thing most tools have: Neo4j Browser highlights matches in the
result, Linkurious switches its search between "all" and "local",
NebulaGraph and TigerGraph locate a vertex by id or value and zoom to
it, Cytoscape's search selects the matches.

## 3. Where a node is read

No tool gives a selected node a fixed half of the canvas. They do one
of four things.

- **A side panel that is closed until asked for.** Linkurious: "the
  property panel remains closed on selection to give you more space
  to explore the graph." Opened, it can be dragged wider, keeps its
  width, and has a search over the properties.
- **Overlays on the canvas.** Bloom's search bar, legend and card
  list float over the scene. A card shows "a few of the available
  properties"; a double-click on a card or a node opens the
  inspector, which shows the properties and lists the relationships
  and neighbours as cards to walk from. The legend folds with an
  arrow, and a presentation mode hides everything but the scene.
- **A strip or a tooltip.** ArangoDB shows the selected document's id
  and attribute names along the bottom of the canvas, each value on
  hover. TigerGraph shows an object's details in a tooltip on hover.
- **A table of its own.** Cytoscape docks a table below the canvas
  that can float, hide, and show only what is selected. Gephi has a
  separate view, the Data Laboratory, and a node's menu has "Select
  in Data Laboratory".

**A list of what is on the canvas** comes with the better ones.
Bloom's card list filters by a search box, and selecting cards
selects on the scene and the reverse. Linkurious shows a table per
type for a selection of several nodes, sorted by any property, in
pages; a click on a row makes the node pulse on the canvas.

## 4. How a person walks

- **Double-click expands** in Neo4j Browser (a second double-click
  undoes it), Linkurious, Memgraph Lab, NebulaGraph and TigerGraph
  (up to 200 neighbours). Bloom differs: a double-click opens the
  inspector, and expanding is in the menu and on a key.
- **Expanding by kind** is in every tool built for exploring: by
  relationship type and direction (Bloom, NebulaGraph), by the
  neighbour's type (Bloom, Linkurious, TigerGraph), with a filter on
  values (NebulaGraph, TigerGraph), over several steps (NebulaGraph,
  TigerGraph).
- **A node with very many neighbours gets its own treatment** in
  Linkurious only. A badge on the node shows how many relationships
  are not yet shown. Above a threshold a double-click opens a choice
  instead of expanding: which type, how many, the most or the least
  connected first.
- **New results are added, never swapped in.** TigerGraph: "your new
  exploration result will be merged together with the previous
  visualized graph", and what is new is marked with a thick border.
  Our explorer already adds; it does not mark what is new.
- **Removing is a view matter:** dismiss a node, dismiss the others,
  clear the scene (Bloom, Neo4j Browser).
- **Other walks:** the relationships among what is selected (Bloom's
  "reveal relationships"), a shortest path between two nodes (Bloom,
  NebulaGraph, TigerGraph), common neighbours (NebulaGraph).

## 5. Limits, and what is said at them

| Tool | Limit as its manual states it |
|---|---|
| Neo4j Bloom | a node query limit, from 100 to 10,000 |
| Memgraph Lab | 5,000 rows of a result; the status bar shows the true total |
| ArangoDB | 250 nodes and a depth of 2 by default |
| NebulaGraph | "no more than 5000" vertices and edges in 2D |
| TigerGraph | 5,000 vertices and 10,000 edges; 200 on a double-click |
| Linkurious | thresholds for an expand and for a very connected node |

Memgraph Lab is the one that says the true total when it cuts a
result short. Most manuals do not say what the person sees at the
limit.

## 6. A node in the address

None of the pages read describes an address that opens the tool on
one node. The nearest things are a saved query behind a share link
(Memgraph Lab, in its paid edition), a published snapshot with an
address of its own (Linkurious), and a start node typed into a
setting (ArangoDB). An explorer that takes a graph and a node in its
address would do something these manuals do not describe.

## 7. A narrow or short space

No manual says anything about a small window or another page's
frame. What they have is ways to give the canvas the whole space:
Bloom's presentation mode, a full-screen result in Neo4j Browser, a
panel that hides when its button is pressed again in TigerGraph,
panels that hide on a key in Cytoscape. The explorer's behaviour in a
frame has to be designed here; there is nothing to copy.

## What to take

1. **A node is called by its values, per type,** with a default the
   tool picks and the person can change, several values allowed, and
   a gap where a value is missing. The id is the fallback only.
2. **Finding has three doors:** a type's nodes, an id, a value. A
   search by value goes through an index or says what it costs; it
   never pretends.
3. **A row in a list shows the name and the value that matched.**
4. **The canvas keeps its room.** A node's details are in something
   that is closed until asked for, floats over the canvas or folds
   away, and can be widened.
5. **The details are a place to walk from:** the neighbours are
   listed there by kind, each by its name, and a click goes to one.
6. **Expanding can be by kind,** and a node with very many
   neighbours offers the choice instead of flooding the canvas.
7. **What is on the canvas can be listed and searched,** and the
   list and the canvas select together.
8. **A cut result says so and gives the true total** where it is
   cheap to know.

## Pages read

Neo4j Browser:
- <https://neo4j.com/docs/browser-manual/current/visual-tour/>
- <https://neo4j.com/docs/browser-manual/current/operations/browser-styling/>
- <https://neo4j.com/docs/browser/operations/result-frames/>

Neo4j Bloom, all under
<https://neo4j.com/docs/bloom-user-guide/current/>:
- `bloom-visual-tour/`, and under it `bloom-overview/`,
  `perspective-drawer/`, `legend-panel/`, `search-bar/`,
  `card-list/`, `bloom-scene-interactions/`, `settings-drawer/`
- `bloom-perspectives/bloom-perspectives/`,
  `bloom-perspectives/perspective-creation/`
- `bloom-tutorial/full-text-search/`
- `bloom-appendix/bloom-appendix/`

Memgraph Lab, all under <https://memgraph.com/docs/memgraph-lab>:
- `querying`, `features/graph-style-script` and two pages under it,
  `features/graph-schema`, `features/sharing-features`,
  `features/layout`

ArangoDB:
- <https://docs.arango.ai/arangodb/stable/components/web-interface/graphs/>

NebulaGraph Explorer, all under
<https://docs.nebula-graph.io/3.4.3/nebula-explorer/>:
- `graph-explorer/ex-ug-query-exploration/`,
  `graph-explorer/ex-ug-graph-exploration/`,
  `graph-explorer/node-filtering/`, `ex-ug-page-overview/`,
  `canvas-operations/canvas-overview/`,
  `canvas-operations/visualization-mode/`

TigerGraph GraphStudio 4.3, all under
<https://www.tigergraph.com/docs/ui/graphstudio/explore-graph/>:
- `search-for-vertices`, `expand-from-vertices`,
  `graph-exploration-panel`

Linkurious Enterprise 4.3, all under
<https://doc.linkurious.com/user-manual/latest/>:
- `captions/`, `search-nodes/`, `search-advanced/`, `expand/`,
  `visualization-inspect/`, `visualization-share/`, `filter-panel/`,
  `visualization-publish/`

Cytoscape, all under <https://manual.cytoscape.org/en/stable/>:
- `Finding_and_Filtering_Nodes_and_Edges.html`,
  `Node_and_Edge_Column_Data.html`, `Styles.html`,
  `Navigation_and_Layout.html`, `Quick_Tour_of_Cytoscape.html`

Gephi (its manual at `docs.gephi.org` had no page on these):
- <https://gephi.org/faq/>
- <https://seinecle.github.io/gephi-tutorials/generated-html/using-filters-en.html>
