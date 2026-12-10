// Frame wiring (GH #270, #271, #278, #279, #580).  All app state --
// the selected graph name, the open node and the active main-region
// tab -- lives here; the panes render from server responses and
// report events back.  Nothing is attached to window (the vendored
// cytoscape and CodeMirror UMD globals are read only inside
// explorer.js and prolog.js).

import { api } from "./api.js";
import { createRosterPane } from "./roster.js";
import { createStatsPane } from "./stats.js";
import { createExplorer } from "./explorer.js";
import { createNodePanel } from "./node-panel.js";
import { createClip } from "./clip.js";
import { createFind } from "./find.js";
import { createNamedBy } from "./named-by.js";
import { createWorkbench } from "./workbench.js";
import { createResults } from "./wb-results.js";
import { createWorkbenchSplitter } from "./wb-splitter.js";
import { createPrefs } from "./prefs.js";
import { createNames } from "./names.js";
import { createFrame } from "./frame.js";
import { createAddress, formatAddress } from "./address.js";

// OPEN is the id the node's panel is on, or null.
const state = { selected: null, open: null, tab: "explorer",
                surface: "builder" };

const byId = (id) => document.getElementById(id);

// What the browser keeps, and of it the person's naming choices for
// the picked graph, as the routes take them (design 3.7, 4).
const prefs = createPrefs();
const names = createNames({ prefs });
const namesParam = () =>
  (state.selected ? names.param(state.selected) : "");

const tabs = {
  explorer: { btn: document.getElementById("tab-explorer"),
              view: document.getElementById("explorer-view") },
  query: { btn: document.getElementById("tab-query"),
           view: document.getElementById("workbench-view") },
};

function showTab(name) {
  state.tab = name;
  for (const [key, t] of Object.entries(tabs)) {
    const on = key === name;
    t.view.hidden = !on;
    t.btn.classList.toggle("active", on);
    t.btn.setAttribute("aria-selected", String(on));
  }
  // Cytoscape measured a zero-size container while the tab was
  // hidden; re-measure now that it has one again (GH #278).
  if (name === "explorer") frame.measure();
}

// A read's step, as the server says it (the capabilities); Find's
// line names it before a search is run.
let readStep = 10000;

// Find (design 3.3): a row of either list asks to read its node;
// "Add these" puts rows on the canvas, which in a narrow page then
// takes the turn.
const find = createFind({
  els: {
    inGraph: byId("find-in-graph"),
    onCanvas: byId("find-on-canvas"),
    form: byId("find-form"),
    canvasForm: byId("canvas-form"),
    filter: byId("canvas-filter"),
    type: byId("find-type"),
    slot: byId("find-slot"),
    op: byId("find-op"),
    value: byId("find-value"),
    go: byId("find-go"),
    hint: byId("find-hint"),
    rows: byId("find-rows"),
    foot: byId("find-foot"),
  },
  readStep: () => readStep,
  namesParam,
  onRead: (brief) => readNode(brief),
  onAdd: (briefs) => {
    explorer.addBriefs(briefs);
    if (frame.size() === "narrow") frame.showCanvas();
  },
  drawn: () => explorer.drawn(),
  onType: (graph, type) => namedBy.show(graph, type),
});

// "Named by" (design 4): a change renames everything at once: Find's
// list is asked for again, the canvas's nodes of the type are named
// again, and so is the open node.
const namedBy = createNamedBy({
  buttonEl: byId("find-named"),
  popEl: byId("find-named-pop"),
  names,
  onRenamed: (type) => {
    find.rerun();
    explorer.rename(type);
    nodePanel.refresh(state.selected);
  },
});

// The page's address for a node of the picked graph (design 3.6),
// for "Copy address".
const addressOf = (id) => new URL(
  formatAddress({ graph: state.selected, node: id }),
  window.location.href).href;

// The node's panel is made before the canvas, which tells it of what
// is drawn as soon as it is made.
const nodePanel = createNodePanel({
  bodyEl: document.getElementById("node-body"),
  titleEl: document.getElementById("node-title"),
  kindEl: document.getElementById("node-kind"),
  backEl: byId("node-back"),
  forwardEl: byId("node-forward"),
  graphName: () => state.selected,
  namesParam,
  isDrawn: (id) => explorer.hasElement(id),
  addressOf,
  clip: createClip({ toastEl: byId("toast") }),
  onExpand: (id) => explorer.expandNode(id),
  onRemove: (id) => explorer.removeElement(id),
  onShow: (brief) => explorer.showNode(brief),
  // A neighbour's row walks to it along its edge; an edge's end is
  // read as a row of Find is.
  onWalk: ({ from, node, edge }) => {
    if (!from) {
      readNode(node);
      return;
    }
    nodePanel.show(state.selected, node.id);
    frame.want("node");
    explorer.walkTo(from, node, edge);
  },
  onAddKind: ({ from, type, direction, count }) =>
    explorer.addKind(from, type, direction, count),
  // An arrow: the canvas selects the node if it still has it.
  onRevisit: (id) => explorer.select(id),
  onOpened: ({ id, label }) => {
    state.open = id;
    frame.setNode(label);
    find.markOpen(id);
    syncAddress();
  },
  onClosed: () => {
    state.open = null;
    frame.setNode(null);
    find.markOpen(null);
    syncAddress();
  },
});

byId("node-dismiss").addEventListener("click", () => nodePanel.hide());

const explorer = createExplorer({
  hostEl: document.getElementById("cy"),
  placeholderEl: document.getElementById("canvas-placeholder"),
  countsEl: document.getElementById("canvas-counts"),
  legendEl: document.getElementById("canvas-legend"),
  noticeEl: document.getElementById("canvas-notice"),
  clearBtn: document.getElementById("canvas-clear"),
  fitBtn: document.getElementById("canvas-fit"),
  tooltipEl: document.getElementById("edge-tooltip"),
  clearRect: () => frame.clearRect(),
  namesParam,
  // A click on the canvas selects and shows the node in its panel,
  // which stays folded if it was (design 3.2).
  onElementSelect: (id) => nodePanel.show(state.selected, id),
  // The panel closes when what it is on goes (I7): a node's edges
  // go with it.
  onElementRemoved: (ids) => {
    if (ids.includes(state.open)) nodePanel.hide();
  },
  onCleared: () => nodePanel.hide(),
  onDrawn: () => {
    find.drawnChanged();
    nodePanel.drawnChanged();
  },
});


const frame = createFrame({
  appEl: byId("app"),
  mainEl: document.querySelector(".main-region"),
  canvasEl: byId("cy"),
  els: {
    graphButton: byId("graph-button"),
    graphName: byId("graph-name"),
    scrim: byId("scrim"),
    segFind: byId("seg-find"),
    segCanvas: byId("seg-canvas"),
    segNode: byId("seg-node"),
    findPanel: byId("find-panel"),
    findTab: byId("find-tab"),
    findFold: byId("find-fold"),
    nodePanel: byId("node-panel"),
    nodeTab: byId("node-tab"),
    nodeFold: byId("node-fold"),
    nodeGrip: byId("node-grip"),
  },
  prefs,
  onLayout: () => explorer.resize(),
});

const stats = createStatsPane({
  bodyEl: document.getElementById("stats-body"),
  // A type's row (S3): Find on that type, with no value.
  onTypeSelect: (type) => {
    showTab("explorer");
    frame.closeDrawer();
    frame.want("find");
    find.setType(type);
  },
  onStats: (name, answer) => find.setSchema(name, answer),
});

createWorkbenchSplitter({
  paneEl: document.getElementById("workbench-view"),
  handleEl: document.getElementById("wb-splitter"),
});

// Result-to-canvas handoff (GH #278): the surfaces hand over node ids
// only; the merge itself is the explorer's own entry point.  One
// results table serves both surfaces -- they answer in one envelope.
const results = createResults({
  statusEl: document.getElementById("wb-status"),
  tableEl: document.getElementById("wb-table"),
  sendBtn: document.getElementById("wb-send"),
  onSendToCanvas: (ids) => {
    showTab("explorer");
    explorer.addNodes(ids);
  },
});

// Free-text Prolog (GH #279): created only if the server advertises
// the capability, so a default GUI never even fetches CodeMirror.
let prolog = null;

const surfaces = {
  builder: { btn: document.getElementById("wb-tab-builder"),
             view: document.getElementById("wb-builder") },
  prolog: { btn: document.getElementById("wb-tab-prolog"),
            view: document.getElementById("wb-prolog") },
};

function showSurface(name) {
  state.surface = name;
  for (const [key, s] of Object.entries(surfaces)) {
    const on = key === name;
    s.view.hidden = !on;
    s.btn.classList.toggle("active", on);
    s.btn.setAttribute("aria-selected", String(on));
  }
  // The table below the splitter belongs to whichever surface last ran;
  // switching surfaces without clearing would show one pane's results
  // under the other's input.
  results.clear();
  // CodeMirror measured a zero-size container while hidden.
  if (name === "prolog" && prolog) prolog.refresh();
}

const workbench = createWorkbench({
  matchEl: document.getElementById("wb-match"),
  whereEl: document.getElementById("wb-where"),
  selectEl: document.getElementById("wb-select"),
  addVertexBtn: document.getElementById("wb-add-vertex"),
  addEdgeBtn: document.getElementById("wb-add-edge"),
  addSlotBtn: document.getElementById("wb-add-slot"),
  addCompareBtn: document.getElementById("wb-add-compare"),
  limitEl: document.getElementById("wb-limit"),
  runBtn: document.getElementById("wb-run"),
  errorEl: document.getElementById("wb-error"),
  results,
  // The builder already loads /types and /stats; the editor's overlay
  // needs exactly those names, so it rides along rather than refetching.
  onSchema: (name, names) => {
    if (prolog) prolog.setGraph(name, names);
  },
});

for (const [name, t] of Object.entries(tabs)) {
  t.btn.addEventListener("click", () => showTab(name));
}

for (const [name, s] of Object.entries(surfaces)) {
  s.btn.addEventListener("click", () => showSurface(name));
}

// CodeMirror 5 ships a UMD bundle, not an ES module: classic tags,
// injected only when the capability says the editor exists.
function loadScript(src) {
  return new Promise((resolve, reject) => {
    const el = document.createElement("script");
    el.src = src;
    el.addEventListener("load", () => resolve());
    el.addEventListener("error",
                        () => reject(new Error(`cannot load ${src}`)));
    document.head.appendChild(el);
  });
}

function loadStylesheet(href) {
  const el = document.createElement("link");
  el.rel = "stylesheet";
  el.href = href;
  document.head.appendChild(el);
}

async function enableProlog(capabilities) {
  loadStylesheet("vendor/codemirror.css");
  await loadScript("vendor/codemirror.js");
  // overlay.js is an ADDON, not part of lib/codemirror.js: without it
  // CodeMirror.overlayMode is undefined and building the vg-prolog mode
  // throws during editor construction (GH #279).
  await loadScript("vendor/codemirror-overlay.js");
  await loadScript("vendor/codemirror-commonlisp.js");
  const { createPrologPane } = await import("./prolog.js");
  prolog = createPrologPane({
    hostEl: document.getElementById("wb-editor"),
    limitEl: document.getElementById("wb-prolog-limit"),
    runBtn: document.getElementById("wb-prolog-run"),
    balanceEl: document.getElementById("wb-balance"),
    errorEl: document.getElementById("wb-prolog-error"),
    results,
    capabilities,
  });
}

// The page's address (design 3.6): #graph=NAME&node=ID, kept current
// as the picked graph and the open node change.
function syncAddress() {
  address.write({ graph: state.selected, node: state.open });
}

function graphIsOpen(name) {
  const g = name && roster.getGraph(name);
  return Boolean(g && g.open);
}

function selectGraph(name) {
  // Switching graphs empties the canvas and the node's panel:
  // nodes from another graph must never linger (GH #271).
  if (name !== state.selected) {
    nodePanel.hide();
    nodePanel.reset();
    find.leave();
  }
  state.selected = name;
  explorer.setGraph(name);
  roster.setSelected(name);
  stats.showGraph(name);
  // The workbench is schema-bound, so it reloads from scratch for the
  // new graph -- a stale pattern row cannot survive the switch.
  workbench.setGraph(name);
  // With an open graph picked the drawer has done its work; with
  // none the sidebar opens (design 3.1).
  frame.setGraph(name, graphIsOpen(name));
  if (graphIsOpen(name)) frame.closeDrawer();
  syncAddress();
}

// Arriving by an address (design 3.6): a graph part picks that graph,
// listed or not; a node part opens that node to be read.  A part
// that is absent changes nothing.
let arrival = 0;

// A node asked to be read by its brief (a row of Find; design 3.3).
// Its panel is put on it and wanted before the node is centred, so
// it lands in what is then clear.  An address still on its way is
// stale from here: the panel is no longer on its node.
function readNode(brief) {
  if (!state.selected) return;
  showTab("explorer");
  nodePanel.show(state.selected, brief.id);
  frame.want("node");
  explorer.showNode(brief);
}

async function arrive(place) {
  if (place.graph && place.graph !== state.selected) {
    selectGraph(place.graph);
  }
  const id = place.node;
  if (!id || !state.selected) {
    syncAddress();
    return;
  }
  showTab("explorer");
  if (id === state.open) {
    frame.want("node");
    return;
  }
  // A later arrival, a click on the canvas or a dismissal makes
  // this one stale.
  const token = ++arrival;
  const still = () => token === arrival && state.open === id;
  nodePanel.pending(id);
  frame.want("node");
  try {
    const body = await explorer.reveal(id, still);
    if (body && still()) nodePanel.showBody(body);
  } catch (err) {
    if (still()) nodePanel.showError(id, err.message);
  }
}

// The address the page was loaded with waits for the first roster
// answer: only then is it known which graphs there are.
let arriving = null;

const address = createAddress({
  onArrive: (place) => {
    if (arriving) arriving = place;
    else arrive(place);
  },
});
arriving = address.read();

const roster = createRosterPane({
  listEl: document.getElementById("roster-list"),
  refreshBtn: document.getElementById("roster-refresh"),
  errorStrip: document.getElementById("error-strip"),
  errorText: document.getElementById("error-strip-text"),
  errorDismiss: document.getElementById("error-strip-dismiss"),
  onSelect: selectGraph,
  onRosterChange: (graphs) => {
    const place = arriving;
    arriving = null;
    // A single open graph needs no pick (GH #554), unless the
    // address names one (design 3.6).
    const lone =
      !state.selected && graphs.length === 1 && graphs[0].open;
    if (lone && !(place && place.graph)) {
      selectGraph(graphs[0].name);
    } else {
      // Selection survives a refresh while its graph is still listed;
      // the stats pane re-renders either way (open state may have
      // changed under it).
      const current = graphs.find((g) => g.name === state.selected);
      if (state.selected && !current) {
        state.selected = null;
      }
      if (!current || !current.open) {
        // Closed (or vanished) selected graph: its canvas contents
        // and its schema-bound builder are stale by definition
        // (#271, #278).
        explorer.clear();
        nodePanel.hide();
        workbench.clear();
      }
      roster.setSelected(state.selected);
      stats.showGraph(state.selected);
      frame.setGraph(state.selected, graphIsOpen(state.selected));
      syncAddress();
    }
    if (place) arrive(place);
  },
});

// A broken editor must not look like a disabled one.  The sub-tab nav is
// revealed as soon as the SERVER says the capability is on, before
// anything is loaded, and a failure to load leaves the nav visible with
// the Prolog tab disabled and the reason on screen.  Previously the nav
// was revealed on enableProlog's last line, so any throw inside it left
// the tab hidden and indistinguishable from :allow-prolog being off --
// which is exactly how a missing CodeMirror addon went unnoticed
// (GH #279).
function prologUnavailable(reason) {
  const btn = surfaces.prolog.btn;
  btn.disabled = true;
  btn.classList.add("failed");
  btn.textContent = "Prolog (unavailable)";
  btn.title = reason;
  const errorEl = document.getElementById("wb-prolog-error");
  errorEl.textContent = reason;
  errorEl.hidden = false;
  showSurface("builder");
  roster.showError(reason);
}

// Capabilities first, roster second: the Prolog sub-tab must exist
// before a graph selection would populate it (GH #279).
async function boot() {
  let capabilities = null;
  try {
    capabilities = await api.capabilities();
  } catch (err) {
    // A GUI that cannot read its capabilities is still a working GUI:
    // the Prolog sub-tab simply never appears, which is honest -- we do
    // not know whether the server offers it.
    console.warn("capabilities unavailable:", err.message);
  }
  // A read-only GUI (GH #384) drops the roster's open/close verbs; the
  // endpoints refuse them regardless, so this is display, not control.
  if (capabilities && capabilities.readOnly) roster.setReadOnly(true);
  if (capabilities && capabilities.readStep > 0) {
    readStep = capabilities.readStep;
  }
  if (capabilities && capabilities.allowProlog && capabilities.prolog) {
    document.getElementById("wb-subtabs").hidden = false;
    try {
      await enableProlog(capabilities.prolog);
    } catch (err) {
      prologUnavailable(
        `The Prolog editor could not load: ${err.message}. The server ` +
        "offers free-text Prolog; this is a client-side fault.");
    }
  }
  roster.refresh();
}

boot();
