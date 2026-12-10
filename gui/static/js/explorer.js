// Explorer canvas (GH #271): cytoscape mount, Bloom-style additive
// expansion, view-local remove/clear.  Find's rows seed it (find.js,
// GH #581).  Strictly read-only -- no mutation endpoint is ever
// called.
//
// cytoscape's UMD build is not an ES module; index.html loads it with
// a classic <script> tag and this file reads window.cytoscape -- the
// ONE deliberate exception to the no-window-globals rule (see
// vendor/VENDOR.md).

import { api } from "./api.js";
import { nodeColor, edgeColor } from "./colors.js";

const NEIGHBORHOOD_LIMIT = 100; // edges one expansion may add
const KIND_LIMIT = 100;         // edges of one kind added at a time
const HANDOFF_LIMIT = 50;       // node ids one query handoff may seed
const BRIEFS_LIMIT = 100;       // ids one briefs request may name

const fmt = (n) => Number(n).toLocaleString("en-US");

// Until a node has a name it is known by its id's first eight digits.
const shortId = (id) => `${String(id).slice(0, 8)}…`;

// The canvas's three fixed colours are the page's theme's (GH #554):
// cytoscape takes no CSS, so they are read when the style is made,
// and made again when the system's setting changes.
function themeColor(name, fallback) {
  const value = getComputedStyle(document.documentElement)
    .getPropertyValue(name).trim();
  return value || fallback;
}

// A node's label is its name, cut at about 130 px; its type is its
// colour (design 3.5).  What the last action added has a dashed ring.
const cyStyle = () => [
  { selector: "node",
    style: {
      "background-color": "data(color)",
      "label": "data(name)",
      "color": themeColor("--text", "#d7dde4"),
      "font-size": "10px",
      "text-valign": "bottom",
      "text-margin-y": 4,
      "text-wrap": "ellipsis",
      "text-max-width": "130px",
      "width": 26,
      "height": 26,
      "border-width": 1,
      "border-style": "solid",
      "border-color": themeColor("--border", "#303a46"),
    } },
  { selector: "node.fresh",
    style: {
      "border-width": 2,
      "border-style": "dashed",
      "border-color": themeColor("--text", "#d7dde4"),
    } },
  { selector: "node:selected",
    style: {
      "border-width": 3,
      "border-style": "solid",
      "border-color": themeColor("--accent", "#4fa3d1"),
    } },
  { selector: "edge",
    style: {
      "line-color": "data(color)",
      "target-arrow-color": "data(color)",
      "target-arrow-shape": "triangle",
      "curve-style": "bezier",
      "width": 1.5,
      "arrow-scale": 0.9,
    } },
  { selector: "edge:selected",
    style: { "width": 3 } },
];

// Layout choice (GH #271): cose with randomize:false and no
// animation.  Existing nodes keep their positions as the starting
// state and new nodes are pre-placed on a ring around their anchor,
// so a merge nudges the picture instead of scrambling it.
const LAYOUT_OPTS = {
  name: "cose",
  animate: false,
  randomize: false,
  numIter: 400,
  fit: false,
  padding: 40,
  nodeDimensionsIncludeLabels: true,
};

// CLEARRECT gives the part of the canvas no panel covers, in the
// canvas's own pixels (frame.js): centring and Fit use it (design
// 3.2).
// NAMESPARAM gives the person's naming choices for the picked graph;
// every request that returns nodes sends it, and a node on the
// canvas carries its name (design 4, GH #581).  ONDRAWN() is told
// whenever the nodes drawn, or a name among them, change.
export function createExplorer({ hostEl, placeholderEl, countsEl,
                                 legendEl, noticeEl, clearBtn, fitBtn,
                                 tooltipEl, clearRect,
                                 namesParam = () => "",
                                 onElementSelect, onElementRemoved,
                                 onCleared, onDrawn }) {
  let graphName = null;
  // Bumped on clear/switch: a late response from the old graph (or a
  // cleared canvas) must never merge into the new one.
  let generation = 0;
  let lastExpand = { id: null, at: 0 };
  // The latest rename asked for each type: an earlier one's answers
  // are dropped.
  const renames = new Map();

  const cy = window.cytoscape({
    container: hostEl,
    style: cyStyle(),
    wheelSensitivity: 0.3,
  });
  window.matchMedia("(prefers-color-scheme: light)")
    .addEventListener("change", () => cy.style(cyStyle()));

  function refreshStatus() {
    const n = cy.nodes().length;
    const e = cy.edges().length;
    countsEl.textContent = `${n} node${n === 1 ? "" : "s"} · ` +
      `${e} edge${e === 1 ? "" : "s"}`;
    placeholderEl.hidden = n > 0;
    if (onDrawn) onDrawn();
    // A dot and a name for each type drawn (design 3.1).
    const types = [...new Set(cy.nodes().map((x) => x.data("type")))];
    legendEl.textContent = "";
    for (const type of types.sort()) {
      const item = document.createElement("span");
      item.className = "legend-item";
      const dot = document.createElement("span");
      dot.className = "legend-dot";
      dot.style.background = nodeColor(type);
      item.append(dot, type);
      legendEl.appendChild(item);
    }
  }

  function notice(text) {
    noticeEl.textContent = text || "";
  }

  // The middle of the clear part, as a place in the graph's space.
  function clearCentre() {
    const r = clearRect();
    const z = cy.zoom();
    const pan = cy.pan();
    return { x: (r.x + r.w / 2 - pan.x) / z,
             y: (r.y + r.h / 2 - pan.y) / z };
  }

  function centre(ele) {
    if (!ele || ele.length === 0) return;
    const r = clearRect();
    const z = cy.zoom();
    const p = ele.isNode() ? ele.position() : ele.midpoint();
    cy.pan({ x: r.x + r.w / 2 - p.x * z,
             y: r.y + r.h / 2 - p.y * z });
  }

  // Everything into the clear part, never magnified past life size.
  function fit() {
    if (cy.nodes().length === 0) return;
    const r = clearRect();
    const bb = cy.elements().boundingBox();
    const zoom = Math.max(0.15, Math.min(
      1, (r.w - 70) / Math.max(bb.w, 1), (r.h - 70) / Math.max(bb.h, 1)));
    cy.viewport({ zoom, pan: {
      x: r.x + r.w / 2 - (bb.x1 + bb.w / 2) * zoom,
      y: r.y + r.h / 2 - (bb.y1 + bb.h / 2) * zoom } });
  }

  // After an expansion from ID: when the node and its neighbours
  // are not all in the clear part, as they are drawn now, the view
  // draws back to show everything; otherwise it stays as it is
  // (design 3.5).
  function drawBack(id) {
    const ele = cy.getElementById(id);
    if (ele.length === 0) return;
    const r = clearRect();
    const bb = ele.closedNeighborhood().renderedBoundingBox(
      { includeLabels: false });
    if (bb.x1 < r.x || bb.x2 > r.x + r.w ||
        bb.y1 < r.y || bb.y2 > r.y + r.h) {
      fit();
    }
  }

  function clear() {
    generation += 1;
    cy.elements().remove();
    notice("");
    tooltipEl.hidden = true;
    refreshStatus();
    // The node's panel may still show a removed element (GH #271).
    if (onCleared) onCleared();
  }

  function setGraph(name) {
    if (name !== graphName) {
      graphName = name;
      clear();
    }
  }

  // Merge NODES/EDGES ({id, type, name} wire briefs) additively --
  // never resets the canvas.  New nodes start on a deterministic ring
  // around ANCHORID's position (or the middle of the clear part),
  // then one cose pass settles the whole picture.  The nodes it adds
  // are marked, and the marks of the action before go (design 3.5).
  function merge(nodes, edges, anchorId) {
    cy.nodes(".fresh").removeClass("fresh");
    const anchor = anchorId && cy.getElementById(anchorId);
    const center = (anchor && anchor.length > 0)
      ? anchor.position()
      : clearCentre();
    const fresh = (nodes || []).filter(
      (n) => cy.getElementById(n.id).length === 0);
    // The anchor, when it is new too, takes the middle of its ring.
    const ring = fresh.filter((n) => n.id !== anchorId);
    const put = (n, position) => cy.add({
      group: "nodes",
      classes: "fresh",
      data: { id: n.id, type: n.type, name: n.name || shortId(n.id),
              color: nodeColor(n.type) },
      position,
    });
    if (ring.length < fresh.length) {
      put(fresh.find((n) => n.id === anchorId), { ...center });
    }
    ring.forEach((n, i) => {
      const angle = (2 * Math.PI * i) / ring.length;
      put(n, { x: center.x + 90 * Math.cos(angle),
               y: center.y + 90 * Math.sin(angle) });
    });
    let added = fresh.length;
    for (const e of (edges || [])) {
      if (cy.getElementById(e.id).length === 0 &&
          cy.getElementById(e.from).length > 0 &&
          cy.getElementById(e.to).length > 0) {
        cy.add({
          group: "edges",
          data: { id: e.id, type: e.type, source: e.from,
                  target: e.to, color: edgeColor(e.type) },
        });
        added += 1;
      }
    }
    // Nothing new leaves the picture as it is: a node asked for
    // again is only selected and centred.
    if (added === 0) return;
    if (cy.nodes().length > 1) settle(anchor);
    if (cy.nodes().length === fresh.length) fit();
    refreshStatus();
  }

  const middle = (eles) => {
    const bb = eles.boundingBox({ includeLabels: false });
    return { x: bb.x1 + bb.w / 2, y: bb.y1 + bb.h / 2 };
  };

  // One cose pass over the whole picture.  cose packs the picture
  // from the origin of its own space, wherever the view is, so the
  // picture is then moved back: ANCHOR, or else the middle of what
  // was drawn before, stays where it was (design 3.5, C5).
  function settle(anchor) {
    const held = (anchor && anchor.length > 0)
      ? anchor : cy.nodes().not(".fresh");
    const before = held.length > 0 ? middle(held) : null;
    cy.layout(LAYOUT_OPTS).run();
    if (!before) return;
    const after = middle(held);
    cy.nodes().shift({ x: before.x - after.x, y: before.y - after.y });
  }

  // Every node drawn, for Find's list of the canvas.
  function drawn() {
    return cy.nodes().map((n) => ({ id: n.id(), type: n.data("type"),
                                    name: n.data("name") }));
  }

  // A change of "Named by" for TYPE (design 4): the canvas's nodes
  // of exactly that type are named again through the briefs route,
  // a hundred ids a request.
  async function rename(type) {
    if (!graphName) return;
    const gen = generation;
    const mine = (renames.get(type) || 0) + 1;
    renames.set(type, mine);
    const ids = cy.nodes().filter((n) => n.data("type") === type)
      .map((n) => n.id());
    for (let i = 0; i < ids.length; i += BRIEFS_LIMIT) {
      let body;
      try {
        body = await api.briefs(graphName,
                                ids.slice(i, i + BRIEFS_LIMIT),
                                namesParam());
      } catch {
        return;
      }
      // The canvas cleared or switched, or a later change of names.
      if (gen !== generation || renames.get(type) !== mine) return;
      for (const brief of (body.nodes || [])) {
        const ele = cy.getElementById(brief.id);
        if (ele.length > 0) {
          ele.data("name", brief.name || shortId(brief.id));
        }
      }
    }
    if (ids.length > 0 && onDrawn) onDrawn();
  }

  // What has the id ID is alone selected, and centred in the clear
  // part; when it is not drawn, nothing is selected.
  function select(id) {
    const ele = cy.getElementById(id);
    cy.elements().unselect();
    if (ele.length === 0) return;
    ele.select();
    centre(ele);
  }

  // A node asked for by its brief (a row of Find): on the canvas,
  // selected and centred.
  function showNode(brief) {
    merge([brief], [], null);
    select(brief.id);
  }

  // A neighbour walked to from the open node (design 3.4): both on
  // the canvas with the edge between, the neighbour selected.
  function walkTo(from, node, edge) {
    merge([from, node], edge ? [edge] : [], from.id);
    select(node.id);
  }

  // One kind of FROM's neighbours on the canvas (design 3.4, 5.8):
  // 100 edges at the most, asked for in as many pages as that takes.
  // COUNT is how many edges of the kind the node has, for the notice.
  async function addKind(from, type, direction, count) {
    if (!graphName) return;
    const gen = generation;
    const nodes = new Map();
    const edges = [];
    let after = "";
    try {
      while (edges.length < KIND_LIMIT) {
        const body = await api.neighbors(graphName, from.id, {
          type, direction, limit: KIND_LIMIT - edges.length, after,
          names: namesParam() });
        if (gen !== generation) return; // canvas cleared/switched
        for (const n of (body.nodes || [])) nodes.set(n.id, n);
        edges.push(...(body.edges || []));
        if (!body.next) break;
        after = body.next;
      }
    } catch (err) {
      if (gen === generation) notice(err.message);
      return;
    }
    merge([from, ...nodes.values()], edges, from.id);
    drawBack(from.id);
    const arrow = direction === "out" ? "→" : "←";
    notice(count > edges.length
           ? `${from.name} ${arrow} ${type}: ${fmt(edges.length)} of ` +
             `${fmt(count)} edges shown`
           : "");
  }

  // Find's "Add these N": on the canvas, then everything in view.
  function addBriefs(briefs) {
    merge(briefs, [], null);
    fit();
  }

  async function expandNode(id) {
    if (!graphName) return;
    // dblclick and dbltap can both fire for one gesture; one fetch
    // per gesture is enough.
    const now = Date.now();
    if (lastExpand.id === id && now - lastExpand.at < 500) return;
    lastExpand = { id, at: now };
    const gen = generation;
    try {
      const body = await api.neighborhood(graphName, id,
                                          NEIGHBORHOOD_LIMIT,
                                          namesParam());
      if (gen !== generation) return; // canvas cleared/switched
      merge(body.nodes, body.edges, id);
      drawBack(id);
      // A cut expansion says the true total (design 3.5, C6).
      const shown = (body.edges || []).length;
      notice(body.truncated
             ? `${cy.getElementById(id).data("name")}: ${fmt(shown)} ` +
               `of ${fmt(body.total)} edges shown`
             : "");
    } catch (err) {
      if (gen !== generation) return;
      notice(err.message);
    }
  }

  // Query-result handoff (GH #278): seed or additively merge the nodes
  // a workbench row named by id.  One briefs request gives each its
  // type and name (design 5.7); an id that is no vertex of this graph
  // is left out of the answer -- the canvas seeds vertices only.
  // Edges between the seeded nodes appear on expansion, as they do
  // for any other seed.
  async function addNodes(ids) {
    if (!graphName || !ids || ids.length === 0) return;
    const gen = generation;
    const wanted = ids.slice(0, HANDOFF_LIMIT);
    const body = await api.briefs(graphName, wanted, namesParam())
      .catch(() => ({ nodes: [] }));
    if (gen !== generation) return; // canvas cleared/switched
    const briefs = body.nodes || [];
    merge(briefs, [], null);
    const missed = wanted.length - briefs.length;
    notice([
      ids.length > wanted.length
        ? `showing ${wanted.length} of ${ids.length} result nodes ` +
          `(limit ${HANDOFF_LIMIT})`
        : "",
      missed > 0 ? `${missed} id(s) were not vertices of this graph` : "",
    ].filter(Boolean).join(" — "));
  }

  // An address's node (design 3.6): a vertex is put on the canvas,
  // an edge with its two ends; either is selected and centred.
  // Resolves to the node route's answer, or to null when the canvas
  // was cleared meanwhile or STILL says the asking is stale; rejects
  // with the route's error.
  async function reveal(id, still) {
    if (!graphName) return null;
    const gen = generation;
    const body = await api.node(graphName, id, namesParam());
    if (gen !== generation || (still && !still())) return null;
    if (body.from !== undefined) {
      merge([body.fromNode, body.toNode].filter(Boolean),
            [{ id: body.id, type: body.type,
               from: body.from, to: body.to }], null);
    } else {
      merge([{ id: body.id, type: body.type, name: body.name }],
            [], null);
    }
    const ele = cy.getElementById(body.id);
    cy.elements().unselect();
    ele.select();
    centre(ele);
    return body;
  }

  // Cytoscape reads its container's size on mount; a tab switch or
  // a change of the frame gives it another, so re-measure (GH #278).
  function resize() {
    cy.resize();
  }

  // View-local removal: cytoscape drops the node's connected edges
  // with it, so nothing dangles.  ONELEMENTREMOVED is told every id
  // that went.
  function removeElement(id) {
    const ele = cy.getElementById(id);
    if (ele.length > 0) {
      const gone = ele.union(ele.connectedEdges()).map((e) => e.id());
      ele.remove();
      refreshStatus();
      if (onElementRemoved) onElementRemoved(gone);
    }
  }

  clearBtn.addEventListener("click", clear);
  fitBtn.addEventListener("click", fit);

  // Single click/tap = select and show; double = expand; right-click
  // (cxttap) = view-local remove.  cytoscape calls any two clicks
  // within a quarter of a second a double click on the second one's
  // target, so only two on the same node expand it.
  let tapped = { id: null, before: null };
  cy.on("tap", (ev) => {
    const id = ev.target === cy ? null : ev.target.id();
    tapped = { id, before: tapped.id };
  });
  cy.on("tap", "node, edge", (ev) => {
    if (onElementSelect) onElementSelect(ev.target.id());
  });
  cy.on("dblclick dbltap", "node", (ev) => {
    if (tapped.before !== ev.target.id()) return;
    expandNode(ev.target.id());
  });
  cy.on("cxttap", "node, edge", (ev) => {
    removeElement(ev.target.id());
  });

  // Cheap DOM tooltip: edge type on hover (cytoscape has no titles).
  cy.on("mouseover", "edge", (ev) => {
    const pos = ev.target.midpoint();
    const pan = cy.pan();
    const zoom = cy.zoom();
    tooltipEl.textContent = ev.target.data("type");
    tooltipEl.style.left =
      `${pos.x * zoom + pan.x + 12 + hostEl.offsetLeft}px`;
    tooltipEl.style.top =
      `${pos.y * zoom + pan.y - 8 + hostEl.offsetTop}px`;
    tooltipEl.hidden = false;
  });
  cy.on("mouseout", "edge", () => {
    tooltipEl.hidden = true;
  });

  refreshStatus();

  return { setGraph, clear, showNode, addBriefs, drawn, rename,
           expandNode, removeElement, addNodes, reveal, fit, resize,
           select, walkTo, addKind,
           hasElement: (id) => cy.getElementById(id).length > 0 };
}
