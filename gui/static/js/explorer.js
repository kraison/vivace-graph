// Explorer canvas (GH #271): cytoscape mount, type-sample entry ramp,
// Bloom-style additive expansion, view-local remove/clear.  Strictly
// read-only -- no mutation endpoint is ever called.
//
// cytoscape's UMD build is not an ES module; index.html loads it with
// a classic <script> tag and this file reads window.cytoscape -- the
// ONE deliberate exception to the no-window-globals rule (see
// vendor/VENDOR.md).

import { api } from "./api.js";

const SAMPLE_LIMIT = 50;        // /nodes default, made explicit so
const NEIGHBORHOOD_LIMIT = 100; // truncation notices can name it
const HANDOFF_LIMIT = 50;       // node ids one query handoff may seed

// Deterministic type -> hue: djb2 over the type name, mod 360.
// Stable across sessions by construction (no randomness, no state).
// Hues moved once when type names went kebab on the wire (GH #277) --
// the mapping is over whatever string the API sends, by design.
export function typeHue(type) {
  let h = 5381;
  for (let i = 0; i < type.length; i += 1) {
    h = ((h * 33) ^ type.charCodeAt(i)) >>> 0;
  }
  return h % 360;
}

const nodeColor = (type) => `hsl(${typeHue(type)}, 55%, 50%)`;
const edgeColor = (type) => `hsl(${typeHue(type)}, 45%, 55%)`;

// The canvas's three fixed colours are the page's theme's (GH #554):
// cytoscape takes no CSS, so they are read when the style is made,
// and made again when the system's setting changes.
function themeColor(name, fallback) {
  const value = getComputedStyle(document.documentElement)
    .getPropertyValue(name).trim();
  return value || fallback;
}

const cyStyle = () => [
  { selector: "node",
    style: {
      "background-color": "data(color)",
      "label": "data(type)",
      "color": themeColor("--text-dim", "#8b96a3"),
      "font-size": "9px",
      "text-valign": "bottom",
      "text-margin-y": 4,
      "width": 26,
      "height": 26,
      "border-width": 1,
      "border-color": themeColor("--border", "#303a46"),
    } },
  { selector: "node:selected",
    style: {
      "border-width": 3,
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
};

const FIND_RESTING =
  "Click a vertex type in the stats to list its nodes.";

// CLEARRECT gives the part of the canvas no panel covers, in the
// canvas's own pixels (frame.js): centring and Fit use it (design
// 3.2).  The list of a type's nodes renders inside Find's panel;
// showing and folding that panel is the frame's (GH #580).
// NAMESPARAM gives the person's naming choices for the picked graph;
// every request that returns nodes sends it, and a node on the
// canvas carries its name (design 4, GH #581).
export function createExplorer({ hostEl, placeholderEl, countsEl,
                                 legendEl, noticeEl, clearBtn, fitBtn,
                                 pickTitle, pickNotice, pickItems,
                                 tooltipEl, clearRect,
                                 namesParam = () => "",
                                 onElementSelect, onElementRemoved,
                                 onCleared, onPicked }) {
  let graphName = null;
  // Bumped on clear/switch: a late response from the old graph (or a
  // cleared canvas) must never merge into the new one.
  let generation = 0;
  let sampleToken = 0;
  let lastExpand = { id: null, at: 0 };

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

  function resetPickList() {
    sampleToken += 1;
    pickTitle.textContent = "Find";
    pickNotice.textContent = FIND_RESTING;
    pickItems.textContent = "";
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

  function clear() {
    generation += 1;
    cy.elements().remove();
    resetPickList();
    notice("");
    tooltipEl.hidden = true;
    refreshStatus();
    // The inspector may still show a removed element (GH #271 m-1).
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
  // then one cose pass settles the whole picture.
  function merge(nodes, edges, anchorId) {
    const anchor = anchorId && cy.getElementById(anchorId);
    const center = (anchor && anchor.length > 0)
      ? anchor.position()
      : clearCentre();
    const fresh = (nodes || []).filter(
      (n) => cy.getElementById(n.id).length === 0);
    fresh.forEach((n, i) => {
      const angle = (2 * Math.PI * i) / fresh.length;
      cy.add({
        group: "nodes",
        data: { id: n.id, type: n.type, name: n.name || "",
                color: nodeColor(n.type) },
        position: { x: center.x + 90 * Math.cos(angle),
                    y: center.y + 90 * Math.sin(angle) },
      });
    });
    for (const e of (edges || [])) {
      if (cy.getElementById(e.id).length === 0 &&
          cy.getElementById(e.from).length > 0 &&
          cy.getElementById(e.to).length > 0) {
        cy.add({
          group: "edges",
          data: { id: e.id, type: e.type, source: e.from,
                  target: e.to, color: edgeColor(e.type) },
        });
      }
    }
    if (cy.nodes().length > 1) cy.layout(LAYOUT_OPTS).run();
    if (cy.nodes().length === fresh.length) fit();
    refreshStatus();
  }

  function seedNode(brief) {
    merge([brief], [], null);
    centre(cy.getElementById(brief.id));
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
      const shown = (body.edges || []).length;
      notice(body.truncated
             ? `neighborhood of ${id.slice(0, 8)}… truncated — ` +
               `showing ${shown} edge${shown === 1 ? "" : "s"} ` +
               `of more (limit ${NEIGHBORHOOD_LIMIT})`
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
  // with it, so nothing dangles.
  function removeElement(id) {
    const ele = cy.getElementById(id);
    if (ele.length > 0) {
      ele.remove();
      refreshStatus();
      if (onElementRemoved) onElementRemoved(id);
    }
  }

  async function showTypeSample(type) {
    if (!graphName) return;
    const gen = generation;
    const token = ++sampleToken;
    const stale = () => gen !== generation || token !== sampleToken;
    pickTitle.textContent = `Pick a ${type} node`;
    pickItems.textContent = "";
    pickNotice.textContent = "loading…";
    try {
      const body = await api.nodes(graphName, {
        type, limit: SAMPLE_LIMIT, names: namesParam() });
      if (stale()) return;
      pickItems.textContent = "";
      pickNotice.textContent = body.truncated
        ? `showing ${body.nodes.length} of more ` +
          `(limit ${SAMPLE_LIMIT})`
        : `${body.nodes.length} node${
            body.nodes.length === 1 ? "" : "s"}`;
      if (body.nodes.length === 0) {
        pickNotice.textContent = "no nodes of this type";
        return;
      }
      for (const n of body.nodes) {
        const li = document.createElement("li");
        const id = document.createElement("span");
        id.className = "pick-id";
        id.textContent = n.id;
        const ty = document.createElement("span");
        ty.className = "pick-type";
        ty.textContent = n.type;
        li.append(id, ty);
        li.addEventListener("click", () => {
          // Find folds first, so the node is centred in what is
          // then clear.
          if (onPicked) onPicked();
          seedNode(n);
        });
        pickItems.appendChild(li);
      }
    } catch (err) {
      if (stale()) return;
      pickItems.textContent = "";
      pickNotice.textContent = err.message;
    }
  }

  clearBtn.addEventListener("click", clear);
  fitBtn.addEventListener("click", fit);

  // Single click/tap = select and show; double = expand; right-click
  // (cxttap) = view-local remove.
  cy.on("tap", "node, edge", (ev) => {
    if (onElementSelect) onElementSelect(ev.target.id());
  });
  cy.on("dblclick dbltap", "node", (ev) => {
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

  resetPickList();
  refreshStatus();

  return { setGraph, clear, showTypeSample, expandNode,
           removeElement, addNodes, reveal, fit, resize,
           hasElement: (id) => cy.getElementById(id).length > 0 };
}
