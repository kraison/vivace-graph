// The open node (design 3.4, GH #582; the inspector of GH #271
// before it): asks /node/:id and shows a vertex (its name and type,
// its whole id, its counts, every slot) or an edge (its type, its
// ends by name, its slots) in the node's panel.  The frame shows and
// folds the panel.  Read-only; Remove is view-local.

import { api } from "./api.js";
import { edgeColor } from "./colors.js";
import { valueCell } from "./values.js";
import { edgeGroups } from "./edge-groups.js";

const fmt = (n) => Number(n).toLocaleString("en-US");

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

function button(text, id, onClick, title) {
  const b = el("button", null, text);
  b.type = "button";
  if (id) b.id = id;
  if (title) b.title = title;
  b.addEventListener("click", onClick);
  return b;
}

function slotsTable(slots) {
  const table = el("table", "slots-table");
  const body = document.createElement("tbody");
  const entries = Object.entries(slots || {});
  if (entries.length === 0) {
    const tr = document.createElement("tr");
    tr.appendChild(el("td", "dim", "no slots"));
    body.appendChild(tr);
  }
  for (const [name, value] of entries) {
    const tr = document.createElement("tr");
    tr.append(el("td", "slot-name", name), valueCell(value));
    body.appendChild(tr);
  }
  table.appendChild(body);
  return table;
}

// Until a node's answer gives its name, it is known by its id's
// first eight digits.
const shortId = (id) => `${String(id).slice(0, 8)}…`;

// ONOPENED({id, label}) is called when a node is asked for, with the
// short id for a label, and again when its answer gives a name;
// ONCLOSED() when the panel has nothing to show.  NAMESPARAM gives
// the person's naming choices, sent with the request (design 4).
// ISDRAWN(id) says whether the canvas has the node; ADDRESSOF(id) is
// the page's address for it; CLIP copies.  ONEXPAND(id),
// ONREMOVE(id), ONSHOW(brief): the buttons.  ONWALK({from, node,
// edge}): a neighbour was asked for; an edge's end comes with NODE
// alone.  ONADDKIND: edge-groups.js.  GRAPHNAME() is the picked
// graph.  BACKEL and FORWARDEL are the two arrows; ONREVISIT(id):
// one was pressed, and the panel is on ID again.
export function createNodePanel({ bodyEl, titleEl, kindEl, backEl,
                                  forwardEl, graphName,
                                  namesParam = () => "", isDrawn,
                                  addressOf, clip, onExpand, onRemove,
                                  onShow, onWalk, onAddKind,
                                  onRevisit, onOpened, onClosed }) {
  // Same stale-token pattern as stats.js: a slow response for an
  // element the user has since clicked away from must not win.
  let requestToken = 0;
  // The id the panel is on, or null, and its answer once it came.
  let current = null;
  let shown = null;
  // The walk's history (design 3.4): the ids opened, in order, and
  // the place in them.  It outlives a dismissal; reset() empties it.
  let trail = [];
  let place = -1;

  function arrows() {
    backEl.disabled = place <= 0;
    forwardEl.disabled = place >= trail.length - 1;
  }

  // ID is opened: it goes after the place, and what was ahead is
  // forgotten.  Opening what the place is on adds nothing.
  function visit(id) {
    if (trail[place] === id) return;
    trail = trail.slice(0, place + 1);
    trail.push(id);
    place = trail.length - 1;
  }

  function head(id, label, kind, color) {
    current = id;
    arrows();
    titleEl.textContent = label;
    // The head shows three lines of a long name; hovering, all.
    titleEl.title = label;
    titleEl.style.color = color || "";
    kindEl.textContent = kind || "";
    if (onOpened) onOpened({ id, label });
  }

  function hide() {
    requestToken += 1;
    current = null;
    shown = null;
    bodyEl.textContent = "";
    titleEl.textContent = "";
    titleEl.title = "";
    titleEl.style.color = "";
    kindEl.textContent = "";
    if (onClosed) onClosed();
  }

  function idLine(id) {
    const line = el("div", "id-line");
    line.append(
      el("span", "dim", "id"), el("code", null, id),
      button("Copy id", "node-copy-id", () => clip.copy(id, "Id")),
      button("Copy address", "node-copy-address",
             () => clip.copy(addressOf(id), "Address"),
             "An address that opens the explorer on this"));
    return line;
  }

  // Expand, then Remove for a node that is drawn and "Show on
  // canvas" for one that is not.
  function vertexActions(node) {
    const actions = el("div", "node-actions");
    actions.dataset.drawn = String(isDrawn(node.id));
    actions.appendChild(button(
      "Expand", "node-expand", () => onExpand(node.id),
      "Add its neighbours to the canvas, 100 edges at the most"));
    if (isDrawn(node.id)) {
      actions.appendChild(button("Remove", "node-remove", () => {
        onRemove(node.id);
        hide();
      }, "Remove from canvas (view only)"));
    } else {
      actions.appendChild(button(
        "Show on canvas", "node-show",
        () => onShow({ id: node.id, type: node.type,
                       name: node.name })));
    }
    return actions;
  }

  function renderVertex(node) {
    head(node.id, node.name || shortId(node.id), node.type);
    bodyEl.textContent = "";
    bodyEl.appendChild(idLine(node.id));
    bodyEl.appendChild(el("p", "node-degrees",
                          `in ${fmt(node.inEdgeCount)} · ` +
                          `out ${fmt(node.outEdgeCount)}`));
    bodyEl.appendChild(vertexActions(node));
    bodyEl.appendChild(el("h3", null, "Slots"));
    bodyEl.appendChild(slotsTable(node.slots));
    bodyEl.appendChild(el("h3", null, "Edges"));
    bodyEl.appendChild(edgeGroups({
      graphName: graphName(), node, namesParam, onWalk, onAddKind }));
  }

  // One end of an edge: by name, a way to that node; an end that is
  // no longer a node by its id alone.
  function endLine(word, id, brief) {
    const line = el("div", "end");
    line.appendChild(el("span", "dim", `${word} `));
    const short = el("code", "dim", shortId(id));
    short.title = id;
    if (brief) {
      const link = button(brief.name || shortId(id), null,
                          () => onWalk({ node: brief }));
      link.className = "link";
      line.append(link, " ", el("span", "chip", brief.type), " ",
                  short);
    } else {
      line.append(short, " ", el("span", "dim", "(no longer a node)"));
    }
    return line;
  }

  function renderEdge(edge) {
    head(edge.id, edge.type, "edge", edgeColor(edge.type));
    bodyEl.textContent = "";
    bodyEl.appendChild(idLine(edge.id));
    const ends = el("div", "ends");
    ends.append(endLine("from", edge.from, edge.fromNode),
                endLine("to", edge.to, edge.toNode));
    bodyEl.appendChild(ends);
    const actions = el("div", "node-actions");
    actions.appendChild(button("Remove", "node-remove", () => {
      onRemove(edge.id);
      hide();
    }, "Remove from canvas (view only)"));
    bodyEl.appendChild(actions);
    bodyEl.appendChild(el("h3", null, "Slots"));
    bodyEl.appendChild(slotsTable(edge.slots));
  }

  // The panel is on ID from now, its answer still to come.
  function wait(id) {
    requestToken += 1;
    shown = null;
    head(id, shortId(id), "");
    bodyEl.textContent = "";
    return requestToken;
  }

  // The same for a node opened from outside (an address), whose
  // answer the caller brings with showBody or showError.
  function pending(id) {
    visit(id);
    return wait(id);
  }

  // An answer of the node route, already in hand.
  function showBody(body) {
    requestToken += 1;
    shown = body;
    const top = bodyEl.scrollTop;
    // An edge body carries from/to; a vertex carries edge counts.
    if (body.from !== undefined) renderEdge(body);
    else renderVertex(body);
    bodyEl.scrollTop = top;
  }

  function showError(id, message) {
    requestToken += 1;
    shown = null;
    head(id, shortId(id), "");
    bodyEl.textContent = "";
    bodyEl.appendChild(el("p", "node-error", message));
  }

  async function ask(graph, id) {
    const token = wait(id);
    try {
      const body = await api.node(graph, id, namesParam());
      if (token !== requestToken) return; // stale response, drop it
      showBody(body);
    } catch (err) {
      if (token !== requestToken) return;
      showError(id, err.message);
    }
  }

  // A node or an edge is opened: by a click, a row, a neighbour.
  async function show(graph, id) {
    if (!graph) return;
    visit(id);
    await ask(graph, id);
  }

  // An arrow: the place moves, and nothing is added.
  function step(by) {
    const id = trail[place + by];
    if (id === undefined || !graphName()) return;
    place += by;
    ask(graphName(), id);
    if (onRevisit) onRevisit(id);
  }

  function reset() {
    trail = [];
    place = -1;
    arrows();
  }

  backEl.addEventListener("click", () => step(-1));
  forwardEl.addEventListener("click", () => step(1));

  // Ask again for the node the panel is on (a change of "Named
  // by"), leaving what is shown until the answer comes.
  async function refresh(graphName) {
    if (!graphName || current === null) return;
    const id = current;
    const token = ++requestToken;
    try {
      const body = await api.node(graphName, id, namesParam());
      if (token !== requestToken) return;
      showBody(body);
    } catch (err) {
      if (token !== requestToken) return;
      showError(id, err.message);
    }
  }

  // The canvas gained or lost something: when it gained or lost
  // the open node, Remove and "Show on canvas" change places, and
  // the keyboard stays on the button it was on, or on the one that
  // took its place.
  function drawnChanged() {
    if (!shown || shown.from !== undefined) return;
    const old = bodyEl.querySelector(".node-actions");
    if (!old || old.dataset.drawn === String(isDrawn(shown.id))) return;
    const held = old.contains(document.activeElement)
      ? document.activeElement.id : null;
    const next = vertexActions(shown);
    old.replaceWith(next);
    if (held) {
      (next.querySelector(`#${held}`) || next.lastElementChild).focus();
    }
  }

  return { show, pending, showBody, showError, hide, refresh,
           drawnChanged, reset };
}
