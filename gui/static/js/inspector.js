// The open node (GH #271; in its panel since GH #580): fetches
// /node/:id on demand and renders a vertex (id, slots, in/out counts,
// Expand/Remove) or an edge (id, from/to, slots) into the panel's
// body.  The panel's title is the node's name, with its type beside
// it; the frame shows and folds the panel.  Read-only; Remove is
// view-local.

import { api } from "./api.js";

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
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
    tr.appendChild(el("td", "slot-name", name));
    // Values arrive already JSON-decoded; render compactly.
    tr.appendChild(el("td", "slot-value",
                      value === null ? "null"
                      : typeof value === "object"
                        ? JSON.stringify(value)
                        : String(value)));
    body.appendChild(tr);
  }
  table.appendChild(body);
  return table;
}

function idLine(label, id) {
  const p = el("p", "inspector-id");
  p.appendChild(el("span", "dim", `${label} `));
  p.appendChild(el("code", null, id));
  return p;
}

// Until a node's answer gives its name, it is known by its id's
// first eight digits.
const shortId = (id) => `${String(id).slice(0, 8)}…`;

// ONOPENED({id, label}) is called when a node is asked for, with the
// short id for a label, and again when its answer gives a name;
// ONCLOSED() when the panel has nothing to show.  NAMESPARAM gives
// the person's naming choices, sent with the request (design 4).
export function createInspector({ bodyEl, titleEl, kindEl,
                                  namesParam = () => "", onExpand,
                                  onRemove, onOpened, onClosed }) {
  // Same stale-token pattern as stats.js: a slow response for an
  // element the user has since clicked away from must not win.
  let requestToken = 0;
  // The id the panel is on, or null.
  let current = null;

  function head(id, label, kind) {
    current = id;
    titleEl.textContent = label;
    kindEl.textContent = kind || "";
    if (onOpened) onOpened({ id, label });
  }

  function hide() {
    requestToken += 1;
    current = null;
    bodyEl.textContent = "";
    titleEl.textContent = "";
    kindEl.textContent = "";
    if (onClosed) onClosed();
  }

  function renderVertex(node) {
    head(node.id, node.name || shortId(node.id), node.type);
    bodyEl.textContent = "";
    bodyEl.appendChild(idLine("id", node.id));
    bodyEl.appendChild(el("p", "inspector-degrees",
                          `in ${node.inEdgeCount} · ` +
                          `out ${node.outEdgeCount}`));
    bodyEl.appendChild(el("h3", null, "Slots"));
    bodyEl.appendChild(slotsTable(node.slots));
    const actions = el("div", "inspector-actions");
    const expand = el("button", null, "Expand");
    expand.type = "button";
    expand.addEventListener("click", () => onExpand(node.id));
    const remove = el("button", null, "Remove");
    remove.type = "button";
    remove.title = "Remove from canvas (view only)";
    remove.addEventListener("click", () => {
      onRemove(node.id);
      hide();
    });
    actions.append(expand, remove);
    bodyEl.appendChild(actions);
  }

  function renderEdge(edge) {
    head(edge.id, edge.type, "edge");
    bodyEl.textContent = "";
    bodyEl.appendChild(idLine("id", edge.id));
    bodyEl.appendChild(idLine("from", edge.from));
    bodyEl.appendChild(idLine("to", edge.to));
    bodyEl.appendChild(el("h3", null, "Slots"));
    bodyEl.appendChild(slotsTable(edge.slots));
  }

  // The panel is on ID from now, its answer still to come.
  function pending(id) {
    requestToken += 1;
    head(id, shortId(id), "");
    bodyEl.textContent = "";
    return requestToken;
  }

  // An answer of the node route, already in hand.
  function showBody(body) {
    requestToken += 1;
    // An edge body carries from/to; a vertex carries edge counts.
    if (body.from !== undefined) renderEdge(body);
    else renderVertex(body);
  }

  function showError(id, message) {
    requestToken += 1;
    head(id, shortId(id), "");
    bodyEl.textContent = "";
    bodyEl.appendChild(el("p", "inspector-error", message));
  }

  async function show(graphName, id) {
    if (!graphName) return;
    const token = pending(id);
    try {
      const body = await api.node(graphName, id, namesParam());
      if (token !== requestToken) return; // stale response, drop it
      showBody(body);
    } catch (err) {
      if (token !== requestToken) return;
      showError(id, err.message);
    }
  }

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

  return { show, pending, showBody, showError, hide, refresh };
}
