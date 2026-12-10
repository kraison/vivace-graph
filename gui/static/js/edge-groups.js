// A node's edges by kind (design 3.4, 5.3; GH #582): one group for
// each edge type in each direction, with its count.  A group lists
// its neighbours 20 at a time, a row for each edge; a row walks to
// that neighbour, and the group's button puts its kind on the
// canvas by itself.

import { api } from "./api.js";
import { edgeColor } from "./colors.js";
import { nodeRow } from "./rows.js";

const PAGE = 20;          // a group's rows a request
const KIND_LIMIT = 100;   // a kind put on the canvas, at the most

const fmt = (n) => Number(n).toLocaleString("en-US");

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

function button(text, className) {
  const b = el("button", className, text);
  b.type = "button";
  return b;
}

// NODE is the node route's answer for a vertex of GRAPHNAME.
// STILL() is false once the panel has moved on: an answer is then
// dropped.  ONWALK({from, node, edge}): a row was asked for.
// ONADDKIND({from, type, direction, count}) resolves when the canvas
// has the kind.
export function edgeGroups({ graphName, node, namesParam, still,
                             onWalk, onAddKind }) {
  const from = { id: node.id, type: node.type, name: node.name };

  function group({ direction, type, count }) {
    const out = direction === "out";
    const box = el("div", "edge-group");
    box.dataset.direction = direction;
    box.dataset.type = type;
    const head = el("div", "group-head");
    const name = el("b", "group-type", type);
    name.style.color = edgeColor(type);
    const add = button(count > KIND_LIMIT ? `Add first ${KIND_LIMIT}`
                       : "Add to canvas", "group-add");
    add.title = "Put these neighbours on the canvas";
    head.append(el("span", "group-arrow", out ? "→" : "←"), name,
                el("span", "group-count", fmt(count)), add);
    const list = el("ul", "find-rows group-rows");
    const foot = el("div", "group-more");
    box.append(head, list, foot);

    let shown = 0;        // rows, one for each edge read
    let next = null;      // what the next page is asked after
    let busy = false;

    // The foot offers the next page while there is one, and keeps
    // the keyboard where it was.
    function tail(hadFocus) {
      foot.textContent = "";
      if (!next) {
        if (hadFocus && list.lastChild) list.lastChild.focus();
        return;
      }
      const left = Math.max(count - shown, 0);
      const more = button(left > 0
        ? `Show ${Math.min(PAGE, left)} more of ${fmt(left)}`
        : "Show more");
      more.addEventListener("click", page);
      foot.appendChild(more);
      if (hadFocus) more.focus();
    }

    async function page() {
      if (busy) return;
      busy = true;
      box.setAttribute("aria-busy", "true");
      const hadFocus = foot.contains(document.activeElement);
      try {
        const body = await api.neighbors(graphName, node.id, {
          type, direction, limit: PAGE, after: next || "",
          names: namesParam() });
        if (!still()) return;
        const briefs = new Map((body.nodes || []).map((n) => [n.id, n]));
        for (const edge of (body.edges || [])) {
          const far = briefs.get(out ? edge.to : edge.from);
          if (far) {
            const li = nodeRow(far, {
              withType: true,
              onRead: () => onWalk({ from, node: far, edge }) });
            li.dataset.edge = edge.id;
            list.appendChild(li);
            shown += 1;
          }
        }
        next = body.next || null;
        tail(hadFocus);
      } catch (err) {
        if (!still()) return;
        foot.textContent = "";
        foot.appendChild(el("p", "group-error", err.message));
      } finally {
        busy = false;
        box.setAttribute("aria-busy", "false");
      }
    }

    add.addEventListener("click", async () => {
      add.disabled = true;
      try {
        await onAddKind({ from, type, direction, count });
      } finally {
        add.disabled = false;
      }
    });

    page();
    return box;
  }

  const all = el("div", "edges-list");
  const kinds = node.edges || [];
  if (kinds.length === 0) all.appendChild(el("p", "dim", "no edges"));
  for (const kind of kinds) all.appendChild(group(kind));
  return all;
}
