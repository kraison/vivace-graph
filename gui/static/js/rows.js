// A node's row (design 3.3, 3.4): its name, its type where asked
// for, and under them the slot that matched with the match marked,
// or else the node's next two slots.  Find's lists and the open
// node's neighbours are made of it.

import { show, empty } from "./values.js";

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

// VALUE into PARENT with the part NEEDLE matched in a mark: found
// ignoring case, and at the start unless OP is "contains".
function marked(parent, value, needle, op) {
  const low = value.toLowerCase();
  const n = needle.toLowerCase();
  let at = -1;
  if (n && low.length === value.length) {
    at = op === "contains" ? low.indexOf(n)
      : (low.startsWith(n) ? 0 : -1);
  }
  if (at < 0) {
    parent.append(value);
    return;
  }
  parent.append(value.slice(0, at),
                el("mark", null, value.slice(at, at + n.length)),
                value.slice(at + n.length));
}

// NODE is a brief with `more`, and `match` where a value was asked.
// SEARCH is the { value, op } that was asked, for the mark.
// ONREAD(node): the row was clicked, or Enter pressed on it.
export function nodeRow(node, { withType, search, onRead }) {
  const li = el("li", "find-row");
  li.dataset.id = node.id;
  li.tabIndex = 0;
  const name = el("div", "row-name");
  name.appendChild(el("span", "row-text", node.name));
  if (withType) name.appendChild(el("span", "chip", node.type));
  const more = el("div", "row-more");
  if (node.match && search) {
    more.append(`${node.match.slot} `);
    marked(more, show(node.match.value), search.value, search.op);
  } else {
    more.textContent = Object.entries(node.more || {})
      .filter(([, value]) => !empty(value))
      .map(([slot, value]) => `${slot} ${show(value)}`)
      .join(" · ");
  }
  li.append(name, more);
  li.addEventListener("click", () => onRead(node));
  li.addEventListener("keydown", (ev) => {
    if (ev.key === "Enter") onRead(node);
  });
  return li;
}
