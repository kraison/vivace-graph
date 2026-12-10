// How a value is shown (design 3.4, I3; GH #582): a string as it
// is, a number as a number, a keyword in the code face, a list as
// its elements, an object as JSON, nothing as "none".  The wire
// writes a keyword with its colon and any other symbol as a plain
// string (design 5.5), so only a keyword can be told from text.

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

const KEYWORD = /^:\S+$/;

// A value as one line of text: a list as its elements.
export function show(value) {
  if (Array.isArray(value)) return value.map(show).join(", ");
  if (value !== null && typeof value === "object") {
    return JSON.stringify(value);
  }
  return String(value);
}

export const empty = (value) =>
  value === null || value === undefined || value === "" ||
  (Array.isArray(value) && value.length === 0);

// A cell of the open node's table of slots.
export function valueCell(value) {
  const td = el("td", "slot-value");
  if (value === null || value === undefined ||
      (Array.isArray(value) && value.length === 0)) {
    td.appendChild(el("span", "dim", "none"));
  } else if (Array.isArray(value)) {
    value.forEach((x, i) => {
      if (i > 0) td.append(" ");
      td.appendChild(el("span", "chip value-chip", show(x)));
    });
  } else if (typeof value === "object") {
    td.appendChild(el("code", null, JSON.stringify(value)));
  } else if (typeof value === "string" && KEYWORD.test(value)) {
    td.appendChild(el("code", null, value));
  } else {
    td.textContent = String(value);
  }
  return td;
}
