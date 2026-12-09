// Find (design 3.3, GH #581): a search of the picked graph by a
// type, a slot, how to match and a value, or by a node's id.  A line
// under the form says what the search will do before it is run; the
// foot says how far it got.  The routes are GET nodes' (design 5.1).
// A second list under the same panel, "On the canvas", is every node
// drawn, by name, filtered as it is typed in.

import { api } from "./api.js";

const PAGE = 50;      // a search's rows a step; "Add these" at most
const NODE_ID = /^[0-9a-f]{32}$/i;
const RESTING = "Pick an open graph to find its nodes.";
const NO_TYPES = "This graph has no vertex types to find nodes of.";

const fmt = (n) => Number(n).toLocaleString("en-US");

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

// A value as a row shows it: a list as its elements.
function show(value) {
  if (Array.isArray(value)) return value.map(show).join(", ");
  if (value !== null && typeof value === "object") {
    return JSON.stringify(value);
  }
  return String(value);
}

const empty = (value) =>
  value === null || value === undefined || value === "" ||
  (Array.isArray(value) && value.length === 0);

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

// ELS: the panel's elements (index.html).  READSTEP() is how many
// ids a read looks up a request.  ONREAD(brief): a row was asked
// for, of either list.  ONADD(briefs): "Add these N to canvas".
// DRAWN() is the canvas's nodes as {id, type, name}.  ONTYPE(graph,
// type) is told the type picked and its entry in the stats, or null.
export function createFind({ els, readStep, namesParam, onRead,
                             onAdd, drawn, onType }) {
  let graph = null;
  let types = [];        // the stats' vertex types
  let search = null;     // the search shown: {type, slot, op, value}
  let rows = [];         // its rows so far
  let answer = null;     // its last answer
  let failed = null;     // or its error's message
  let busy = false;
  // Bumped by every search: an answer for an earlier one is dropped.
  let token = 0;
  let openId = null;
  // What the rows' place says while there is no graph to search.
  let resting = RESTING;
  // Which list is shown: "graph" or "canvas".
  let list = "graph";

  const entry = (name) => types.find((t) => t.name === name) || null;
  const stored = (name, otherwise) => {
    const t = entry(name);
    return t && Number.isFinite(t.stored) ? t.stored : otherwise;
  };
  const form = () => ({ type: els.type.value, slot: els.slot.value,
                        op: els.op.value,
                        value: els.value.value.trim() });

  // How the server will serve F, as the stats let the page tell.
  function how(f) {
    if (NODE_ID.test(f.value)) return "id";
    if (!f.value) return "list";
    const kind = ((entry(f.type) || {}).served || {})[f.slot];
    if (kind && (f.op === "is" ||
                 (f.op === "starts" && kind === "ordered"))) {
      return "index";
    }
    return "read";
  }

  function line(way, slot) {
    if (way === "id") {
      return "That is a node's id: it is looked up directly.";
    }
    if (way === "list") {
      return "No value: lists the type's nodes as stored.";
    }
    if (way === "index") return `${slot} has an index: found at once.`;
    return "No index serves this: it reads the type's nodes, " +
      `${fmt(readStep())} at a time.`;
  }

  function hint() {
    const f = form();
    els.hint.textContent = graph && f.type ? line(how(f), f.slot) : "";
  }

  function fillTypes(keep) {
    els.type.textContent = "";
    for (const t of types) {
      const option = el("option", null,
                        `${t.name} · ${fmt(stored(t.name, 0))}`);
      option.value = t.name;
      els.type.appendChild(option);
    }
    els.type.value = entry(keep) ? keep
      : (types.length > 0 ? types[0].name : "");
  }

  // The type's slots, its ancestors' among them; a slot an index
  // serves is marked (design 5.6).
  function fillSlots(keep) {
    const t = entry(els.type.value);
    const slots = t ? (t.allSlots || t.slots || []) : [];
    els.slot.textContent = "";
    const any = el("option", null, "any slot");
    any.value = "";
    els.slot.appendChild(any);
    for (const slot of slots) {
      const kind = (t.served || {})[slot];
      const option = el("option", null,
                        kind === "ordered" ? `${slot} (index)`
                        : kind === "unique" ? `${slot} (unique)`
                        : slot);
      option.value = slot;
      els.slot.appendChild(option);
    }
    els.slot.value = slots.includes(keep) ? keep : "";
    if (onType) onType(graph, t);
  }

  // A row of either list: the name, the type where WITHTYPE, and a
  // second line where the node has a match or more slots to show
  // (the canvas's nodes have neither).
  function rowFor(node, withType) {
    const li = el("li", "find-row");
    li.dataset.id = node.id;
    li.tabIndex = 0;
    const name = el("div", "row-name");
    name.appendChild(el("span", "row-text", node.name));
    if (withType) name.appendChild(el("span", "chip", node.type));
    const more = el("div", "row-more");
    if (node.match) {
      more.append(`${node.match.slot} `);
      marked(more, show(node.match.value), search.value, search.op);
    } else {
      more.textContent = Object.entries(node.more || {})
        .filter(([, value]) => !empty(value))
        .map(([slot, value]) => `${slot} ${show(value)}`)
        .join(" · ");
    }
    li.append(name, more);
    if (node.id === openId) li.classList.add("on");
    li.addEventListener("click", () => onRead(node));
    li.addEventListener("keydown", (ev) => {
      if (ev.key === "Enter") onRead(node);
    });
    return li;
  }

  function note(text) {
    els.rows.textContent = "";
    els.rows.appendChild(el("li", "find-note", text));
  }

  function footText() {
    const n = fmt(rows.length);
    if (answer.how === "id") {
      return rows.length > 0 ? "1 node has this id"
        : "No node of this graph has this id";
    }
    if (answer.how === "list") {
      return `${n} of ${fmt(stored(search.type, rows.length))}`;
    }
    if (answer.how === "index") {
      const slot = answer.indexedBy || search.slot;
      return answer.next ? `${n} by the index on ${slot}`
        : `${n} found by the index on ${slot}`;
    }
    return answer.next
      ? `Read ${fmt(answer.read)} of ` +
        `${fmt(stored(search.type, answer.read))} · ${n} found`
      : `Read all ${fmt(answer.read)} · ${n} found`;
  }

  function button(id, text, title, act) {
    const b = el("button", null, text);
    b.id = id;
    b.type = "button";
    b.disabled = busy;
    if (title) b.title = title;
    b.addEventListener("click", act);
    return b;
  }

  // Every node drawn, in the order of the names, those kept whose
  // name has what the filter says, ignoring case (design 3.3).
  function renderCanvas() {
    const all = drawn ? drawn() : [];
    const needle = els.filter.value.trim().toLowerCase();
    const hits = all
      .filter((n) => !needle ||
              (n.name || "").toLowerCase().includes(needle))
      .sort((a, b) => (a.name || "").localeCompare(b.name || ""));
    for (const node of hits) els.rows.appendChild(rowFor(node, true));
    els.foot.appendChild(el("span", null,
      `${fmt(hits.length)} of ${fmt(all.length)} on the canvas`));
  }

  function render() {
    const canvas = list === "canvas";
    els.rows.setAttribute("aria-busy", String(busy && !canvas));
    els.rows.textContent = "";
    els.foot.textContent = "";
    if (!graph) {
      if (resting) note(resting);
      return;
    }
    if (canvas) {
      renderCanvas();
      return;
    }
    if (failed) {
      note(failed);
      return;
    }
    // A subtype's row, and a node found by its id, say their type.
    for (const node of rows) {
      els.rows.appendChild(rowFor(
        node, Boolean(answer) &&
          (answer.how === "id" || node.type !== search.type)));
    }
    if (!answer) return;       // the first answer is on its way
    els.foot.appendChild(el("span", null, footText()));
    if (answer.next) {
      els.foot.appendChild(button(
        "find-more", answer.how === "read" ? "Read on" : "More",
        null, () => run(true)));
    }
    if (rows.length > 0) {
      const n = Math.min(rows.length, PAGE);
      els.foot.appendChild(button(
        "find-add", `Add these ${n} to canvas`,
        "Up to 50; the edges among them come with expanding",
        () => onAdd(rows.slice(0, PAGE))));
    }
  }

  // Ask: the form's search from its start; with MORE, the next step
  // of the search shown; with AGAIN, the search shown from its start.
  async function run(more, again) {
    if (!graph || !els.type.value) return;
    if (more && (busy || !answer || !answer.next)) return;
    if (again && !search) return;
    if (!more) {
      if (!again) search = form();
      rows = [];
      answer = null;
      failed = null;
      els.rows.parentNode.scrollTop = 0;
    }
    const mine = ++token;
    const asked = search;
    busy = true;
    render();
    try {
      const body = await api.nodes(graph, {
        type: asked.type,
        slot: asked.value ? asked.slot : "",
        op: asked.value ? asked.op : "",
        value: asked.value,
        limit: PAGE,
        after: more ? answer.next : "",
        names: namesParam() });
      if (mine !== token) return;
      rows = rows.concat(body.nodes || []);
      answer = body;
      // The line follows the answer where the server served the
      // search another way than the stats let the page tell
      // (design 5.1: an index that canonicalizes).
      const f = form();
      const same = f.type === asked.type && f.slot === asked.slot &&
        f.op === asked.op && f.value === asked.value;
      if (same && body.how && body.how !== how(asked)) {
        els.hint.textContent =
          line(body.how, body.indexedBy || asked.slot);
      }
    } catch (err) {
      if (mine !== token) return;
      rows = [];
      answer = null;
      failed = err.message;
    }
    busy = false;
    render();
  }

  function reset() {
    token += 1;
    search = null;
    rows = [];
    answer = null;
    failed = null;
    busy = false;
  }

  // STATS is the stats route's answer for the picked graph NAME, or
  // null when there is no graph or its stats failed.  The same graph
  // again (a roster refresh) keeps the form and the rows.
  function setSchema(name, stats) {
    const found = (stats && stats.schema &&
                   stats.schema.vertexTypes) || [];
    if (!name || !stats || found.length === 0) {
      reset();
      graph = null;
      resting = name && stats ? NO_TYPES : RESTING;
      emptyForm();
      render();
      return;
    }
    const same = name === graph;
    const type = els.type.value;
    const slot = els.slot.value;
    graph = name;
    types = found;
    if (same && entry(type)) {
      fillTypes(type);
      fillSlots(slot);
      hint();
      render();
      return;
    }
    reset();
    setList("graph");
    els.value.value = "";
    els.op.value = "starts";
    fillTypes(null);
    fillSlots("");
    hint();
    run(false);
  }

  // Which list is shown: its tab, and its form.
  function setList(name) {
    list = name;
    for (const [key, tab] of [["graph", els.inGraph],
                              ["canvas", els.onCanvas]]) {
      tab.classList.toggle("on", key === name);
      tab.setAttribute("aria-selected", String(key === name));
    }
    els.form.hidden = name !== "graph";
    els.canvasForm.hidden = name !== "canvas";
  }

  function showList(name) {
    setList(name);
    render();
  }

  // The form emptied and no type to pick.
  function emptyForm() {
    types = [];
    els.value.value = "";
    fillTypes(null);
    fillSlots("");
    hint();
  }

  // The picked graph is changing: nothing of the old one stays to be
  // pressed while the new one's stats are on their way (R7).
  function leave() {
    reset();
    graph = null;
    resting = "";
    emptyForm();
    render();
  }

  // A type's row of the stats (S3): the type, no value, its list.
  function setType(type) {
    if (!graph || !entry(type)) return;
    showList("graph");
    els.type.value = type;
    els.value.value = "";
    fillSlots("");
    hint();
    run(false);
  }

  function markOpen(id) {
    openId = id;
    for (const li of els.rows.children) {
      li.classList.toggle("on", Boolean(id) && li.dataset.id === id);
    }
  }

  els.type.addEventListener("change", () => {
    fillSlots(els.slot.value);
    hint();
    run(false);
  });
  els.slot.addEventListener("change", hint);
  els.op.addEventListener("change", hint);
  els.value.addEventListener("input", hint);
  els.value.addEventListener("keydown", (ev) => {
    if (ev.key === "Enter") run(false);
  });
  els.go.addEventListener("click", () => run(false));
  els.inGraph.addEventListener("click", () => showList("graph"));
  els.onCanvas.addEventListener("click", () => showList("canvas"));
  els.filter.addEventListener("input", () => {
    if (list === "canvas") render();
  });

  render();

  return {
    setSchema, setType, markOpen, leave,
    rerun: () => run(false, true),
    // The canvas's nodes, or a name among them, changed.
    drawnChanged: () => {
      if (list === "canvas") render();
    },
  };
}
