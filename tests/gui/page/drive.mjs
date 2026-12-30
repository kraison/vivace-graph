// Drive the GUI's real page in a headless browser (GH #580); run by
// tests/gui/run-page-drive.sh against tests/gui/page/server.lisp.
//   node drive.mjs DEBUG-PORT ROOT-URL MOUNTED-URL [SHOT-DIR]
//
// A check's name begins with what it covers: the function numbers of
// docs/gui-explorer-functions.md (R2, C7), or a section of the
// rework's design (3.2).  The last check fails if a number of that
// list has none.
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { connect } from "./lib.mjs";
import { sidebarChecks } from "./checks-sidebar.mjs";
import { explorerChecks } from "./checks-explorer.mjs";
import { nodeChecks } from "./checks-node.mjs";
import { frameChecks } from "./checks-frame.mjs";
import { findChecks } from "./checks-find.mjs";
import { addressChecks } from "./checks-address.mjs";

const [port, rootUrl, mountedUrl, shots] = process.argv.slice(2);
const h = await connect(port, shots);
const { check, until, value, click } = h;

const GRAPH = "drive-library";
const ctx = { rootUrl, mountedUrl, graph: GRAPH };

// --- what every group of checks uses ------------------------------------

// A JSON answer of the server, asked from inside the page.
h.api = (path) => value(
  `fetch(${JSON.stringify(path)}).then(function(r){return r.json();})`);

// A verb sent behind the page's back: the roster is not told.
h.verb = (graph, verb) => value(
  `fetch("api/graphs/${graph}/${verb}",{method:"POST"})` +
  `.then(function(r){return r.status;})`);

h.rosterReady = () => until(
  `document.querySelectorAll("#roster-list li.roster-item").length === 3`,
  20000);

// Load URL as a new visit; KEEP leaves what the browser kept.
h.fresh = async (url, keep = false) => {
  if (!keep) {
    await value(`(function(){try{localStorage.removeItem("vivace-gui");}` +
                `catch(e){}return 1;}())`);
  }
  // Another document first, so a change of fragment alone reloads.
  await h.navigate("about:blank");
  await h.navigate(url);
  await h.rosterReady();
};

h.sidebarOpen = async () => !(await h.hasClass("side-off"));

h.sidebar = async (open) => {
  if ((await h.sidebarOpen()) !== open) {
    await click("#graph-button");
    await until(async () => (await h.sidebarOpen()) === open, 3000);
  }
};

// Pick GRAPH in the roster and wait for its stats.
h.pick = async (graph) => {
  await h.sidebar(true);
  await click(`li[data-graph="${graph}"]`);
  await until(
    `document.querySelector('li[data-graph="${graph}"]')` +
    `.classList.contains("selected") && ` +
    `document.querySelector("#stats-body .placeholder") === null`,
    10000);
};

h.statsShown = () => until(
  `document.getElementById("stats-body").textContent` +
  `.indexOf("Counts by type") >= 0`, 10000);

// --- Find (design 3.3) ---------------------------------------------------

// Find shown, whatever the size.
h.showFind = async () => {
  if (!(await h.hasClass("find-off"))) return;
  await click((await h.hasClass("narrow")) ? "#seg-find" : "#find-tab");
};

// The search asked last has its answer.
h.found = () => until(
  `document.getElementById("find-rows").getAttribute("aria-busy")` +
  ` === "false"`, 10000);

h.foot = () => value(
  `(function(){var s=document.querySelector("#find-foot span");` +
  `return s?s.textContent:"";}())`);

// A text field filled as by hand: a click, its text selected, then
// the keys.  An empty STRING deletes what was there.
h.fill = async (sel, string) => {
  if (!(await click(sel))) return false;
  await value(`document.querySelector(${JSON.stringify(sel)}).select()`);
  if (string === "") {
    for (const type of ["keyDown", "keyUp"]) {
      await h.send("Input.dispatchKeyEvent", {
        type, key: "Backspace", code: "Backspace",
        windowsVirtualKeyCode: 8 });
    }
  } else {
    await h.send("Input.insertText", { text: string });
  }
  return true;
};

h.key = async (key, code) => {
  for (const type of ["keyDown", "keyUp"]) {
    await h.send("Input.dispatchKeyEvent", {
      type, key, code: key, windowsVirtualKeyCode: code,
      text: type === "keyDown" && key === "Enter" ? "\r" : undefined });
  }
};

// Fill Find's form and press Find; the foot's text when answered.
// A part left out stays as it is; a change of type runs a search of
// its own first.
h.search = async ({ type, slot, op, value: wanted = "" } = {}) => {
  await h.showFind();
  if (type !== undefined && type !== (await value(
        `document.getElementById("find-type").value`))) {
    await h.choose("#find-type", type);
    await h.found();
  }
  if (slot !== undefined) await h.choose("#find-slot", slot);
  if (op !== undefined) await h.choose("#find-op", op);
  await h.fill("#find-value", wanted);
  await click("#find-go");
  await h.found();
  return h.foot();
};

// Click TYPE's row in the stats and wait for Find's answer.
h.findType = async (type) => {
  await h.sidebar(true);
  await click(`tr[data-type="${type}"]`);
  await until(
    `document.getElementById("find-type").value === "${type}"`, 5000);
  await h.found();
};

// The selector of Find's row for the node ID.
h.rowOf = (id) => `#find-rows li[data-id="${id}"]`;

// Find the node ID by its id; false, with a failed check, when Find
// has no row for it.
const lookUp = async (id) => {
  await h.showFind();
  // Find has no graph to search until the graph's stats have come, and
  // they empty it: a node opened by its address is shown before that.
  await until(`document.getElementById("find-type").value !== ""`);
  await h.fill("#find-value", id);
  await click("#find-go");
  await h.found();
  if (await h.count(h.rowOf(id)) === 1) return true;
  check(`Find has ${id.slice(0, 8)}`, false, await h.foot());
  return false;
};

const drawn = (id) => until(
  async () => (await h.cy(`cy.getElementById("${id}").length`)) === 1,
  5000);

// Put the node ID on the canvas and nothing more: found by its id,
// added by "Add these", and Find folded.  TYPE is said for the
// reader; an id is looked up whatever the type.
h.seed = async (type, id) => {
  if (!(await lookUp(id))) return false;
  await click("#find-add");
  await drawn(id);
  if (!(await h.hasClass("narrow")) && !(await h.hasClass("find-off"))) {
    await click("#find-fold");
  }
  return true;
};

// Ask to read the node ID by its row in Find: on the canvas,
// selected, its panel answered.
h.read = async (id) => {
  if (!(await lookUp(id))) return false;
  await click(h.rowOf(id));
  await drawn(id);
  await until(
    `document.querySelector("#node-body .slots-table") !== null`, 5000);
  return true;
};

// Ids by name, from the server, every page of the type's list.
h.named = async (type) => {
  const map = {};
  let after = "";
  for (;;) {
    const body = await h.api(
      `api/graphs/${GRAPH}/nodes?type=${type}&limit=200` +
      (after ? `&after=${encodeURIComponent(after)}` : ""));
    for (const n of body.nodes) map[n.name] = n.id;
    if (!body.next) return map;
    after = body.next;
  }
};

// DRIVE_ONLY=node,address runs those groups alone, for a loop on
// one file; what needs the whole run is then left out, and said.
const groups = [
  ["sidebar", sidebarChecks], ["explorer", explorerChecks],
  ["node", nodeChecks], ["frame", frameChecks], ["find", findChecks],
  ["address", addressChecks]];
const only = (process.env.DRIVE_ONLY || "").split(",").filter(Boolean);
const unknown = only.filter((n) => !groups.some(([name]) => name === n));

try {
  if (unknown.length > 0) {
    throw new Error(`DRIVE_ONLY names no group: ${unknown.join(", ")}`);
  }
  for (const [name, run] of groups) {
    if (only.length === 0 || only.includes(name)) await run(h, ctx);
  }
  if (only.length > 0) {
    console.log(`only ${only.join(", ")}: the checks of the whole ` +
                "run (C14, every function has a check) are left out");
    throw null;
  }

  // --- C14: the page wrote nothing. -------------------------------------
  const wrote = h.requests.filter((r) =>
    r.method !== "GET" &&
    !(r.method === "POST" && /\/(query|open|close)$/.test(r.url)));
  check("C14 the page asked only to read, to query, and for the " +
        "Open and Close the driver clicked", wrote.length === 0,
        wrote.slice(0, 5));

  check("no error in the page", h.errors.length === 0, h.errors);

  // --- every function of the list has a check ---------------------------
  const doc = readFileSync(fileURLToPath(new URL(
    "../../../docs/gui-explorer-functions.md", import.meta.url)), "utf8");
  const wanted = new Set();
  for (const m of doc.matchAll(/^\|\s*([FRSPCIW]\d+)\s*\|/gm)) {
    wanted.add(m[1]);
  }
  const covered = new Set();
  for (const name of h.checks) {
    for (const token of name.split(" ")) {
      if (/^[FRSPCIW]\d+$/.test(token)) covered.add(token);
      else if (!/^\d\.\d+$/.test(token)) break;
    }
  }
  const missing = [...wanted].filter((n) => !covered.has(n));
  check("every function of the list has a check",
        wanted.size >= 48 && missing.length === 0,
        { listed: wanted.size, missing });
} catch (e) {
  if (e !== null) {
    check("the driver ran to the end", false,
          e && (e.stack || e.message || String(e)));
  }
}
console.log(`${h.checks.length} checks, ${h.failures()} failed`);
h.close();
process.exit(h.failures() ? 1 : 0);
