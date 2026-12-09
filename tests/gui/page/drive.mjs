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

// Click TYPE's row in the stats and wait for the list's answer.
h.listType = async (type) => {
  await h.sidebar(true);
  await click(`tr[data-type="${type}"]`);
  await until(
    `document.getElementById("pick-list-title").textContent === ` +
    `"Pick a ${type} node" && ` +
    `document.getElementById("pick-list-notice").textContent ` +
    `!== "loading…"`, 10000);
};

// The selector of the list's row for the node ID.
h.rowOf = async (id) => {
  const n = await value(
    `Array.from(document.querySelectorAll("#pick-list-items li"))` +
    `.findIndex(function(li){return li.querySelector(".pick-id")` +
    `.textContent===${JSON.stringify(id)};})`);
  return n >= 0 ? `#pick-list-items li:nth-child(${n + 1})` : null;
};

// Put the node ID on the canvas through the list of its TYPE.
h.seed = async (type, id) => {
  const before = await h.nodesDrawn();
  await h.listType(type);
  await h.sidebar(false);
  if (await h.hasClass("find-off")) await click("#find-tab");
  const row = await h.rowOf(id);
  if (!row) {
    check(`the list of ${type} has ${id.slice(0, 8)}`, false);
    return false;
  }
  await click(row);
  await until(async () => (await h.nodesDrawn()) === before + 1, 5000);
  return true;
};

// Ids by name, from the server: a row of the list shows only an id.
h.named = async (type) => {
  const body = await h.api(
    `api/graphs/${GRAPH}/nodes?type=${type}&limit=200`);
  const map = {};
  for (const n of body.nodes) map[n.name] = n.id;
  return map;
};

try {
  await sidebarChecks(h, ctx);
  await explorerChecks(h, ctx);
  await frameChecks(h, ctx);
  await findChecks(h, ctx);
  await addressChecks(h, ctx);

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
  check("the driver ran to the end", false,
        e && (e.stack || e.message || String(e)));
}
console.log(`${h.checks.length} checks, ${h.failures()} failed`);
h.close();
process.exit(h.failures() ? 1 : 0);
