// Drive the GUI's real page in a headless browser (GH #580, unit 2
// task 1).  Speak the DevTools protocol to a Chromium headless shell;
// run by run-page-drive.sh.
//   node drive.mjs PORT ROOT-URL MOUNTED-URL [SHOT-DIR]
import { readFileSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

const [port, rootUrl, mountedUrl, shots] = process.argv.slice(2);
let failures = 0;
const checks = [];
function check(name, ok, detail) {
  checks.push(name);
  if (!ok) { failures += 1; }
  console.log((ok ? "ok " : "FAILED ") + name +
              (ok || detail === undefined ? "" : " -- " +
               JSON.stringify(detail)));
}

const sleep = (ms) => new Promise((d) => setTimeout(d, ms));

async function target() {
  for (let i = 0; i < 100; i += 1) {
    try {
      const list = await (await fetch(
        `http://127.0.0.1:${port}/json/list`)).json();
      const page = list.find((t) => t.type === "page");
      if (page) { return page.webSocketDebuggerUrl; }
    } catch (e) { /* not up yet */ }
    await sleep(100);
  }
  throw new Error("the browser did not start");
}

const socket = new WebSocket(await target());
await new Promise((d) => socket.addEventListener("open", d));
let next = 0;
const waiting = new Map();
const errors = [];
const requests = [];
let onPaused = null;
socket.addEventListener("message", (event) => {
  const m = JSON.parse(event.data);
  if (m.method === "Runtime.exceptionThrown") {
    errors.push(m.params.exceptionDetails.exception?.description ||
                m.params.exceptionDetails.text);
  }
  if (m.method === "Runtime.consoleAPICalled" &&
      m.params.type === "error") {
    errors.push(m.params.args.map((a) => a.value).join(" "));
  }
  if (m.method === "Network.requestWillBeSent") {
    requests.push({ method: m.params.request.method,
                    url: m.params.request.url });
  }
  if (m.method === "Fetch.requestPaused" && onPaused) {
    onPaused(m.params).catch((e) => { errors.push(String(e)); });
  }
  const done = waiting.get(m.id);
  if (done) { waiting.delete(m.id); done(m); }
});

function send(method, params = {}) {
  const id = (next += 1);
  return new Promise((d) => {
    waiting.set(id, d);
    socket.send(JSON.stringify({ id, method, params }));
  });
}

async function value(expression) {
  const a = await send("Runtime.evaluate",
                       { expression, awaitPromise: true,
                         returnByValue: true });
  const r = a.result || {};
  if (r.exceptionDetails) {
    return "threw: " + (r.exceptionDetails.exception?.description || "");
  }
  return r.result ? r.result.value : undefined;
}

// Wait on a condition, never on a fixed sleep: the expression is
// evaluated until truthy or MS passes (the limit is the answer then).
async function until(expression, ms = 5000) {
  const end = Date.now() + ms;
  for (;;) {
    const v = typeof expression === "function"
      ? await expression() : await value(expression);
    if (typeof v === "string" && v.startsWith("threw:")) {
      // a missing element while the page is still booting
    } else if (v) {
      return v;
    }
    if (Date.now() >= end) {
      return (typeof v === "string" && v.startsWith("threw:"))
        ? null : v;
    }
    await sleep(50);
  }
}

async function size(w, h, dark) {
  await send("Emulation.setDeviceMetricsOverride",
             { width: w, height: h, deviceScaleFactor: 1,
               mobile: w < 600 });
  await send("Emulation.setEmulatedMedia", { features: [
    { name: "prefers-color-scheme", value: dark ? "dark" : "light" }] });
  await until(`matchMedia("(prefers-color-scheme: ` +
              `${dark ? "dark" : "light"})").matches`, 3000);
}

async function shot(name) {
  if (!shots) { return; }
  const a = await send("Page.captureScreenshot", { format: "png" });
  writeFileSync(`${shots}/${name}.png`,
                Buffer.from(a.result.data, "base64"));
}

const q = (sel) => `document.querySelector(${JSON.stringify(sel)})`;

// A click with the mouse, where the element is drawn: one that
// something covers fails here, as it would under a person's hand.
async function click(sel) {
  const r = await value(
    `(function(){var e=${q(sel)};if(!e){return "no such element";}` +
    `e.scrollIntoView({block:"nearest"});` +
    `var b=e.getBoundingClientRect();` +
    `if(!(b.width>0&&b.height>0)){return "not drawn";}` +
    `var x=b.left+b.width/2,y=b.top+b.height/2;` +
    `var top=document.elementFromPoint(x,y);` +
    `if(!top||!(e===top||e.contains(top)||top.contains(e))){` +
    `return "covered by "+(top?top.tagName+"#"+top.id+"."+top.className:` +
    `"nothing");}return [x,y];}())`);
  if (!Array.isArray(r)) {
    check("click " + sel, false, r);
    return false;
  }
  const at = { x: r[0], y: r[1], button: "left", clickCount: 1 };
  await send("Input.dispatchMouseEvent", { type: "mouseMoved", ...at });
  await send("Input.dispatchMouseEvent", { type: "mousePressed", ...at });
  await send("Input.dispatchMouseEvent", { type: "mouseReleased", ...at });
  return true;
}

const text = (sel) => value(
  `(function(){var e=${q(sel)};return e?e.textContent:null;}())`);
const count = (sel) => value(
  `document.querySelectorAll(${JSON.stringify(sel)}).length`);
const seen = (sel) => value(
  `(function(){var e=${q(sel)};if(!e){return false;}` +
  `var r=e.getBoundingClientRect();` +
  `return r.width>0&&r.height>0;}())`);

// The canvas, reached only the way the page itself registers it.
const CY = 'document.getElementById("cy")._cyreg.cy';
const nodesDrawn = () => value(`${CY}.nodes().length`);

async function at(id) {
  return value(
    `(function(){var cy=${CY};` +
    `var e=cy.getElementById(${JSON.stringify(id)});` +
    `if(!e||e.length===0){return null;}` +
    `var p;if(e.isNode()){p=e.renderedPosition();}` +
    `else{var m=e.midpoint(),z=cy.zoom(),k=cy.pan();` +
    `p={x:m.x*z+k.x,y:m.y*z+k.y};}` +
    `var b=document.getElementById("cy").getBoundingClientRect();` +
    `return {x:b.left+p.x,y:b.top+p.y};}())`);
}

async function canvasClick(pt) {
  const clear = await value(
    `(function(){var cy=document.getElementById("cy");` +
    `var t=document.elementFromPoint(${pt.x},${pt.y});` +
    `return !!t&&cy.contains(t);}())`);
  if (!clear) {
    check("canvas click", false, "covered at " + JSON.stringify(pt));
    return false;
  }
  const at0 = { x: pt.x, y: pt.y, button: "left", clickCount: 1 };
  await send("Input.dispatchMouseEvent", { type: "mouseMoved", ...at0 });
  await send("Input.dispatchMouseEvent", { type: "mousePressed", ...at0 });
  await send("Input.dispatchMouseEvent", { type: "mouseReleased", ...at0 });
  return true;
}

const pause = (ms) => value(
  `new Promise(function(r){setTimeout(function(){r(true);},${ms});})`);
const rosterNames = () => value(
  `Array.from(document.querySelectorAll("#roster-list li"))` +
  `.map(function(li){return li.dataset.graph;}).sort()`);

async function main() {
  await send("Runtime.enable");
  await send("Page.enable");
  await send("Network.enable");
  await size(1280, 800, true);
  await send("Page.navigate", { url: rootUrl });
  await until(async () => (await count("#roster-list li")) === 3, 20000);

  // --- F2: the frame's two tabs. --------------------------------------
  const first = await seen("#explorer-view") &&
    !(await seen("#workbench-view"));
  await click("#tab-query");
  const queryOn = await until(
    `!document.getElementById("workbench-view").hidden && ` +
    `document.getElementById("explorer-view").hidden`, 5000);
  await click("#tab-explorer");
  const explorerOn = await until(
    `document.getElementById("workbench-view").hidden && ` +
    `!document.getElementById("explorer-view").hidden`, 5000);
  check("F2 the two tabs show one view each",
        first && !!queryOn && !!explorerOn,
        { first, queryOn, explorerOn });

  // --- R1: the roster. ------------------------------------------------
  const rows = await value(
    `Array.from(document.querySelectorAll("#roster-list li"))` +
    `.map(function(li){return {` +
    `name:li.dataset.graph,` +
    `loc:(li.querySelector(".roster-location")||{}).textContent||"",` +
    `badge:(li.querySelector(".badge")||{}).textContent||""};})`);
  const named = (n) => rows.find((r) => r.name === n);
  check("R1 the roster lists three graphs with locations and badges",
        rows.length === 3 &&
        ["drive-library", "drive-annex", "drive-damaged"]
          .every(named) &&
        rows.every((r) => r.loc.length > 0 &&
                         (r.badge === "open" || r.badge === "closed")) &&
        named("drive-library").badge === "open" &&
        named("drive-annex").badge === "closed" &&
        named("drive-damaged").badge === "closed",
        rows);
  await shot("wide-roster");

  // --- Pick the open graph; the stats. --------------------------------
  await click('li[data-graph="drive-library"]');
  const picked = await until(
    `document.querySelector('li[data-graph="drive-library"]')` +
    `.classList.contains("selected") && ` +
    `document.getElementById("stats-body").textContent` +
    `.indexOf("Counts by type") >= 0`, 10000);

  const stat = (label) => value(
    `(function(){var bs=document.querySelectorAll("#stats-body .stat");` +
    `var s=Array.from(bs).find(function(b){` +
    `return (b.querySelector(".stat-label")||{}).textContent===` +
    `${JSON.stringify(label)};});` +
    `return s?(s.querySelector(".stat-value")||{}).textContent:null;}())`);
  const verts = await stat("vertices");
  const edges = await stat("edges");
  const bytes = await stat("on disk");
  check("S1 the totals",
        !!picked && verts === "123" && edges === "126" &&
        /^[\d.]+ (B|KiB|MiB|GiB|TiB)$/.test(bytes || ""),
        { picked, verts, edges, bytes });

  const kinds = await value(
    `Array.from(document.querySelectorAll(` +
    `"#stats-body .type-table tr")).map(function(tr){` +
    `return {type:tr.dataset.type,kind:tr.dataset.kind,` +
    `tag:(tr.querySelector(".kind-tag")||{}).textContent,` +
    `count:(tr.querySelector(".count")||{}).textContent};})`);
  const note = await text("#stats-body .stats-note");
  check("S2 both kinds of rows and their note",
        kinds.length === 4 &&
        kinds.filter((r) => r.kind === "vertex")
          .every((r) => r.tag === "V") &&
        kinds.filter((r) => r.kind === "edge")
          .every((r) => r.tag === "E") &&
        kinds.some((r) => r.type === "volume" && r.count === "120") &&
        kinds.some((r) => r.type === "shelf" && r.count === "3") &&
        kinds.some((r) => r.type === "holds" && r.count === "123") &&
        kinds.some((r) => r.type === "cites" && r.count === "3") &&
        /deleted nodes/.test(note || "") &&
        /compacted/.test(note || ""),
        { kinds, note });

  const section = (heading) => value(
    `(function(){var hs=Array.from(` +
    `document.querySelectorAll("#stats-body h3"));` +
    `var h=hs.find(function(e){return e.textContent===` +
    `${JSON.stringify(heading)};});` +
    `return h&&h.nextElementSibling?` +
    `h.nextElementSibling.textContent:null;}())`);
  const views = await section("Views");
  check("S5 the view's name and class",
        /volumes-by-title on volume/.test(views || ""), views);
  const indexes = await section("Indexes");
  check("S6 the index's owner, slots and kind",
        /volume\(title\) ordered/.test(indexes || ""), indexes);
  const schema = await section("Schema");
  check("S7 the schema's types and slots",
        /volume → title, year, state, tags/.test(schema || "") &&
        /reader → name/.test(schema || "") &&
        /holds → since/.test(schema || "") &&
        /cites → \(no slots\)/.test(schema || ""), schema);

  // --- S3: a vertex type's row lists its nodes. -----------------------
  await click('tr[data-type="volume"]');
  const listed = await until(
    `!document.getElementById("pick-list").hidden && ` +
    `document.querySelectorAll("#pick-list-items li").length === 50`,
    10000);
  const pickTitle = await text("#pick-list-title");
  const pickNotice = await text("#pick-list-notice");
  const tabOn = await value(
    `document.getElementById("tab-explorer").classList.contains("active")`);
  check("S3 a click on volume lists its nodes",
        !!listed && pickTitle === "Pick a volume node" &&
        /showing 50 of more/.test(pickNotice || "") && tabOn,
        { pickTitle, pickNotice, tabOn });

  // --- S4: an edge type's row does nothing. ---------------------------
  requests.length = 0;
  await click('tr[data-type="holds"]');
  await pause(400);
  const nodeReqs = requests.filter((r) => r.url.indexOf("/nodes") >= 0);
  check("S4 a click on an edge type's row changes nothing",
        (await text("#pick-list-title")) === pickTitle &&
        (await count("#pick-list-items li")) === 50 &&
        nodeReqs.length === 0,
        { title: await text("#pick-list-title"), nodeReqs });

  // A row seeds the canvas; the node's click opens the inspector.
  await click("#pick-list-items li");
  await until(() => nodesDrawn().then((n) => n === 1), 10000);
  const nodeId = await value(`${CY}.nodes()[0].id()`);
  const pt = await at(nodeId);
  if (pt) { await canvasClick(pt); }
  const shown = await until(
    `!document.getElementById("inspector-dock").hidden`, 10000);

  // --- F3: the theme reaches the page and the canvas. -----------------
  await size(1280, 800, true);
  const bgDark = await value(
    `getComputedStyle(document.body).backgroundColor`);
  const labelDark = await value(`${CY}.nodes()[0].style("color")`);
  await size(1280, 800, false);
  const changed = await until(
    `(function(){var b=getComputedStyle(document.body)` +
    `.backgroundColor;var c=${CY}.nodes()[0].style("color");` +
    `return b!==${JSON.stringify(bgDark)}&&` +
    `c!==${JSON.stringify(labelDark)};})()`, 5000);
  const bgLight = await value(
    `getComputedStyle(document.body).backgroundColor`);
  const labelLight = await value(`${CY}.nodes()[0].style("color")`);
  check("F3 light and dark reach the page and the canvas",
        !!shown && !!changed && bgLight !== bgDark &&
        labelLight !== labelDark,
        { bgDark, bgLight, labelDark, labelLight });
  await shot("wide-light");
  await size(1280, 800, true);

  // --- R7: another graph empties the canvas and the inspector. -------
  await click('li[data-graph="drive-annex"]');
  const emptied = await until(
    `${CY}.nodes().length === 0 && ` +
    `document.getElementById("inspector-dock").hidden`, 10000);
  check("R7 picking another graph empties the canvas and the inspector",
        !!emptied,
        { nodes: await nodesDrawn(),
          hidden: await value(
            `document.getElementById("inspector-dock").hidden`) });

  // --- S8: a closed graph says so. ------------------------------------
  const closedShown = await until(
    `document.getElementById("stats-body").textContent` +
    `.indexOf("is not open") >= 0`, 10000);
  check("S8 a closed graph says it is not open",
        !!closedShown &&
        /drive-annex is not open/.test(await text("#stats-body")),
        await text("#stats-body"));

  // --- R2: Open, then Close, turn the badge. --------------------------
  await click('li[data-graph="drive-annex"] button');
  const opened = await until(
    `(function(){var li=document.querySelector(` +
    `'li[data-graph="drive-annex"]');` +
    `return li&&(li.querySelector(".badge")||{}).textContent` +
    `==="open";})()`, 10000);
  await click('li[data-graph="drive-annex"] button');
  const closed = await until(
    `(function(){var li=document.querySelector(` +
    `'li[data-graph="drive-annex"]');` +
    `return li&&(li.querySelector(".badge")||{}).textContent` +
    `==="closed";})()`, 10000);
  check("R2 Open and Close turn drive-annex's badge",
        !!opened && !!closed, { opened, closed });

  // --- R3: Refresh asks again; nothing polls. -------------------------
  requests.length = 0;
  await click("#roster-refresh");
  const asked = await until(
    () => requests.filter((r) => r.url.endsWith("/api/graphs"))
      .length >= 1, 10000);
  await pause(800);
  const rosterReqs = requests.filter(
    (r) => r.url.endsWith("/api/graphs"));
  check("R3 Refresh asks the roster again, and nothing polls",
        !!asked && rosterReqs.length === 1, rosterReqs);

  // --- R4: the engine's message, and its dismissal. ------------------
  await click('li[data-graph="drive-damaged"] button');
  const strip = await until(
    `!document.getElementById("error-strip").hidden`, 10000);
  const stripText = await text("#error-strip-text");
  check("R4 Open on the damaged graph shows the engine's message",
        !!strip && /not closed properly/.test(stripText || ""),
        stripText);
  await click("#error-strip-dismiss");
  const stripGone = await until(
    `document.getElementById("error-strip").hidden`, 5000);
  check("R4 the strip is dismissed", !!stripGone);

  // --- S9: one stats request for a pick, the Workbench shown. --------
  await click("#tab-query");
  const wbOn = await until(
    `!document.getElementById("workbench-view").hidden`, 5000);
  requests.length = 0;
  await click('li[data-graph="drive-library"]');
  const statsAsked = await until(
    () => requests.filter((r) => /\/stats$/.test(r.url))
      .length >= 1, 10000);
  await pause(800);
  const statsReqs = requests.filter((r) => /\/stats$/.test(r.url));
  check("S9 one stats request for a pick, the Workbench tab shown",
        !!wbOn && !!statsAsked && statsReqs.length === 1, statsReqs);

  // --- R6: the pick survives a refresh. ------------------------------
  await click("#roster-refresh");
  const kept = await until(
    `(function(){var li=document.querySelector(` +
    `'li[data-graph="drive-library"]');` +
    `return li&&li.classList.contains("selected");})()`, 10000);
  check("R6 the pick survives a refresh", !!kept);

  // --- F4: under a prefix, the same three graphs, nothing outside. ---
  const rootNames = await rosterNames();
  const mark = requests.length;
  await send("Page.navigate", { url: mountedUrl });
  await until(async () => (await count("#roster-list li")) === 3, 20000);
  await until(async () => (await value(`location.href`)) === mountedUrl,
              10000);
  const mountedNames = await rosterNames();
  const outside = requests.slice(mark).filter((r) => {
    let u;
    try { u = new URL(r.url); } catch (e) { return true; }
    if (u.host !== new URL(mountedUrl).host) { return false; }
    if (u.pathname === "/favicon.ico") { return false; }
    return u.pathname.indexOf("/gui/") !== 0;
  });
  check("F4 the mounted page lists the three graphs, under /gui/",
        JSON.stringify(mountedNames) === JSON.stringify(rootNames) &&
        outside.length === 0,
        { rootNames, mountedNames, outside });
  await shot("mounted");

  // --- R5: a lone open graph needs no click. -------------------------
  // The server has three stores, so this one condition is shown the
  // page with the roster it would get from a one-store image.
  const lib = named("drive-library") || {};
  const stub = JSON.stringify({ graphs: [
    { name: "drive-library", location: lib.loc || "", open: true }] });
  await send("Fetch.enable", { patterns: [
    { urlPattern: "*api/graphs", requestStage: "Request" }] });
  onPaused = async (p) => {
    if (p.request.url.endsWith("/api/graphs")) {
      await send("Fetch.fulfillRequest", {
        requestId: p.requestId,
        responseCode: 200,
        responseHeaders: [
          { name: "Content-Type",
            value: "application/json; charset=utf-8" }],
        body: Buffer.from(stub).toString("base64"),
      });
    } else {
      await send("Fetch.continueRequest", { requestId: p.requestId });
    }
  };
  await send("Page.navigate", { url: rootUrl });
  const one = await until(async () => (await count("#roster-list li")) === 1, 20000);
  const lone = await value(
    `(function(){var li=document.querySelector("#roster-list li");` +
    `return li?{name:li.dataset.graph,` +
    `selected:li.classList.contains("selected"),` +
    `badge:(li.querySelector(".badge")||{}).textContent}:null;}())`);
  check("R5 a lone open graph is picked without a click",
        !!one && !!lone && lone.name === "drive-library" &&
        lone.selected && lone.badge === "open", lone);
  onPaused = null;
  await send("Fetch.disable");

  // --- The page's own health, then the list's coverage. ---------------
  check("no error in the page", errors.length === 0, errors);

  const docPath = fileURLToPath(
    new URL("../../../docs/gui-explorer-functions.md", import.meta.url));
  const doc = readFileSync(docPath, "utf8");
  const wanted = [];
  for (const m of doc.matchAll(/^\|\s*([FRS])(\d+)\s*\|/gm)) {
    const n = m[1] + m[2];
    if (n === "F1" || n === "F5") { continue; }
    if (!wanted.includes(n)) { wanted.push(n); }
  }
  const covered = new Set();
  for (const name of checks) {
    for (const token of name.split(" ")) {
      if (/^[FRS]\d+$/.test(token)) { covered.add(token); }
      else { break; }
    }
  }
  const missing = wanted.filter((n) => !covered.has(n));
  check("every function of the list has a check",
        missing.length === 0, missing);
}

try {
  await main();
} catch (e) {
  check("the driver ran to the end", false,
        e && (e.stack || e.message || String(e)));
}
console.log(`${checks.length} checks, ${failures} failed`);
socket.close();
process.exit(failures ? 1 : 0);
