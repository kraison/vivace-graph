// The list of a type's nodes, the canvas, the open node and the
// workbench's hand-over (functions F3, P1 to P4, C1 to C13, I1 to I7,
// W1, W2; design 3.1's status line and 3.2's rule for a click).
export async function explorerChecks(h, ctx) {
  const { check, until, value, click, text, count, seen, cy } = h;
  const G = ctx.graph;
  const near = (a, b, by = 3) => Math.abs(a - b) <= by;
  const app = (name) => h.hasClass(name);
  const canvasLine = () => text("#canvas-counts");
  const panelOn = (title) => until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(title)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  const closed = () => until(
    `document.getElementById("app").classList.contains("no-node")`);
  const slots = () => value(
    `(function(){var o={};document.querySelectorAll(` +
    `"#node-body .slots-table tr").forEach(function(tr){` +
    `var k=tr.querySelector(".slot-name");` +
    `if(k){o[k.textContent]=tr.querySelector(".slot-value")` +
    `.textContent;}});return o;}())`);
  const ids = () => value(
    `Array.from(document.querySelectorAll(` +
    `"#node-body .inspector-id")).map(function(p){` +
    `return p.textContent;})`);
  const positions = () => cy(
    `cy.nodes().map(function(n){var p=n.position();` +
    `return [n.id(),p.x,p.y];})`);
  const foldFind = async () => {
    if (!(await app("find-off"))) await click("#find-fold");
  };

  await h.size(1280, 800);
  await h.fresh(ctx.rootUrl);
  await h.pick(G);
  await h.statsShown();

  // --- before anything is drawn ------------------------------------------
  const hint = await h.box("#canvas-placeholder");
  const findBox = await h.box("#find-panel");
  const hintText = (await text("#canvas-placeholder"))
    .replace(/\s+/g, " ");
  check("C12 an empty canvas says how to begin, clear of Find",
        await seen("#canvas-placeholder") &&
        /pick a node to seed the canvas/.test(hintText) &&
        hint.left >= findBox.right, { hint, findBox, hintText });

  const shelves = await h.named("shelf");
  const volumes = await h.named("volume");
  const nameOf = {};
  for (const [name, id] of Object.entries(volumes)) nameOf[id] = name;

  // --- the list of a type's nodes ----------------------------------------
  await h.listType("volume");
  await h.sidebar(false);
  const listed = await value(
    `Array.from(document.querySelectorAll("#pick-list-items li"))` +
    `.map(function(li){return [` +
    `li.querySelector(".pick-id").textContent,` +
    `li.querySelector(".pick-type").textContent];})`);
  check("P1 P2 the list has 50 nodes of the type, each an id and the " +
        "type, and says it was cut",
        listed.length === 50 &&
        listed.every(([id, type]) => nameOf[id] && type === "volume") &&
        (await text("#pick-list-notice")) ===
          "showing 50 of more (limit 50)",
        await text("#pick-list-notice"));

  // A volume without a year, and one with; neither is one of North's.
  const free = listed.map(([id]) => id)
    .filter((id) => nameOf[id] > "Volume 003");
  const A = free.find((id) => /7$/.test(nameOf[id]));
  const B = free.find((id) => !/7$/.test(nameOf[id]));
  await click(await h.rowOf(A));
  await until(async () => (await h.nodesDrawn()) === 1);
  let host = await h.box("#cy");
  let where = await h.place(A);
  check("P3 a row puts its node on the canvas, centred, and folds Find",
        (await cy("cy.nodes()[0].id()")) === A &&
        await app("find-off") && await seen("#find-tab") &&
        !(await seen("#find-panel")) &&
        near(where.x, host.left + host.width / 2) &&
        near(where.y, host.top + host.height / 2), { where, host });
  check("C12 the line goes when a node is drawn",
        !(await seen("#canvas-placeholder")));
  await click("#find-tab");
  check("P3 3.2 the list is still in Find when it is unfolded",
        await seen("#find-panel") &&
        (await count("#pick-list-items li")) === 50);
  await click(await h.rowOf(B));
  await until(async () => (await h.nodesDrawn()) === 2);
  await h.seed("shelf", shelves.North);

  // --- what is drawn -----------------------------------------------------
  const look = await cy(
    `cy.nodes().map(function(n){return [n.id(),n.style("label"),` +
    `n.style("background-color"),n.style("shape")];})`);
  const of = (id) => look.find((l) => l[0] === id) || [];
  check("C1 a node is a disc in its type's colour with the type " +
        "under it",
        of(A)[1] === "volume" && of(shelves.North)[1] === "shelf" &&
        of(A)[2] === of(B)[2] && of(A)[2] !== of(shelves.North)[2] &&
        of(A)[3] === "ellipse", look);
  const legend = await value(
    `Array.from(document.querySelectorAll(` +
    `"#canvas-legend .legend-item")).map(function(e){` +
    `return [e.textContent,` +
    `e.querySelector(".legend-dot").style.background];})`);
  const status = await h.box("#canvas-status");
  host = await h.box("#cy");
  check("C9 3.1 the status line, under the canvas, counts what is " +
        "drawn and names each type's colour",
        (await canvasLine()) === "3 nodes · 0 edges" &&
        JSON.stringify(legend.map((l) => l[0])) ===
          JSON.stringify(["shelf", "volume"]) &&
        legend.every((l) => /^(rgb|hsl)/.test(l[1])) &&
        near(status.top, host.bottom, 1) &&
        await seen("#canvas-fit") && await seen("#canvas-clear"),
        { line: await canvasLine(), legend, status, host });

  // --- a click on a node -------------------------------------------------
  await h.tap(A);
  await panelOn(nameOf[A]);
  const body = await h.api(`api/graphs/${G}/node/${A}`);
  const shown = await slots();
  check("C4 I1 a click on a node shows it: its name and type, its " +
        "whole id, its edge counts and every slot",
        await seen("#node-panel") &&
        (await text("#node-kind")) === "volume" &&
        (await ids())[0] === `id ${A}` &&
        (await text("#node-body .inspector-degrees")) ===
          `in ${body.inEdgeCount} · out ${body.outEdgeCount}` &&
        body.inEdgeCount === 1 &&
        JSON.stringify(Object.keys(shown)) ===
          JSON.stringify(["title", "year", "state", "tags"]) &&
        shown.title === nameOf[A],
        { shown, degrees: await text("#node-body .inspector-degrees") });
  check("I3 a list is shown as JSON on one line, and nothing as null",
        shown.tags === JSON.stringify(body.slots.tags) &&
        /^\["drive","bay-\d"\]$/.test(shown.tags) &&
        shown.year === "null" && /^:on-(loan|shelf)$/.test(shown.state),
        shown);
  await h.shot("wide-node");

  // --- a folded panel stays folded ---------------------------------------
  await click("#node-fold");
  const tabA = await text("#node-tab");
  await h.tap(B);
  const tabB = await until(
    `document.getElementById("node-tab").textContent === ` +
    `${JSON.stringify("‹ " + nameOf[B])}`);
  check("C4 3.2 a click on the canvas leaves a folded panel folded, " +
        "and its tab takes the new name",
        tabA === `‹ ${nameOf[A]}` && !!tabB &&
        !(await seen("#node-panel")) && await seen("#node-tab") &&
        (await cy(`cy.$(":selected").map(function(e){return e.id();})`))
          .join() === B, { tabA, tabB: await text("#node-tab") });
  await click("#node-tab");
  await panelOn(nameOf[B]);
  check("3.2 the node's tab unfolds its panel",
        await seen("#node-panel") && !(await seen("#node-tab")));

  // --- Expand, and an edge -----------------------------------------------
  await h.tap(shelves.North);
  await panelOn("North");
  await click("#node-body .inspector-actions button:first-child");
  await until(async () => (await h.nodesDrawn()) === 6);
  const v = [1, 2, 3].map((n) => volumes[`Volume 00${n}`]);
  check("I4 Expand adds the node's neighbourhood",
        (await h.edgesDrawn()) === 3 &&
        (await cy(`cy.nodes().map(function(n){return n.id();})`))
          .filter((id) => v.includes(id)).length === 3,
        await canvasLine());
  const edgeTo = (to) => cy(
    `cy.edges().filter(function(e){return e.source().id()===` +
    `${JSON.stringify(shelves.North)}&&e.target().id()===` +
    `${JSON.stringify(to)};})[0].id()`);
  const e1 = await edgeTo(v[0]);
  await h.tap(e1);
  await until(`document.getElementById("node-kind").textContent ` +
              `=== "edge"`);
  await until(`document.querySelector("#node-body .slots-table") ` +
              `!== null`);
  const edgeIds = await ids();
  check("C4 I2 a click on an edge shows it: its type, its id, the " +
        "ids it runs from and to, and its slots",
        (await text("#node-title")) === "holds" &&
        JSON.stringify(edgeIds) === JSON.stringify(
          [`id ${e1}`, `from ${shelves.North}`, `to ${v[0]}`]) &&
        JSON.stringify(await slots()) ===
          JSON.stringify({ since: "2020" }),
        { edgeIds, slots: await slots() });

  const edgeLook = await cy(
    `cy.edges().map(function(e){return [e.style("line-color"),` +
    `e.style("target-arrow-color"),e.style("target-arrow-shape"),` +
    `e.style("source-arrow-shape")];})`);
  check("C2 an edge is a line in its type's colour with an arrow at " +
        "its target",
        edgeLook.length === 3 &&
        edgeLook.every((l) => l[0] === edgeLook[0][0] && l[1] === l[0] &&
                              l[2] === "triangle" && l[3] === "none"),
        edgeLook);

  const e2 = await edgeTo(v[1]);
  await h.hover(e2);
  const tipOn = await until(
    `!document.getElementById("edge-tooltip").hidden`);
  const tip = await text("#edge-tooltip");
  const at2 = await h.place(e2);
  const tipBox = await h.box("#edge-tooltip");
  await h.moveTo(host.left + 8, host.top + 8);
  const tipOff = await until(
    `document.getElementById("edge-tooltip").hidden`);
  check("C3 hovering an edge shows its type beside it",
        !!tipOn && tip === "holds" && !!tipOff &&
        near(tipBox.left, at2.x + 12, 4) && near(tipBox.top, at2.y - 8, 4),
        { tip, at2, tipBox });

  // --- a double click ----------------------------------------------------
  const before = await positions();
  await h.doubleTap(v[0]);
  await until(async () => (await h.nodesDrawn()) === 7);
  const after = await positions();
  const moved = before.map(([id, x, y]) => {
    const now = after.find((p) => p[0] === id);
    return now ? Math.hypot(now[1] - x, now[2] - y) : Infinity;
  });
  let closest = Infinity;
  for (let i = 0; i < after.length; i += 1) {
    for (let j = i + 1; j < after.length; j += 1) {
      closest = Math.min(closest, Math.hypot(
        after[i][1] - after[j][1], after[i][2] - after[j][2]));
    }
  }
  check("C5 a double click adds the node's neighbourhood, both " +
        "directions, to what is drawn",
        after.some((p) => p[0] === shelves.Central) &&
        (await h.edgesDrawn()) === 4 &&
        moved.every((d) => Number.isFinite(d)),
        { line: await canvasLine(), moved });
  check("C11 one layout pass settles the picture without scattering " +
        "it or stacking nodes",
        closest > 20 && Math.max(...moved) < 400,
        { closest, moved });

  // --- removing ----------------------------------------------------------
  const e3 = await edgeTo(v[2]);
  await h.rightTap(e3);
  await until(async () => (await h.edgesDrawn()) === 3);
  const afterEdge = [await h.nodesDrawn(), await h.edgesDrawn()];
  await h.rightTap(v[1]);
  await until(async () => (await h.nodesDrawn()) === 6);
  check("C7 a right click removes an edge alone, and a node with " +
        "its edges, from the view",
        JSON.stringify(afterEdge) === "[7,3]" &&
        (await h.edgesDrawn()) === 2 &&
        (await canvasLine()) === "6 nodes · 2 edges",
        { afterEdge, line: await canvasLine() });

  await h.tap(B);
  await panelOn(nameOf[B]);
  await click("#node-body .inspector-actions button:nth-child(2)");
  await closed();
  check("I5 Remove takes the node off the canvas and closes its panel",
        (await h.nodesDrawn()) === 5 &&
        (await cy(`cy.getElementById(${JSON.stringify(B)}).length`))
          === 0 && !(await seen("#node-panel")), await canvasLine());

  await h.tap(A);
  await panelOn(nameOf[A]);
  await h.rightTap(A);
  const byRemoval = await closed();
  await h.tap(shelves.North);
  await panelOn("North");
  await click("#canvas-clear");
  const byClear = await closed();
  const stats = await h.api(`api/graphs/${G}/stats`);
  check("I7 the panel closes when its node is removed and when the " +
        "canvas is cleared", !!byRemoval && !!byClear);
  check("C8 Clear empties the view only",
        (await h.nodesDrawn()) === 0 &&
        (await canvasLine()) === "0 nodes · 0 edges" &&
        await seen("#canvas-placeholder") &&
        stats.vertexCount === 124 && stats.edgeCount === 126,
        { line: await canvasLine(), stats: stats.vertexCount });

  // --- dismissing, and a server that says no -----------------------------
  await h.seed("volume", A);
  await h.tap(A);
  await panelOn(nameOf[A]);
  await click("#node-dismiss");
  const dismissed = await closed();
  check("I6 the dismiss button closes the panel and leaves the node",
        !!dismissed && (await h.nodesDrawn()) === 1 &&
        !(await seen("#node-tab")));

  await h.verb(G, "close");
  await h.tap(A);
  const refused = await until(
    `(document.querySelector("#node-body .inspector-error")||{})` +
    `.textContent`);
  check("I6 the node's panel shows the server's message on an error",
        refused === `Graph ${G} is not open` && await seen("#node-panel"),
        refused);
  await h.listType("volume");
  check("P4 the list shows the server's message on an error",
        (await text("#pick-list-notice")) === `Graph ${G} is not open` &&
        (await count("#pick-list-items li")) === 0,
        await text("#pick-list-notice"));
  await h.verb(G, "open");
  await h.listType("reader");
  check("P4 a type with no node says so",
        (await text("#pick-list-notice")) === "no nodes of this type" &&
        (await count("#pick-list-items li")) === 0,
        await text("#pick-list-notice"));
  await h.sidebar(false);
  await click("#find-fold");
  check("P4 Find's fold button puts the list away",
        !(await seen("#find-panel")) && await seen("#find-tab"));
  await click("#node-dismiss");
  await closed();

  // --- moving about ------------------------------------------------------
  host = await h.box("#cy");
  where = await h.place(A);
  await h.drag(where.x, where.y, where.x + 120, where.y + 60);
  const dragged = await h.place(A);
  const pan0 = await cy("cy.pan()");
  await h.drag(host.left + 60, host.top + 60,
               host.left + 10, host.top + 100);
  const pan1 = await cy("cy.pan()");
  const panned = await h.place(A);
  const zoom0 = await cy("cy.zoom()");
  await h.wheel(host.left + host.width / 2, host.top + host.height / 2,
                -240);
  const zoom1 = await until(async () => {
    const z = await cy("cy.zoom()");
    return z !== zoom0 ? z : null;
  });
  check("C10 a node drags, the background pans, the wheel zooms",
        near(dragged.x, where.x + 120, 6) &&
        near(dragged.y, where.y + 60, 6) &&
        near(pan1.x - pan0.x, -50, 6) && near(pan1.y - pan0.y, 40, 6) &&
        near(panned.x, dragged.x - 50, 6) && zoom1 > zoom0,
        { where, dragged, pan0, pan1, zoom0, zoom1 });

  // --- an answer that comes too late -------------------------------------
  await click("#canvas-clear");
  await h.seed("shelf", shelves.North);
  await foldFind();
  await h.hold(/\/neighborhood\//);
  await h.doubleTap(shelves.North);
  await until(() => h.heldCount() === 1);
  await click("#canvas-clear");
  await h.release();
  await h.idle(600);
  check("C13 an answer that arrives after Clear is dropped",
        (await h.nodesDrawn()) === 0 && (await h.edgesDrawn()) === 0,
        await canvasLine());

  // --- a neighbourhood cut at the limit, and Fit -------------------------
  await h.seed("shelf", shelves.Central);
  await foldFind();
  await h.doubleTap(shelves.Central);
  await until(async () => (await h.edgesDrawn()) === 100, 15000);
  const cut = await text("#canvas-notice");
  check("C5 C6 a neighbourhood is cut at 100 edges, and the status " +
        "line says so",
        (await h.nodesDrawn()) === 101 &&
        /truncated — showing 100 edges of more \(limit 100\)/.test(cut),
        { cut, line: await canvasLine() });

  const outside = () => cy(
    `(function(){var w=cy.width(),h=cy.height();` +
    `return cy.nodes().filter(function(n){var p=n.renderedPosition();` +
    `return p.x<0||p.y<0||p.x>w||p.y>h;}).length;}())`);
  host = await h.box("#cy");
  for (let i = 0; i < 6; i += 1) {
    await h.wheel(host.left + 200, host.top + 200, -400);
  }
  await until(async () => (await outside()) > 10);
  const lost = await outside();
  await click("#canvas-fit");
  check("3.1 Fit brings every node into view",
        lost > 10 && (await outside()) === 0,
        { lost, now: await outside() });
  await h.shot("wide-hundred");

  // --- light and dark ----------------------------------------------------
  const paint = () => value(
    `[getComputedStyle(document.body).backgroundColor,` +
    `document.getElementById("cy")._cyreg.cy.nodes()[0]` +
    `.style("color")]`);
  const dark = await paint();
  await h.size(1280, 800, false);
  const light = await until(async () => {
    const now = await paint();
    return now[0] !== dark[0] && now[1] !== dark[1] ? now : null;
  });
  check("F3 light or dark by the system's setting, the canvas included",
        !!light, { dark, light: await paint() });
  await h.shot("wide-light");
  await h.size(1280, 800, true);

  // --- from the workbench ------------------------------------------------
  await click("#canvas-clear");
  await click("#tab-query");
  await until(`!document.getElementById("wb-add-vertex").disabled`);
  await click("#wb-add-vertex");
  await h.choose("#wb-match .wb-row select", "volume");
  await h.type("#wb-limit", "100");
  await click("#wb-run");
  const offer = await until(
    `document.getElementById("wb-send").textContent === ` +
    `"Send 100 nodes to canvas" && ` +
    `!document.getElementById("wb-send").hidden`, 15000);
  await click("#wb-send");
  await until(async () => (await h.nodesDrawn()) === 50);
  const said = await text("#canvas-notice");
  check("W1 a result's nodes go to the canvas, 50 at the most, and " +
        "the Explorer is shown",
        !!offer && (await h.nodesDrawn()) === 50 &&
        await seen("#explorer-view") && !(await seen("#workbench-view")),
        await canvasLine());
  check("W2 the status line says when more than 50 were sent",
        said === "showing 50 of 100 result nodes (limit 50)", said);

  await click("#canvas-clear");
  await click("#tab-query");
  const cell = await text("#wb-table .wb-id");
  await click("#wb-table .wb-id");
  await until(async () => (await h.nodesDrawn()) === 1);
  check("W1 a cell that holds a node's id sends that one node",
        (await cy("cy.nodes()[0].id()")) === cell &&
        await seen("#explorer-view"), cell);

  // A slot of a shelf holds text shaped like an id that is no node's.
  await click("#tab-query");
  await h.choose("#wb-match .wb-row select", "shelf");
  await click("#wb-add-slot");
  await h.choose("#wb-where .wb-row select:nth-of-type(2)", "code");
  await click("#wb-run");
  await until(`document.getElementById("wb-status").textContent` +
              `.indexOf("3 rows") === 0`, 15000);
  // The cell's place in the table, for a selector to click it by.
  const stray = await value(
    `(function(){var b=Array.from(document.querySelectorAll(` +
    `"#wb-table .wb-id")).find(function(e){` +
    `return e.textContent==="0123456789abcdef0123456789abcdef";});` +
    `if(!b){return null;}var td=b.parentElement,tr=td.parentElement;` +
    `return "#wb-table tbody tr:nth-child("+(tr.sectionRowIndex+1)+` +
    `") td:nth-child("+(td.cellIndex+1)+") .wb-id";}())`);
  const drawnBefore = await h.nodesDrawn();
  if (stray) await click(stray);
  const refusal = await until(
    `document.getElementById("canvas-notice").textContent`);
  check("W2 the status line says when an id was not a vertex of " +
        "this graph",
        !!stray && refusal === "1 id(s) were not vertices of this graph" &&
        (await h.nodesDrawn()) === drawnBefore &&
        await seen("#explorer-view"), { stray, refusal });
}
