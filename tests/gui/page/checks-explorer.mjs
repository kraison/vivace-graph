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
  const idShown = () => text("#node-body .id-line code");
  // Each slot's value as its parts: [tag, class, text] of each
  // element in the cell; none for plain text.
  const cells = () => value(
    `(function(){var o={};document.querySelectorAll(` +
    `"#node-body .slots-table tr").forEach(function(tr){` +
    `var k=tr.querySelector(".slot-name"),` +
    `v=tr.querySelector(".slot-value");` +
    `if(k){o[k.textContent]=Array.from(v.children).map(function(c){` +
    `return [c.tagName.toLowerCase(),c.className,c.textContent];});}` +
    `});return o;}())`);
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

  // --- three nodes to work on --------------------------------------------
  // Find's own checks are in checks-find.mjs.  A volume without a
  // year, and one with; neither is one of North's.
  const A = volumes["Volume 117"];
  const B = volumes["Volume 118"];
  await h.seed("volume", A);
  let host = await h.box("#cy");
  let where = await h.place(A);
  check("C12 the line goes when a node is drawn",
        (await h.nodesDrawn()) === 1 &&
        !(await seen("#canvas-placeholder")));
  await h.seed("volume", B);
  await h.seed("shelf", shelves.North);

  // --- what is drawn -----------------------------------------------------
  const look = await cy(
    `cy.nodes().map(function(n){return [n.id(),n.style("label"),` +
    `n.style("background-color"),n.style("shape")];})`);
  const of = (id) => look.find((l) => l[0] === id) || [];
  check("C1 3.5 a node is a disc in its type's colour with its name " +
        "under it",
        of(A)[1] === nameOf[A] && of(shelves.North)[1] === "North" &&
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
  check("C4 I1 3.4 a click on a node shows it: its name and type, " +
        "its whole id, its edge counts and every slot",
        await seen("#node-panel") &&
        (await text("#node-kind")) === "volume" &&
        (await idShown()) === A &&
        (await text("#node-body .node-degrees")) ===
          `in ${body.inEdgeCount} · out ${body.outEdgeCount}` &&
        body.inEdgeCount === 1 &&
        JSON.stringify(Object.keys(shown)) ===
          JSON.stringify(["title", "year", "state", "tags"]) &&
        shown.title === nameOf[A],
        { shown, degrees: await text("#node-body .node-degrees") });
  const parts = await cells();
  check("I3 3.4 a list is shown as its elements, a keyword in the " +
        "code face, and nothing as none",
        JSON.stringify(parts.tags.map((c) => c[2])) ===
          JSON.stringify(body.slots.tags) &&
        JSON.stringify(body.slots.tags) ===
          JSON.stringify(["drive", "bay-5"]) &&
        parts.tags.every((c) => c[0] === "span" &&
                                /\bchip\b/.test(c[1])) &&
        JSON.stringify(parts.year) ===
          JSON.stringify([["span", "dim", "none"]]) &&
        JSON.stringify(parts.state) ===
          JSON.stringify([["code", "", ":on-loan"]]) &&
        parts.title.length === 0, parts);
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
  await click("#node-expand");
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
  // Each end: the word, the link's name, the type, the short id
  // and what hovering it says.
  const ends = await value(
    `Array.from(document.querySelectorAll("#node-body .end"))` +
    `.map(function(d){var l=d.querySelector(".link"),` +
    `c=d.querySelector(".chip"),s=d.querySelector("code");` +
    `return [d.firstChild.textContent.trim(),l&&l.textContent,` +
    `c&&c.textContent,s.textContent,s.title];})`);
  check("C4 I2 3.4 a click on an edge shows it: its type, its id, " +
        "its ends by name with their types and short ids, its slots",
        (await text("#node-title")) === "holds" &&
        (await idShown()) === e1 &&
        JSON.stringify(ends) === JSON.stringify([
          ["from", "North", "shelf",
           `${shelves.North.slice(0, 8)}…`, shelves.North],
          ["to", "Volume 001", "volume",
           `${v[0].slice(0, 8)}…`, v[0]]]) &&
        JSON.stringify(await slots()) ===
          JSON.stringify({ since: "2020" }),
        { ends, slots: await slots() });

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
  // A pass rearranges what is drawn (a node went 405 px in a
  // picture 270 px wide), so the bound is on the picture, not on
  // how far a node went: seven nodes stay within 600 px each way,
  // and the node the pass began from does not move.
  const span = (k) => Math.max(...after.map((p) => p[k])) -
    Math.min(...after.map((p) => p[k]));
  const anchorMoved = moved[before.findIndex((p) => p[0] === v[0])];
  check("C5 C11 one layout pass settles the picture without " +
        "scattering it or stacking nodes, and the node expanded " +
        "stays where it was",
        closest > 20 && anchorMoved <= 1 &&
        span(1) <= 600 && span(2) <= 600,
        { closest, anchorMoved, wide: span(1), tall: span(2), moved });

  // --- removing ----------------------------------------------------------
  // The double click asked for its node's panel too.
  await panelOn("Volume 001");
  const e3 = await edgeTo(v[2]);
  await h.rightTap(e3);
  await until(async () => (await h.edgesDrawn()) === 3);
  const afterEdge = [await h.nodesDrawn(), await h.edgesDrawn()];
  await h.rightTap(v[1]);
  await until(async () => (await h.nodesDrawn()) === 6);
  check("I7 3.4 removing something else leaves the panel on its node",
        (await text("#node-title")) === "Volume 001" &&
        !(await app("no-node")),
        { title: await text("#node-title") });
  check("C7 a right click removes an edge alone, and a node with " +
        "its edges, from the view",
        JSON.stringify(afterEdge) === "[7,3]" &&
        (await h.edgesDrawn()) === 2 &&
        (await canvasLine()) === "6 nodes · 2 edges",
        { afterEdge, line: await canvasLine() });

  // The panel stayed open and may be over the node: bring the
  // picture into the clear part before the click on it.
  await click("#canvas-fit");
  await h.tap(B);
  await panelOn(nameOf[B]);
  await click("#node-remove");
  await closed();
  check("I5 Remove takes the node off the canvas and closes its panel",
        (await h.nodesDrawn()) === 5 &&
        (await cy(`cy.getElementById(${JSON.stringify(B)}).length`))
          === 0 && !(await seen("#node-panel")), await canvasLine());

  await h.tap(A);
  await panelOn(nameOf[A]);
  // The panel may have come over the node: bring it back into the
  // clear part before the click on it.
  await click("#canvas-fit");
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
        stats.vertexCount === 130 && stats.edgeCount === 126,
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
    `(document.querySelector("#node-body .node-error")||{})` +
    `.textContent`);
  check("I6 the node's panel shows the server's message on an error",
        refused === `Graph ${G} is not open` && await seen("#node-panel"),
        refused);
  await h.search({ type: "volume" });
  check("P4 the list's place has the server's message on an error",
        (await text("#find-rows .find-note")) ===
          `Graph ${G} is not open` &&
        (await count("#find-rows li.find-row")) === 0 &&
        (await text("#find-foot")) === "",
        await text("#find-rows"));
  await h.verb(G, "open");
  const none = await h.search({ type: "reader" });
  check("P4 a type whose nodes are all deleted says 0 of 1",
        none === "0 of 1" &&
        (await count("#find-rows li")) === 0 &&
        (await count("#find-more")) === 0, none);
  const kept = await h.search({ type: "shelf" });
  await click("#find-fold");
  const away = !(await seen("#find-panel")) && await seen("#find-tab");
  await click("#find-tab");
  check("P4 Find's fold button puts Find away, and its tab brings " +
        "the search back",
        away && await seen("#find-panel") && kept === "3 of 3" &&
        (await h.foot()) === kept &&
        (await count("#find-rows li.find-row")) === 3,
        { away, kept });
  await click("#find-fold");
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

  const outside = () => cy(
    `(function(){var w=cy.width(),h=cy.height();` +
    `return cy.nodes().filter(function(n){var p=n.renderedPosition();` +
    `return p.x<0||p.y<0||p.x>w||p.y>h;}).length;}())`);
  const fresh = () => cy(
    `cy.nodes(".fresh").map(function(n){return n.id();}).sort()`);

  // --- a long name -------------------------------------------------------
  const atlases = await h.named("atlas");
  const longName = Object.keys(atlases).find((n) => n.length > 100);
  await h.seed("atlas", atlases[longName]);
  const long = await cy(
    `(function(){var n=cy.getElementById(` +
    `${JSON.stringify(atlases[longName])});return [n.style("label"),` +
    `n.style("text-wrap"),n.boundingBox({includeLabels:true}).w];}())`);
  check("C1 3.5 a long name is cut with an ellipsis at about 130 px",
        long[0] === longName && long[1] === "ellipsis" &&
        long[2] > 100 && long[2] <= 140, long);
  await click("#canvas-clear");

  // --- an expansion that fits, and what it added -------------------------
  await h.seed("shelf", shelves.North);
  // Opened first, so that its panel is there before the expansion,
  // and brought to the middle of what is then clear: three
  // neighbours fit around it there.
  await h.tap(shelves.North);
  await panelOn("North");
  await click("#canvas-fit");
  const view0 = await cy(`[cy.zoom(),cy.pan().x,cy.pan().y]`);
  const north0 = await h.place(shelves.North);
  await h.doubleTap(shelves.North);
  await until(async () => (await h.nodesDrawn()) === 4);
  const view1 = await cy(`[cy.zoom(),cy.pan().x,cy.pan().y]`);
  const north1 = await h.place(shelves.North);
  check("C5 3.5 an expansion that fits leaves the view, and the " +
        "node, where they were",
        view0[0] === 1 && JSON.stringify(view1) === JSON.stringify(view0) &&
        near(north1.x, north0.x, 1) && near(north1.y, north0.y, 1) &&
        (await outside()) === 0,
        { view0, view1, north0, north1, out: await outside() });
  const three = [1, 2, 3].map((n) => volumes[`Volume 00${n}`]).sort();
  const marked = await fresh();
  const ring = await cy(
    `[cy.getElementById(${JSON.stringify(three[0])})` +
    `.style("border-style"),cy.getElementById(` +
    `${JSON.stringify(shelves.North)}).style("border-style")]`);
  await h.read(A);
  const markedThen = await fresh();
  check("3.5 what an action added is marked until the next action",
        JSON.stringify(marked) === JSON.stringify(three) &&
        ring[0] === "dashed" && ring[1] === "solid" &&
        JSON.stringify(markedThen) === JSON.stringify([A]),
        { marked, ring, markedThen });
  await click("#node-dismiss");
  await closed();
  await click("#canvas-clear");

  // --- a neighbourhood cut at the limit, and Fit -------------------------
  await h.seed("shelf", shelves.Central);
  await foldFind();
  // Drawn large first, so that a hundred neighbours cannot fit.
  let at = await h.place(shelves.Central);
  for (let i = 0; i < 40 && (await cy("cy.zoom()")) < 2; i += 1) {
    await h.wheel(at.x, at.y, -400);
    await h.idle(60);
  }
  const zoomed = await cy("cy.zoom()");
  at = await h.place(shelves.Central);
  await h.doubleTap(shelves.Central);
  await until(async () => (await h.edgesDrawn()) === 100, 15000);
  const cut = await text("#canvas-notice");
  check("C5 C6 3.5 a neighbourhood is cut at 100 edges, and the " +
        "status line says the true total",
        (await h.nodesDrawn()) === 101 &&
        cut === "Central: 100 of 120 edges shown",
        { cut, line: await canvasLine() });
  check("C5 3.5 the view draws back when the neighbours do not fit",
        zoomed >= 2 && (await outside()) === 0 &&
        (await cy("cy.zoom()")) < zoomed,
        { zoomed, now: await cy("cy.zoom()"), out: await outside() });

  host = await h.box("#cy");
  // Zoomed in by the wheel until the view has lost more than ten:
  // how many notches that takes depends on the zoom it began at.
  for (let i = 0; i < 40 && (await outside()) <= 10; i += 1) {
    await h.wheel(host.left + 200, host.top + 200, -400);
    await h.idle(60);
  }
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
