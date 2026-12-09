// The frame: Find and the open node as panels that fold, the three
// sizes, what the browser keeps, and nothing wider than its box
// (function F1; design 3.1, 3.2, 3.7).
export async function frameChecks(h, ctx) {
  const { check, until, value, click, text, count, seen, cy } = h;
  const G = ctx.graph;
  const near = (a, b, by = 3) => Math.abs(a - b) <= by;
  const app = (name) => h.hasClass(name);
  const titleIs = (title) => until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(title)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  const keep = (object) => value(
    `localStorage.setItem("vivace-gui",` +
    `${JSON.stringify(JSON.stringify(object))})`);
  const keepRaw = (string) => value(
    `localStorage.setItem("vivace-gui",${JSON.stringify(string)})`);
  const unfold = async (which) => {
    if (await app(`${which}-off`)) await click(`#${which}-tab`);
  };
  const selected = async () =>
    (await cy(`cy.$(":selected").map(function(e){return e.id();})`))
      .join();
  // A person changing the address by hand.
  const go = (fragment) => value(
    `(location.hash = ${JSON.stringify(fragment)})`);

  // What reaches past the page's edge: each drawn element's visible
  // part (cut by every ancestor that clips) against #app's box; and
  // whether the document scrolls sideways.
  const overflow = () => value(
    `(function(){var a=document.getElementById("app")` +
    `.getBoundingClientRect();var out=[];` +
    `document.querySelectorAll("#app *").forEach(function(e){` +
    `var r=e.getBoundingClientRect();` +
    `if(!(r.width>0&&r.height>0)){return;}` +
    `var left=r.left,right=r.right;` +
    `for(var p=e.parentElement;p&&p.id!=="app";p=p.parentElement){` +
    `if(getComputedStyle(p).overflowX!=="visible"){` +
    `var q=p.getBoundingClientRect();` +
    `left=Math.max(left,q.left);right=Math.min(right,q.right);}}` +
    `if(right-left<=0){return;}` +
    `if(left<a.left-0.5||right>a.right+0.5){` +
    `out.push(e.tagName+"#"+e.id+"."+e.className+" "+` +
    `Math.round(left)+".."+Math.round(right));}});` +
    `return {past:out.slice(0,6),` +
    `page:document.documentElement.scrollWidth-window.innerWidth};}())`);
  // Boxes that would scroll sideways.
  const sideways = () => value(
    `Array.from(document.querySelectorAll(".top, .sidebar, .panel, ` +
    `.panel-body, .pick-list-items, .canvas-status, .seg"))` +
    `.filter(function(e){return e.clientWidth>0&&` +
    `e.scrollWidth>e.clientWidth+1;}).map(function(e){` +
    `return e.className+" "+e.scrollWidth+">"+e.clientWidth;})`);
  // Measured wherever something else is drawn: the Explorer as it
  // stands, each turn of a narrow page, the sidebar open, the
  // Workbench.
  async function fits(label) {
    const measure = async (where) => {
      const o = await overflow();
      const s = await sideways();
      check(`F1 3.2 at ${label}, ${where}: nothing reaches past the ` +
            `page's edge or scrolls sideways`,
            o.past.length === 0 && o.page <= 0 && s.length === 0,
            { ...o, sideways: s });
    };
    await measure("the Explorer");
    if (await app("narrow")) {
      const classes = await value(
        `document.getElementById("app").className`);
      const turn = ["find", "canvas", "node"].find(
        (t) => classes.includes(`turn-${t}`)) || "canvas";
      await click("#seg-find");
      await measure("Find's turn");
      if (!(await value(`document.getElementById("seg-node").disabled`))) {
        await click("#seg-node");
        await measure("the node's turn");
      }
      await click(`#seg-${turn}`);
    }
    await h.sidebar(true);
    await measure("the sidebar open");
    await h.sidebar(false);
    await click("#tab-query");
    await measure("the Workbench");
    await click("#tab-explorer");
  }

  await h.size(1280, 800);
  await h.fresh(ctx.rootUrl);
  await h.pick(G);
  await h.statsShown();
  const volumes = await h.named("volume");
  const nameOf = {};
  for (const [name, id] of Object.entries(volumes)) nameOf[id] = name;
  const listedIds = async () => value(
    `Array.from(document.querySelectorAll(` +
    `"#pick-list-items .pick-id")).map(function(e){` +
    `return e.textContent;})`);
  await h.listType("volume");
  const [A, B, C] = await listedIds();
  await h.seed("volume", A);
  await h.seed("volume", B);

  // --- wide: both panels, over the canvas --------------------------------
  await unfold("find");
  await h.tap(A);
  await titleIs(nameOf[A]);
  let host = await h.box("#cy");
  let find = await h.box("#find-panel");
  let node = await h.box("#node-panel");
  const main = await h.box(".main-region");
  check("3.2 F1 with room both panels are open, over the canvas, " +
        "which keeps the whole main region",
        await seen("#find-panel") && await seen("#node-panel") &&
        host.width === main.width && host.width === 1280 &&
        near(find.left, 10, 1) && find.width === 340 &&
        near(node.right, 1270, 1) && node.width === 360,
        { host, find, node });
  await h.shot("wide-both");

  // The clear part, with Find folded: what is left of the node's
  // panel, whose middle is far from the canvas's own.
  await click("#find-fold");
  await go(`#graph=${G}&node=${C}`);
  await titleIs(nameOf[C]);
  const middle = (host.left + node.left) / 2;
  const whereC = await h.place(C);
  check("3.2 centring uses the part of the canvas that is clear",
        near(whereC.x, middle, 8) &&
        near(whereC.y, host.top + host.height / 2, 8) &&
        Math.abs(middle - (host.left + host.width / 2)) > 150,
        { whereC, middle });
  const xs = () => cy(
    `(function(){var b=cy.container().getBoundingClientRect();` +
    `return cy.nodes().map(function(n){` +
    `return b.left+n.renderedPosition().x;});}())`);
  // The picture is dragged to the right, under the node's panel.
  await h.drag(host.left + 40, host.top + 60,
               host.left + 540, host.top + 60);
  const lost = (await xs()).filter((x) => x > node.left).length;
  await click("#canvas-fit");
  const fitted = await xs();
  const mean = fitted.reduce((sum, x) => sum + x, 0) / fitted.length;
  check("3.2 Fit uses the part of the canvas that is clear",
        lost > 0 && fitted.length === 3 &&
        fitted.every((x) => x > host.left && x < node.left) &&
        near(mean, middle, 20), { lost, fitted, mean, middle });
  await click("#find-tab");

  // --- folding -----------------------------------------------------------
  await click("#find-fold");
  await click("#node-fold");
  const tabs = [await text("#find-tab"), await text("#node-tab")];
  const folded = !(await seen("#find-panel")) &&
    !(await seen("#node-panel")) && await seen("#find-tab") &&
    await seen("#node-tab");
  await click("#find-tab");
  await click("#node-tab");
  check("3.2 a folded panel leaves a tab, and the tab unfolds it",
        folded && tabs[0].trim() === "Find ›" &&
        tabs[1] === `‹ ${nameOf[C]}` && await seen("#find-panel") &&
        await seen("#node-panel") && !(await seen("#find-tab")) &&
        !(await seen("#node-tab")), tabs);

  // --- the node panel's width --------------------------------------------
  const grip = await h.spot("#node-grip");
  await h.drag(grip[0], grip[1], grip[0] - 100, grip[1]);
  const wider = (await h.box("#node-panel")).width;
  await h.drag(grip[0] - 100, grip[1], grip[0] + 400, grip[1]);
  const least = (await h.box("#node-panel")).width;
  await h.drag(1270 - 280, grip[1], 1270 - 420, grip[1]);
  const set = (await h.box("#node-panel")).width;
  check("3.7 the node panel's left edge drags its width, 280 px at " +
        "the least",
        near(wider, 460, 2) && least === 280 && near(set, 420, 2),
        { wider, least, set });

  // --- kept in the browser -----------------------------------------------
  await click("#find-fold");
  await click("#node-fold");
  await h.fresh(`${ctx.rootUrl}#graph=${G}`, true);
  await h.statsShown();
  const findKept = await app("find-off") && await seen("#find-tab");
  await h.seed("volume", A);
  await h.tap(A);
  await until(`document.getElementById("node-tab").textContent === ` +
              `${JSON.stringify("‹ " + nameOf[A])}`);
  const nodeKept = await app("node-off") && await seen("#node-tab");
  await click("#node-tab");
  await titleIs(nameOf[A]);
  check("3.7 what was folded, and the node panel's width, are kept " +
        "in the browser",
        findKept && nodeKept &&
        near((await h.box("#node-panel")).width, 420, 2),
        { findKept, nodeKept, width: (await h.box("#node-panel")).width });
  await h.seed("volume", B);

  // --- less room: one panel at a time ------------------------------------
  // Find asked for first and the node last, both open while wide.
  await unfold("find");
  await click("#node-fold");
  await click("#node-tab");
  const bothWide = await seen("#find-panel") && await seen("#node-panel");
  await h.sidebar(true);
  const narrowed = (await h.box(".main-region")).width;
  const one = [await seen("#find-panel"), await seen("#node-panel"),
               await seen("#find-tab"), await seen("#node-tab")];
  await click("#find-tab");
  const other = [await seen("#find-panel"), await seen("#node-panel"),
                 await seen("#find-tab"), await seen("#node-tab")];
  await h.sidebar(false);
  check("3.2 F1 with a main region under 1,000 px one panel shows at " +
        "a time: opening one folds the other to its tab",
        bothWide && narrowed === 980 &&
        one.join() === "false,true,true,false" &&
        other.join() === "true,false,false,true", { narrowed, one, other });
  check("3.2 a narrower page changes no choice: with room again both " +
        "are back",
        await seen("#find-panel") && await seen("#node-panel"));
  await fits("1280 by 800");

  // --- in a frame: 900 by 520 --------------------------------------------
  await h.size(900, 520);
  host = await h.box("#cy");
  const inFrame = [await seen("#find-panel"), await seen("#node-panel")];
  await click("#node-tab");
  node = await h.box("#node-panel");
  check("3.2 at 900 by 520 one panel shows, and the canvas keeps " +
        "400 px clear",
        inFrame.filter(Boolean).length === 1 && await app("drawer") &&
        !(await h.sidebarOpen()) && host.width === 900 &&
        node.left - host.left >= 400, { inFrame, host, node });
  await h.shot("frame-node");
  await click("#graph-button");
  await until(() => h.sidebarOpen());
  const side = await h.box("#sidebar");
  check("3.1 F1 under 1,000 px the sidebar comes over the page",
        side.left === 0 && side.width <= 320 &&
        (await h.box("#cy")).width === 900 && await seen("#scrim"),
        side);
  await h.shot("frame-drawer");
  await h.clickAt(800, 300);
  const byScrim = await until(async () => !(await h.sidebarOpen()));
  check("3.1 a click outside the sidebar folds it",
        !!byScrim && !(await seen("#sidebar")) && !(await seen("#scrim")));
  await click("#graph-button");
  await until(() => h.sidebarOpen());
  await click(`li[data-graph="${G}"]`);
  const byPick = await until(async () => !(await h.sidebarOpen()));
  check("3.1 picking a graph in the drawer folds it", !!byPick);
  await click("#graph-button");
  await until(() => h.sidebarOpen());
  await click('tr[data-type="shelf"]');
  const byType = await until(async () => !(await h.sidebarOpen()));
  await until(`document.querySelectorAll("#pick-list-items li")` +
              `.length === 3`);
  check("S3 3.1 a type's row folds the drawer and lists the type " +
        "in Find",
        !!byType && await seen("#find-panel") &&
        (await count("#pick-list-items li")) === 3 &&
        !(await seen("#node-panel")));
  await fits("900 by 520");

  // --- narrow: 400 by 760 ------------------------------------------------
  await h.size(400, 760);
  await click("#canvas-fit");
  const turns = async () => [await seen("#find-panel"),
                             await seen("#cy"),
                             await seen("#node-panel")].join();
  const canvasTurn = await turns();
  await click("#seg-find");
  const findTurn = await turns();
  find = await h.box("#find-panel");
  await click("#seg-canvas");
  check("3.2 F1 under 620 px Find, the canvas and the node take " +
        "turns at the whole region, by a switch under the bar",
        await app("narrow") && await seen("#seg") &&
        canvasTurn === "false,true,false" &&
        findTurn === "true,true,false" && find.width === 400 &&
        (await turns()) === "false,true,false" &&
        !(await seen("#find-tab")), { canvasTurn, findTurn, find });
  await h.tap(B);
  const offer = await until(
    `document.getElementById("node-tab").textContent === ` +
    `${JSON.stringify("Read: " + nameOf[B])}`);
  const still = await turns();
  const line = await h.box("#node-tab");
  const status = await h.box("#canvas-status");
  check("3.2 narrow, a tap on a node leaves the canvas and offers " +
        "to read it, on a line above the status line",
        !!offer && still === "false,true,false" &&
        line.bottom <= status.top && line.width > 300,
        { offer, still, line });
  await h.shot("narrow-canvas");
  await click("#node-tab");
  await titleIs(nameOf[B]);
  node = await h.box("#node-panel");
  check("3.2 narrow, the line opens the node at the whole width",
        (await turns()) === "false,true,true" && node.width === 400 &&
        !(await seen("#node-tab")) &&
        (await text("#seg-node")) === nameOf[B], node);
  await h.shot("narrow-node");
  await click("#graph-button");
  await until(() => h.sidebarOpen());
  await h.shot("narrow-drawer");
  await click('tr[data-type="shelf"]');
  await until(`document.querySelectorAll("#pick-list-items li")` +
              `.length === 3 && document.getElementById(` +
              `"pick-list-title").textContent === "Pick a shelf node"`);
  const listTurn = await turns();
  const drawnBefore = await h.nodesDrawn();
  await click("#pick-list-items li");
  await until(async () => (await h.nodesDrawn()) === drawnBefore + 1);
  check("P3 3.2 narrow, a type's row gives Find the turn and a row " +
        "of the list gives it to the canvas",
        listTurn === "true,true,false" &&
        (await turns()) === "false,true,false",
        { listTurn, now: await turns() });
  await fits("400 by 760");

  // --- short and narrow, as a small frame --------------------------------
  await h.size(600, 420);
  const bar = await h.box(".top");
  host = await h.box("#cy");
  check("3.2 under 480 px of height the bar tightens and the page " +
        "still draws",
        await app("short") && await app("narrow") && bar.height === 32 &&
        await seen("#seg") && host.height > 250 && host.width === 600,
        { bar, host });
  await h.shot("small-frame");
  await fits("600 by 420");

  // --- a resize loses nothing --------------------------------------------
  await h.size(1280, 800);
  await click("#canvas-fit");
  await unfold("find");
  await h.tap(A);
  await titleIs(nameOf[A]);
  await unfold("node");
  // No Fit after the sizes: the view itself must have survived, each
  // node where it was.
  const placeBefore = await h.place(B);
  for (const [w, t] of [[900, 520], [400, 760], [1280, 800]]) {
    await h.size(w, t);
  }
  const placeAfter = await h.place(B);
  const back = await seen("#find-panel") && await seen("#node-panel") &&
    (await text("#node-title")) === nameOf[A];
  await h.tap(B);
  await titleIs(nameOf[B]);
  check("3.2 a page resized through every size loses nothing: both " +
        "panels, the open node, and a click still lands on its node",
        back && (await selected()) === B &&
        near(placeAfter.x, placeBefore.x, 2) &&
        near(placeAfter.y, placeBefore.y, 2),
        { back, sel: await selected(), placeBefore, placeAfter });

  // --- no storage, or junk in it -----------------------------------------
  const errorsBefore = h.errors.length;
  const undo = await h.beforeLoad(
    `Object.defineProperty(window, "localStorage", { get: function () ` +
    `{ throw new Error("no storage here"); } });`);
  await h.navigate("about:blank");
  await h.navigate(`${ctx.rootUrl}#graph=${G}`);
  await h.rosterReady();
  await h.statsShown();
  const bare = [await h.sidebarOpen(), await app("find-off")];
  await click("#graph-button");
  await until(() => h.sidebarOpen());
  await click("#find-fold");
  await click("#graph-button");
  check("3.7 with no storage at all the page starts on its defaults " +
        "and works",
        bare.join() === "false,false" && !(await h.sidebarOpen()) &&
        await app("find-off") && h.errors.length === errorsBefore,
        { bare, errors: h.errors.slice(errorsBefore) });
  await undo();

  const defaults = async () => {
    await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${A}`, true);
    await titleIs(nameOf[A]);
    return [await h.sidebarOpen(), await app("find-off"),
            (await h.box("#node-panel")).width].join();
  };
  await h.fresh(ctx.rootUrl);
  await keepRaw("{");
  const junk = await defaults();
  await keep({ nodeWidth: "wide", side: 7, find: "no", node: null });
  const wrong = await defaults();
  await keep({ nodeWidth: 99999 });
  const huge = await defaults();
  check("3.7 junk in what the browser kept reads as the defaults, " +
        "and a width is held to what the page allows",
        junk === "false,false,360" && wrong === "false,false,360" &&
        huge === "false,false,1240" &&
        h.errors.length === errorsBefore, { junk, wrong, huge });
  await h.fresh(ctx.rootUrl);
}
