// The bar, the sidebar behind its button, the roster and the stats
// (functions F2, F4, R1 to R7, S1 to S9; design 3.1, 3.7).
export async function sidebarChecks(h, ctx) {
  const { check, until, value, click, text, count, seen } = h;
  const G = ctx.graph;
  const row = (g) => `li[data-graph="${g}"]`;
  const badge = (g) => value(
    `(function(){var li=document.querySelector('${row(g)}');` +
    `return li?li.querySelector(".badge").textContent:null;}())`);
  const canvasWidth = async () => (await h.box("#cy")).width;

  await h.size(1280, 800);
  await h.fresh(ctx.rootUrl);

  // --- with no graph picked ---------------------------------------------
  check("3.1 with no graph picked the sidebar is open",
        await seen("#sidebar") && await h.sidebarOpen() &&
        (await text("#graph-name")).trim() === "Graphs",
        await text("#graph-name"));

  const first = await seen("#explorer-view") &&
    !(await seen("#workbench-view"));
  await click("#tab-query");
  const queryOn = await until(
    `!document.getElementById("workbench-view").hidden && ` +
    `document.getElementById("explorer-view").hidden`);
  await click("#tab-explorer");
  const explorerOn = await until(
    `document.getElementById("workbench-view").hidden && ` +
    `!document.getElementById("explorer-view").hidden`);
  check("F2 the two tabs show one view each",
        first && !!queryOn && !!explorerOn,
        { first, queryOn, explorerOn });

  const rows = await value(
    `Array.from(document.querySelectorAll("#roster-list li"))` +
    `.map(function(li){return {name:li.dataset.graph,` +
    `loc:(li.querySelector(".roster-location")||{}).textContent||"",` +
    `badge:(li.querySelector(".badge")||{}).textContent||""};})`);
  const named = (n) => rows.find((r) => r.name === n) || {};
  check("R1 the roster lists three graphs with locations and badges",
        rows.length === 3 && rows.every((r) => r.loc.length > 0) &&
        named(G).badge === "open" &&
        named("drive-annex").badge === "closed" &&
        named("drive-damaged").badge === "closed", rows);
  await h.shot("wide-no-graph");

  // --- a pick: the bar, and the sidebar folds ----------------------------
  await click(row(G));
  await h.statsShown();
  const whole = await canvasWidth();
  check("3.1 F1 the sidebar is folded with a graph picked, and the " +
        "canvas has the page's width",
        !(await h.sidebarOpen()) && !(await seen("#sidebar")) &&
        whole === 1280, whole);
  check("3.1 the bar has the graph's name and the two tabs",
        (await text("#graph-name")).trim() === G &&
        await seen("#tab-explorer") && await seen("#tab-query") &&
        (await h.box("#tab-explorer")).top <
          (await h.box("#explorer-view")).top &&
        await value(`document.getElementById("graph-button")` +
                    `.getAttribute("aria-expanded")`) === "false",
        await text("#graph-name"));

  await click("#graph-button");
  await until(() => h.sidebarOpen());
  const beside = await canvasWidth();
  check("3.1 the button unfolds it as a column beside the main region",
        await seen("#sidebar") && !(await h.hasClass("drawer")) &&
        beside === 1280 - (await h.box("#sidebar")).width &&
        beside < whole, { whole, beside });

  // --- the stats ---------------------------------------------------------
  const stat = (label) => value(
    `(function(){var bs=document.querySelectorAll("#stats-body .stat");` +
    `var s=Array.from(bs).find(function(b){` +
    `return b.querySelector(".stat-label").textContent===` +
    `${JSON.stringify(label)};});` +
    `return s?s.querySelector(".stat-value").textContent:null;}())`);
  // 3 shelves, 120 volumes, 4 atlases, 2 stamps and the deleted reader;
  // 123 holds, 3 cites.
  const totals = [await stat("vertices"), await stat("edges"),
                  await stat("on disk")];
  check("S1 the totals",
        totals[0] === "130" && totals[1] === "126" &&
        /^[\d.]+ (B|KiB|MiB|GiB)$/.test(totals[2] || ""), totals);

  const kinds = await value(
    `Array.from(document.querySelectorAll(` +
    `"#stats-body .type-table tr")).map(function(tr){` +
    `return [tr.dataset.kind,tr.querySelector(".kind-tag").textContent,` +
    `tr.dataset.type,tr.querySelector(".count").textContent]` +
    `.join(" ");}).sort()`);
  const note = await text("#stats-body .stats-note");
  check("S2 counts by type, V and E marked, with the note on deleted " +
        "nodes",
        JSON.stringify(kinds) === JSON.stringify([
          "edge E cites 3", "edge E holds 123", "vertex V atlas 4",
          "vertex V reader 1", "vertex V shelf 3", "vertex V stamp 2",
          "vertex V volume 120"]) &&
        /deleted nodes/.test(note || "") && /compacted/.test(note || ""),
        { kinds, note });

  const section = (heading) => value(
    `(function(){var hs=Array.from(` +
    `document.querySelectorAll("#stats-body h3"));` +
    `var h=hs.find(function(e){return e.textContent===` +
    `${JSON.stringify(heading)};});` +
    `return h&&h.nextElementSibling?` +
    `h.nextElementSibling.textContent:null;}())`);
  const views = await section("Views");
  check("S5 a view's name and class",
        /volumes-by-title on volume/.test(views || ""), views);
  const indexes = await section("Indexes");
  check("S6 an index's owner, slots and kind",
        /volume\(title\) ordered/.test(indexes || ""), indexes);
  const schema = await section("Schema");
  check("S7 the schema's types and slots",
        /volume → title, year, state, tags/.test(schema || "") &&
        /shelf → name, code/.test(schema || "") &&
        /holds → since/.test(schema || "") &&
        /cites → \(no slots\)/.test(schema || ""), schema);
  await h.shot("wide-sidebar");

  // --- a type's row ------------------------------------------------------
  await click("#tab-query");
  await h.findType("volume");
  const typeIs = () => value(
    `document.getElementById("find-type").value`);
  check("S3 a vertex type's row lists its nodes and shows the Explorer",
        (await typeIs()) === "volume" &&
        (await count("#find-rows li.find-row")) === 40 &&
        await seen("#find-panel") && await seen("#explorer-view") &&
        !(await seen("#workbench-view")),
        await h.foot());

  let mark = h.requests.length;
  await click('tr[data-type="holds"]');
  await h.idle(400);
  check("S4 an edge type's row does nothing",
        (await typeIs()) === "volume" &&
        (await count("#find-rows li.find-row")) === 40 &&
        h.asked(/\/nodes\?/, mark).length === 0,
        h.asked(/\/nodes\?/, mark));

  // --- another graph empties what the first one filled -------------------
  await click("#tab-query");
  await until(`!document.getElementById("wb-add-vertex").disabled`);
  await click("#wb-add-vertex");
  const builderRows = await count("#wb-match .wb-row");
  await click("#tab-explorer");
  await click("#find-rows li.find-row");
  await until(async () => (await h.nodesDrawn()) === 1);
  const drawn = await h.cy("cy.nodes()[0].id()");
  await h.tap(drawn);
  const opened = await until(
    `!document.getElementById("app").classList.contains("no-node") && ` +
    `document.getElementById("node-body").textContent.length > 0`);
  await click(row("drive-annex"));
  const emptied = await until(
    `document.getElementById("app").classList.contains("no-node")` +
    ` && document.querySelectorAll("#wb-match .wb-row").length === 0`);
  check("R7 I7 picking another graph empties the canvas, the node's " +
        "panel and the builder",
        builderRows === 1 && !!opened && !!emptied &&
        (await h.nodesDrawn()) === 0 && !(await seen("#node-panel")),
        { builderRows, opened, emptied });

  const closedSaid = await until(
    `document.getElementById("stats-body").textContent` +
    `.indexOf("drive-annex is not open") >= 0`);
  check("S8 a closed graph shows the server's message",
        !!closedSaid, await text("#stats-body"));
  check("3.3 with a closed graph picked Find says to pick an open one",
        (await text("#find-rows .find-note")) ===
          "Pick an open graph to find its nodes." &&
        (await count("#find-type option")) === 0,
        await text("#find-rows"));
  check("3.1 with a closed graph picked the sidebar is open",
        await h.sidebarOpen() && await seen("#sidebar"));

  // --- Open and Close ----------------------------------------------------
  await click(`${row("drive-annex")} button`);
  const opens = await until(
    async () => (await badge("drive-annex")) === "open");
  await click(`${row("drive-annex")} button`);
  const closes = await until(
    async () => (await badge("drive-annex")) === "closed");
  check("R2 Open and Close turn a graph's badge",
        !!opens && !!closes, { opens, closes });

  const verbs = () => value(
    `Array.from(document.querySelectorAll(` +
    `"#roster-list button, #roster-refresh"))` +
    `.map(function(b){return b.disabled;})`);
  await h.hold(/\/open$/);
  await click(`${row("drive-annex")} button`);
  await until(() => h.heldCount() === 1);
  const during = await verbs();
  await h.release();
  await until(async () => (await badge("drive-annex")) === "open");
  const after = await verbs();
  check("R2 one verb at a time: the others wait for its answer",
        during.length === 4 && during.every((d) => d === true) &&
        after.length === 4 && after.every((d) => d === false),
        { during, after });
  await click(`${row("drive-annex")} button`);
  await until(async () => (await badge("drive-annex")) === "closed");

  mark = h.requests.length;
  await click("#roster-refresh");
  const asked = await h.answered(/\/api\/graphs$/, mark);
  await h.idle(600);
  check("R3 Refresh asks for the roster once more, and nothing polls",
        !!asked && h.asked(/\/api\/graphs$/, mark).length === 1,
        h.requests.slice(mark));

  await click(`${row("drive-damaged")} button`);
  await until(`!document.getElementById("error-strip").hidden`);
  const strip = await text("#error-strip-text");
  await click("#error-strip-dismiss");
  const dismissed = await until(
    `document.getElementById("error-strip").hidden`);
  check("R4 an engine error is shown word for word and can be dismissed",
        /\.dirty exists; graph not closed properly/.test(strip || "") &&
        !!dismissed, strip);
  check("R2 a verb on a row does not pick that row's graph",
        (await text("#graph-name")).trim() === "drive-annex" &&
        await value(`document.querySelector('${row("drive-annex")}')` +
                    `.classList.contains("selected")`) === true,
        await text("#graph-name"));

  // --- one stats request a pick, shared with the builder -----------------
  await click("#tab-query");
  mark = h.requests.length;
  await click(row(G));
  await h.answered(/\/stats$/, mark);
  await h.statsShown();
  await h.idle(600);
  check("S9 one stats request for a pick, with the builder in view",
        h.asked(/\/stats$/, mark).length === 1,
        h.asked(/\/stats$/, mark));
  await click("#tab-explorer");

  // --- the pick and the sidebar's choice survive -------------------------
  mark = h.requests.length;
  await click("#roster-refresh");
  await h.answered(/\/api\/graphs$/, mark);
  await until(
    `(function(){var b=document.getElementById("roster-refresh");` +
    `return b.textContent==="Refresh"&&!b.disabled;}())`);
  await h.answered(/\/stats$/, mark);
  check("R6 the pick survives a refresh",
        await value(`document.querySelector('${row(G)}')` +
                    `.classList.contains("selected")`) === true &&
        (await text("#graph-name")).trim() === G);

  // The column was asked for above, so a pick leaves it open now.
  check("3.1 the column the person asked for stays through a pick",
        await h.sidebarOpen());
  await h.fresh(`${ctx.rootUrl}#graph=${G}`, true);
  await h.statsShown();
  const keptOpen = await h.sidebarOpen();
  await click("#graph-button");
  await until(async () => !(await h.sidebarOpen()));
  await h.fresh(`${ctx.rootUrl}#graph=${G}`, true);
  await h.statsShown();
  check("3.7 the sidebar's choice is kept in the browser, either way",
        keptOpen === true && !(await h.sidebarOpen()),
        { keptOpen, now: await h.sidebarOpen() });

  // --- a read-only server, under a prefix --------------------------------
  mark = h.requests.length;
  await h.fresh(ctx.mountedUrl);
  const mounted = await value(
    `Array.from(document.querySelectorAll("#roster-list li"))` +
    `.map(function(li){return li.dataset.graph;}).sort()`);
  const host = new URL(ctx.mountedUrl).host;
  const outside = h.requests.slice(mark).filter((r) => {
    const u = new URL(r.url);
    return u.host === host && u.pathname !== "/favicon.ico" &&
      !u.pathname.startsWith("/gui/");
  });
  check("F4 under a prefix the page asks for nothing outside it",
        mounted.length === 3 && outside.length === 0 &&
        h.asked(/\/gui\/api\/graphs$/, mark).length === 1,
        { mounted, outside });
  check("R2 a read-only server shows no Open or Close",
        (await count("#roster-list li.roster-item")) === 3 &&
        (await count("#roster-list button")) === 0,
        await count("#roster-list button"));
  await h.shot("mounted");

  // --- a lone open graph -------------------------------------------------
  // The server has three stores, so the page is shown the roster a
  // one-store image would send.
  await h.stub(/\/api\/graphs$/, JSON.stringify({ graphs: [
    { name: G, location: named(G).loc, open: true }] }));
  await h.navigate("about:blank");
  await h.navigate(ctx.rootUrl);
  const lone = await until(
    `document.querySelectorAll("#roster-list li.selected").length === 1` +
    ` && document.getElementById("graph-name").textContent.trim() ` +
    `=== "${G}"`, 20000);
  await h.statsShown();
  check("R5 a lone open graph is picked without a click",
        !!lone && !(await h.sidebarOpen()), lone);
  await h.release();
}
