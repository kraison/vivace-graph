// Find, and how a node is named (functions S3, P1 to P4; design 3.3
// and 4; GH #581).
export async function findChecks(h, ctx) {
  const { check, until, value, click, text, count, seen, cy } = h;
  const G = ctx.graph;
  const near = (a, b, by = 3) => Math.abs(a - b) <= by;
  const app = (name) => h.hasClass(name);
  // Find's rows as shown: the name, the type's chip, the second
  // line, what is marked in it, and whether it is the open node's.
  const rowsShown = () => value(
    `Array.from(document.querySelectorAll("#find-rows li.find-row"))` +
    `.map(function(li){var m=li.querySelector(".row-more mark");` +
    `var c=li.querySelector(".chip");return {id:li.dataset.id,` +
    `name:li.querySelector(".row-text").textContent,` +
    `chip:c?c.textContent:null,` +
    `more:li.querySelector(".row-more").textContent,` +
    `mark:m?m.textContent:null,on:li.classList.contains("on")};})`);
  const hint = () => text("#find-hint");
  const field = (id) => value(
    `document.getElementById(${JSON.stringify(id)}).value`);
  const option = (select, val) => value(
    `(function(){var o=document.querySelector(` +
    `${JSON.stringify(`#${select} option[value="${val}"]`)});` +
    `return o?o.textContent:null;}())`);
  // The foot's next step, pressed until the search has ended.
  const toTheEnd = async () => {
    const feet = [await h.foot()];
    for (let i = 0; i < 12 && (await count("#find-more")) === 1; i += 1) {
      await click("#find-more");
      await h.found();
      feet.push(await h.foot());
    }
    return feet;
  };
  const selected = async () =>
    (await cy(`cy.$(":selected").map(function(e){return e.id();})`))
      .join();
  const INDEX = "title has an index: found at once.";
  const READ =
    "No index serves this: it reads the type's nodes, 40 at a time.";
  const keep = (object) => value(
    `localStorage.setItem("vivace-gui",` +
    `${JSON.stringify(JSON.stringify(object))})`);
  const titleIs = (title) => until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(title)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  const go = (fragment) => value(
    `(location.hash = ${JSON.stringify(fragment)})`);
  // The names the canvas's nodes carry, by id.
  const carried = () => cy(
    `cy.nodes().map(function(n){return [n.id(), n.data("name")];})`);
  const allNamed = async () => {
    const pairs = await carried();
    return pairs.length > 0 &&
      pairs.every((p) => typeof p[1] === "string" && p[1] !== "");
  };

  await h.size(1280, 800);
  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
  const volumes = await h.named("volume");
  const shelves = await h.named("shelf");
  const V1 = volumes["Volume 001"];

  // --- names kept and sent; the canvas's nodes carry them ----------------
  // The workbench's hand-over (W1): one briefs request for its nodes.
  await click("#tab-query");
  await until(`!document.getElementById("wb-add-vertex").disabled`);
  await click("#wb-add-vertex");
  await h.choose("#wb-match .wb-row select", "volume");
  await h.type("#wb-limit", "100");
  await click("#wb-run");
  await until(
    `document.getElementById("wb-send").textContent === ` +
    `"Send 100 nodes to canvas" && ` +
    `!document.getElementById("wb-send").hidden`, 15000);
  let mark = h.requests.length;
  await click("#wb-send");
  await until(async () => (await h.nodesDrawn()) === 50);
  check("W1 5.7 the hand-over asks briefs once, and no node",
        h.asked(/\/briefs\?/, mark).length === 1 &&
        h.asked(/\/node\//, mark).length === 0,
        h.requests.slice(mark).map((r) => r.url.slice(-60)));
  const handed = await allNamed();

  // A row of the list, an expansion, an address.
  await click("#canvas-clear");
  await h.seed("shelf", shelves.Central);
  await h.doubleTap(shelves.Central);
  await until(async () => (await h.nodesDrawn()) > 50);
  const walked = await allNamed();
  await go(`#graph=${G}&node=${shelves.North}`);
  await titleIs("North");
  const names = Object.fromEntries(await carried());
  check("3.5 every node on the canvas carries its name: from the " +
        "hand-over, a row, an expansion and an address",
        handed && walked && (await allNamed()) &&
        names[shelves.Central] === "Central" &&
        names[shelves.North] === "North",
        { handed, walked, central: names[shelves.Central],
          north: names[shelves.North] });

  // A choice kept in the browser is sent with the node's request.
  await keep({ names: { [G]: { volume: ["year", "title"] } } });
  mark = h.requests.length;
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${V1}`, true);
  const chosen = await titleIs("1901 · Volume 001");
  check("4 3.7 a kept choice is sent and names the node",
        !!chosen &&
        h.asked(/\/node\/[0-9a-f]+\?names=volume%3Ayear%2Ctitle$/,
                mark).length >= 1 &&
        Object.fromEntries(await carried())[V1] === "1901 · Volume 001",
        { title: await text("#node-title"),
          asked: h.asked(/\/node\//, mark).map((r) => r.url.slice(-50)) });

  // Review Focus 5: junk under names.
  const errorsBefore = h.errors.length;
  const junk = [];
  for (const kept of ["x", { [G]: "x" },
                      { [G]: { volume: ["nope"] } }]) {
    await keep({ names: kept });
    await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${V1}`, true);
    junk.push(Boolean(await titleIs("Volume 001")));
  }
  check("3.7 junk under names starts the page, and the node has its " +
        "default name",
        junk.every(Boolean) && h.errors.length === errorsBefore,
        { junk, errors: h.errors.slice(errorsBefore) });

  // --- with no graph ------------------------------------------------------
  await h.fresh(ctx.rootUrl);
  check("3.3 with no graph picked Find says to pick one",
        (await text("#find-rows .find-note")) ===
          "Pick an open graph to find its nodes." &&
        (await text("#find-foot")) === "" && (await hint()) === "",
        await text("#find-rows"));

  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
  await h.found();

  // --- a type's row of the stats (S3) -------------------------------------
  await h.search({ type: "shelf", value: "Cen" });
  await click("#find-fold");
  await click("#tab-query");
  await h.findType("volume");
  await h.sidebar(false);
  check("S3 3.3 a type's row sets Find's type, empties the value, " +
        "opens Find and shows the Explorer",
        (await field("find-type")) === "volume" &&
        (await field("find-value")) === "" &&
        await seen("#find-panel") && await seen("#explorer-view") &&
        !(await seen("#workbench-view")) &&
        (await count("#find-rows li.find-row")) === 40,
        { type: await field("find-type"), foot: await h.foot() });

  // --- no value: the type as stored (P1, P2) ------------------------------
  // The line as the form alone gives it: typed, then deleted, with
  // no search run.
  await h.fill("#find-value", "x");
  const typedLine = await hint();
  await h.fill("#find-value", "");
  const listLine = await hint();
  const first = await rowsShown();
  const feet = await toTheEnd();
  const all = await rowsShown();
  const byName = Object.fromEntries(all.map((r) => [r.name, r]));
  check("P1 3.3 no value lists the type as stored: each row a name, " +
        "then its next two slots",
        listLine === "No value: lists the type's nodes as stored." &&
        typedLine === READ && first.length === 40 &&
        all.every((r) => /^(Volume \d{3}|Atlas 0\d)/.test(r.name)) &&
        byName["Volume 001"].more === "year 1901 · state :on-loan" &&
        byName["Volume 007"].more === "state :on-loan",
        { listLine, one: byName["Volume 001"], seven: byName["Volume 007"] });
  check("P2 3.3 the foot says how many of how many, and More goes on " +
        "to the end with no row twice",
        JSON.stringify(feet) === JSON.stringify(
          ["40 of 124", "80 of 124", "120 of 124", "124 of 124"]) &&
        (await count("#find-more")) === 0 &&
        new Set(all.map((r) => r.id)).size === 124,
        { feet, rows: all.length });
  const atlases = all.filter((r) => /^Atlas/.test(r.name));
  check("3.3 a row of a subtype carries its own type",
        atlases.length === 4 &&
        atlases.every((r) => r.chip === "atlas") &&
        all.filter((r) => /^Volume/.test(r.name))
          .every((r) => r.chip === null),
        atlases.map((r) => r.chip));
  // Review Focus 1: a name 200 letters long with no space.
  // Its id from the server, so a later check does not lean on this
  // list's rows.
  const longId = (Object.entries(volumes)
    .find(([name]) => name.length > 200) || [])[1];
  const long = atlases.find((r) => r.id === longId);
  const cut = async () => value(
    `(function(){var li=document.querySelector(` +
    `${JSON.stringify(h.rowOf(longId || "none"))});` +
    `if(!li){return null;}li.scrollIntoView({block:"nearest"});` +
    `var t=li.querySelector(".row-text");` +
    `var ul=document.getElementById("find-rows");` +
    `return {row:li.getBoundingClientRect().width,` +
    `list:ul.getBoundingClientRect().width,` +
    `cut:t.scrollWidth>t.clientWidth,` +
    `sideways:ul.parentNode.scrollWidth>ul.parentNode.clientWidth};}())`);
  const wideCut = await cut();
  check("3.3 a long name is cut, not spilled",
        !!long && !!wideCut && wideCut.cut && !wideCut.sideways &&
        wideCut.row <= wideCut.list, wideCut);

  // --- an id --------------------------------------------------------------
  await h.search({ type: "volume" });
  await h.fill("#find-value", shelves.Central);
  const idLine = await hint();
  await click("#find-go");
  await h.found();
  const one = await h.foot();
  const byId = await rowsShown();
  const noOne = await h.search(
    { value: "0123456789abcdef0123456789abcdef" });
  check("3.3 an id is looked up directly, whatever the type",
        idLine === "That is a node's id: it is looked up directly." &&
        one === "1 node has this id" && byId.length === 1 &&
        byId[0].name === "Central" && byId[0].chip === "shelf" &&
        noOne === "No node of this graph has this id" &&
        (await count("#find-rows li")) === 0,
        { idLine, one, byId, noOne });

  // --- an index -----------------------------------------------------------
  const nine = await h.search(
    { type: "volume", slot: "title", op: "starts", value: "Volume 00" });
  const nineRows = await rowsShown();
  const indexLine = await hint();
  const forty = await h.search({ value: "Volume" });
  const walked120 = await toTheEnd();
  const exact = await h.search({ op: "is", value: "Volume 042" });
  const exactRows = await rowsShown();
  check("3.3 an index serves \"starts with\" and \"is\", a step at a " +
        "time, and the match is marked",
        (await option("find-type", "volume")) === "volume · 124" &&
        (await option("find-slot", "title")) === "title (index)" &&
        indexLine === INDEX && nineRows.length === 9 &&
        nineRows.every((r) => /^title Volume 00\d$/.test(r.more) &&
                       r.mark === "Volume 00") &&
        nine === "9 found by the index on title" &&
        forty === "40 by the index on title" &&
        walked120[walked120.length - 1] ===
          "120 found by the index on title" &&
        exact === "1 found by the index on title" &&
        exactRows.length === 1 && exactRows[0].name === "Volume 042",
        { indexLine, nine, forty, walked120, exact });

  // --- a read -------------------------------------------------------------
  const readFirst = await h.search(
    { type: "volume", slot: "", op: "contains", value: "bay-3" });
  const readLine = await hint();
  const readOn = await text("#find-more");
  const readFeet = await toTheEnd();
  const readRows = await rowsShown();
  check("3.3 anything else is read a step at a time, and says how " +
        "far it got",
        readLine === READ && /^Read 40 of 124 · \d+ found$/.test(readFirst) &&
        readOn === "Read on" &&
        readFeet[readFeet.length - 1] === "Read all 124 · 17 found" &&
        readRows.length === 17 &&
        readRows.every((r) => /^tags /.test(r.more) && r.mark === "bay-3"),
        { readLine, readFeet, row: readRows[0] });

  // --- a unique slot, and an index that canonicalizes ---------------------
  await h.search({ type: "atlas" });
  await h.choose("#find-slot", "plate");
  await h.choose("#find-op", "is");
  await h.fill("#find-value", "P-2");
  const uniqueIs = await hint();
  await h.choose("#find-op", "starts");
  const uniqueStarts = await hint();
  const plate = await h.search({ op: "is", value: "P-2" });
  check("3.3 a unique slot serves \"is\" only",
        (await option("find-slot", "plate")) === "plate (unique)" &&
        uniqueIs === "plate has an index: found at once." &&
        uniqueStarts === READ &&
        plate === "1 found by the index on plate" &&
        (await rowsShown())[0].name === "Atlas 02",
        { uniqueIs, uniqueStarts, plate });
  // Review Focus 4: the stats say region is served; "starts with" on
  // an index that canonicalizes is a read all the same.
  await h.choose("#find-slot", "region");
  await h.choose("#find-op", "starts");
  await h.fill("#find-value", "no");
  const promised = await hint();
  await click("#find-go");
  await h.found();
  const northern = (await rowsShown()).map((r) => r.name).sort();
  check("3.3 the line follows the answer when the server read where " +
        "the line said an index",
        promised === "region has an index: found at once." &&
        (await hint()) === READ && /^Read /.test(await h.foot()) &&
        northern.join() === "Atlas 01,Atlas 02",
        { promised, now: await hint(), foot: await h.foot(), northern });

  // --- a change of type ---------------------------------------------------
  await h.search({ type: "atlas", slot: "title", op: "starts", value: "At" });
  mark = h.requests.length;
  await h.choose("#find-type", "volume");
  await h.found();
  const again = await rowsShown();
  check("3.3 changing the type runs the search again with the value " +
        "kept",
        (await field("find-value")) === "At" &&
        (await field("find-slot")) === "title" &&
        h.asked(/\/nodes\?type=volume&slot=title&op=starts&value=At&/,
                mark).length === 1 &&
        again.length === 4 && again.every((r) => r.chip === "atlas"),
        { asked: h.asked(/\/nodes\?/, mark).map((r) => r.url.slice(-80)),
          rows: again.length });

  // --- the keyboard -------------------------------------------------------
  await h.fill("#find-value", "Volume 05");
  await h.key("Enter", 13);
  await h.found();
  const entered = await rowsShown();
  await click("#canvas-clear");
  await value(`document.querySelector(` +
              `${JSON.stringify(h.rowOf(entered[3] ? entered[3].id : ""))})` +
              `.focus()`);
  await h.key("Enter", 13);
  const openedByKey = await until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(entered[3] ? entered[3].name : "")}`);
  check("3.3 Enter in the value runs the search, and Enter on a row " +
        "opens it",
        entered.length === 10 &&
        entered.every((r) => /^Volume 05/.test(r.name)) &&
        !!openedByKey && (await h.nodesDrawn()) === 1,
        { entered: entered.length, openedByKey });

  // --- a row (P3) ---------------------------------------------------------
  // The node's panel folded: asking to read unfolds it.
  await click("#node-fold");
  // A search of its own, so this check does not lean on the last.
  await h.search({ value: "Volume 05" });
  const target = (await rowsShown())[6] || { id: "none", name: "" };
  await click(h.rowOf(target.id));
  await until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(target.name)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  let findBox = await h.box("#find-panel");
  let nodeBox = await h.box("#node-panel");
  const host = await h.box("#cy");
  const where = await h.place(target.id);
  const middle = (findBox.right + nodeBox.left) / 2;
  check("P3 3.3 a row puts its node on the canvas, selects it and " +
        "opens it to be read, and Find stays",
        (await selected()) === target.id &&
        (await h.nodesDrawn()) === 2 &&
        await seen("#node-panel") && await seen("#find-panel") &&
        (await rowsShown()).filter((r) => r.on).map((r) => r.id).join()
          === target.id &&
        where && near(where.x, middle, 8) &&
        near(where.y, host.top + host.height / 2, 8),
        { sel: await selected(), where, middle });
  await h.shot("find-wide");

  // --- "Add these" --------------------------------------------------------
  await click("#canvas-clear");
  await h.search({ type: "volume", slot: "", value: "" });
  const offer40 = await text("#find-add");
  await click("#find-add");
  await until(async () => (await h.nodesDrawn()) === 40);
  const drew40 = await h.nodesDrawn();
  await click("#canvas-clear");
  await click("#find-more");
  await h.found();
  const offer50 = await text("#find-add");
  const first50 = (await rowsShown()).slice(0, 50).map((r) => r.id);
  await click("#find-add");
  await until(async () => (await h.nodesDrawn()) === 50);
  const drew = await cy(`cy.nodes().map(function(n){return n.id();})`);
  check("3.3 Add these N puts the rows shown on the canvas, the " +
        "first 50 at the most",
        offer40 === "Add these 40 to canvas" && drew40 === 40 &&
        offer50 === "Add these 50 to canvas" && drew.length === 50 &&
        drew.slice().sort().join() === first50.slice().sort().join() &&
        (await selected()) === "" && await app("no-node"),
        { offer40, drew40, offer50, drew: drew.length });
  const before = [await h.foot(), await count("#find-rows li.find-row")];
  await click("#canvas-clear");
  check("C8 3.3 Clear leaves Find's search as it is",
        (await h.nodesDrawn()) === 0 &&
        (await h.foot()) === before[0] &&
        (await count("#find-rows li.find-row")) === before[1] &&
        before[1] === 80, before);

  // --- the stats are asked for once, and a refresh keeps the search -------
  await h.search({ type: "shelf", slot: "", op: "starts", value: "Cen" });
  const kept = [await field("find-type"), await field("find-value"),
                await h.foot(), (await rowsShown()).map((r) => r.name)
                  .join()];
  mark = h.requests.length;
  await h.sidebar(true);
  await click("#roster-refresh");
  await h.answered(/\/stats$/, mark);
  await h.idle(300);
  await h.sidebar(false);
  check("S9 3.3 Find asks for no stats of its own, and a refresh " +
        "keeps the type, the value and the rows",
        h.asked(/\/stats$/, mark).length === 1 &&
        h.asked(/\/nodes\?/, mark).length === 0 &&
        JSON.stringify([await field("find-type"),
                        await field("find-value"), await h.foot(),
                        (await rowsShown()).map((r) => r.name).join()])
          === JSON.stringify(kept) && kept[3] === "Central",
        { kept, stats: h.asked(/\/stats$/, mark).length,
          nodes: h.asked(/\/nodes\?/, mark).length });

  // --- Review Focus 2: two searches close together, More twice ------------
  await h.search({ type: "volume", slot: "title", op: "starts",
                   value: "Volume" });
  await h.hold(/\/nodes\?/);
  await h.fill("#find-value", "Volume 03");
  await click("#find-go");
  await until(() => h.heldCount() === 1);
  await h.fill("#find-value", "Volume 04");
  await click("#find-go");
  await until(() => h.heldCount() === 2);
  // The second is answered first, then the first.
  await h.release({ reverse: true });
  await h.found();
  await h.idle(400);
  const lastAsked = await rowsShown();
  await h.search({ value: "Volume" });
  await h.hold(/\/nodes\?/);
  await click("#find-more");
  await until(() => h.heldCount() === 1);
  await h.clickAt(...(await h.spot("#find-more")));
  await h.idle(300);
  const heldTwice = h.heldCount();
  await h.release();
  await h.found();
  const afterMore = await rowsShown();
  check("3.3 the list ends on the search asked last, and More " +
        "pressed twice asks once",
        lastAsked.length === 10 &&
        lastAsked.every((r) => /^Volume 04/.test(r.name)) &&
        heldTwice === 1 && afterMore.length === 80 &&
        new Set(afterMore.map((r) => r.id)).size === 80,
        { last: lastAsked.map((r) => r.name).slice(0, 3), heldTwice,
          rows: afterMore.length });

  // --- Review Focus 3: a value trimmed and sent encoded --------------------
  const errorsBefore2 = h.errors.length;
  const trimmed = await h.search({ value: "  Volume 00  " });
  mark = h.requests.length;
  await h.search({ slot: "", op: "contains", value: "50% & more #1+" });
  const odd = await toTheEnd();
  check("3.3 a value is trimmed, and sent encoded whatever is in it",
        trimmed === "9 found by the index on title" &&
        odd[odd.length - 1] === "Read all 124 · 0 found" &&
        h.asked(/[?&]value=50%25%20%26%20more%20%231%2B&/, mark)
          .length >= 1 &&
        h.errors.length === errorsBefore2,
        { trimmed, odd, errors: h.errors.slice(errorsBefore2) });

  // --- less room ----------------------------------------------------------
  await click("#canvas-clear");
  await h.search({ type: "shelf", slot: "", value: "" });
  await h.size(900, 520);
  await h.showFind();
  await click(h.rowOf(shelves.North));
  await until(
    `document.getElementById("node-title").textContent === "North"`);
  check("P3 3.2 at 900 a row gives Find's place to the node",
        await seen("#node-panel") && !(await seen("#find-panel")) &&
        await seen("#find-tab") && (await selected()) === shelves.North);

  await h.size(400, 760);
  await click("#seg-find");
  await h.search({ type: "atlas", slot: "", value: "" });
  const narrowCut = await cut();
  await h.shot("find-narrow");
  await click(h.rowOf(longId));
  await until(async () => (await selected()) === longId);
  check("P3 3.2 narrow, a row gives the node the turn",
        await app("turn-node") && await seen("#node-panel") &&
        !(await seen("#find-panel")));
  check("3.3 narrow, a long name is cut, and the form keeps to the " +
        "page",
        !!narrowCut && narrowCut.cut && !narrowCut.sideways &&
        narrowCut.row <= narrowCut.list && narrowCut.list <= 400,
        narrowCut);
  await h.size(1280, 800);

  // --- on the canvas (design 3.3) -----------------------------------------
  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
  await h.found();
  await h.read(V1);
  await h.read(shelves.Central);
  await h.doubleTap(shelves.Central);
  await until(async () => (await h.edgesDrawn()) === 100, 15000);
  const inGraph = [await h.foot(), await count("#find-rows li.find-row")];
  await click("#find-on-canvas");
  const sorted = (list) => list.slice().sort((a, b) => a.localeCompare(b));
  let onCanvas = (await carried()).map((p) => p[1]);
  let listed = await rowsShown();
  check("3.3 On the canvas lists every node drawn, by name with its " +
        "type, in the order of the names",
        onCanvas.length >= 101 && listed.length === onCanvas.length &&
        JSON.stringify(listed.map((r) => r.name)) ===
          JSON.stringify(sorted(onCanvas)) &&
        listed.every((r) => r.chip === "volume" || r.chip === "shelf") &&
        (await h.foot()) ===
          `${onCanvas.length} of ${onCanvas.length} on the canvas` &&
        await seen("#canvas-form") && !(await seen("#find-form")),
        { drawn: onCanvas.length, listed: listed.length,
          foot: await h.foot() });

  await h.fill("#canvas-filter", "volume 00");
  const wanted = sorted(onCanvas.filter(
    (name) => name.toLowerCase().includes("volume 00")));
  listed = await rowsShown();
  check("3.3 the canvas's list is filtered as it is typed in, " +
        "ignoring case",
        wanted.includes("Volume 001") &&
        JSON.stringify(listed.map((r) => r.name)) ===
          JSON.stringify(wanted) &&
        (await h.foot()) ===
          `${wanted.length} of ${onCanvas.length} on the canvas`,
        { wanted, foot: await h.foot() });

  // Where each node is in the picture, whatever the view.
  const picture = () => cy(
    `JSON.stringify(cy.nodes().map(function(n){var p=n.position();` +
    `return [n.id(),Math.round(p.x),Math.round(p.y)];}))`);
  const pictureBefore = await picture();
  await click(h.rowOf(V1));
  await until(
    `document.getElementById("node-title").textContent === ` +
    `"Volume 001"`);
  findBox = await h.box("#find-panel");
  nodeBox = await h.box("#node-panel");
  const whereV1 = await h.place(V1);
  check("3.3 a row of the canvas's list selects, centres and opens " +
        "its node, and leaves the picture as it was",
        (await selected()) === V1 && await seen("#node-panel") &&
        whereV1 && near(whereV1.x, (findBox.right + nodeBox.left) / 2, 8) &&
        (await rowsShown()).filter((r) => r.on).map((r) => r.id).join()
          === V1 && (await h.nodesDrawn()) === onCanvas.length &&
        (await picture()) === pictureBefore,
        { sel: await selected(), whereV1,
          moved: (await picture()) !== pictureBefore });

  await h.fill("#canvas-filter", "");
  // A right click where V1 is drawn removes the node on top there,
  // which the layout may have made another: the list must have lost
  // the row of whichever node the canvas lost.
  const idsBefore = (await carried()).map((p) => p[0]);
  await h.rightTap(V1);
  await until(async () =>
    (await count("#find-rows li.find-row")) === onCanvas.length - 1);
  const idsAfter = (await carried()).map((p) => p[0]);
  const gone = idsBefore.filter((id) => !idsAfter.includes(id));
  const afterRemoval = [await count("#find-rows li.find-row"),
                        gone.length === 1
                          ? await count(h.rowOf(gone[0])) : -1,
                        await h.foot()];
  await click("#canvas-clear");
  check("C7 C8 3.3 the canvas's list follows the canvas: a node " +
        "removed leaves it, and Clear empties it",
        afterRemoval[0] === onCanvas.length - 1 && afterRemoval[1] === 0 &&
        afterRemoval[2] === `${onCanvas.length - 1} of ` +
          `${onCanvas.length - 1} on the canvas` &&
        (await count("#find-rows li.find-row")) === 0 &&
        (await h.foot()) === "0 of 0 on the canvas", afterRemoval);

  await click("#find-in-graph");
  check("3.3 In the graph's search is still there after the other " +
        "list",
        inGraph[0] === "1 node has this id" && inGraph[1] === 1 &&
        (await h.foot()) === inGraph[0] &&
        (await count("#find-rows li.find-row")) === 1 &&
        await seen("#find-form") && !(await seen("#canvas-form")),
        { inGraph, now: await h.foot() });

  // --- Named by (design 4) ------------------------------------------------
  const boxes = () => value(
    `Array.from(document.querySelectorAll(` +
    `"#find-named-pop input[type=checkbox]")).map(function(b){` +
    `return [b.dataset.slot,b.checked];})`);
  const openBoxes = async () => {
    if (!(await seen("#find-named-pop"))) await click("#find-named");
  };
  const tick = async (slot) => {
    await openBoxes();
    return click(`#find-named-pop input[data-slot="${slot}"]`);
  };
  const nameOfRow = async (id) => {
    const row = (await rowsShown()).find((r) => r.id === id);
    return row ? row.name : null;
  };
  const rowNamed = (id, name) =>
    until(async () => (await nameOfRow(id)) === name);
  const keptNames = () => value(
    `(JSON.parse(localStorage.getItem("vivace-gui")||"{}").names||{})`);
  const popFits = async () => {
    const pop = await h.box("#find-named-pop");
    const page = await h.box("#app");
    return pop && pop.width > 0 && pop.left >= page.left &&
      pop.right <= page.right &&
      (await value(`document.documentElement.scrollWidth - ` +
                   `window.innerWidth`)) <= 0;
  };

  await h.read(V1);
  const origin0 = await value("performance.timeOrigin");
  await h.search({ type: "volume", slot: "title", op: "starts",
                   value: "Volume 00" });
  const said = await text("#find-named");
  await openBoxes();
  const defaults = await boxes();
  const fitsWide = await popFits();
  // Each box beside its slot's name, on one line.
  const lines = await value(
    `Array.from(document.querySelectorAll("#find-named-pop label"))` +
    `.map(function(l){var b=l.querySelector("input")` +
    `.getBoundingClientRect();` +
    `return [Math.round(l.getBoundingClientRect().height),` +
    `Math.round(b.width)];})`);
  check("4 Named by shows the type's default: its slots as tick " +
        "boxes, each beside its name, the naming ones ticked",
        said === "title ▾" && JSON.stringify(defaults) ===
          JSON.stringify([["title", true], ["year", false],
                          ["state", false], ["tags", false]]) &&
        lines.length === 4 &&
        lines.every(([tall, wide]) => tall <= 24 && wide <= 20) &&
        fitsWide, { said, defaults, lines, fitsWide });

  await tick("year");
  await rowNamed(V1, "Volume 001 · 1901");
  await until(
    `document.getElementById("node-title").textContent === ` +
    `"Volume 001 · 1901"`);
  const renamed = {
    row: await nameOfRow(V1),
    title: await text("#node-title"),
    canvas: Object.fromEntries(await carried())[V1],
    label: await h.cy(
      `cy.getElementById(${JSON.stringify(V1)}).style("label")`),
    button: await text("#find-named"),
    boxes: JSON.stringify(await boxes()),
  };
  await click("#node-fold");
  renamed.tab = await text("#node-tab");
  await click("#node-tab");
  await click("#find-on-canvas");
  renamed.listed = await nameOfRow(V1);
  await click("#find-in-graph");
  check("4 a change renames the list, the canvas's list and label, " +
        "the open node and its tab at once",
        renamed.row === "Volume 001 · 1901" &&
        renamed.title === "Volume 001 · 1901" &&
        renamed.canvas === "Volume 001 · 1901" &&
        renamed.label === "Volume 001 · 1901" &&
        renamed.listed === "Volume 001 · 1901" &&
        renamed.tab === "‹ Volume 001 · 1901" &&
        renamed.button === "title, year ▾" &&
        renamed.boxes === JSON.stringify(
          [["title", true], ["year", true], ["state", false],
           ["tags", false]]) &&
        (await value("performance.timeOrigin")) === origin0, renamed);

  await tick("title");
  await rowNamed(V1, "1901");
  mark = h.requests.length;
  await tick("title");
  await rowNamed(V1, "1901 · Volume 001");
  check("4 the name follows the order ticked, and a search carries " +
        "the choice",
        (await nameOfRow(V1)) === "1901 · Volume 001" &&
        (await text("#find-named")) === "year, title ▾" &&
        h.asked(/\/nodes\?.*&names=volume%3Ayear%2Ctitle$/, mark)
          .length === 1 &&
        JSON.stringify(await keptNames()) ===
          JSON.stringify({ [G]: { volume: ["year", "title"] } }),
        { row: await nameOfRow(V1), kept: await keptNames(),
          asked: h.asked(/\/nodes\?/, mark).map((r) => r.url.slice(-60)) });

  // The choice rides on an expansion and on the workbench's
  // hand-over too.
  const yearFirst = (list) =>
    list.every((name) => /^(\d{4} · )?Volume \d{3}$/.test(name)) &&
    list.some((name) => /^\d{4} · /.test(name));
  // The boxes lie over the first rows: put away before a row.
  await click("#named-done");
  await click("#canvas-clear");
  await h.read(shelves.Central);
  mark = h.requests.length;
  await h.doubleTap(shelves.Central);
  await until(async () => (await h.edgesDrawn()) === 100, 15000);
  const expanded = (await carried())
    .filter((p) => p[0] !== shelves.Central).map((p) => p[1]);
  const expansionAsked = h.asked(
    /\/neighborhood\/[0-9a-f]+\?limit=100&names=volume%3Ayear%2Ctitle$/,
    mark).length;
  await click("#canvas-clear");
  await click("#tab-query");
  await until(`!document.getElementById("wb-add-vertex").disabled`);
  await click("#wb-add-vertex");
  await h.choose("#wb-match .wb-row select", "volume");
  await h.type("#wb-limit", "100");
  await click("#wb-run");
  await until(
    `document.getElementById("wb-send").textContent === ` +
    `"Send 100 nodes to canvas" && ` +
    `!document.getElementById("wb-send").hidden`, 15000);
  mark = h.requests.length;
  await click("#wb-send");
  await until(async () => (await h.nodesDrawn()) === 50);
  const handedOver = (await carried()).map((p) => p[1]);
  check("4 5.4 5.7 an expansion and the workbench's hand-over carry " +
        "the choice",
        expansionAsked === 1 && expanded.length === 100 &&
        yearFirst(expanded) &&
        h.asked(/\/briefs\?ids=.*&names=volume%3Ayear%2Ctitle$/, mark)
          .length === 1 && yearFirst(handedOver),
        { expansionAsked, expanded: expanded.slice(0, 2),
          handedOver: handedOver.slice(0, 2) });

  await h.search({ value: "At" });
  const atlasRows = (await rowsShown()).map((r) => r.name).sort();
  check("4 a choice does not reach a subtype",
        atlasRows.length === 4 &&
        atlasRows.slice(0, 3).join() === "Atlas 01,Atlas 02,Atlas 03",
        atlasRows.map((n) => n.slice(0, 12)));

  // More than a hundred volumes on the canvas, by several searches.
  await click("#canvas-clear");
  for (const prefix of ["Volume 0", "Volume 04", "Volume 05",
                        "Volume 06", "Volume 07", "Volume 08",
                        "Volume 09", "Volume 1"]) {
    await h.search({ value: prefix });
    await click("#find-add");
  }
  await until(async () => (await h.nodesDrawn()) === 120);
  mark = h.requests.length;
  await tick("state");
  await until(async () => (await carried()).every(
    (p) => /^\d{4} · Volume \d{3} · :on-/.test(p[1]) ||
           /^Volume \d{3} · :on-/.test(p[1])), 10000);
  const asks = h.asked(/\/briefs\?/, mark).map(
    (r) => decodeURIComponent(r.url.split("ids=")[1].split("&")[0])
      .split(",").length);
  check("4 5.7 the canvas is renamed a hundred ids a request",
        (await h.nodesDrawn()) === 120 &&
        JSON.stringify(asks) === "[100,20]" &&
        (await carried()).every((p) => / · :on-(loan|shelf)$/.test(p[1])),
        { drawn: await h.nodesDrawn(), asks,
          one: (await carried())[0] });

  await h.fresh(`${ctx.rootUrl}#graph=${G}`, true);
  await h.statsShown();
  await h.found();
  await h.search({ type: "volume", slot: "title", op: "starts",
                   value: "Volume 00" });
  const keptButton = await text("#find-named");
  const keptRow = await nameOfRow(V1);
  await click(h.rowOf(V1));
  const keptTitle = await until(
    `document.getElementById("node-title").textContent === ` +
    `"1901 · Volume 001 · :on-loan"`);
  check("4 3.7 the choice is kept in the browser, and names a node " +
        "asked for by its row",
        keptButton === "year, title, state ▾" &&
        keptRow === "1901 · Volume 001 · :on-loan" && !!keptTitle,
        { keptButton, keptRow, title: await text("#node-title") });
  await click("#node-dismiss");
  await click("#canvas-clear");

  // The names arrive while the canvas's list is the one shown.
  await click("#find-add");
  await until(async () => (await h.nodesDrawn()) === 9);
  await h.hold(/\/briefs\?/);
  await tick("tags");
  await until(() => h.heldCount() === 1);
  await click("#find-on-canvas");
  const lateBefore = await nameOfRow(V1);
  await h.release();
  const lateAfter = await rowNamed(
    V1, "1901 · Volume 001 · :on-loan · drive, bay-1");
  await click("#find-in-graph");
  check("4 the canvas's list is renamed when the names come while " +
        "it is shown",
        lateBefore === "1901 · Volume 001 · :on-loan" && !!lateAfter,
        { lateBefore, now: await nameOfRow(V1) });

  await openBoxes();
  mark = h.requests.length;
  await click("#named-default");
  await rowNamed(V1, "Volume 001");
  const defaulted = { button: await text("#find-named"),
                      boxes: JSON.stringify(await boxes()),
                      kept: await keptNames() };
  await click("#named-done");
  check("4 Use the default forgets the choice, and Done puts the " +
        "boxes away",
        defaulted.button === "title ▾" &&
        defaulted.boxes === JSON.stringify(defaults) &&
        JSON.stringify(defaulted.kept) === "{}" &&
        h.asked(/\/nodes\?/, mark).length === 1 &&
        h.asked(/\/nodes\?.*names=/, mark).length === 0 &&
        !(await seen("#find-named-pop")), defaulted);

  await h.search({ type: "atlas", slot: "", value: "" });
  await openBoxes();
  const inherited = (await boxes()).map((b) => b[0]);
  check("4 a subtype's boxes have its inherited slots too",
        ["title", "year", "state", "tags", "scale", "plate", "region"]
          .every((slot) => inherited.includes(slot)) &&
        inherited.length === 7 && (await text("#find-named")) === "title ▾",
        inherited);

  await h.search({ type: "stamp", slot: "", value: "" });
  const stampButton = await text("#find-named");
  await openBoxes();
  const stampBoxes = await boxes();
  const stampSays = await text("#find-named-pop");
  check("4 a type named by its first text says so, and ticks none",
        stampButton === "its first text ▾" &&
        JSON.stringify(stampBoxes) ===
          JSON.stringify([["ink", false], ["mark", false]]) &&
        stampSays.includes("None is ticked: a stamp is named by its " +
                           "first slot that holds text.") &&
        (await rowsShown()).map((r) => r.name).sort().join()
          === "Round,Square",
        { stampButton, stampBoxes, stampSays });

  // Review Focus 5: a kept slot the type no longer has.
  await keep({ names: { [G]: { volume: ["nope", "title"] } } });
  await h.fresh(`${ctx.rootUrl}#graph=${G}`, true);
  await h.statsShown();
  await h.found();
  await h.search({ type: "volume", slot: "title", op: "starts",
                   value: "Volume 00" });
  const staleButton = await text("#find-named");
  await openBoxes();
  check("4 a kept slot the type lacks is not ticked, and names " +
        "nothing",
        staleButton === "title ▾" &&
        JSON.stringify(await boxes()) === JSON.stringify(defaults) &&
        (await nameOfRow(V1)) === "Volume 001",
        { staleButton, row: await nameOfRow(V1) });

  await h.size(400, 760);
  await click("#seg-find");
  await openBoxes();
  const fitsNarrow = await popFits();
  check("4 narrow, the boxes keep to the page", fitsNarrow,
        await h.box("#find-named-pop"));
  await h.shot("named-narrow");
  await h.size(1280, 800);

  // --- found in the branch's review ---------------------------------------
  // Two changes of "Named by" close together, the first answered
  // last; and the keyboard's place after a tick.
  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
  await h.found();
  await h.search({ type: "volume", slot: "title", op: "starts",
                   value: "Volume 00" });
  await click("#find-add");
  await until(async () => (await h.nodesDrawn()) === 9);
  await h.hold(/\/briefs\?/);
  await tick("year");
  const focusOn = await value(
    `(document.activeElement.dataset || {}).slot || ` +
    `document.activeElement.tagName`);
  await until(() => h.heldCount() === 1);
  await tick("state");
  await until(() => h.heldCount() === 2);
  await h.release({ reverse: true });
  await h.idle(600);
  const settled = Object.fromEntries(await carried())[V1];
  check("4 two changes close together leave the canvas on the last " +
        "one, whichever is answered last",
        settled === "Volume 001 · 1901 · :on-loan", settled);
  check("4 the keyboard stays on the box that was ticked",
        focusOn === "year", focusOn);
  await click("#named-default");
  await rowNamed(V1, "Volume 001");
  await click("#named-done");

  // Another graph picked: nothing of the first stays in Find to be
  // pressed while the second's stats are on their way (R7), and its
  // list comes In the graph whatever list was shown.
  const annex = `li[data-graph="drive-annex"]`;
  const badge = () => value(
    `(document.querySelector('${annex} .badge')||{}).textContent`);
  await h.sidebar(true);
  await click(`${annex} button`);
  await until(async () => (await badge()) === "open");
  await h.search({ type: "volume", slot: "", value: "" });
  const mine = await count("#find-rows li.find-row");
  await h.hold(/drive-annex\/stats$/);
  await click(annex);
  await until(() => h.heldCount() >= 1);
  const between = [await count("#find-rows li.find-row"),
                   await count("#find-add"),
                   await count("#find-type option")];
  await h.release();
  await until(
    `document.getElementById("find-type").value === "folder"`);
  await h.found();
  const theirs = [(await rowsShown()).map((r) => r.name).sort().join(),
                  await h.foot()];
  await click("#find-on-canvas");
  await click(`li[data-graph="${G}"]`);
  await until(
    `document.getElementById("find-type").value === "atlas" || ` +
    `document.getElementById("find-type").value === "volume"`);
  await h.found();
  const back = {
    form: await seen("#find-form"),
    filter: await seen("#canvas-form"),
    tab: await value(
      `document.getElementById("find-in-graph").classList` +
      `.contains("on") && !document.getElementById("find-on-canvas")` +
      `.classList.contains("on")`),
    foot: await h.foot(),
  };
  check("R7 3.3 another graph picked empties Find at once, and its " +
        "own list comes In the graph",
        mine === 40 && between.join() === "0,0,0" &&
        theirs[0] === "East,West" && theirs[1] === "2 of 2" &&
        back.form && !back.filter && back.tab &&
        / of \d+$/.test(back.foot) && !/canvas/.test(back.foot),
        { mine, between, theirs, back });
  await click(`${annex} button`);
  await until(async () => (await badge()) === "closed");
  await h.sidebar(false);

  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
}
