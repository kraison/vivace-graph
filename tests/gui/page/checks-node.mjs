// The open node (design 3.4, GH #582): what the panel shows of a
// vertex and of an edge, and copying.  The checks the panel had
// before the rework's last unit, and the canvas's own, are in
// checks-explorer.mjs.
export async function nodeChecks(h, ctx) {
  const { check, until, value, click, text, seen, cy } = h;
  const G = ctx.graph;
  const app = (name) => h.hasClass(name);
  const titleIs = (title) => until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(title)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  const closed = () => until(
    `document.getElementById("app").classList.contains("no-node")`);
  // Each slot's value: its text, and [tag, class, text] of each
  // element in its cell.
  const cells = () => value(
    `(function(){var o={};document.querySelectorAll(` +
    `"#node-body .slots-table tr").forEach(function(tr){` +
    `var k=tr.querySelector(".slot-name"),` +
    `v=tr.querySelector(".slot-value");` +
    `if(k){o[k.textContent]={text:v.textContent,` +
    `parts:Array.from(v.children).map(function(c){` +
    `return [c.tagName.toLowerCase(),c.className,c.textContent];})};}` +
    `});return o;}())`);
  // The table as drawn: how many lines each slot's name takes, and
  // whether anything is wider than the panel's body.
  const table = () => value(
    `(function(){var b=document.getElementById("node-body");` +
    `return {names:Array.from(b.querySelectorAll(".slot-name"))` +
    `.map(function(td){var r=document.createRange();` +
    `r.selectNodeContents(td);` +
    `return [td.textContent,r.getClientRects().length];}),` +
    `wide:b.scrollWidth,box:b.clientWidth,` +
    `panel:Math.round(document.getElementById("node-panel")` +
    `.getBoundingClientRect().width)};}())`);
  const toast = () => value(
    `(function(){var t=document.getElementById("toast");` +
    `return t&&!t.hidden?t.textContent:"";}())`);
  const toastIs = (said) => until(
    `(function(){var t=document.getElementById("toast");` +
    `return t&&!t.hidden&&t.textContent===${JSON.stringify(said)};}())`,
    4000);
  const toastGone = () => until(
    `(function(){var t=document.getElementById("toast");` +
    `return !t||t.hidden;}())`, 5000);
  const selected = async () =>
    (await cy(`cy.$(":selected").map(function(e){return e.id();})`))
      .join();
  const ends = () => value(
    `Array.from(document.querySelectorAll("#node-body .end"))` +
    `.map(function(d){var l=d.querySelector(".link"),` +
    `c=d.querySelector(".chip"),s=d.querySelector("code");` +
    `return [d.firstChild.textContent.trim(),l&&l.textContent,` +
    `c&&c.textContent,s.textContent,s.title,d.textContent];})`);

  await h.size(1280, 800);
  await h.fresh(ctx.rootUrl);
  await h.pick(G);
  await h.statsShown();
  const shelves = await h.named("shelf");
  const volumes = await h.named("volume");
  const atlases = await h.named("atlas");
  const stamps = await h.named("stamp");
  const V118 = volumes["Volume 118"];
  const here = async () => (await value("location.href")).split("#")[0];

  // --- values ------------------------------------------------------------
  await h.read(V118);
  await titleIs("Volume 118");
  const volume = await cells();
  await h.read(stamps.Round);
  await titleIs("Round");
  const stamp = await cells();
  check("I3 3.4 a value is shown as what it is: a number plain, an " +
        "object as JSON in the code face",
        volume.year.text === "2018" && volume.year.parts.length === 0 &&
        volume.title.text === "Volume 118" &&
        JSON.stringify(volume.state.parts) ===
          JSON.stringify([["code", "", ":on-shelf"]]) &&
        JSON.stringify(volume.tags.parts.map((c) => c[2])) ===
          JSON.stringify(["drive", "bay-6"]) &&
        JSON.stringify(stamp.ink.parts) === JSON.stringify(
          [["code", "", "{\"colour\":\"red\",\"batch\":7}"]]) &&
        stamp.mark.text === "Round" && stamp.mark.parts.length === 0,
        { volume, stamp });

  // --- a long value at the panel's least width ---------------------------
  const longName = Object.keys(atlases).find((n) => n.length > 100);
  await h.read(atlases[longName]);
  await titleIs(longName);
  const grip = await h.spot("#node-grip");
  await h.drag(grip[0], grip[1], grip[0] + 400, grip[1]);
  const least = await table();
  // The title's height in lines of its own face, and what hovering
  // it says.
  const head = await value(
    `(function(){var t=document.getElementById("node-title");` +
    `var s=getComputedStyle(t);` +
    `return [t.getBoundingClientRect().height/` +
    `(parseFloat(s.lineHeight)||parseFloat(s.fontSize)*1.3),` +
    `t.title,t.textContent];}())`);
  check("3.4 a long name takes three lines of the panel's head at " +
        "the most, and is whole on hover",
        head[0] > 2 && head[0] <= 3.2 && head[1] === longName &&
        head[2] === longName, [head[0], head[1].length]);
  await h.shot("node-least");
  await h.size(400, 700);
  await until(() => app("narrow"));
  await click("#seg-node");
  const narrow = await table();
  await h.shot("node-narrow");
  await h.size(1280, 800);
  await until(async () => !(await app("narrow")));
  const whole = (t) => t.names.length === 7 &&
    t.names.every((n) => n[1] === 1) && t.wide <= t.box;
  check("3.4 a slot's name is not broken inside a word at the " +
        "panel's least width, nor in a narrow page, and nothing is " +
        "wider than the panel",
        least.panel === 280 && whole(least) && whole(narrow),
        { least, narrow });

  // --- copying -----------------------------------------------------------
  await h.send("Browser.grantPermissions", {
    permissions: ["clipboardReadWrite", "clipboardSanitizedWrite"],
    origin: new URL(ctx.rootUrl).origin });
  await h.read(V118);
  await titleIs("Volume 118");
  await click("#node-copy-id");
  const saidId = await toastIs("Id copied");
  const clipId = await value("navigator.clipboard.readText()");
  await click("#node-copy-address");
  const saidAddress = await toastIs("Address copied");
  const clipAddress = await value("navigator.clipboard.readText()");
  const gone = await toastGone();
  check("3.4 3.6 Copy id and Copy address copy, and say so for a " +
        "moment",
        !!saidId && clipId === V118 && !!saidAddress &&
        clipAddress === `${await here()}#graph=${G}&node=${V118}` &&
        clipAddress === (await value("location.href")) && !!gone,
        { saidId, clipId, saidAddress, clipAddress, gone });

  // A page with no clipboard to write, as one served over plain
  // http: the older way copies.
  let undo = await h.beforeLoad(
    `window.driveClipboard = navigator.clipboard;` +
    `Object.defineProperty(navigator, "clipboard",` +
    `{ get: function () { return undefined; }, configurable: true });`);
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${V118}`);
  await titleIs("Volume 118");
  await value(`window.driveClipboard.writeText("nothing yet")`);
  await click("#node-copy-id");
  const olderSaid = await toastIs("Id copied");
  const olderClip = await value("window.driveClipboard.readText()");
  check("3.4 with no clipboard to write, the older way copies",
        !!olderSaid && olderClip === V118 &&
        (await value("navigator.clipboard === undefined")),
        { olderSaid, olderClip, toast: await toast() });
  await undo();

  // Neither way works: the text itself, until it is clicked.
  const errorsBefore = h.errors.length;
  undo = await h.beforeLoad(
    `Object.defineProperty(navigator, "clipboard",` +
    `{ get: function () { return undefined; }, configurable: true });` +
    `document.execCommand = function () { return false; };`);
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${V118}`);
  await titleIs("Volume 118");
  await click("#node-copy-id");
  const field = () => value(
    `(function(){var t=document.getElementById("toast"),` +
    `f=t.querySelector("input");return f&&!t.hidden?[f.value,` +
    `document.activeElement===f,f.selectionStart,f.selectionEnd,` +
    `f.readOnly]:null;}())`);
  const byHand = await until(async () => await field(), 4000);
  await h.idle(2000);
  // A click on the text, as to select it, must leave it there.
  await click("#toast input");
  const stays = await field();
  await click("#toast button");
  const dismissed = await toastGone();
  check("3.4 where nothing can copy, the text is in a field, " +
        "selected, for the person to copy, until it is dismissed",
        JSON.stringify(byHand) ===
          JSON.stringify([V118, true, 0, 32, true]) &&
        !!stays && stays[0] === V118 && !!dismissed &&
        h.errors.length === errorsBefore,
        { byHand, stays, dismissed, errors: h.errors.slice(errorsBefore) });
  await undo();

  // --- an edge -----------------------------------------------------------
  const hood = await h.api(
    `api/graphs/${G}/neighborhood/${shelves.North}?limit=10`);
  const edge = hood.edges.find(
    (e) => e.to === volumes["Volume 003"]);
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${edge.id}`);
  await titleIs("holds");
  const edgeEnds = await ends();
  const copyButtons = await value(
    `Array.from(document.querySelectorAll("#node-body .id-line ` +
    `button")).map(function(b){return b.textContent;})`);
  await click("#node-copy-address");
  const edgeSaid = await toastIs("Address copied");
  check("I2 3.4 3.6 an edge has its ends by name, and its id and " +
        "address to copy",
        (await text("#node-kind")) === "edge" &&
        JSON.stringify(edgeEnds.map((e) => e.slice(0, 5))) ===
          JSON.stringify([
            ["from", "North", "shelf",
             `${edge.from.slice(0, 8)}…`, edge.from],
            ["to", "Volume 003", "volume",
             `${edge.to.slice(0, 8)}…`, edge.to]]) &&
        JSON.stringify(copyButtons) ===
          JSON.stringify(["Copy id", "Copy address"]) && !!edgeSaid,
        { edgeEnds, copyButtons });

  await click("#node-body .end:first-child .link");
  await titleIs("North");
  check("I2 3.4 an edge's end is a way to that node",
        (await text("#node-kind")) === "shelf" &&
        (await selected()) === edge.from &&
        (await value("location.hash")) ===
          `#graph=${G}&node=${edge.from}` &&
        (await h.nodesDrawn()) === 2 && (await h.edgesDrawn()) === 1,
        { kind: await text("#node-kind"), selected: await selected() });

  // An end that is no longer a node: the answer says so with null.
  const answer = await h.api(`api/graphs/${G}/node/${edge.id}`);
  await h.stub(new RegExp(`/node/${edge.id}`),
               JSON.stringify({ ...answer, toNode: null }));
  await h.tap(edge.id);
  await titleIs("holds");
  const goneEnd = await ends();
  await h.release();
  check("3.4 an end that is no longer a node is shown by its id and " +
        "is no way anywhere",
        goneEnd.length === 2 && goneEnd[0][1] === "North" &&
        goneEnd[1][1] === null && goneEnd[1][2] === null &&
        goneEnd[1][3] === `${edge.to.slice(0, 8)}…` &&
        goneEnd[1][4] === edge.to &&
        goneEnd[1][5].replace(/\s+/g, " ") ===
          `to ${edge.to.slice(0, 8)}… (no longer a node)`, goneEnd);

  // --- two clicks close together, on two things --------------------------
  // cytoscape calls two clicks within a quarter of a second a
  // double click on the second one's target.  The driver's clicks
  // are sometimes that close and sometimes not, so for this check
  // the quarter second is made five.
  const onEdge = await h.place(edge.id);
  const onNorth = await h.place(shelves.North);
  await cy("cy.multiClickDebounceTime(5000) && 1");
  await h.clickAt(onEdge.x, onEdge.y);
  await h.clickAt(onNorth.x, onNorth.y);
  await titleIs("North");
  await h.idle(700);
  await cy("cy.multiClickDebounceTime(250) && 1");
  check("C5 a click on an edge and at once on a node is no double " +
        "click on the node",
        (await h.nodesDrawn()) === 2 && (await h.edgesDrawn()) === 1,
        { nodes: await h.nodesDrawn(), edges: await h.edgesDrawn() });

  // --- removing ----------------------------------------------------------
  await h.tap(edge.id);
  await titleIs("holds");
  await click("#node-remove");
  const edgeClosed = await closed();
  check("I5 3.4 an edge's Remove takes the edge alone and closes " +
        "its panel",
        !!edgeClosed && (await h.nodesDrawn()) === 2 &&
        (await h.edgesDrawn()) === 0,
        { nodes: await h.nodesDrawn(), edges: await h.edgesDrawn() });

  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${edge.id}`);
  await titleIs("holds");
  await click("#canvas-fit");
  await h.rightTap(edge.to);
  const withNode = await closed();
  check("I7 3.4 a node removed takes its edge's panel with it",
        !!withNode && (await h.nodesDrawn()) === 1 &&
        (await h.edgesDrawn()) === 0,
        { nodes: await h.nodesDrawn(), edges: await h.edgesDrawn() });

  // === the edges, by kind (design 3.4, 5.3) ==============================
  const V117 = volumes["Volume 117"];
  const V119 = volumes["Volume 119"];
  const V2 = volumes["Volume 002"];
  const V3 = volumes["Volume 003"];
  const Central = shelves.Central;
  const North = shelves.North;
  const groups = () => value(
    `Array.from(document.querySelectorAll("#node-body .edge-group"))` +
    `.map(function(g){var m=g.querySelector(".group-more button"),` +
    `e=g.querySelector(".group-error");return {` +
    `dir:g.dataset.direction,type:g.dataset.type,` +
    `head:[".group-arrow",".group-type",".group-count"].map(` +
    `function(s){return g.querySelector(s).textContent;}).join(" "),` +
    `add:g.querySelector(".group-add").textContent,` +
    `rows:Array.from(g.querySelectorAll("li.find-row")).map(` +
    `function(li){return li.querySelector(".row-text").textContent;}),` +
    `more:m?m.textContent:"",error:e?e.textContent:""};})`);
  // The panel is on TITLE and every group has its first answer.
  const groupsOf = async (title) => {
    await titleIs(title);
    await until(
      `document.querySelector("#node-body .edges-list") !== null && ` +
      `document.querySelectorAll('#node-body .edge-group` +
      `[aria-busy="true"]').length === 0`);
    return groups();
  };
  const groupSel = (dir, type) =>
    `#node-body .edge-group[data-direction="${dir}"]` +
    `[data-type="${type}"]`;
  const rowsIn = (dir, type) => h.count(`${groupSel(dir, type)} li`);
  const marked = () => cy(
    `cy.nodes(".fresh").map(function(n){return n.id();}).sort()`);
  const arrow = { out: "→", in: "←" };
  const said = (n) => Object.entries(n.more || {})
    .filter(([, v]) => v !== null && v !== "")
    .map(([slot, v]) => `${slot} ${Array.isArray(v) ? v.join(", ") : v}`)
    .join(" · ");

  await h.fresh(ctx.rootUrl);
  await h.pick(G);
  await h.statsShown();
  await h.read(V118);
  const g118 = await groupsOf("Volume 118");
  const b118 = await h.api(`api/graphs/${G}/node/${V118}`);
  await h.read(V117);
  const g117 = await groupsOf("Volume 117");
  await h.read(stamps.Round);
  const gRound = await groupsOf("Round");
  const heads = g118.map((g) => g.head);
  check("3.4 5.2 a node's edges are grouped by kind and direction, " +
        "with counts, each neighbour by name",
        JSON.stringify(heads) === JSON.stringify(b118.edges.map(
          (e) => `${arrow[e.direction]} ${e.type} ${e.count}`)) &&
        heads[0] === "→ cites 1" &&
        JSON.stringify(heads.slice().sort()) ===
          JSON.stringify(["← cites 1", "← holds 1", "→ cites 1"]) &&
        g118.find((g) => g.head === "→ cites 1").rows.join() ===
          "Volume 120" &&
        g118.find((g) => g.head === "← cites 1").rows.join() ===
          "Volume 119" &&
        g118.find((g) => g.head === "← holds 1").rows.join() ===
          "Central" &&
        g118.every((g) => g.add === "Add to canvas" && g.more === "") &&
        g117.length === 1 && g117[0].head === "← holds 1" &&
        gRound.length === 0 &&
        (await text("#node-body .edges-list")) === "no edges",
        { g118, g117, gRound });

  // --- a node with more edges than a page --------------------------------
  let mark = h.requests.length;
  await h.read(Central);
  let hub = (await groupsOf("Central"))[0];
  const asked = h.asked(/\/neighbors\//, mark).map((r) => r.url);
  const first = await h.api(
    `api/graphs/${G}/neighbors/${Central}?type=holds&direction=out`);
  const row = await value(
    `(function(){var li=document.querySelector("#node-body ` +
    `.edge-group li.find-row");return [li.dataset.id,` +
    `li.querySelector(".row-text").textContent,` +
    `li.querySelector(".chip").textContent,` +
    `li.querySelector(".row-more").textContent];}())`);
  const steps = [[hub.rows.length, hub.more]];
  for (let i = 0; i < 5; i += 1) {
    const had = steps[steps.length - 1][0];
    await click(`${groupSel("out", "holds")} .group-more button`);
    await until(async () => (await rowsIn("out", "holds")) > had);
    hub = (await groupsOf("Central"))[0];
    steps.push([hub.rows.length, hub.more]);
    if (i === 0) {
      steps.focus = await value(
        `document.activeElement && document.activeElement.textContent`);
    }
  }
  check("3.4 5.8 a group lists its first 20 neighbours and 20 more " +
        "at a time, never the node's whole kind",
        asked.length === 1 &&
        /\/neighbors\/[0-9a-f]{32}\?type=holds&direction=out&limit=20$/
          .test(asked[0]) &&
        hub.head === "→ holds 120" && hub.add === "Add first 100" &&
        JSON.stringify(steps) === JSON.stringify([
          [20, "Show 20 more of 100"], [40, "Show 20 more of 80"],
          [60, "Show 20 more of 60"], [80, "Show 20 more of 40"],
          [100, "Show 20 more of 20"], [120, ""]]) &&
        new Set(hub.rows).size === 120 &&
        steps.focus === "Show 20 more of 80",
        { asked, steps, focus: steps.focus, head: hub.head });
  check("3.4 a neighbour's row is its name, its type and two of its " +
        "slots, as a row of Find is",
        row[0] === first.nodes[0].id && row[1] === first.nodes[0].name &&
        /^Volume \d{3}$/.test(row[1]) && row[2] === "volume" &&
        row[3] === said(first.nodes[0]) && /^(year|state) /.test(row[3]),
        { row, more: first.nodes[0].more });

  // --- walking to a neighbour --------------------------------------------
  await click("#canvas-clear");
  await h.seed("shelf", North);
  await h.tap(North);
  await groupsOf("North");
  await click(`${groupSel("out", "holds")} li[data-id="${V2}"]`);
  await groupsOf("Volume 002");
  const walked = {
    nodes: (await cy(`cy.nodes().map(function(n){return n.id();})`))
      .sort().join(),
    edges: await cy(
      `cy.edges().map(function(e){return [e.source().id(),` +
      `e.target().id(),e.data("type")].join(">");})`),
    selected: await selected(),
    hash: await value("location.hash"),
    at: await h.place(V2),
    panel: await h.box("#node-panel"),
  };
  check("3.4 a click on a neighbour walks to it: on the canvas with " +
        "the edge between, selected, in the clear part, and opened",
        walked.nodes === [North, V2].sort().join() &&
        walked.edges.join() === `${North}>${V2}>holds` &&
        walked.selected === V2 &&
        walked.hash === `#graph=${G}&node=${V2}` &&
        typeof walked.at === "object" && walked.at !== null &&
        walked.at.x < walked.panel.left, walked);

  await h.tap(North);
  await groupsOf("North");
  await value(
    `document.querySelector(${JSON.stringify(
      `${groupSel("out", "holds")} li[data-id="${V3}"]`)}).focus()`);
  await h.key("Enter", 13);
  await groupsOf("Volume 003");
  check("3.4 Enter on a neighbour's row walks to it",
        (await h.nodesDrawn()) === 3 && (await h.edgesDrawn()) === 2 &&
        (await selected()) === V3,
        { nodes: await h.nodesDrawn(), selected: await selected() });

  // --- a kind by itself --------------------------------------------------
  await click("#canvas-clear");
  await h.seed("volume", V118);
  await h.tap(V118);
  await groupsOf("Volume 118");
  await click(`${groupSel("in", "cites")} .group-add`);
  await until(async () => (await h.nodesDrawn()) === 2);
  await h.idle(400);
  check("3.4 a kind is put on the canvas by itself, and what it " +
        "added is marked",
        (await h.nodesDrawn()) === 2 && (await h.edgesDrawn()) === 1 &&
        JSON.stringify(await marked()) === JSON.stringify([V119]) &&
        (await text("#canvas-notice")) === "" &&
        (await text("#node-title")) === "Volume 118",
        { nodes: await h.nodesDrawn(), marked: await marked(),
          notice: await text("#canvas-notice") });

  // A kind coming in, over the limit: the scratch graph has none,
  // so the node's answer is made to say 150.
  await click("#canvas-clear");
  await h.seed("volume", V118);
  await h.stub(new RegExp(`/node/${V118}`), JSON.stringify({
    ...b118, edges: b118.edges.map(
      (e) => (e.direction === "in" && e.type === "cites"
              ? { ...e, count: 150 } : e)) }));
  await h.tap(V118);
  const many = (await groupsOf("Volume 118")).find(
    (g) => g.dir === "in" && g.type === "cites");
  await h.release();
  await click(`${groupSel("in", "cites")} .group-add`);
  await until(async () => (await h.nodesDrawn()) === 2);
  const inSaid = await until(
    `document.getElementById("canvas-notice").textContent`);
  check("3.4 a kind coming in says so with its arrow, in its head " +
        "and in the status line",
        !!many && many.head === "← cites 150" &&
        many.add === "Add first 100" &&
        inSaid === "Volume 118 ← cites: 1 of 150 edges shown",
        { many, inSaid });

  await click("#canvas-clear");
  await h.seed("shelf", Central);
  await h.tap(Central);
  await groupsOf("Central");
  mark = h.requests.length;
  await click(`${groupSel("out", "holds")} .group-add`);
  await until(async () => (await h.edgesDrawn()) === 100, 15000);
  const limits = h.asked(/\/neighbors\//, mark)
    .map((r) => Number(/limit=(\d+)/.exec(r.url)[1]));
  // How many nodes are under a panel, or off the canvas.
  const outOfView = await cy(
    `(function(){var host=document.getElementById("cy"),` +
    `b=host.getBoundingClientRect();` +
    `return cy.nodes().filter(function(n){var p=n.renderedPosition();` +
    `var top=document.elementFromPoint(b.left+p.x,b.top+p.y);` +
    `return !top||!host.contains(top);}).length;}())`);
  check("3.4 3.5 5.8 a kind over 100 says Add first 100, adds 100 " +
        "in as many requests as that takes, says of how many, and " +
        "all of it is in the clear part",
        (await h.nodesDrawn()) === 101 &&
        (await text("#canvas-notice")) ===
          "Central → holds: 100 of 120 edges shown" &&
        JSON.stringify(limits) === JSON.stringify([100, 60, 20]) &&
        outOfView === 0,
        { nodes: await h.nodesDrawn(), limits, outOfView,
          notice: await text("#canvas-notice") });
  await h.shot("node-hub");

  // --- answers that come too late ----------------------------------------
  await click("#canvas-clear");
  await h.hold(new RegExp(`/neighbors/${Central}`));
  await h.read(Central);
  await until(() => h.heldCount() === 1);
  await h.read(V117);
  const before = await groupsOf("Volume 117");
  await h.release();
  await h.idle(600);
  const late = await groups();
  check("3.4 a page that arrives for a node no longer open is dropped",
        before.length === 1 && late.length === 1 &&
        late[0].head === "← holds 1" && late[0].rows.join() === "Central",
        { before, late });

  await click("#canvas-clear");
  await h.seed("shelf", Central);
  await h.tap(Central);
  await groupsOf("Central");
  await h.hold(/\/neighbors\/.*limit=60/);
  await click(`${groupSel("out", "holds")} .group-add`);
  await until(() => h.heldCount() === 1);
  await click("#canvas-clear");
  await h.release();
  await h.idle(700);
  check("C13 3.4 a kind on its way when the canvas is cleared is " +
        "dropped",
        (await h.nodesDrawn()) === 0 && (await h.edgesDrawn()) === 0 &&
        (await text("#canvas-notice")) === "",
        { nodes: await h.nodesDrawn(), edges: await h.edgesDrawn() });

  // --- a group that fails ------------------------------------------------
  await h.stub(
    new RegExp(`/neighbors/${V118}\\?type=cites&direction=in`),
    JSON.stringify({ error: "unknown-type",
                     message: "Unknown edge type cites" }), 404);
  await h.read(V118);
  const failed = await groupsOf("Volume 118");
  await h.release();
  const bad = failed.find((g) => g.head === "← cites 1");
  check("3.4 a group's failure is the server's message in its " +
        "place, and the other groups are whole",
        !!bad && bad.error === "Unknown edge type cites" &&
        bad.rows.length === 0 &&
        failed.filter((g) => g !== bad).every(
          (g) => g.rows.length === 1 && g.error === ""), failed);

  // --- Named by reaches the neighbours -----------------------------------
  await h.read(North);
  await groupsOf("North");
  await h.search({ type: "volume" });
  await click("#find-named");
  await click(`#find-named-pop input[data-slot="year"]`);
  await until(async () => {
    const now = await groups();
    return now.length === 1 && now[0].rows.length === 3 &&
      now[0].rows.every((r) => / · 19\d\d$/.test(r));
  });
  const renamed = (await groups())[0].rows.slice().sort();
  await click("#named-default");
  await click("#named-done");
  check("4 3.4 a change of Named by renames the neighbours' rows",
        JSON.stringify(renamed) === JSON.stringify([
          "Volume 001 · 1901", "Volume 002 · 1902",
          "Volume 003 · 1903"]), renamed);

  // === walking back and forward (design 3.4) =============================
  const V1 = volumes["Volume 001"];
  const arrowsOff = () => value(
    `[document.getElementById("node-back").disabled,` +
    `document.getElementById("node-forward").disabled]`);
  const where = async () => ({
    title: await text("#node-title"),
    hash: await value("location.hash"),
    selected: await selected(),
    off: await arrowsOff(),
  });
  const at = (id) => `#graph=${G}&node=${id}`;

  await h.fresh(ctx.rootUrl);
  await h.pick(G);
  await h.statsShown();
  await h.seed("shelf", North);
  await h.tap(North);
  await groupsOf("North");
  const alone = await arrowsOff();
  await click(`${groupSel("out", "holds")} li[data-id="${V2}"]`);
  await groupsOf("Volume 002");
  const between = await cy("cy.edges()[0].id()");
  await h.tap(between);
  await titleIs("holds");
  const s0 = await where();
  await click("#node-back");
  await groupsOf("Volume 002");
  const s1 = await where();
  await click("#node-back");
  await groupsOf("North");
  const s2 = await where();
  await click("#node-forward");
  await groupsOf("Volume 002");
  await click("#node-forward");
  await titleIs("holds");
  const s3 = await where();
  const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);
  check("3.4 two arrows walk back and forward through what was " +
        "opened, a node or an edge",
        same(alone, [true, true]) &&
        same(s0, { title: "holds", hash: at(between),
                   selected: between, off: [false, true] }) &&
        same(s1, { title: "Volume 002", hash: at(V2), selected: V2,
                   off: [false, false] }) &&
        same(s2, { title: "North", hash: at(North), selected: North,
                   off: [true, false] }) &&
        same(s3, s0) &&
        (await value(`[document.getElementById("node-back").title,` +
                     `document.getElementById("node-forward").title]`))
          .join("|") === "Back to the node before|Forward again",
        { alone, s0, s1, s2, s3 });

  // From the middle, a node opened forgets what was ahead.
  await click("#node-back");
  await groupsOf("Volume 002");
  await click("#node-back");
  await groupsOf("North");
  await click(`${groupSel("out", "holds")} li[data-id="${V3}"]`);
  await groupsOf("Volume 003");
  const forgot = await where();
  await click("#node-back");
  await groupsOf("North");
  const toNorth = await where();
  check("3.4 opening a node from the middle of the history forgets " +
        "what was ahead",
        same(forgot.off, [false, true]) && forgot.title === "Volume 003" &&
        same(toNorth.off, [true, false]) && toNorth.title === "North",
        { forgot, toNorth });

  // North is open, with Volume 003 ahead: a click on North adds
  // nothing, so what is ahead is kept.
  await click("#canvas-fit");
  await h.tap(North);
  await groupsOf("North");
  await h.idle(300);
  check("3.4 opening what is open adds nothing to the history",
        same(await arrowsOff(), [true, false]), await arrowsOff());

  // --- back to a node the canvas no longer has ---------------------------
  await click("#node-forward");
  await groupsOf("Volume 003");
  await click("#canvas-fit");
  await h.rightTap(North);
  await until(async () => (await h.nodesDrawn()) === 2);
  const stayed = await text("#node-title");
  await click("#node-back");
  await groupsOf("North");
  const undrawn = {
    stayed,
    title: await text("#node-title"),
    selected: await selected(),
    drawn: await cy(`cy.getElementById(${JSON.stringify(North)}).length`),
    buttons: await value(
      `Array.from(document.querySelectorAll("#node-body ` +
      `.node-actions button")).map(function(b){return b.textContent;})`),
  };
  await click("#node-show");
  await until(async () => (await h.nodesDrawn()) === 3);
  await until(`document.getElementById("node-remove") !== null`);
  const shownNow = {
    selected: await selected(),
    buttons: await value(
      `Array.from(document.querySelectorAll("#node-body ` +
      `.node-actions button")).map(function(b){return b.textContent;})`),
    title: await text("#node-title"),
    off: await arrowsOff(),
    focus: await value("document.activeElement.id"),
  };
  check("3.4 back to a node no longer drawn opens it without " +
        "drawing it, and Show on canvas draws it and leaves the " +
        "keyboard on the button in its place",
        same(undrawn, { stayed: "Volume 003", title: "North",
                        selected: "", drawn: 0,
                        buttons: ["Expand", "Show on canvas"] }) &&
        same(shownNow, { selected: North,
                         buttons: ["Expand", "Remove"], title: "North",
                         off: [true, false], focus: "node-remove" }),
        { undrawn, shownNow });

  // Expand by the keyboard: the canvas changes, the buttons do not.
  const drawnBefore = await h.nodesDrawn();
  await value(`document.getElementById("node-expand").focus()`);
  await h.key("Enter", 13);
  await until(async () => (await h.nodesDrawn()) > drawnBefore);
  await h.idle(300);
  check("3.4 the keyboard stays on Expand after it is pressed",
        (await value("document.activeElement.id")) === "node-expand" &&
        (await h.nodesDrawn()) === 4,
        { focus: await value("document.activeElement.id"),
          nodes: await h.nodesDrawn() });

  // --- two arrows pressed close together ---------------------------------
  // North, Volume 001, North again: back twice with both answers
  // held, and the first asked answered last.
  await click(`${groupSel("out", "holds")} li[data-id="${V1}"]`);
  await groupsOf("Volume 001");
  await click(`${groupSel("in", "holds")} li[data-id="${North}"]`);
  await groupsOf("North");
  await h.hold(/\/node\//);
  await click("#node-back");
  await click("#node-back");
  await until(() => h.heldCount() === 2);
  await h.release({ reverse: true });
  await h.idle(600);
  const quick = await where();
  check("3.4 back pressed twice quickly ends on the node asked last",
        quick.title === "North" && quick.hash === at(North) &&
        same(quick.off, [true, false]) &&
        (await text("#node-kind")) === "shelf", quick);

  // --- a node of the history that is gone --------------------------------
  await h.stub(new RegExp(`/node/${V1}`),
               JSON.stringify({ error: "unknown-node",
                                message: `Unknown node ${V1}` }), 404);
  await click("#node-forward");
  const goneSaid = await until(
    `(document.querySelector("#node-body .node-error")||{})` +
    `.textContent`);
  const goneAt = await where();
  await click("#node-forward");
  await groupsOf("North");
  await h.release();
  check("3.4 a node of the history that is gone shows the server's " +
        "message, and the arrows still work",
        goneSaid === `Unknown node ${V1}` &&
        goneAt.title === `${V1.slice(0, 8)}…` &&
        same(goneAt.off, [false, false]) &&
        same(await arrowsOff(), [false, true]) &&
        (await text("#node-title")) === "North",
        { goneSaid, goneAt, then: await where() });

  // --- another graph -----------------------------------------------------
  const rosterRow = (g) => `li[data-graph="${g}"]`;
  const badge = (g) => text(`${rosterRow(g)} .badge`);
  await h.sidebar(true);
  await click(`${rosterRow("drive-annex")} button`);
  await until(async () => (await badge("drive-annex")) === "open");
  await h.pick("drive-annex");
  // Its types come after its stats.
  await until(
    `document.getElementById("find-type").value === "folder"`);
  await h.search({ type: "folder" });
  await click("#find-rows li.find-row");
  await until(
    `document.querySelector("#node-body .slots-table") !== null`);
  const elsewhere = await where();
  await h.sidebar(true);
  await click(`${rosterRow("drive-annex")} button`);
  await until(async () => (await badge("drive-annex")) === "closed");
  check("R7 3.4 another graph empties the history",
        /^(East|West)$/.test(elsewhere.title) &&
        same(elsewhere.off, [true, true]), elsewhere);
}
