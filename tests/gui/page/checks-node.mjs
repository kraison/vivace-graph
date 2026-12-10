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
  const byHand = await toastIs(V118);
  await h.idle(2000);
  const stays = await toast();
  await click("#toast");
  const dismissed = await toastGone();
  check("3.4 where nothing can copy, the text is shown to be copied " +
        "by hand until it is clicked",
        !!byHand && stays === V118 && !!dismissed &&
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
}
