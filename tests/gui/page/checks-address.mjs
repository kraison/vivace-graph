// The page's address, #graph=NAME&node=ID (function F5; design 3.6).
export async function addressChecks(h, ctx) {
  const { check, until, value, click, text, seen, cy } = h;
  const G = ctx.graph;
  const app = (name) => h.hasClass(name);
  const hash = () => value("location.hash");
  const titleIs = (title) => until(
    `document.getElementById("node-title").textContent === ` +
    `${JSON.stringify(title)} && ` +
    `document.querySelector("#node-body .slots-table") !== null`);
  const refusal = () => until(
    `(document.querySelector("#node-body .node-error")||{})` +
    `.textContent`);
  const selected = async () =>
    (await cy(`cy.$(":selected").map(function(e){return e.id();})`))
      .join();
  const drawn = async () =>
    (await cy(`cy.nodes().map(function(n){return n.id();})`)).sort()
      .join();
  // A person, or an embedding page, changing the fragment.
  const go = (fragment) => value(
    `(location.hash = ${JSON.stringify(fragment)})`);
  const keep = (object) => value(
    `localStorage.setItem("vivace-gui",` +
    `${JSON.stringify(JSON.stringify(object))})`);

  await h.size(1280, 800);
  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
  const volumes = await h.named("volume");
  const shelves = await h.named("shelf");
  const name = (n) => `Volume ${String(n).padStart(3, "0")}`;
  const [A, B, C] = [10, 20, 30].map((n) => volumes[name(n)]);
  const hood = await h.api(
    `api/graphs/${G}/neighborhood/${shelves.North}?limit=10`);
  const edge = hood.edges[0];

  // --- arriving ----------------------------------------------------------
  // The node's panel folded and Find the last asked: an address
  // unfolds the node all the same.
  await keep({ find: true, node: false, side: false });
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${A}`, true);
  await titleIs(name(10));
  check("3.6 F5 an address opens the page on its graph and node: " +
        "drawn, selected, and unfolded to be read",
        (await text("#graph-name")).trim() === G &&
        (await drawn()) === A && (await selected()) === A &&
        await seen("#node-panel") && !(await h.sidebarOpen()) &&
        (await hash()) === `#graph=${G}&node=${A}`,
        { drawn: await drawn(), hash: await hash() });
  await h.shot("arrived");

  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${edge.id}`);
  await until(`document.getElementById("node-kind").textContent ` +
              `=== "edge"`);
  check("3.6 an edge's id opens the edge, with its two ends on the " +
        "canvas",
        (await text("#node-title")) === "holds" &&
        (await drawn()) === [edge.from, edge.to].sort().join() &&
        (await h.edgesDrawn()) === 1 && (await selected()) === edge.id &&
        await seen("#node-panel"),
        { drawn: await drawn(), sel: await selected() });

  // --- the address follows, and the history does not grow ----------------
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${A}`);
  await titleIs(name(10));
  // A browser stops counting at fifty entries: start from one.
  await h.send("Page.resetNavigationHistory");
  const length0 = await value("history.length");
  const origin0 = await value("performance.timeOrigin");
  const steps = [];
  await h.seed("volume", volumes[name(40)]);
  await h.tap(volumes[name(40)]);
  await titleIs(name(40));
  steps.push(await hash());
  await click("#node-dismiss");
  await until(async () => (await hash()) === `#graph=${G}`);
  steps.push(await hash());
  await h.pick("drive-annex");
  steps.push(await hash());
  await h.pick(G);
  await h.statsShown();
  steps.push(await hash());
  check("3.6 the address follows the open node and the picked graph",
        JSON.stringify(steps) === JSON.stringify([
          `#graph=${G}&node=${volumes[name(40)]}`, `#graph=${G}`,
          "#graph=drive-annex", `#graph=${G}`]), steps);
  await h.sidebar(false);

  await go(`#graph=${G}&node=${B}`);
  await titleIs(name(20));
  const followed = (await selected()) === B &&
    (await drawn()).includes(B) && await seen("#node-panel");
  await go(`#graph=${G}&node=${C}`);
  await titleIs(name(30));
  check("3.6 a fragment changed while the page is open is followed, " +
        "in the same page",
        followed && (await selected()) === C &&
        (await value("performance.timeOrigin")) === origin0,
        { followed, sel: await selected() });
  // What an address opened is in the walk's history (design 3.4),
  // and the arrows add nothing to the browser's.
  await click("#node-back");
  await titleIs(name(20));
  const backTo = await hash();
  await click("#node-forward");
  await titleIs(name(30));
  check("3.6 3.4 a node opened by an address is in the walk's history",
        backTo === `#graph=${G}&node=${B}` &&
        (await hash()) === `#graph=${G}&node=${C}`,
        { backTo, then: await hash() });
  // The two changes the driver typed are the only new entries.
  const length1 = await value("history.length");
  check("3.6 the page adds nothing to the browser's history",
        length1 - length0 === 2, { length0, length1 });

  // --- a part that is absent changes nothing -----------------------------
  await go(`#graph=${G}`);
  await h.idle(300);
  check("3.6 an address without a node leaves the open node open, " +
        "and the page writes it back",
        (await text("#node-title")) === name(30) &&
        await seen("#node-panel") &&
        (await until(async () =>
          (await hash()) === `#graph=${G}&node=${C}`)), await hash());

  // --- two arrivals close together ---------------------------------------
  await h.hold(/\/node\//);
  await go(`#graph=${G}&node=${A}`);
  await until(() => h.heldCount() === 1);
  await go(`#graph=${G}&node=${B}`);
  await until(() => h.heldCount() === 2);
  // The second is answered first, then the first: the stale one.
  await h.release({ reverse: true });
  await titleIs(name(20));
  await h.idle(500);
  check("3.6 of two arrivals close together the later one wins, " +
        "and the earlier answer is dropped",
        (await text("#node-title")) === name(20) &&
        (await selected()) === B && (await hash()).endsWith(B) &&
        !(await drawn()).includes(A),
        { title: await text("#node-title"), sel: await selected() });

  // --- what the server refuses -------------------------------------------
  const noNode = "0123456789abcdef0123456789abcdef";
  const said = await h.api(`api/graphs/${G}/node/${noNode}`);
  await h.fresh(`${ctx.rootUrl}#graph=${G}&node=${noNode}`);
  const unknown = await refusal();
  check("3.6 I6 an id of no node shows the server's message in the " +
        "node's panel, unfolded",
        !!said.message && unknown === said.message &&
        await seen("#node-panel") &&
        (await text("#node-title")) === "01234567…" &&
        (await h.nodesDrawn()) === 0, { unknown, said });

  await h.fresh(`${ctx.rootUrl}#graph=drive-annex&node=${A}`);
  const closedNode = await refusal();
  const closedStats = await until(
    `document.getElementById("stats-body").textContent` +
    `.indexOf("drive-annex is not open") >= 0`);
  check("3.6 S8 a graph that is not open shows the server's message " +
        "in the stats, with the sidebar open, and in the panel",
        !!closedStats && await h.sidebarOpen() &&
        closedNode === "Graph drive-annex is not open" &&
        (await text("#graph-name")).trim() === "drive-annex",
        { closedNode, stats: await text("#stats-body") });

  await h.fresh(`${ctx.rootUrl}#graph=no-such-graph`);
  const strange = await until(
    `(document.querySelector("#stats-body .stats-error")||{})` +
    `.textContent`);
  const picked = (await text("#graph-name")).trim();
  await click("#roster-refresh");
  await until(`document.querySelector("#stats-body .placeholder") ` +
              `!== null`);
  check("3.6 a graph that is not listed shows the server's message; " +
        "the next refresh drops the pick and the address",
        /no-such-graph/.test(strange || "") &&
        picked === "no-such-graph" &&
        (await text("#graph-name")).trim() === "Graphs" &&
        (await hash()) === "",
        { strange, picked, hash: await hash() });

  // --- the address's graph wins over a lone open one ---------------------
  await h.stub(/\/api\/graphs$/, JSON.stringify({ graphs: [
    { name: G, location: "", open: true }] }));
  await h.navigate("about:blank");
  const mark = h.requests.length;
  await h.navigate(`${ctx.rootUrl}#graph=drive-annex`);
  const won = await until(
    `document.getElementById("graph-name").textContent.trim() ` +
    `=== "drive-annex" && document.getElementById("stats-body")` +
    `.textContent.indexOf("drive-annex is not open") >= 0`, 20000);
  await h.idle(300);
  check("R5 3.6 the address's graph wins over a lone open one, " +
        "which is not picked first",
        !!won && (await hash()) === "#graph=drive-annex" &&
        h.asked(/drive-library\/stats$/, mark).length === 0,
        { hash: await hash(), asked: h.asked(/\/stats$/, mark) });
  await h.release();

  // --- under a prefix ----------------------------------------------------
  await h.fresh(`${ctx.mountedUrl}#graph=${G}&node=${A}`);
  await titleIs(name(10));
  await go(`#graph=${G}&node=${B}`);
  await titleIs(name(20));
  await click("#node-dismiss");
  await until(async () => (await hash()) === `#graph=${G}`);
  check("3.6 F4 under a prefix the address works and stays under it",
        (await value("location.pathname")) === "/gui/" &&
        (await drawn()) === [A, B].sort().join(),
        await value("location.href"));

  // --- names that need encoding, and parts the page does not know --------
  const pure = await value(
    `import("./js/address.js").then(function(m){` +
    `var odd="a&b c#d=é";` +
    `return {back:m.parseAddress(m.formatAddress(` +
    `{graph:odd,node:"n 1"})),` +
    `made:m.formatAddress({graph:odd,node:null}),` +
    `first:m.parseAddress("#tab=x&graph=a&graph=b&node="),` +
    `alone:m.formatAddress(m.parseAddress("#node=abc")),` +
    `none:m.parseAddress("")};})`);
  check("3.6 a name survives the address; the first of a repeated " +
        "part wins; an unknown part is ignored; a node needs a graph",
        JSON.stringify(pure.back) ===
          JSON.stringify({ graph: "a&b c#d=é", node: "n 1" }) &&
        pure.made === "#graph=a%26b%20c%23d%3D%C3%A9" &&
        JSON.stringify(pure.first) ===
          JSON.stringify({ graph: "a", node: null }) &&
        pure.alone === "" &&
        JSON.stringify(pure.none) ===
          JSON.stringify({ graph: null, node: null }), pure);
}
