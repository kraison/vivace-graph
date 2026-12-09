// Find, and how a node is named (functions S3, P1 to P4; design 3.3
// and 4; GH #581).
export async function findChecks(h, ctx) {
  const { check, until, value, click, text, cy } = h;
  const G = ctx.graph;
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

  await h.fresh(`${ctx.rootUrl}#graph=${G}`);
  await h.statsShown();
}
