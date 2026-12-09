// Drive the explorer mockup in a headless browser over the DevTools
// protocol; run by 2026-12-09-explorer-drive.sh.
//   node 2026-12-09-explorer-drive.mjs DEBUG-PORT FILE-URL SHOT-DIR
import { writeFileSync } from 'node:fs';
const [port, url, shots] = process.argv.slice(2);
let failed = 0;
function check(name, ok, detail) {
  console.log((ok ? 'ok ' : 'FAILED ') + name +
              (ok || detail === undefined ? '' : ' -- ' + JSON.stringify(detail)));
  if (!ok) { failed = 1; }
}
const sleep = (ms) => new Promise((d) => setTimeout(d, ms));
async function target() {
  for (let i = 0; i < 100; i += 1) {
    try {
      const list = await (await fetch(`http://127.0.0.1:${port}/json/list`)).json();
      const page = list.find((t) => t.type === 'page');
      if (page) { return page.webSocketDebuggerUrl; }
    } catch (e) { /* not up yet */ }
    await sleep(100);
  }
  throw new Error('the browser did not start');
}
const socket = new WebSocket(await target());
await new Promise((d) => socket.addEventListener('open', d));
let next = 0;
const waiting = new Map();
const errors = [];
socket.addEventListener('message', (event) => {
  const m = JSON.parse(event.data);
  if (m.method === 'Runtime.exceptionThrown') {
    errors.push(m.params.exceptionDetails.exception?.description ||
                m.params.exceptionDetails.text);
  }
  if (m.method === 'Runtime.consoleAPICalled' && m.params.type === 'error') {
    errors.push(m.params.args.map((a) => a.value).join(' '));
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
  const a = await send('Runtime.evaluate',
                       { expression, awaitPromise: true, returnByValue: true });
  const r = a.result || {};
  if (r.exceptionDetails) {
    return 'threw: ' + (r.exceptionDetails.exception?.description || '');
  }
  return r.result ? r.result.value : undefined;
}
let wide = 1280;
async function size(w, hgt, dark) {
  wide = w;
  await send('Emulation.setDeviceMetricsOverride',
             { width: w, height: hgt, deviceScaleFactor: 1, mobile: w < 600 });
  await send('Emulation.setEmulatedMedia', { features: [
    { name: 'prefers-color-scheme', value: dark ? 'dark' : 'light' }] });
  await sleep(250);
}
async function shot(name) {
  await sleep(250);
  const a = await send('Page.captureScreenshot', { format: 'png' });
  writeFileSync(`${shots}/${name}.png`, Buffer.from(a.result.data, 'base64'));
}
const q = (sel) => `document.querySelector(${JSON.stringify(sel)})`;
// A click with the mouse, where the element is: one that something
// covers fails here, as it would under a person's hand.
const click = async (sel, edge) => {
  const r = await value(
    `(function(){var e=${q(sel)};if(!e){return 'no such element';}` +
    `e.scrollIntoView({block:'nearest'});` +
    `var b=e.getBoundingClientRect();` +
    `if(!(b.width>0&&b.height>0)){return 'not drawn';}` +
    `var x=${edge === 'right' ? 'b.right-8' : 'b.left+b.width/2'},` +
    `y=b.top+b.height/2;` +
    `var top=document.elementFromPoint(x,y);` +
    `if(!top||!(e===top||e.contains(top)||top.contains(e))){` +
    `return 'covered by '+(top?top.tagName+'#'+top.id+'.'+top.className:` +
    `'nothing');}return [x,y];}())`);
  if (!Array.isArray(r)) { check('click ' + sel, false, r); return; }
  const at = { x: r[0], y: r[1], button: 'left', clickCount: 1 };
  await send('Input.dispatchMouseEvent', { type: 'mousePressed', ...at });
  await send('Input.dispatchMouseEvent', { type: 'mouseReleased', ...at });
  await sleep(60);
};
const text = (sel) => value(
  `(function(){var e=${q(sel)};return e?e.textContent:null;}())`);
const count = (sel) => value(
  `document.querySelectorAll(${JSON.stringify(sel)}).length`);
const type = (sel, v) => value(
  `(function(){var e=${q(sel)};if(!e){return 'no';}` +
  `e.value=${JSON.stringify(v)};` +
  `e.dispatchEvent(new Event('input',{bubbles:true}));` +
  `e.dispatchEvent(new Event('change',{bubbles:true}));return 'ok';}())`);
// Drawn, with a box of its own.
const seen = (sel) => value(
  `(function(){var e=${q(sel)};if(!e){return false;}` +
  `var r=e.getBoundingClientRect();return r.width>0&&r.height>0;}())`);
const overflow = () => value(
  `document.documentElement.scrollWidth - ${wide}`);
const nodes = () => value('cy.nodes().length');
const hex = /^[0-9a-f]{8}/;

await send('Runtime.enable');
await send('Page.enable');
await size(1280, 800, true);
await send('Page.navigate', { url });
await sleep(900);

// --- It opens at work, and a node has a name. ------------------------
check('the canvas opens with a book and what it touches',
  await nodes() >= 4, await nodes());
check('the open node is titled by its name, not its id',
  !hex.test(await text('#n-title')), await text('#n-title'));
check('Find lists fifty books of 412,306',
  await count('#f-rows li') === 50 &&
  (await text('#f-foot span')) === '50 of 412,306', await text('#f-foot span'));
check('a row is a name, not an id',
  !hex.test(await text('#f-rows li .cap')), await text('#f-rows li .cap'));
check('a row has a second line of slots',
  /isbn .* · year \d{4}/.test(await text('#f-rows li .more')),
  await text('#f-rows li .more'));
check('a node on the canvas is labelled with its name',
  await value('cy.nodes()[0].data("label")') === await text('#n-title')
    .then((t) => t.replace(/ book$/, '')),
  await value('cy.nodes()[0].data("label")'));
check('the page is no wider than the window', (await overflow()) <= 0,
      await overflow());
const cyWide = await value('document.getElementById("cy").clientWidth');
const mainWide = await value(
  'document.querySelector(".main").clientWidth');
check('the open node takes no room from the canvas', cyWide === mainWide,
      { cyWide, mainWide });
await shot('wide-open');

// --- Find by a value: an index, then a read. --------------------------
await type('#f-slot', 'title');
await type('#f-text', 'harbour');
check('the hint says an index will serve',
  /has an index/.test(await text('#f-hint')), await text('#f-hint'));
await click('#f-go');
check('the index answers with a count',
  /^[\d,]+ found by the index on title/.test(await text('#f-foot span')),
  await text('#f-foot span'));
check('every hit starts with the value', await value(
  `Array.from(document.querySelectorAll('#f-rows li .cap'))` +
  `.every(function(e){return /^Harbour/.test(e.textContent);})`) === true);
await type('#f-slot', 'language');
await type('#f-text', 'welsh');
check('the hint says there is no index and what a read costs',
  /No index serves this.*20,000 at a time/.test(await text('#f-hint')),
  await text('#f-hint'));
await click('#f-go');
check('a read says how far it got and what it found',
  /^Read [\d,]+ of 412,306 · 50 found$/.test(await text('#f-foot span')),
  await text('#f-foot span'));
check('a hit shows the slot that matched, marked',
  (await text('#f-rows li .more')) === 'language Welsh' &&
  (await text('#f-rows li .more mark')) === 'Welsh',
  await text('#f-rows li .more'));
await click('#f-foot button');
check('reading on finds more',
  /· 100 found$/.test(await text('#f-foot span')), await text('#f-foot span'));
await shot('wide-read');

// --- Read: a row opens the node and puts it on the canvas. -----------
const before = await nodes();
const rowName = await text('#f-rows li .cap');
await click('#f-rows li');
check('a click on a row opens that node',
  (await text('#n-title')).startsWith(rowName), await text('#n-title'));
check('and puts it on the canvas', await nodes() === before + 1);
check('the address names the graph and the node',
  /#graph=library&node=[0-9a-f]{32}$/.test(await text('#addr')),
  await text('#addr'));
check('every slot is listed', await count('#n-body .slots tr') === 7,
      await count('#n-body .slots tr'));
check('a symbol keeps its stored spelling',
  /^:on-(loan|shelf)$|^:withdrawn$/.test(
    await text('#n-body .slots tr:nth-child(5) code')),
  await text('#n-body .slots tr:nth-child(5) code'));

// --- Walk: a neighbour by name, and back. -----------------------------
const from = await text('#n-title');
const neighbour = await text('#n-body .group .rows li .cap');
check('a neighbour is listed by its name', !hex.test(neighbour), neighbour);
await click('#n-body .group .rows li');
check('a click on a neighbour walks to it',
  (await text('#n-title')).startsWith(neighbour), await text('#n-title'));
await click('#n-back');
check('back returns to the node before', await text('#n-title') === from,
      await text('#n-title'));
await click('#n-fwd');
check('forward goes again',
  (await text('#n-title')).startsWith(neighbour), await text('#n-title'));

// --- A node with very many edges. -------------------------------------
await type('#f-text', '');
await type('#f-type', 'branch');
check('the branches are listed by name',
  await text('#f-rows li .cap') === 'Central', await text('#f-rows li .cap'));
await click('#f-rows li');
check('its edges are grouped by kind, with counts',
  await text('#n-body .group .ghead .n') === '29,451',
  await text('#n-body .group .ghead .n'));
check('a large group lists twenty and offers more',
  await value(`document.querySelector('#n-body .group')` +
    `.querySelectorAll('.rows li').length`) === 20 &&
  /^Show 20 more of 29,431$/.test(await text('#n-body .group .tail button')),
  await text('#n-body .group .tail button'));
const beforeBig = await nodes();
await click('#n-body .acts button');
check('expanding it adds a hundred at the most',
  (await nodes()) - beforeBig <= 100, (await nodes()) - beforeBig);
check('and says the true total',
  /100 of 33,814 edges shown/.test(await text('#notice')),
  await text('#notice'));
await shot('wide-branch');

// --- Folding. ---------------------------------------------------------
await click('#node-fold');
check('folded, the node leaves a tab with its name',
  !(await seen('#nodep')) && (await seen('#nodetab')) &&
  /Central/.test(await text('#nodetab')), await text('#nodetab'));
await value('cy.nodes()[0].emit("tap")');
check('a click on the canvas leaves it folded',
  !(await seen('#nodep')) && !/Central/.test(await text('#nodetab')),
  await text('#nodetab'));
await click('#find-fold');
check('Find folds to a tab too',
  !(await seen('#find')) && (await seen('#findtab')));
await shot('wide-folded');
await click('#nodetab');
await click('#findtab');
check('both unfold again', (await seen('#nodep')) && (await seen('#find')));

// --- Names are the person's to choose. --------------------------------
await type('#f-type', 'book');
await click('#f-named');
await click('#named-year');
check('named by title and year',
  / · \d{4}$/.test(await text('#f-rows li .cap')),
  await text('#f-rows li .cap'));
check('the canvas follows', await value(
  `cy.nodes().filter(function(n){return n.data('type')==='book';})` +
  `.every(function(n){return / · \\d{4}$/.test(n.data('label'));})`) === true);
await click('#f-pop .acts button');
check('the default comes back',
  !/ · \d{4}$/.test(await text('#f-rows li .cap')),
  await text('#f-rows li .cap'));
await click('#f-pop .acts button:last-child');

// --- By id. -----------------------------------------------------------
const anId = await value('S.sel.id');
const anName = await value('S.sel.label');
await type('#f-text', anId);
check('the hint knows an id', /is a node's id/.test(await text('#f-hint')));
await click('#f-go');
check('an id finds its node, whatever the type chosen',
  await count('#f-rows li') === 1 &&
  (await text('#f-rows li .cap')).startsWith(anName) &&
  (await text('#f-foot span')) === '1 node has this id',
  await text('#f-foot span'));
await type('#f-text', '0123456789abcdef0123456789abcdef');
await click('#f-go');
check('an id of no node says so',
  (await text('#f-foot span')) === 'No node of this graph has this id');
await type('#f-text', '');
await click('#f-go');

// --- What is on the canvas. -------------------------------------------
await click('#ft-canvas');
check('the canvas can be listed',
  await count('#f-rows li') === await nodes(), await count('#f-rows li'));
await type('#c-text', 'central');
check('and filtered', await count('#f-rows li') === 1,
      await count('#f-rows li'));
await click('#f-rows li');
check('a click there opens the node',
  (await text('#n-title')).startsWith('Central'), await text('#n-title'));
await type('#c-text', '');
await click('#ft-graph');

// --- An edge. ---------------------------------------------------------
await value('cy.edges()[0].emit("tap")');
check('an edge opens with its ends by name',
  / edge$/.test(await text('#n-title')) &&
  await count('#n-body .ends button.link') === 2 &&
  !hex.test(await text('#n-body .ends button.link')),
  await text('#n-title'));
await click('#n-body .ends button.link');
check('an end is a way to its node', !/ edge$/.test(await text('#n-title')));

// --- Removing, clearing. ----------------------------------------------
const n1 = await nodes();
await value('cy.nodes()[2].emit("cxttap")');
check('a right click removes from the view', await nodes() === n1 - 1);
await click('#clear');
check('Clear empties the canvas and closes the node',
  await nodes() === 0 && !(await seen('#nodep')) && (await seen('#empty')));

// --- The frame: stats, the workbench, the roster. ----------------------
await click('#gbtn');
const shownSide = await seen('#side');
await click('#gbtn');
check('the Graphs button folds and unfolds the sidebar',
  shownSide !== (await seen('#side')));
if (!(await seen('#side'))) { await click('#gbtn'); }
await click('#stats tr.seed:nth-child(2)');
check('a vertex type in Stats lists that type in Find',
  await value('document.getElementById("f-type").value') === 'author' &&
  (await text('#f-foot span')) === '50 of 88,410', await text('#f-foot span'));
await click('#tab-workbench');
await click('#wb-send');
check('the workbench still sends nodes to the canvas',
  await nodes() === 3 && (await seen('#cy')));
await click('#roster li:nth-child(2) button');
check('an engine error is shown in the strip',
  (await seen('#strip')) && /not closed cleanly/.test(await text('#strip-text')));
await click('#strip-x');
await click('#roster li:nth-child(2)');
check('a closed graph says so and empties the canvas',
  /is not open/.test(await text('#stats')) && await nodes() === 0);
await click('#roster li:nth-child(1)');

// --- Arriving by an address. ------------------------------------------
await type('#f-type', 'member');
await click('#f-rows li:nth-child(3)');
const who = await text('#n-title');
await click('#arrive');
check('an address opens the page on its node',
  await nodes() === 1 && await text('#n-title') === who &&
  (await seen('#nodep')), { who, n: await nodes() });
await size(1280, 800, false);
await shot('wide-light');

// --- In a frame. ------------------------------------------------------
await size(900, 520, true);
check('in a frame one panel is open at a time, beside the canvas',
  !(await value('app.classList.contains("narrow")')) &&
  (await seen('#nodep')) && !(await seen('#find')) &&
  (await seen('#findtab')) && !(await seen('#side')));
check('in a frame the canvas keeps 400 px clear',
  await value('clearRect().w') >= 400, await value('clearRect().w'));
await click('#findtab');
check('in a frame Find takes its turn',
  (await seen('#find')) && !(await seen('#nodep')) && (await seen('#nodetab')));
await click('#f-rows li:nth-child(2)');
check('in a frame a row gives the turn to the node',
  (await seen('#nodep')) && !(await seen('#find')));
check('in a frame nothing is wider than the window', (await overflow()) <= 0);
await shot('frame');

// --- Narrow. ----------------------------------------------------------
await size(400, 760, true);
check('narrow, the three take turns',
  (await value('app.classList.contains("narrow")')) && (await seen('#seg')));
check('narrow, nothing is wider than the screen', (await overflow()) <= 0,
      await overflow());
await click('#seg-canvas');
check('the canvas has the whole width',
  !(await seen('#find')) && !(await seen('#nodep')) && (await seen('#cy')));
await value('cy.nodes()[0].emit("tap")');
check('a tap on a node leaves the canvas and offers to read it',
  (await seen('#cy')) && /^Read: /.test(await text('#nodetab')),
  await text('#nodetab'));
await shot('narrow-canvas');
await click('#nodetab');
check('the node has the whole width',
  (await seen('#nodep')) && !(await seen('#nodetab')));
await shot('narrow-node');
await click('#n-body .group .rows li');
check('walking stays on the node', await seen('#nodep'));
await click('#seg-find');
check('Find has the whole width', (await seen('#find')) && !(await seen('#nodep')));
await shot('narrow-find');
await click('#f-rows li');
check('a row opens the node', await seen('#nodep'));
await click('#gbtn');
check('the sidebar comes over the page', await seen('#side'));
await shot('narrow-side');
await click('#scrim', 'right');
check('and goes again', !(await seen('#side')));
check('narrow, still nothing wider than the screen', (await overflow()) <= 0,
      await overflow());

// --- Short and narrow, as a small frame. -------------------------------
await size(600, 420, true);
check('short and narrow still draws', (await seen('#seg')) &&
  (await value('app.classList.contains("short")')));
await click('#seg-canvas');
await shot('small-frame');

check('no error in the page', errors.length === 0, errors);
socket.close();
process.exit(failed);
