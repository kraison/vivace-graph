// The page driver's plumbing (GH #580): the DevTools protocol over a
// WebSocket to a Chromium headless shell, and what the checks are
// written in.  node 22's own WebSocket and fetch; no package.
//
// Everything a person does with the mouse is done with the mouse
// (Input.dispatchMouseEvent at the place the thing is drawn), so an
// element something covers fails as it would under a hand.  A wait
// is a condition with a time limit, never a fixed sleep, wherever
// the server or the layout answers.
import { writeFileSync } from "node:fs";

export const sleep = (ms) => new Promise((d) => setTimeout(d, ms));

// The canvas, as cytoscape itself registers it on its container.
// The page exposes nothing for the driver.
export const CY = 'document.getElementById("cy")._cyreg.cy';

export async function connect(port, shots) {
  async function target() {
    for (let i = 0; i < 100; i += 1) {
      try {
        const list = await (await fetch(
          `http://127.0.0.1:${port}/json/list`)).json();
        const page = list.find((t) => t.type === "page");
        if (page) return page.webSocketDebuggerUrl;
      } catch (e) { /* not up yet */ }
      await sleep(100);
    }
    throw new Error("the browser did not start");
  }

  const socket = new WebSocket(await target());
  await new Promise((d) => socket.addEventListener("open", d));
  let next = 0;
  const waiting = new Map();
  const errors = [];
  // Every request the page made: {id, method, url, status, done}.
  const requests = [];
  const byRequestId = new Map();
  // Requests held back by hold(), to be let go by release().
  let held = null;
  let stubbed = null;

  socket.addEventListener("message", (event) => {
    const m = JSON.parse(event.data);
    const p = m.params;
    if (m.method === "Runtime.exceptionThrown") {
      errors.push(p.exceptionDetails.exception?.description ||
                  p.exceptionDetails.text);
    } else if (m.method === "Runtime.consoleAPICalled" &&
               p.type === "error") {
      errors.push(p.args.map((a) => a.value).join(" "));
    } else if (m.method === "Network.requestWillBeSent") {
      const r = { method: p.request.method, url: p.request.url,
                  status: null, done: false };
      requests.push(r);
      byRequestId.set(p.requestId, r);
    } else if (m.method === "Network.responseReceived") {
      const r = byRequestId.get(p.requestId);
      if (r) r.status = p.response.status;
    } else if (m.method === "Network.loadingFinished" ||
               m.method === "Network.loadingFailed") {
      const r = byRequestId.get(p.requestId);
      if (r) r.done = true;
    } else if (m.method === "Fetch.requestPaused") {
      paused(p);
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

  function paused(p) {
    if (stubbed && stubbed.test(p.request.url)) {
      send("Fetch.fulfillRequest", {
        requestId: p.requestId, responseCode: stubbed.status,
        responseHeaders: [{ name: "Content-Type",
                            value: "application/json; charset=utf-8" }],
        body: Buffer.from(stubbed.body).toString("base64") });
    } else if (held && held.test(p.request.url)) {
      held.ids.push(p.requestId);
    } else {
      send("Fetch.continueRequest", { requestId: p.requestId });
    }
  }

  // --- checks -----------------------------------------------------------
  const checks = [];
  let failures = 0;
  function check(name, ok, detail) {
    checks.push(name);
    if (!ok) failures += 1;
    console.log((ok ? "ok " : "FAILED ") + name +
                (ok || detail === undefined ? ""
                 : " -- " + JSON.stringify(detail)));
    return Boolean(ok);
  }

  // --- the page ---------------------------------------------------------
  async function value(expression) {
    const a = await send("Runtime.evaluate",
                         { expression, awaitPromise: true,
                           returnByValue: true });
    const r = a.result || {};
    if (r.exceptionDetails) {
      return "threw: " +
        (r.exceptionDetails.exception?.description ||
         r.exceptionDetails.text || "");
    }
    return r.result ? r.result.value : undefined;
  }

  const threw = (v) => typeof v === "string" && v.startsWith("threw:");

  // EXPRESSION is a string evaluated in the page or a function here;
  // the answer is its first truthy value, or its last value when MS
  // have passed.
  async function until(expression, ms = 8000) {
    const end = Date.now() + ms;
    for (;;) {
      const v = typeof expression === "function"
        ? await expression() : await value(expression);
      if (v && !threw(v)) return v;
      if (Date.now() >= end) return threw(v) ? null : v;
      await sleep(40);
    }
  }

  // A fixed wait, for showing that nothing happens.
  const idle = (ms) => sleep(ms);

  let wide = 1280;
  let tall = 800;
  async function size(w, h, dark = true) {
    wide = w;
    tall = h;
    await send("Emulation.setDeviceMetricsOverride",
               { width: w, height: h, deviceScaleFactor: 1,
                 mobile: false });
    await send("Emulation.setEmulatedMedia", { features: [
      { name: "prefers-color-scheme",
        value: dark ? "dark" : "light" }] });
    await until(`window.innerWidth === ${w} && ` +
                `window.innerHeight === ${h}`, 3000);
    // Two frames: the page's ResizeObserver has run and drawn.
    await value(`new Promise(function(d){requestAnimationFrame(` +
                `function(){requestAnimationFrame(function(){d(1);});` +
                `});})`);
  }

  async function shot(name) {
    if (!shots) return;
    const a = await send("Page.captureScreenshot", { format: "png" });
    writeFileSync(`${shots}/${name}.png`,
                  Buffer.from(a.result.data, "base64"));
  }

  async function navigate(url) {
    await send("Page.navigate", { url });
    await until(`document.readyState === "complete"`, 20000);
  }

  // A script run in every new document before the page's own.
  async function beforeLoad(source) {
    const a = await send("Page.addScriptToEvaluateOnNewDocument",
                         { source });
    const identifier = a.result.identifier;
    return () => send("Page.removeScriptToEvaluateOnNewDocument",
                      { identifier });
  }

  const q = (sel) => `document.querySelector(${JSON.stringify(sel)})`;
  const text = (sel) => value(
    `(function(){var e=${q(sel)};return e?e.textContent:null;}())`);
  const count = (sel) => value(
    `document.querySelectorAll(${JSON.stringify(sel)}).length`);
  // Drawn, with a box of its own.
  const seen = (sel) => value(
    `(function(){var e=${q(sel)};if(!e){return false;}` +
    `var r=e.getBoundingClientRect();` +
    `return r.width>0&&r.height>0;}())`);
  const box = (sel) => value(
    `(function(){var e=${q(sel)};if(!e){return null;}` +
    `var r=e.getBoundingClientRect();return {left:r.left,top:r.top,` +
    `right:r.right,bottom:r.bottom,width:r.width,height:r.height};}())`);
  const hasClass = (name) => value(
    `document.getElementById("app").classList.contains(` +
    `${JSON.stringify(name)})`);

  // --- the mouse --------------------------------------------------------
  async function mouse(type, x, y, more = {}) {
    await send("Input.dispatchMouseEvent",
               { type, x, y, button: "none", ...more });
  }

  async function clickAt(x, y, button = "left") {
    await mouse("mouseMoved", x, y);
    await mouse("mousePressed", x, y, { button, clickCount: 1 });
    await mouse("mouseReleased", x, y, { button, clickCount: 1 });
  }

  async function doubleClickAt(x, y) {
    await mouse("mouseMoved", x, y);
    for (const clickCount of [1, 2]) {
      await mouse("mousePressed", x, y, { button: "left", clickCount });
      await mouse("mouseReleased", x, y, { button: "left", clickCount });
    }
  }

  async function moveTo(x, y, fromX = x - 40, fromY = y - 30) {
    for (let i = 0; i <= 4; i += 1) {
      await mouse("mouseMoved", fromX + (x - fromX) * i / 4,
                  fromY + (y - fromY) * i / 4);
    }
  }

  async function drag(x1, y1, x2, y2) {
    await mouse("mouseMoved", x1, y1);
    await mouse("mousePressed", x1, y1,
                { button: "left", buttons: 1, clickCount: 1 });
    for (let i = 1; i <= 6; i += 1) {
      await mouse("mouseMoved", x1 + (x2 - x1) * i / 6,
                  y1 + (y2 - y1) * i / 6,
                  { button: "left", buttons: 1 });
    }
    await mouse("mouseReleased", x2, y2,
                { button: "left", clickCount: 1 });
  }

  const wheel = (x, y, deltaY) =>
    mouse("mouseWheel", x, y, { deltaX: 0, deltaY });

  // Where SEL can be clicked: its middle, if it is drawn and nothing
  // else is on top of it there.
  async function spot(sel) {
    return value(
      `(function(){var e=${q(sel)};if(!e){return "no such element";}` +
      `e.scrollIntoView({block:"nearest"});` +
      `var b=e.getBoundingClientRect();` +
      `if(!(b.width>0&&b.height>0)){return "not drawn";}` +
      `var x=b.left+b.width/2,y=b.top+b.height/2;` +
      `var top=document.elementFromPoint(x,y);` +
      `if(!top||!(e===top||e.contains(top)||top.contains(e))){` +
      `return "covered by "+(top?top.tagName+"#"+top.id+"."+` +
      `top.className:"nothing");}return [x,y];}())`);
  }

  // A click that cannot be made is a failed check of its own.
  async function click(sel) {
    const r = await spot(sel);
    if (!Array.isArray(r)) {
      check("click " + sel, false, r);
      return false;
    }
    await clickAt(r[0], r[1]);
    return true;
  }

  // --- the canvas -------------------------------------------------------
  // EXPRESSION sees the canvas as `cy`.
  const cy = (expression) =>
    value(`(function(cy){return ${expression};}(${CY}))`);
  const nodesDrawn = () => cy("cy.nodes().length");
  const edgesDrawn = () => cy("cy.edges().length");

  // Where a node (its middle) or an edge (its midpoint) is drawn, in
  // the page's pixels; null when it is not on the canvas, and a
  // string when something else is on top of it there.
  async function place(id) {
    return value(
      `(function(){var cy=${CY};` +
      `var e=cy.getElementById(${JSON.stringify(id)});` +
      `if(!e||e.length===0){return null;}` +
      `var p;if(e.isNode()){p=e.renderedPosition();}` +
      `else{var m=e.midpoint(),z=cy.zoom(),k=cy.pan();` +
      `p={x:m.x*z+k.x,y:m.y*z+k.y};}` +
      `var host=document.getElementById("cy");` +
      `var b=host.getBoundingClientRect();` +
      `var x=b.left+p.x,y=b.top+p.y;` +
      `var top=document.elementFromPoint(x,y);` +
      `if(!top||!host.contains(top)){return "covered by "+` +
      `(top?top.tagName+"#"+top.id+"."+top.className:"nothing");}` +
      `return {x:x,y:y};}())`);
  }

  async function onCanvas(id, act, what) {
    const p = await place(id);
    if (!p || typeof p === "string") {
      check(`${what} ${id.slice(0, 8)} on the canvas`, false, p);
      return false;
    }
    await act(p.x, p.y);
    return true;
  }
  const tap = (id) => onCanvas(id, clickAt, "click");
  const doubleTap = (id) => onCanvas(id, doubleClickAt, "double click");
  const rightTap = (id) =>
    onCanvas(id, (x, y) => clickAt(x, y, "right"), "right click");
  const hover = (id) => onCanvas(id, moveTo, "hover");

  // --- requests ---------------------------------------------------------
  // Those made since MARK (a length of `requests`) whose address
  // matches PATTERN.
  const asked = (pattern, mark = 0) =>
    requests.slice(mark).filter((r) => pattern.test(r.url));
  // Wait for one to be asked after MARK and answered.
  const answered = (pattern, mark, ms = 10000) =>
    until(() => asked(pattern, mark).some((r) => r.done), ms);

  async function intercept() {
    await send("Fetch.enable", { patterns: [
      { urlPattern: "*", requestStage: "Request" }] });
  }

  // Hold back every request whose address matches PATTERN.
  async function hold(pattern) {
    held = { test: (url) => pattern.test(url), ids: [] };
    await intercept();
  }
  const heldCount = () => (held ? held.ids.length : 0);

  // Answer every request whose address matches PATTERN with BODY.
  async function stub(pattern, body, status = 200) {
    stubbed = { test: (url) => pattern.test(url), body, status };
    await intercept();
  }

  // Let the held requests go, the last one first with REVERSE.
  async function release({ reverse = false } = {}) {
    const ids = held ? held.ids.slice() : [];
    if (reverse) ids.reverse();
    held = null;
    stubbed = null;
    for (const requestId of ids) {
      await send("Fetch.continueRequest", { requestId });
      // Each answer is handled before the next request goes.
      if (reverse) await sleep(300);
    }
    await send("Fetch.disable");
  }

  // --- forms ------------------------------------------------------------
  // A select's list is the browser's, not the page's: its value is
  // set and the change announced.
  const choose = (sel, val) => value(
    `(function(){var e=${q(sel)};if(!e){return "no such element";}` +
    `e.value=${JSON.stringify(val)};` +
    `e.dispatchEvent(new Event("change",{bubbles:true}));` +
    `return e.value;}())`);

  // Type into a field: a click to focus it, its text selected, then
  // the keys.
  async function type(sel, string) {
    if (!(await click(sel))) return false;
    await value(`${q(sel)}.select()`);
    await send("Input.insertText", { text: string });
    return true;
  }

  await send("Runtime.enable");
  await send("Page.enable");
  await send("Network.enable");

  return {
    send, value, until, idle, size, shot, navigate, beforeLoad,
    check, checks, errors, requests,
    failures: () => failures,
    viewport: () => ({ wide, tall }),
    text, count, seen, box, hasClass,
    mouse, clickAt, doubleClickAt, moveTo, drag, wheel, spot, click,
    cy, nodesDrawn, edgesDrawn, place, tap, doubleTap, rightTap, hover,
    asked, answered, hold, heldCount, stub, release,
    choose, type,
    close: () => socket.close(),
  };
}
