// The page's frame (design 3.1, 3.2, GH #580): the three sizes, the
// sidebar behind its button, Find and the open node as panels that
// fold to tabs, and the part of the canvas no panel covers.
//
// Sizes are measured on the page's own box, not the window, so a
// frame of another page behaves as its size says.  The person's
// choices (prefs.js) are never changed by a size: a narrower page
// hides what it has no room for and shows it again when it has.

const NARROW_BELOW = 620;       // the page: Find, canvas, node by turns
const DRAWER_BELOW = 1000;      // the page: the sidebar over the page
const BOTH_FROM = 1000;         // the main region: both panels at once
const SHORT_BELOW = 480;
const NODE_WIDTH_MIN = 280;
const CLEAR_MIN = 160;          // less canvas than this is none

export function sizeOf(pageWidth, mainWidth) {
  if (pageWidth < NARROW_BELOW) return "narrow";
  return mainWidth < BOTH_FROM ? "medium" : "wide";
}

export function createFrame({ appEl, mainEl, canvasEl, els, prefs,
                              onLayout }) {
  let size = "wide";
  let drawer = false;
  // The sidebar is open or folded for the time being; prefs "side"
  // is what the person chose for it as a column.
  let sideOpen = false;
  let decided = false;          // the first roster answer has come
  let graphOpen = false;        // an open graph is picked
  let nodeLabel = null;         // the open node's name, or null
  let last = "node";            // the panel asked for last
  let turn = "canvas";          // narrow: whose turn it is

  const sideRule = () =>
    drawer ? !graphOpen : (!graphOpen || prefs.get("side") === true);

  function nodeWidth() {
    const most = Math.max(NODE_WIDTH_MIN, appEl.clientWidth - 40);
    return Math.max(NODE_WIDTH_MIN,
                    Math.min(most, prefs.get("nodeWidth")));
  }

  // What is shown, from the choices, the size and the open node.
  function shown() {
    const open = nodeLabel !== null;
    if (size === "narrow") {
      const t = turn === "node" && !open ? "canvas" : turn;
      return { find: t === "find", node: t === "node", turn: t };
    }
    let find = prefs.get("find");
    let node = prefs.get("node") && open;
    if (size === "medium" && find && node) {
      if (last === "find") node = false;
      else find = false;
    }
    return { find, node, turn: null };
  }

  function apply() {
    const s = shown();
    const cls = appEl.classList;
    cls.toggle("narrow", size === "narrow");
    cls.toggle("medium", size === "medium");
    cls.toggle("drawer", drawer);
    cls.toggle("side-off", !sideOpen);
    cls.toggle("find-off", !s.find);
    cls.toggle("node-off", !s.node);
    cls.toggle("no-node", nodeLabel === null);
    for (const t of ["find", "canvas", "node"]) {
      cls.toggle(`turn-${t}`, s.turn === t);
    }
    els.segFind.classList.toggle("active", s.turn === "find");
    els.segCanvas.classList.toggle("active", s.turn === "canvas");
    els.segNode.classList.toggle("active", s.turn === "node");
    els.segNode.disabled = nodeLabel === null;
    els.segNode.textContent = nodeLabel === null ? "Node" : nodeLabel;
    els.nodeTab.textContent = nodeLabel === null ? ""
      : size === "narrow" ? `Read: ${nodeLabel}` : `‹ ${nodeLabel}`;
    els.graphButton.setAttribute("aria-expanded", String(sideOpen));
    appEl.style.setProperty("--node-width", `${nodeWidth()}px`);
    tellClear();
    if (onLayout) onLayout();
  }

  // The stylesheet keeps the empty canvas's line in the clear part.
  function tellClear() {
    const r = clearRect();
    const width = canvasEl.getBoundingClientRect().width;
    appEl.style.setProperty("--clear-left", `${r.x}px`);
    appEl.style.setProperty("--clear-right", `${width - r.x - r.w}px`);
  }

  function measure() {
    const width = appEl.clientWidth;
    if (width === 0) return;            // not drawn: nothing to learn
    const nowDrawer = width < DRAWER_BELOW;
    if (nowDrawer !== drawer) {
      drawer = nowDrawer;
      if (decided) sideOpen = sideRule();
    }
    appEl.classList.toggle("short", appEl.clientHeight < SHORT_BELOW);
    // The main region's width depends on the sidebar's column.
    appEl.classList.toggle("drawer", drawer);
    appEl.classList.toggle("side-off", !sideOpen);
    size = sizeOf(width, mainEl.clientWidth);
    apply();
  }

  // The picked graph, and whether it is open (design 3.1, 10.1):
  // with no open graph picked the sidebar opens.
  function setGraph(name, isOpen) {
    els.graphName.textContent = name || "Graphs";
    const was = graphOpen;
    graphOpen = Boolean(name && isOpen);
    if (!decided || graphOpen !== was) {
      decided = true;
      sideOpen = sideRule();
    }
    measure();
  }

  function closeDrawer() {
    if (drawer && sideOpen) {
      sideOpen = false;
      measure();
    }
  }

  function setNode(label) {
    nodeLabel = label === null || label === undefined ? null : label;
    if (nodeLabel === null && turn === "node") turn = "canvas";
    apply();
  }

  // Unfold a panel: the person's choice, and in a narrow page its
  // turn.  In the middle size the other one hides behind its tab.
  function want(which) {
    prefs.set(which, true);
    last = which;
    if (size === "narrow") turn = which;
    apply();
  }

  function fold(which) {
    prefs.set(which, false);
    apply();
  }

  function showCanvas() {
    turn = "canvas";
    apply();
  }

  // The canvas less what the panels cover, in the canvas's pixels.
  function clearRect() {
    const host = canvasEl.getBoundingClientRect();
    let left = 0;
    let right = 0;
    if (size !== "narrow") {
      const find = els.findPanel.getBoundingClientRect();
      const node = els.nodePanel.getBoundingClientRect();
      if (find.width > 0) left = Math.max(0, find.right - host.left);
      if (node.width > 0) right = Math.max(0, host.right - node.left);
      if (host.width - left - right < CLEAR_MIN) {
        left = 0;
        right = 0;
      }
    }
    return { x: left, y: 0, w: host.width - left - right,
             h: host.height };
  }

  els.graphButton.addEventListener("click", () => {
    sideOpen = !sideOpen;
    // Only a choice made on the column, with a graph to see, is kept.
    if (!drawer && graphOpen) prefs.set("side", sideOpen);
    measure();
  });
  els.scrim.addEventListener("click", closeDrawer);
  els.findFold.addEventListener("click", () => fold("find"));
  els.findTab.addEventListener("click", () => want("find"));
  els.nodeFold.addEventListener("click", () => fold("node"));
  els.nodeTab.addEventListener("click", () => want("node"));
  els.segFind.addEventListener("click", () => want("find"));
  els.segCanvas.addEventListener("click", showCanvas);
  els.segNode.addEventListener("click", () => want("node"));

  // The node panel's left edge drags its width (design 3.4, 3.7).
  els.nodeGrip.addEventListener("pointerdown", (down) => {
    const grip = els.nodeGrip;
    grip.setPointerCapture(down.pointerId);
    const from = nodeWidth();
    let width = from;
    const most = () => Math.max(NODE_WIDTH_MIN, appEl.clientWidth - 40);
    const move = (ev) => {
      width = Math.max(NODE_WIDTH_MIN,
                       Math.min(most(), from + down.clientX - ev.clientX));
      appEl.style.setProperty("--node-width", `${width}px`);
      tellClear();
    };
    const up = () => {
      grip.removeEventListener("pointermove", move);
      grip.removeEventListener("pointerup", up);
      grip.removeEventListener("pointercancel", up);
      prefs.set("nodeWidth", width);
    };
    grip.addEventListener("pointermove", move);
    grip.addEventListener("pointerup", up);
    grip.addEventListener("pointercancel", up);
  });

  new ResizeObserver(measure).observe(appEl);
  measure();

  return { measure, size: () => size, setGraph, closeDrawer, setNode,
           want, fold, showCanvas, clearRect };
}
