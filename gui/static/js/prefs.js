// What the browser keeps for the page (design 3.7, GH #580): one
// localStorage item.  The page works without it: storage may throw
// (a private window, a frame without storage) or hold junk.

const KEY = "vivace-gui";

// side: the sidebar as a column; null until the person chooses.
const DEFAULTS = { side: null, find: true, node: true, nodeWidth: 360 };

function sound(key, value) {
  if (key === "side") return value === null || typeof value === "boolean";
  if (key === "nodeWidth") return Number.isFinite(value) && value > 0;
  return typeof value === "boolean";
}

export function createPrefs() {
  const kept = { ...DEFAULTS };
  try {
    const stored = JSON.parse(window.localStorage.getItem(KEY) || "{}");
    for (const key of Object.keys(DEFAULTS)) {
      if (stored && sound(key, stored[key])) kept[key] = stored[key];
    }
  } catch {
    // No storage, or junk in it: the defaults serve.
  }

  function set(key, value) {
    if (!(key in DEFAULTS) || !sound(key, value)) return;
    kept[key] = value;
    try {
      window.localStorage.setItem(KEY, JSON.stringify(kept));
    } catch {
      // Not kept; the page goes on.
    }
  }

  return { get: (key) => kept[key], set };
}
