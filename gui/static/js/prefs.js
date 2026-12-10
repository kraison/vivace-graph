// What the browser keeps for the page (design 3.7, GH #580, #581):
// one localStorage item.  The page works without it: storage may
// throw (a private window, a frame without storage) or hold junk.

const KEY = "vivace-gui";

// side: the sidebar as a column; null until the person chooses.
// names: graph -> type -> the slots a person names it by (names.js).
const DEFAULTS = { side: null, find: true, node: true, nodeWidth: 360,
                   names: {} };

const plain = (v) =>
  v !== null && typeof v === "object" && !Array.isArray(v);

function soundNames(value) {
  return plain(value) && Object.values(value).every((types) =>
    plain(types) && Object.values(types).every((slots) =>
      Array.isArray(slots) &&
      slots.every((slot) => typeof slot === "string")));
}

function sound(key, value) {
  if (key === "names") return soundNames(value);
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
