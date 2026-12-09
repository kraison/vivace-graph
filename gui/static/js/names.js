// How a person chose to name each type, per graph (design 4, 3.7;
// GH #581).  Kept through prefs.js; sent as the routes' "names"
// parameter, type:slot,slot;type:slot, which the server reads by a
// node's own type and ignores where it knows no such type or slot.

export function createNames({ prefs }) {
  const all = () => prefs.get("names") || {};

  // The slots chosen for TYPE in GRAPH, or null.
  function chosen(graph, type) {
    const slots = (all()[graph] || {})[type];
    return Array.isArray(slots) && slots.length > 0
      ? slots.slice() : null;
  }

  // An empty list, or null, forgets the type's choice.
  function set(graph, type, slots) {
    const next = { ...all() };
    const mine = { ...(next[graph] || {}) };
    if (slots && slots.length > 0) mine[type] = slots.slice();
    else delete mine[type];
    if (Object.keys(mine).length > 0) next[graph] = mine;
    else delete next[graph];
    prefs.set("names", next);
  }

  function param(graph) {
    return Object.entries(all()[graph] || {})
      .filter(([, slots]) => slots.length > 0)
      .map(([type, slots]) => `${type}:${slots.join(",")}`)
      .join(";");
  }

  return { chosen, set, param };
}
