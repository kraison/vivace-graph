// The page's address (design 3.6, GH #580): #graph=NAME&node=ID,
// both parts optional.  A fragment, so the static page works under
// any prefix and the server has no part in it.  It is kept current
// with replaceState only, so an embedding page's Back button is not
// filled with the explorer's steps.

// The first of a repeated part wins; an unknown part is ignored.
export function parseAddress(hash) {
  const params = new URLSearchParams(String(hash || "").replace(/^#/, ""));
  return { graph: params.get("graph") || null,
           node: params.get("node") || null };
}

// A node means nothing without its graph.
export function formatAddress({ graph, node }) {
  if (!graph) return "";
  const head = `#graph=${encodeURIComponent(graph)}`;
  return node ? `${head}&node=${encodeURIComponent(node)}` : head;
}

export function createAddress({ onArrive }) {
  function read() {
    return parseAddress(window.location.hash);
  }

  function write(place) {
    const next = formatAddress(place);
    if (next === formatAddress(read())) return;
    // With nothing to say, the path and the query stay as they are.
    const url = next ||
      window.location.pathname + window.location.search;
    try {
      window.history.replaceState(window.history.state, "", url);
    } catch {
      // A frame that may not touch its history: the page goes on.
    }
  }

  // replaceState fires no hashchange, so this hears only a person
  // or an embedding page changing the fragment.
  window.addEventListener("hashchange", () => onArrive(read()));

  return { read, write };
}
