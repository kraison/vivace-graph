// Tiny JSON fetch wrapper (GH #270).  Every failure -- a network
// error or an {error, message} body -- rejects with an ApiError whose
// .message carries the server's text verbatim.
//
// Paths are RELATIVE ("api/...", no leading slash): they resolve
// against the page's URL, so the same build serves at / and mounted
// under a host listener's prefix (GH #384; the server redirects a
// slashless mount root so the base is always a directory).

export class ApiError extends Error {
  constructor(message, { code = "network-error", status = 0 } = {}) {
    super(message);
    this.name = "ApiError";
    this.code = code;
    this.status = status;
  }
}

async function request(path, options = {}) {
  let response;
  try {
    response = await fetch(path, options);
  } catch (err) {
    throw new ApiError(`Cannot reach the server: ${err.message}`);
  }
  let body = null;
  try {
    body = await response.json();
  } catch {
    // Non-JSON body (e.g. the static handler's plain-text 404).
  }
  if (!response.ok) {
    const message = body && body.message
      ? body.message
      : `HTTP ${response.status} from ${path}`;
    const code = body && body.error ? body.error : "http-error";
    throw new ApiError(message, { code, status: response.status });
  }
  return body;
}

const graphPath = (name, tail) =>
  `api/graphs/${encodeURIComponent(name)}/${tail}`;

// A query string of the parts that have a value.
function query(parts) {
  const pairs = Object.entries(parts).filter(
    ([, v]) => v !== undefined && v !== null && v !== "");
  return pairs.length === 0 ? "" : "?" + pairs.map(
    ([k, v]) => `${k}=${encodeURIComponent(v)}`).join("&");
}

// One stats request per graph at a time (GH #546): the stats pane and
// the builder both ask at a pick, and a second pick asks again.  They
// share the answer that is on its way; a later ask reads afresh.
const statsPending = new Map();

function statsOnce(name) {
  let pending = statsPending.get(name);
  if (!pending) {
    const forget = () => {
      if (statsPending.get(name) === pending) statsPending.delete(name);
    };
    pending = request(graphPath(name, "stats"));
    statsPending.set(name, pending);
    pending.then(forget, forget);
  }
  return pending;
}

export const api = {
  // What this server offers (GH #279): server-level, fetched once at
  // boot, before any graph exists to ask about.
  capabilities: () => request("api/capabilities"),
  graphs: () => request("api/graphs"),
  openGraph: (name) =>
    request(graphPath(name, "open"), { method: "POST" }),
  closeGraph: (name) =>
    request(graphPath(name, "close"), { method: "POST" }),
  stats: (name) => statsOnce(name),
  types: (name) => request(graphPath(name, "types")),
  // Query workbench (GH #278): the structured DSL rides as a JSON
  // document, so this is the one POST with a body.
  query: (name, dsl) =>
    request(graphPath(name, "query"), {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(dsl),
    }),
  // Free-text Prolog (GH #279).  Present on every build; the server
  // refuses it with a 403 unless it was started with :ALLOW-PROLOG.
  prolog: (name, text, limit) =>
    request(graphPath(name, "prolog"), {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ query: text, limit }),
    }),
  // Explorer reads (GH #271, #553).  A part with no value is left
  // out and the server applies its default.  NAMES is the person's
  // naming choices (names.js), on every route that returns nodes.
  // SEARCH: { type, slot, op, value, limit, after, names }.
  nodes: (name, search) =>
    request(graphPath(name, `nodes${query(search)}`)),
  node: (name, id, names) =>
    request(graphPath(name, `node/${encodeURIComponent(id)}` +
                      query({ names }))),
  neighborhood: (name, id, limit, names) =>
    request(graphPath(name,
                      `neighborhood/${encodeURIComponent(id)}` +
                      query({ limit, names }))),
  // One kind of a node's neighbours, a page at a time (design 5.3).
  // SEARCH: { type, direction, limit, after, names }.
  neighbors: (name, id, search) =>
    request(graphPath(name, `neighbors/${encodeURIComponent(id)}` +
                      query(search))),
  // Briefs for up to 100 ids; an id that is no vertex is left out.
  briefs: (name, ids, names) =>
    request(graphPath(name, `briefs${query({ ids: ids.join(","),
                                              names })}`)),
};
