# The Explorer's Routes (rework unit 1) Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** The GUI's read routes give a node a name, list and search a
type's nodes a bounded step at a time, count and page a node's edges
by kind, and write symbols as stored, with the present page untouched
and still working.

**Architecture:** Three new files in `gui/` beside `api.lisp`, each one
concern: `names.lisp` (a node's name, briefs), `find.lisp` (the `nodes`
route: list, id, read, index), `walk.lisp` (edge counts by kind, the
`neighbors` and `briefs` routes). They read the engine through its
existing functions, internals included; no file of the engine's core
changes. Tests are FiveAM over real HTTP, in new files of the GUI
suite.

**Tech Stack:** Common Lisp (SBCL), ningle/clack, cl-json's explicit
encoder (`%obj`, `%arr`, `%bool` in `gui/api.lisp`), FiveAM, drakma.

**Spec:** `docs/superpowers/specs/2026-12-09-gui-explorer-rework-design.md`,
sections 4, 5 and 7. Read it first; this plan does not repeat its
reasons.

## Global Constraints

- **Files that may change:** `gui/*.lisp`, `graph-db.asd` (the two GUI
  systems' file lists only), `tests/gui/*`, `tests/perf/gui-routes-*`,
  `docs/vivace-graph-v3-doc.org` (the GUI section), `CHANGELOG.md`.
  Nothing else. No file of `graph-db/core`.
- **Nothing under `gui/static/` changes** in this unit.
- **Fields are only added** to today's answers. None is removed or
  renamed. The one changed value is section 5.5's.
- **Lisp style:** spaces only, no tabs; 80 columns at the most, code
  and comments and docstrings alike; comments one or two lines that
  point at the design (`design 5.1`) or the issue (`GH #553`), no
  essays.
- **Engine internals** are called as `graph-db::name`, as `api.lisp`
  does. Keys of JSON objects are camel case from keywords
  (`:in-edge-count`); schema names (types, slots) are strings made by
  `%wire-symbol`, never keywords.
- **Test data is domain-neutral** and no host name appears anywhere.
- **Names in the test package are unique:** a FiveAM test or a helper
  that reuses a name silently replaces the first. Before naming one,
  `grep -n "NAME" tests/gui/*.lisp`.
- **Handlers run on server threads** and see global values, not a
  test's `let`: a test that changes a GUI special sets it with `setf`
  under `unwind-protect` (see the header of `tests/gui/suite.lisp`).
- **Verify command for every task:**
  `tests/run-system-tests.sh graph-db/gui-test` (about two minutes;
  741 checks pass at the start). It must end with `Fail: 0`.
- **Never weaken a present test.** If one fails, the code is wrong or
  the test pinned the old spelling of 5.5 (Task 3 names those).

## Review Focus

Inputs the design implies and a person will meet; each has its test
in the task named.

1. **A value that needs decoding:** `value=caf%C3%A9`, `value=a%26b`,
   `value=50%25`. It matches as typed (Task 4).
2. **A naming slot with no value, a list or a symbol:** the name
   leaves out the empty one, joins a list's elements with ", ", and
   writes a symbol as stored (Task 2).
3. **A node deleted between two steps,** the very node `next` names
   included: the search goes on, shows no deleted node and repeats
   none (Task 4).
4. **A type with a subtype:** the parent's list holds the subtype's
   nodes under their own type; a search of the subtype through the
   parent's index returns no node of a sibling type (Task 5).
5. **A `next` from another search** (another type, slot or value), or
   a mangled one: 400 `malformed-after`, never another search's rows
   (Task 4).

---

## File Structure

| File | Holds |
|---|---|
| `gui/names.lisp` (new) | `*names*`, `%parse-names`, `%naming-slots`, `%node-name`, `%value-text`, `%vertex-brief` (moved from `api.lisp`) |
| `gui/find.lisp` (new) | `*read-step*`, the place in a walk, the four ways `nodes` is served, `api-graph-nodes` (moved from `api.lisp`) |
| `gui/walk.lisp` (new) | `%edge-kind-counts`, `api-graph-neighbors`, `api-graph-briefs` |
| `gui/api.lisp` | `%json-value`'s symbol branch; the node, neighborhood and stats handlers' new fields |
| `gui/server.lisp` | the two new routes; `:names` on `make-gui-app` and `start-gui`; `readStep` in capabilities |
| `graph-db.asd` | `graph-db/gui`: `package`, `api`, `names`, `find`, `walk`, then the rest as now. `graph-db/gui-test`: the three new test files after `gui-tests` |
| `tests/gui/names-tests.lisp`, `find-tests.lisp`, `walk-tests.lisp` (new) | this unit's tests |
| `tests/gui/suite.lisp` | `with-gui-server` passes `:names`; the second fixture (Task 4) |
| `tests/perf/gui-routes-bench.lisp`, `run-gui-routes-bench.sh` (new) | the bench |

---

### Task 1: The bench, and the numbers before

**Files:**
- Create: `tests/perf/gui-routes-bench.lisp`,
  `tests/perf/run-gui-routes-bench.sh`

**Interfaces:**
- Produces: `tests/perf/run-gui-routes-bench.sh [ITEMS]` prints one
  line a measure, `NAME<TAB>MILLISECONDS` or `NAME<TAB>absent`, and
  exits 0. ITEMS defaults to 400000.

- [ ] **Step 1: Write the bench.** The script starts one fresh SBCL
  on this checkout (`CL_SOURCE_REGISTRY` as `tests/run-system-tests.sh`
  sets it), loads `graph-db/gui`, binds a scratch system directory,
  and makes a graph `:gui-bench-graph` in a scratch directory with:
  - `bench-item`, ITEMS nodes, slots `label` (a distinct string,
    `"item-0000001"` style, with `:index t`), `kind` (one of ten
    strings by the node's number, with a `def-index`), `n` (the
    number), `a`, `b`, `c` (short strings);
  - `bench-hub`, 20 nodes, slot `name`;
  - `bench-link` edges: each hub to ITEMS/20 items.

  Nodes and edges are made 5,000 a transaction. It then starts the GUI
  on a free loopback port and times each request below with drakma,
  the median of five after one unmeasured, a 404 answer printed as
  `absent`:

  | Name | Request |
  |---|---|
  | `nodes-50` | `nodes?type=bench-item&limit=50` |
  | `nodes-index-starts` | `nodes?type=bench-item&slot=label&op=starts&value=item-00001&limit=50` |
  | `nodes-index-is-low` | `nodes?type=bench-item&slot=kind&op=is&value=kind-3&limit=50`, then the same with the answer's `next` as `after` |
  | `nodes-read-step` | `nodes?type=bench-item&slot=a&op=is&value=no-such-value` |
  | `nodes-read-deep` | the fifth request of that read, each sent the `next` before |
  | `node-hub` | `node/HUB-ID` |
  | `neighbors-20` | `neighbors/HUB-ID?type=bench-link&direction=out&limit=20` |
  | `neighborhood-100` | `neighborhood/HUB-ID?limit=100` |
  | `briefs-100` | `briefs?ids=` and 100 item ids |

  The present `nodes` route ignores a parameter it does not know and
  answers a plain list, so the three search measures are `absent`
  unless the answer's `how` is what the measure is of ("index",
  "index", "read"). Scratch is removed at exit.

- [ ] **Step 2: Run it small.** `tests/perf/run-gui-routes-bench.sh
  2000`. Expected: nine lines; `nodes-50`, `node-hub` and
  `neighborhood-100` have numbers, the rest say `absent`.

- [ ] **Step 3: Commit.** `tests/perf/gui-routes-bench.lisp`,
  `tests/perf/run-gui-routes-bench.sh`; message
  `gui: a bench for the explorer's routes (#553)`.

The full run (400,000) and its recording are the controller's, not
the worker's: it takes minutes and its numbers go in the issue.

---

### Task 2: A node's name

**Files:**
- Create: `gui/names.lisp`, `tests/gui/names-tests.lisp`
- Modify: `gui/api.lisp` (`%vertex-brief` moves out),
  `gui/server.lisp` (`:names`), `graph-db.asd`,
  `tests/gui/suite.lisp` (`with-gui-server` takes `:names`)

**Interfaces:**
- Produces, all in package `graph-db.gui`:
  - `*names*`: what the mounting program gave, an alist of a type's
    symbol and a list of slot symbols; bound around each request by
    `make-gui-app`, as `*allow-prolog*` is.
  - `make-gui-app` and `start-gui` take `:names`, a list such as
    `'((gui-person home-city name))`.
  - `(%parse-names string graph)` returns the person's choices as the
    same kind of alist, from `"type:slot,slot;type:slot"`; an unknown
    type or slot, or a malformed part, is left out without a signal.
  - `(%naming-slots class chosen)` returns the type's naming slots: a
    list of slot symbols, or `:first-text` where the rule falls to
    the first slot holding a string. Precedence: CHOSEN, then
    `*names*`, then the first of `name`, `title`, `label` the class
    has (design 4).
  - `(%value-text value)` returns a value as a person reads it: a
    string as it is, a number printed, a keyword as `":net-host"`,
    another symbol as `"net-host"` (lower case, no package), a list
    as its elements' texts joined by `", "`, NIL as NIL.
  - `(%node-name node chosen)` returns a string: the naming slots'
    texts joined by `" · "`, empty ones left out; else the first
    eight characters of the id and `"…"`.
  - `(%vertex-brief v &key chosen more)` returns the alist
    `((:id . ...) (:type . ...) (:name . ...))`, with `(:more . obj)`
    when MORE: an object of the first two slots, in the class's
    order, that are not naming slots, each `slot-name: json value`.
  - `(%request-names params graph)` returns
    `(%parse-names (param params "names") graph)`.
- Every route that returns briefs passes `(%request-names params
  graph)` as CHOSEN: after this task, `nodes` and `neighborhood`.

- [ ] **Step 1: Write the failing tests** in
  `tests/gui/names-tests.lisp` (`(in-suite gui-suite)`), with the
  present fixture (Alice: name "Alice", age 34, home-city "Paris";
  Bob: name "Bob", age 41, no home-city):
  - `name-by-the-rule`: `nodes?type=gui-person` gives each node a
    `name` of "Alice" or "Bob".
  - `name-by-the-persons-choice`:
    `nodes?type=gui-person&names=gui-person:home-city,name` gives
    "Paris · Alice" and "Bob" (the empty slot left out).
  - `name-ignores-what-it-does-not-know`:
    `names=no-such:x;gui-person:no-such-slot,name;;:` gives "Alice"
    and "Bob" and status 200.
  - `name-by-the-programs-defaults`: a server started with
    `:names '((gui-person age))` gives "34" and "41"; with
    `&names=gui-person:name` on the request the person's choice wins.
  - `name-falls-to-the-first-text-slot`: make two `gui-zone3` nodes in
    a transaction, one with `x1-y2` "north", one with `x1-y2` 7; the
    first is named "north", the second by its id's first eight
    characters and "…".
  - `name-of-a-list-and-a-symbol` (Review Focus 2): a `gui-person`
    with `name` NIL, `home-city` `(:a "b")` and `age` `:net-host`,
    asked with `names=gui-person:name,home-city,age`, is named
    `":a, b · :net-host"`.
  - `neighborhood-briefs-have-names`: Alice's neighbourhood names its
    three nodes "Alice", "Paris", "Tokyo".
  - `a-brief-keeps-id-and-type`: the `nodes` answer's nodes still have
    `id` and `type` as before.

- [ ] **Step 2: Run** the verify command. Expected: the new tests
  fail (no `name`), the old 741 checks pass.

- [ ] **Step 3: Implement** the interfaces above. The class of a node
  is `(class-of node)`; its slots in order are
  `(graph-db::data-slots class)`, as `%node-slots-alist` uses.

- [ ] **Step 4: Run** the verify command. Expected: `Fail: 0`.

- [ ] **Step 5: Commit**; message `gui: a node has a name (#553)`.

---

### Task 3: A symbol among values keeps its stored spelling

**Files:**
- Modify: `gui/api.lisp` (`%json-value`), `tests/gui/names-tests.lisp`,
  and any present test that pinned the camel-case spelling of a
  *value* (not of a key)

**Interfaces:**
- Consumes: `%value-text` (Task 2).
- Produces: `%json-value` writes a symbol or keyword as the string
  `%value-text` gives. NIL stays null and T stays true. Keys of
  objects are untouched (`%wire-symbol`).

- [ ] **Step 1: Write the failing test** `node-symbols-as-stored`: a
  `gui-person` with `age` `:net-host` and `home-city` the symbol
  `graph-db/gui-test::far-away`; the raw body of `node/ID` (the
  fourth value of `gui-request`, since the decoder folds spellings)
  contains `"age":":net-host"` and `"home-city":"far-away"`, and
  contains neither `netHost` nor `farAway`.

- [ ] **Step 2: Run** the verify command; the test fails.

- [ ] **Step 3: Change `%json-value`'s `(or string number keyword
  symbol)` branch** so that a symbol goes through `%value-text`.
  `names.lisp` loads after `api.lisp`: move `%value-text` to
  `api.lisp` beside `%wire-symbol` if the load order needs it.

- [ ] **Step 4: Run** the verify command. If a present test fails
  because it expected a camel-case *value* from the node route, change
  that expectation to the stored spelling and list each such test in
  the commit message. A failing workbench test (`query-*`, `prolog-*`)
  means the change reached too far: result rows are not this task's
  (design 5.5, GH #578).

- [ ] **Step 5: Commit**; message
  `gui: a symbol among a node's values is written as stored (#553)`.

---

### Task 4: `nodes` lists, finds an id, and reads a step at a time

**Files:**
- Create: `gui/find.lisp`, `tests/gui/find-tests.lisp`
- Modify: `gui/api.lisp` (`api-graph-nodes` and its helpers move to
  `find.lisp`), `gui/server.lisp` (capabilities), `graph-db.asd`,
  `tests/gui/suite.lisp` (the second fixture)

**Interfaces:**
- Consumes: `%vertex-brief`, `%request-names`, `%value-text`.
- Produces:
  - `*read-step*`, a `defparameter`, 10000: the most nodes one request
    reads. `GET api/capabilities` gains `readStep` with its value.
  - `GET nodes` as design 5.1, but for the index (Task 5): parameters
    `type`, `slot`, `op`, `value`, `limit`, `after`, `names`; answer
    fields `type`, `nodes`, `truncated`, `how`, `read`, `of`, `next`.
  - Errors, in the present contract (`gui-error`): 400 `missing-type`
    (no `type` and `value` is not 32 hex digits), 404 `unknown-type`,
    400 `unknown-slot` (a `slot` the type lacks), 400 `bad-op` (not
    `starts`, `contains`, `is`), 400 `malformed-after`.
  - `(%walk-type graph type place fn)`: calls FN on each live vertex of
    TYPE and its subtypes after PLACE in the type index's order, until
    FN returns true; returns the place after the last vertex FN saw,
    or NIL at the end. A place names a type id, the id last read and
    how many ids were passed (design 5.1, "next"). Task 5 does not use
    it; Task 7 writes its own for an adjacency list.
  - `(%encode-place search place)` and `(%decode-place search string)`:
    a place as a string of `[A-Za-z0-9._-]` and back. SEARCH is what
    the request asked (type, slot, op, value); a string made for
    another search, or mangled, decodes to a 400 `malformed-after`.
  - `(%slot-matches-p node slots op needle)` returns the first of
    SLOTS whose `%value-text` (each element's, for a list) starts
    with, contains or equals NEEDLE ignoring case, as
    `(values slot text)`, or NIL.
  - Fixture: `with-find-fixture` in `tests/gui/suite.lisp` makes a
    second graph `:gui-find-graph` with its own schema (below) and
    binds `*fixture*` to a plist of what it made; it tears down as
    `with-gui-fixture` does.

    ```lisp
    (def-vertex gui-doc ()
      ((title :type string :index t) (lang) (code :unique t)
       (pages) (shelf))
      :gui-find-graph)
    (def-vertex gui-report (gui-doc) ((author)) :gui-find-graph)
    (def-vertex gui-note () ((body)) :gui-find-graph)
    (def-index gui-doc lang :gui-find-graph)
    (def-index gui-doc pages :gui-find-graph)
    ```

    Thirty `gui-doc` nodes: titles "Doc 00" to "Doc 29", `lang`
    "en", "fr", "cy" by number mod 3, `code` "C-00" to "C-29",
    `pages` the number, `shelf` the number mod 5. Six `gui-report`
    nodes: titles "Report 0" to "Report 5", `lang` "en", `code`
    "R-0" to "R-5", `pages` 100 to 105, `shelf` 9, `author` "Ada".
    Four `gui-note` nodes with bodies "café au lait", "a&b", "50%"
    and the list `("alpha" "beta")`. (If `:index` or `:unique` is
    spelled otherwise, follow `examples/example.lisp`.) The indexes
    serve no search until Task 5: this task's tests name no indexed
    slot with `is` or `starts`, so they hold after it too.

- [ ] **Step 1: Write the failing tests** in
  `tests/gui/find-tests.lisp`. A helper `find-all (query)` follows
  `next` until it is absent and returns every node met and the last
  answer; each test that pages asserts no id is met twice.
  - `nodes-list-pages-with-next`: `type=gui-doc&limit=10`: `how` is
    "list", 10 nodes, `truncated` true, `next` present, `of` 36;
    following `next` gives 36 nodes in all (the six reports included,
    each with `type` "gui-report").
  - `nodes-rows-carry-more`: a `gui-doc` row's `more` has exactly
    `lang` and `code` (the first two slots that do not name it).
  - `nodes-by-id`: `value=` a report's id, with `type=gui-note`: `how`
    "id", one node, of type "gui-report". With no `type`: the same.
    An id of no node, and an edge's id: 200, no nodes.
  - `nodes-read-any-slot`: `type=gui-doc&op=contains&value=doc 1`:
    `how` "read", ten nodes ("Doc 10" to "Doc 19"), each with `match`
    `{slot: "title", value: "Doc 1x"}`.
  - `nodes-read-ignores-case-and-lists`: `slot=shelf&op=is&value=3`
    finds six docs; `slot=author&op=starts&value=ADA` on
    `type=gui-report` finds six; `type=gui-note&op=is&value=BETA`
    finds the note whose body is the list.
  - `nodes-read-stops-at-its-step`: with `*read-step*` set to 8,
    `type=gui-doc&op=is&value=doc 29` (any slot): the first answer
    has `read` 8 and a `next`; following it ends with `read` 36 in
    the last answer and "Doc 29" found once.
  - `nodes-read-stops-at-its-limit`: `op=contains&value=doc&limit=5`
    answers 5 nodes and a `next` before the step is used up; all 30
    are met once by the end.
  - `nodes-value-is-decoded` (Review Focus 1): on `type=gui-note`,
    `op=contains` with `value=caf%C3%A9`, `value=a%26b` and
    `value=50%25` each find their one note.
  - `nodes-skip-the-deleted` (Review Focus 3): with `limit=10`, read
    the first page of `type=gui-doc`; delete the node the page ended
    on and one not yet met; follow `next`: neither deleted node
    appears after the deletes, no node twice, 35 met in all (the
    first page's ten and the 25 left).
  - `nodes-after-of-another-search` (Review Focus 5): the `next` of
    `type=gui-doc&limit=10` sent with `type=gui-note`, and with
    `type=gui-doc&slot=lang&op=contains&value=e`: 400
    `malformed-after`; so is `after=zzz`.
  - `nodes-error-contract`: `unknown-slot`, `bad-op`, and the two
    present errors (`missing-type`, `unknown-type`) unchanged.
  - `nodes-limit-is-capped`: `limit=5000` answers at most 200.
  - `capabilities-say-the-read-step`: `readStep` is 10000.

- [ ] **Step 2: Run** the verify command; the new tests fail.

- [ ] **Step 3: Implement.** A step runs under
  `graph-db:with-read-snapshot`, as the neighbourhood does. The walk
  goes over the type's own id and its subtypes' in a fixed order
  (`graph-db::resolve-node-type-ids` is what `map-vertices` uses),
  each type's list with `graph-db::get-type-index-list` and
  `graph-db::map-index-list`, which gives ids without reading nodes;
  ids up to the place are passed unread; a node is read with
  `graph-db:lookup-vertex` and skipped when absent or
  `graph-db::deleted-p`. `of` is the count `%type-index-counts`
  makes, summed over the type and its subtypes. A place whose id is
  no longer in the list falls back to its count.

- [ ] **Step 4: Run** the verify command. Expected: `Fail: 0`.

- [ ] **Step 5: Commit**; message
  `gui: nodes lists, finds an id and reads a step at a time (#553)`.

---

### Task 5: `nodes` through an index, and what the stats say of a type

**Files:**
- Modify: `gui/find.lisp`, `gui/api.lisp` (`%schema-summary`),
  `tests/gui/find-tests.lisp`

**Interfaces:**
- Consumes: Task 4's fixture, `%encode-place`, `%decode-place`,
  `%naming-slots`.
- Produces:
  - `(%serving-index graph class slot op value)` returns NIL, or
    `(values kind thing)`: `:ordered` and the slot index, or `:unique`
    and the class's name, by design 5.1's test: an ordered index whose
    first slot is SLOT, the class's own or inherited
    (`graph-db::class-secondary-index-descriptors`), for `is`, and for
    `starts` when VALUE is a string and the index's first
    canonicalizer is NIL; a unique constraint on that one slot
    (`graph-db::class-unique-slots`), not scoped to an origin, for
    `is`.
  - `(%served-slots graph class)` returns an alist of slot name and
    `"ordered"` or `"unique"`: the slots `%serving-index` would serve
    for `is`.
  - `nodes` answers `how` "index" and `indexedBy` when
    `%serving-index` is true, paged as design 5.1 says; `read` counts
    the index's entries passed over.
  - The stats' `schema.vertexTypes` entries gain `served`
    (`{slot: kind}`) and `namedBy` (a list of slot names, empty for
    `:first-text`).

- [ ] **Step 1: Write the failing tests:**
  - `nodes-index-is`: `type=gui-doc&slot=lang&op=is&value=cy`: `how`
    "index", `indexedBy` "lang", ten nodes, no `next`.
  - `nodes-index-is-pages` : `slot=lang&op=is&value=en&limit=4`:
    sixteen nodes in all over four pages (ten docs, six reports),
    none twice.
  - `nodes-index-starts`: `slot=title&op=starts&value=Doc 2`: `how`
    "index", ten nodes, in the index's order ("Doc 20" first).
  - `nodes-index-starts-is-exact-case`: `value=doc 2` finds none
    (the index matches as declared).
  - `nodes-index-contains-is-a-read`: `slot=title&op=contains&value=oc
    2`: `how` "read", ten nodes.
  - `nodes-index-of-an-ancestor` (Review Focus 4):
    `type=gui-report&slot=lang&op=is&value=en`: `how` "index", six
    nodes, every one a "gui-report".
  - `nodes-unique-is`: `slot=code&op=is&value=C-07`: `how` "index",
    one node, "Doc 07"; `value=no-such`: none.
  - `nodes-index-number`: an indexed integer slot is found by its
    digits: `slot=pages&op=is&value=7`: `how` "index", "Doc 07".
  - `nodes-index-skips-the-deleted`: delete "Doc 20"; `title` starts
    "Doc 2" finds nine.
  - `stats-say-what-serves-a-type`: `gui-doc`'s entry has `served`
    with `title`, `lang` and `pages` "ordered" and `code` "unique";
    `gui-report`'s has the same four (inherited); `gui-note`'s is
    empty. `namedBy` is `["title"]` for `gui-doc` and `[]` for
    `gui-note`.

- [ ] **Step 2: Run** the verify command; the new tests fail.

- [ ] **Step 3: Implement.** The ordered walk is `graph-db::ix-map`
  with START and END each a one-element tuple, canonicalized as
  `graph-db:map-index` canonicalizes its bounds; for `starts`, END is
  the value with the highest character appended, and each hit's own
  first component is checked to begin with the value. `ix-map` gives
  a key and an id without reading the node; entries up to the place
  are passed unread; a node is read, skipped when absent, deleted or
  not of the type asked (`typep`), and the walk leaves by
  `return-from` at `limit` hits or `*read-step*` entries. A slot
  index not yet created (`gethash` of owner and slots in
  `graph-db::secondary-indexes` is NIL) has no entries. The value is
  tried as a string and, when `parse-integer` takes all of it, as
  that integer, the two walks one after the other in one search. The
  unique lookup is `graph-db:unique-lookup`.

- [ ] **Step 4: Run** the verify command. Expected: `Fail: 0`.

- [ ] **Step 5: Commit**; message
  `gui: nodes through an index, paged; the stats say what serves a
  type (#553)`.

---

### Task 6: The node route counts edges by kind; the neighbourhood says its total

**Files:**
- Create: `gui/walk.lisp`, `tests/gui/walk-tests.lisp`
- Modify: `gui/api.lisp` (`api-graph-node`,
  `api-graph-neighborhood`), `graph-db.asd`

**Interfaces:**
- Consumes: `%vertex-brief`, `%request-names`.
- Produces:
  - `(%edge-kind-counts graph vertex)` returns a list of
    `(direction type-symbol count)`, `direction` `:out` or `:in`, one
    for each edge type the vertex has live edges of, sorted by
    direction (`out` first) then type name.
  - `node/:id` for a vertex gains `name` and `edges`
    (`[{direction, type, count}]`, `direction` "out" or "in");
    `inEdgeCount` and `outEdgeCount` are the sums. For an edge it
    gains `fromNode` and `toNode`, briefs.
  - `neighborhood/:id` gains `total` (the two sums added);
    `truncated` is `total > limit`; it reads no more than `limit`
    edges.

- [ ] **Step 1: Write the failing tests** (the present fixture, whose
  one edge type is `gui-visited`):
  - `node-counts-edges-by-kind`: Alice: `edges` is
    `[{direction "out", type "gui-visited", count 2}]`; Paris:
    `[{direction "in", type "gui-visited", count 2}]`; sums unchanged
    (`outEdgeCount` 2, `inEdgeCount` 0 for Alice).
  - `node-counts-follow-a-delete`: delete Alice's edge to Tokyo:
    Alice's count is 1 and `outEdgeCount` 1.
  - `node-has-a-name`: Alice's `name` is "Alice"; with
    `?names=gui-person:age` it is "34".
  - `edge-ends-are-briefs`: an edge's `fromNode.name` is "Alice" and
    `toNode.name` "Paris"; `from` and `to` are still the ids.
  - `neighborhood-says-its-total`: Alice, `limit=1`: one edge,
    `truncated` true, `total` 2. With no limit: `total` 2,
    `truncated` false.

- [ ] **Step 2: Run** the verify command; the new tests fail.

- [ ] **Step 3: Implement.** Count first from the adjacency index:
  for each edge type id of the schema, the key
  `(graph-db::make-ve-key :id (graph-db::id vertex) :type-id tid)`,
  `graph-db::lookup-ve-out-index-list` and `-in-`, and the ids
  counted with `graph-db::map-index-list`, no edge read. If
  `node-counts-follow-a-delete` fails that way, count with
  `graph-db:map-edges` over `:vertex` and `:direction` without
  collecting, and say in the report which it is: the bench then
  prices it. The neighbourhood stops reading at `limit` edges
  (`map-edges` left by `return-from`), out edges first as now.

- [ ] **Step 4: Run** the verify command. Expected: `Fail: 0`.

- [ ] **Step 5: Commit**; message
  `gui: a node's edges counted by kind; a neighbourhood's total
  (#553)`.

---

### Task 7: `neighbors` and `briefs`

**Files:**
- Modify: `gui/walk.lisp`, `gui/server.lisp` (two routes),
  `tests/gui/walk-tests.lisp`

**Interfaces:**
- Consumes: `%edge-kind-counts`, `%vertex-brief`, `%request-names`,
  `%parse-node-id`, `%encode-place`, `%decode-place`.
- Produces:
  - `GET /api/graphs/:name/neighbors/:id` (design 5.3): parameters
    `type`, `direction`, `limit` (default 20, 100 at the most),
    `after`, `names`; answer `nodes` (briefs with `more`), `edges`
    (`{id, type, from, to}`), `count`, `next`. Errors: 400
    `malformed-id`, 404 `unknown-node` (no such vertex, or an edge's
    id), 400 `missing-type`, 404 `unknown-type` (not an edge type),
    400 `bad-direction` (not `out` or `in`), 400 `malformed-after`.
  - `GET /api/graphs/:name/briefs` (design 5.7): parameters `ids`,
    `names`; answer `nodes`. Errors: 400 `missing-ids`, 400
    `malformed-id` (any id not 32 hex digits), 400 `too-many-ids`
    (over 100).
  - Both are GETs, so the read-only rail passes them.

- [ ] **Step 1: Write the failing tests.** A helper makes a hub: one
  `gui-city` "Hub" and 45 `gui-person` nodes "V00" to "V44", each
  with a `gui-visited` edge to it.
  - `neighbors-page-by-page`: the hub,
    `type=gui-visited&direction=in`: 20 nodes, 20 edges, `count` 45,
    a `next`; following it: 45 distinct people in all, each edge's
    `to` the hub's id and its `from` the person's.
  - `neighbors-other-direction-is-empty`: `direction=out`: no nodes,
    `count` 0, no `next`.
  - `neighbors-names-and-more`: with `names=gui-person:age`, a row's
    `name` is its age's text; a row has `more`.
  - `neighbors-skip-a-deleted-edge`: delete one person's edge: 44.
  - `neighbors-error-contract`: each error above; an edge's id as
    `:id` is `unknown-node`; `type=gui-person` is `unknown-type`.
  - `neighbors-limit-is-capped`: `limit=500` answers at most 100.
  - `briefs-in-the-order-asked`: `ids=` Bob, Paris, Alice: three
    briefs in that order with their names.
  - `briefs-leave-out-what-is-not-a-vertex`: an edge's id and a
    well-formed id of nothing among them: left out, status 200.
  - `briefs-error-contract`: no `ids`; a malformed id; 101 ids.
  - `new-routes-pass-the-read-only-rail`: on a read-only server both
    answer 200.

- [ ] **Step 2: Run** the verify command; the new tests fail.

- [ ] **Step 3: Implement.** A page walks the adjacency list of the
  node and edge type (as Task 6 finds it) from the place, reads each
  edge with `graph-db:lookup-edge`, skips an absent or deleted one,
  and reads its far end with `graph-db:lookup-vertex`; under one
  `graph-db:with-read-snapshot`. A subtype of the edge type asked is
  its own list: walk the type's and its subtypes', in a fixed order.

- [ ] **Step 4: Run** the verify command. Expected: `Fail: 0`.

- [ ] **Step 5: Commit**; message
  `gui: a node's neighbours a kind and a page at a time; briefs for
  ids in hand (#553)`.

---

### Task 8: The manual and the changelog

**Files:**
- Modify: `docs/vivace-graph-v3-doc.org` (the section "The GUI
  cockpit"), `CHANGELOG.md` (under `## [Unreleased]`)

- [ ] **Step 1: The manual.** In the GUI section, where the read
  routes are described: `nodes`'s parameters and answer and its four
  ways (`how`), with the read's step and `next`; `node`'s `name`,
  `edges`, `fromNode`, `toNode`; `neighbors`; `briefs`;
  `neighborhood`'s `total`; the stats' `served` and `namedBy`;
  `readStep` in capabilities; `:names` on `start-gui` and
  `make-gui-app`; how a name is made. One example request and answer
  for `nodes` with a read. Say that a symbol among a node's values is
  written as stored, and that result rows are not (GH #578).

- [ ] **Step 2: The changelog.** Under Added: the two routes, the
  names, the search. Under Changed: a symbol among a node's values in
  the node route is its stored spelling (it was camel case), with the
  before and after of one value.

- [ ] **Step 3: Check** `grep -n "neighbors\|briefs\|readStep"
  docs/vivace-graph-v3-doc.org` finds each, and the verify command
  still ends `Fail: 0`.

- [ ] **Step 4: Commit**; message
  `docs: the explorer's routes in the manual and the changelog
  (#553)`.

The bench's full run before (after Task 1) and after (after Task 7),
the read step set from it, and the numbers written into the manual
and the unit's issue are the controller's.

---

## What the build changed (2026-12-09)

The tasks above are as planned. Building and reviewing them changed
these things, and the design document says each where it belongs:

- **Task 4:** a plain list is bounded by the read step too, and `read`
  counts every id looked up, live node or not; with no slot named a
  node is matched over its own type's slots; a place whose node is
  gone passes one id fewer than its count.
- **Task 5:** an index declared and never built has no index object
  (the registry itself is NIL until one is created); a probe the
  canonicalizer refuses is left out; probes that canonicalize alike
  are walked once; a hit is kept only when the node as read still
  carries the entry's key (`%index-hit-p`); only integers are tried
  as numbers.
- **Task 6:** the counts by kind read each edge: a deleted edge stays
  in the adjacency index until the store is compacted.
- **Task 7:** `neighbors` gives no `count`, since counting reads every
  edge of the kind and the node route has it; an edge is a row when
  `active-edge-p` keeps it; the fixture's edge type and its subtype
  are in the reviewed functor inventory.
- **How it was built:** each task by a local-agent worker from a
  brief, a second worker reviewing tasks 4, 5 and 7, the session
  checking each finding against the code, one fix-up round each, and
  a mutation check of every task's tests by the session.
- **The bench:** the first run after showed every `nodes` answer
  counting the type's ids again (250 ms a request on 400,000), a
  step walking the ids twice to its place, and the node route 40%
  slower under a read snapshot a worker had added. The count moved to
  the stats (`stored`), the walk is one pass, the snapshot went; the
  bench reopens its graph and times steps over unread nodes.
