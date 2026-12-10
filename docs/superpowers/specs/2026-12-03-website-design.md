# The vivace-graph website: design

Status: approved by Kevin, 2026-12-03, with host names removed from
the public repositories. A line marked **(Kevin)** was decided by him
in the design conversation; a line marked (Claude's call) and the
rest were proposed and approved with the whole.

## Intent

A home for vivace-graph and its public libraries that goes beyond
GitHub's READMEs. It is built now so it is ready ahead of a wider
release of the work around the engine. It hangs off the existing
chatsubolabs.com site **(Kevin)**.

## Who it is for

- **Lisp developers**, who want install steps, the manual, guides and
  an API reference **(Kevin)**.
- **AI and LLM people**, in particular those working on neuro-symbolic
  AI, ontologies and graph-based agent memory **(Kevin)**. Most of them
  write Python, not Lisp, so the site explains the ideas without
  assuming Lisp and gives them one guided way in.
- **Buyers** come later, as a separate side of the site. They are out
  of scope here **(Kevin)**.

## Positioning

Decided by Kevin, 2026-12-03, while choosing the look (#2):

- **VivaceGraph is presented first as a graph database, a Prolog
  engine and a modern expert system.** The engine reasons backward
  with compiled, tabled Prolog. It reasons forward with rules that run
  incrementally from each commit and with productions that act. It
  explains every conclusion, and enforces its ontology inside the
  transaction.
- **Its use with language models comes second:** as an agent's
  memory, and as the symbolic half of a neuro-symbolic system, where a
  model's logic runs under the engine's budgets and checks.
- **Time is not the lead.** Some research found two time axes and
  revision without loss widely shared; what sets the engine apart there
  (absence in kinds, imprecise time, derived validity) supports the
  story rather than leading it.
- **Research that is not yet in the public engine stays off the
  site** until Kevin decides where it goes.

## Goals

1. A first-time AI visitor can follow a guide and, the same day, have a
   graph memory working with their own agent **(Kevin: "try it with a
   guide")**. Target: about 15 minutes on macOS or Linux.
2. A Lisp developer finds the manual, the guides, release notes and an
   API reference for the engine and each library.
3. The core ideas (claims with source and time, revision, absence,
   rules with provenance, ontology constraints) are explained in prose
   a non-Lisp reader can follow.
4. `cl-mcp` and `cl-mcp-server` are presented as forks of Abhijit
   Rao's work (GitHub `quasi`), crediting him and saying what the forks
   add **(Kevin)**.

## Non-goals

- A buyer side, pricing, sign-ups or contact forms for products.
- A packaged binary or container that lets the guide skip installing
  Lisp. It was considered and not chosen **(Kevin)**; see Approaches.
- A stream of writing. Articles will be rare; the site is mostly
  documentation **(Kevin: "rarely, mostly docs")**.
- Comments, accounts or a forum.
- The older public repositories: graph-utils, cl-skip-list, the Kyoto
  and Tokyo Cabinet bindings, vivace-graph v1 and v2. They do not
  speak to this audience.
- Documentation for the `experiment` branch. The site shows the latest
  release only.

## Anti-goals

These would make it a failure even if it works.

- **A site that drifts from the code.** Every documentation page is
  built from a file in its repository at a release tag, never from a
  hand copy (accepted by Kevin with the site map). This is the
  repository's own rule, docs travel with code, applied to the site.
- **A private project's name or plans on a public page.** The
  engine's design specs under `docs/superpowers/` and several older
  design docs name a private consumer; they are not user docs and stay
  off the site. The build checks for this (see Checks).
- **A host name of Kevin's machines in a public repository.** They
  are removed at source now rather than filtered by the site later
  **(Kevin, 2026-12-03)**; see Host names.
- **A site that phones home.** No third-party analytics, fonts, CDNs
  or search services; the web server's own logs are enough.

## Constraints and current state

Measured on 2026-12-03.

- **The parent site.** chatsubolabs.com is WordPress (OnePress theme)
  on Apache, on a web server Kevin runs; its configuration is recorded
  in the private infra repository. Its "Selected Work" section has a
  VivaceGraph card that still describes v2 ("a full graph database,
  RDF store, and Prolog implementation") and links to GitHub.
- **Self-hosted.** The site is served by that same web server; no
  hosted service.
- **Doc sources.** The engine's manual is
  `docs/vivace-graph-v3-doc.org`: Org, about 7,700 lines, four parts.
  The engine's other user docs (`docs/rules.md`, `docs/time-travel.md`,
  `docs/guarded-query.md`, `docs/architecture.md` with its SVG
  figures, `examples/`) and every library's docs are Markdown.
  `cl-mcp-server`'s docs follow a tutorials / how-to / reference /
  explanation layout.
- **Private names in user docs.** The manual, `README.md` and
  `docs/rules.md` name no private consumer. They, cl-llm's docs and
  cl-mcp-server's (which ships blackboard tools and a how-to for them)
  do mention the blackboard and link to its private repository, and
  use host names such as a benchmark host's as examples.
- **Host names in the public repositories:** about 80 files. In
  vivace-graph, 32 design notes and plans, 24 benchmark reports (some
  with a host in the file name), 6 user docs including the manual and
  the CHANGELOG, and 3 code comments; in cl-llm, 14 files; in
  vivace-cabinet, 4 design notes. The perf suite writes the machine's
  name into every report and baseline file name (`perf-host` in
  `tests/perf/suite.lisp`), so the names would come back.
- **Releases.** Only vivace-graph has release tags: `v5.1.0` (on
  `master`, 2026-11-18) is the latest, and `experiment` is about 100
  commits ahead of it. cl-llm, cl-temporal-extent, vivace-cabinet,
  cl-mcp and cl-mcp-server have no tags; cl-llm declares version 0.1.0
  and cl-temporal-extent 0.5.0.
- **The site cannot build on `v5.1.0`.** cl-llm's memory server calls
  `open-graph ... :if-not-closed` (`agent/mcp/config.lisp`), which
  exists only after that tag, and cl-llm's CI tests against
  `experiment` alone. `docs/architecture.md` and its figures also
  arrived after the tag. Cutting a release means the full validation
  matrix (`docs/ci.md`, "Cutting a release").
- **Not in Quicklisp.** None of graph-db, cl-llm, cl-temporal-extent
  or cl-mcp is in the Quicklisp dist, so today a newcomer clones each
  into `local-projects`. cl-llm's README says `(ql:quickload :cl-llm)`
  without saying so.
- **The guide's target.** cl-llm serves its agent memory as an MCP
  server directly (`docs/agent-memory.md`, "The memory as an MCP
  server"): `claude mcp add ... scripts/run-memory-mcp.sh`, with
  `CL_LLM_MEMORY_QUERY_TOOL=1` adding the guarded Prolog tool. Its docs
  are written against the engine's `experiment` branch.
- **A dependency outside these repositories.** The memory server
  loads cl-mcp, which loads `opsis/conditions` from Abhijit Rao's
  `quasi/opsis`. opsis has no LICENSE file (its `.asd` says MIT), no
  tags, and is not in Quicklisp. It is to be forked under kraison
  (below).
- **Licences.** vivace-graph's and cl-temporal-extent's LICENSE is
  MIT with an X11-style clause against promoting the software with
  the copyright holder's name, which Kevin keeps **(Kevin,
  2026-12-03)**. GitHub cannot name it and shows it as unidentified;
  the system definitions and READMEs now state it, and the site's
  pages say the same. vivace-cabinet is plain MIT. cl-mcp gained an MIT
  LICENSE naming Abhijit Rao and Kevin Raison on 2026-12-03 (550734a),
  and both forks' READMEs now credit him.
- **Docstrings.** In an image of the engine from September 2026, 266
  of the `graph-db` package's 567 exported functions and macros (47%)
  and 16 of its 77 exported classes have a docstring.
- **Kevin's working rules** that bind the build: UI work is staged as
  a clickable mockup first; Lisp stays within 80 columns; the site's
  source is committed, never left in a working tree.

## Approaches

Considered on 2026-12-03:

1. **A static site built from the repositories with Hugo.** A build
   script fetches each repository at its release tag, collects the doc
   files and hands them to Hugo, which reads Org and Markdown. Hugo is
   one program, and its documentation themes bring search, navigation
   and code highlighting. Costs: a second tool beside WordPress, theme
   work so it feels part of Chatsubo Labs, and Hugo's Org reader covers
   most of Org but not all, so the manual may need small fixes.
   **Chosen (Kevin).**
2. **The same pipeline with a generator written in Common Lisp.** A
   good signal to the Lisp audience and no outside tool, but a project
   of its own (weeks, not days), with search, navigation, highlighting
   and an Org reader to build and keep. The API reference generator
   below would carry over unchanged if this is revisited.
3. **Pages written in WordPress.** Nothing new to host, but every doc
   page is a hand copy that drifts, and WordPress has little docs
   navigation or code highlighting. Ruled out.

GitHub Pages was dropped: it cannot sit under a path on
chatsubolabs.com, and the work is self-hosted.

For the first visit of an AI visitor there were three options: read
and follow; **a guide to try it (chosen, Kevin)**; or a packaged
binary or container that needs nothing installed. The last reaches
the most people but is new engineering, and was not chosen.

## The design

### Address

`https://www.chatsubolabs.com/vivace-graph/`, served by an Apache
`Alias` on the existing virtual host, beside WordPress. A subdomain
was the alternative; it would be simpler to move later, but a path
keeps whatever search ranking the site earns with the domain that also
presents Chatsubo Labs. Either can redirect later.

### Site map

Accepted by Kevin on 2026-12-03.

| Page | What it holds | Source |
|---|---|---|
| Home | Why symbolic agent memory, in one paragraph; three ways in: Try it, Concepts, Docs | written for the site |
| Try it | The 15-minute guide | written for the site; its commands come from the guide script (below) |
| Concepts | The ideas, without Lisp | written for the site |
| Docs | The engine manual; rules; time travel; guarded queries; architecture and its figures; examples | vivace-graph at its tag |
| API reference | Exported functions, macros and classes per package | generated from the image at the tag |
| Libraries | One page each: cl-llm (agent memory), cl-temporal-extent, vivace-cabinet, cl-mcp, cl-mcp-server | each repository at its tag |
| News | Release notes and the occasional article | each CHANGELOG at its tag; articles written for the site |

### The site's repository

The site gets a public repository of its own, `kraison/vivace-graph-site`
(Claude's call), holding:

- the Hugo configuration and the theme;
- the pages written for the site (Home, Try it, Concepts, articles);
- a **manifest**: for each repository, its URL, the tag to build from
  (or a commit, for a dependency with no tags), and which of its files
  become which pages;
- the build script, the API reference generator and the guide script.

Nothing from another repository is copied into it by hand.

### The build

1. For each manifest entry, fetch the repository at its tag into a
   scratch directory.
2. Copy the mapped files into Hugo's content tree, adding front matter
   (title, section, weight). Relative links between docs are rewritten
   to site URLs; a link to a file the site does not publish becomes a
   link to that file on GitHub at the tag.
3. Generate the API reference (below).
4. Generate release notes from each `CHANGELOG.md` at its tag.
5. Run Hugo and the checks. The output is one static directory.
6. Deploy (below).

Building the same manifest twice gives the same site.

### The API reference

A Lisp script, run in a fresh SBCL per repository with that tag's
systems loaded, writes one Markdown page per exported package: each
external function, macro, generic function and class, with its
arglist and docstring. A symbol without a docstring is listed with its
arglist only. With about half of the engine's exports documented,
filling the rest is follow-up work in the engine; the reference should
make the gap visible, not hide it.

### The Try it guide

> **Replaced on 2026-12-03** by the written pages' design,
> `docs/superpowers/specs/2026-12-03-written-pages-design.md` in
> kraison/vivace-graph-site (Kevin's decisions on
> kraison/vivace-graph-site#3). The guide is now three parts: the
> graph, rules that act, and agent memory. Its check runs on GitHub's
> hosted runner. The text below is the original.

The steps, for macOS and Linux:

1. Install SBCL.
2. Install Quicklisp.
3. Fetch the libraries at the pinned tags into `local-projects`.
4. Add the memory to the agent: one `claude mcp add` line, and the
   equivalent for other MCP clients.
5. A short scripted conversation to paste in.

The conversation shows what a vector store alone does not: the agent
replaces a belief and still answers what it believed before; it
records "I looked and found nothing" as a fact in its own right; and
it answers a Prolog query over its memory through the guarded query
tool.

The guide pins a pair of engine and cl-llm tags known to work
together. A **guide script** holds the guide's commands; the page
shows them and a check runs them in a fresh Linux environment, so the
page and the check cannot disagree. The check runs on every new tag
of either repository before the manifest moves to it.

### Concepts

> **Replaced on 2026-12-03** by the same design. The Concepts pages
> are seven, in the positioning's order: the graph, rules, explanations,
> the ontology, claims, time, and working with a model.

Pages written for the site and reviewed by Kevin: claims (subject,
relation, object, producer, standing and two time axes); revision and
supersession; the kinds of absence; rules, backward and forward, with
provenance; ontology constraints; vector search beside the symbols;
time travel. Each ends with links to the manual section and the cl-llm
document that covers it.

### Libraries

Each library's page is built from its README and doc files at its
tag. The cl-mcp and cl-mcp-server pages open with a notice that they
are forks of Abhijit Rao's originals, linking them, and what the forks
add; both READMEs carry the same notice since 2026-12-03.

### Look

Mockups of Home, a Docs page and the Try it page, clickable in a
browser, come before any theme work; Kevin picks. The site should feel
related to chatsubolabs.com (its name and palette) while working as a
docs site: client-side search, a docs sidebar, code highlighting with
a copy button, dark mode, and fonts and scripts served from the site
itself.

**Kevin chose mockup E on 2026-12-03** (vivace-graph-site
`mockups/e-loop.html`, ce27489). It has:

- a serif text face, with the Neuropol wordmark that chatsubolabs.com
  uses;
- a light default and a dark mode;
- the headline "An expert system with a graph database inside";
- as its opening picture, the five-step loop between a language model
  and the engine: propose, check, a fact arrives, fire forward, say
  why.

### Deploy

The build output is copied over SSH into a directory on the web
server that the `Alias` serves; that server is the one already
serving chatsubolabs.com, not one under migration. One command builds
and deploys from the manifest. The Apache change and the directory
are recorded in the infra repository's notes for that host. The
builder prepares both, and the change to the live virtual host is
applied on Kevin's go-ahead (Claude's call).

The same command then writes the engine's GitHub wiki Home from a
template in the site's repository and pushes it when it changed, so
the wiki names the release the site was built from and points to the
site (**Kevin**, 2026-12-09, kraison/vivace-graph-site#9).

On chatsubolabs.com, two edits in WordPress: a menu link to the site,
and the VivaceGraph card in Selected Work rewritten to describe v5 and
link to the site. These need the WordPress admin, so Kevin makes them;
the new card text is drafted for him.

### Checks

- No page contains a private consumer's name or a host name (a word
  list kept outside the public repository and passed to the build).
  The word "blackboard" is not on it **(Kevin)**.
- No link to a private repository; one found is fixed at its source,
  as text without the link, before the tag (Claude's call).
- No broken internal links.
- The guide script passes on the pinned tags.

### Host names

Every host name of Kevin's machines leaves the public repositories
(vivace-graph, cl-llm, cl-temporal-extent, vivace-cabinet, cl-mcp,
cl-mcp-server): user docs, CHANGELOGs, design notes and plans,
benchmark reports and their file names, and code comments **(Kevin)**.

- Each machine gets a neutral alias that says what it is (for example
  `x86-linux-1`, `m3-mac-1`); the alias-to-host table is kept in the
  private infra repository, not here.
- `perf-host` reports the alias, read from the environment or a file
  outside the repository, and falls back to a neutral default, never
  to `machine-instance`. Existing baselines are renamed to their
  aliases so `check-perf` still finds them.
- A check fails when a host name is added to a public repository.
- Git history is left as it is.

The private consumer's name stays where Kevin's 2026-08-20 ruling
left it, in the older design docs, which the site does not publish.

### Before launch

- A first tagged release of each library the site documents.
- Done 2026-12-03: cl-mcp's LICENSE and the fork notices in both
  forks' READMEs.
- Done 2026-12-03 (#526): each licence stated where it is declared,
  with vivace-cabinet's LICENSE in a form GitHub identifies as MIT;
  opsis forked under kraison with an MIT LICENSE naming Abhijit Rao,
  credited as cl-mcp is, and tagged `v0.1.0`; cl-llm's README install
  section says what to clone.

## Decided after the builder check (Kevin, 2026-12-03)

1. **The next engine release waits for the current work on
   `experiment` to settle;** Kevin will cut it as soon as he can. The
   public site goes live from that release's tag, not from `v5.1.0`.
2. **opsis is forked under kraison** with a LICENSE, and the guide
   pins the fork.
3. **The site goes live in stages:** Home, Concepts, Docs and
   Libraries with the engine release; Try it once its check passes on
   the pinned versions.

## Order of the work

Proposed: nothing below waits for the release except going live.

- **Now:** the site's repository; the mockups and, once Kevin picks,
  the theme; the pages written for the site; the build, the manifest
  and the API reference generator; the guide script and its check;
  the LICENSE fixes; the opsis fork; the host names removed; the
  Apache change, prepared. The
  build runs against `experiment` and is previewed locally; nothing is
  deployed.
- **At the engine release:** tag cl-llm, cl-temporal-extent,
  vivace-cabinet, cl-mcp, cl-mcp-server and opsis at commits that work
  with it; move the manifest to those tags; go live with stage one.
- **After:** Try it goes live when its check passes on the tags.

### Later, not in this unit

- Listing the libraries on Ultralisp or in Quicklisp, which would make
  step 3 of the guide a single line.
- Filling the engine's missing docstrings.
- The buyer side.

## Success

- A stranger on macOS or Linux follows Try it and has a working memory
  in their MCP client in about 15 minutes; the guide's check passes on
  the pinned tags.
- Every documentation page traces to a file at a tag; rebuilding from
  the manifest reproduces the site.
- The checks pass on every build.

## Left to the builder

- The Hugo theme, within the Look section's requirements.
- Fixes for whatever of the manual Hugo's Org reader renders badly.
- Where the build runs, and whether by hand or from CI.
- URL scheme inside the site, and the search tool.
- The environment the guide's check runs in.
