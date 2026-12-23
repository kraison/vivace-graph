# A rule makes the thing it concludes about

Design for GH #649. Approved by Kevin, 2026-12-23.

## 1. Why

Some rules conclude about a thing that is not there yet: an incident
opened on a machine, an action proposed. People then add decisions and
notes to that thing, so it must be a node from the conclusion's first
moment, and the same rule concluding again must find the same node.

Today a rule cannot do it. A conclusion that links to a thing with no
node is refused (`:link-endpoint`). A unary or property conclusion is
stored under the thing's key alone, with no edge. And a rule's text has
no way to build a key out of what its body found.

Decided already (Kevin, 2026-12-19, on #649): the engine makes the node,
in the rule's own write, not the consumer in a second one.

## 2. What a rule says

The head spells the key of the thing it makes, with `thing-key`:

    head: (claim ?c fact "incident" (thing-key "disk-full" ?m)
                 "open" nil nil)
    body: (claim ?p fact "machine" ?m "disk" "state" "full")

For the machine `m-17` this concludes that the incident
`disk-full/m-17` is open, and makes that incident if there is none.

- **An end spelled with `thing-key` is a thing the rule makes.** An end
  that is a plain variable or a string is a thing the rule expects to
  find, and one with no node is treated as today. So a mistaken rule
  cannot fill the store with things nobody meant.
- **`(thing-key PART...)`** takes strings and variables the body binds,
  one or more. `(thing-key ?m)` makes the thing whose key is `?m`.
- **The spelling:** the parts joined by `/`. In every part but the last,
  `%` and `/` are written `%25` and `%2F`; the last is as it is. So a
  key reads plainly, a thing's own key may hold a `/`, and two
  different lists of the same number of parts never give one key.
- It stands only in a head, at the subject's key or the object's.

## 3. Who makes the node

A consumer registers one function per namespace, because only it knows
the class and whether the write is allowed:

    (register-thing-maker :incident function)
    function: (graph namespace key) => the node

- The engine looks for the node first and calls the maker only when
  there is none, inside the rule's transaction, just before it writes
  the conclusion. The conclusion's edge to its thing is made as for any
  claim.
- **The maker makes the node and nothing else.** A claim it wrote would
  be missed by the forward step, which does not hear its own commits.
  A fact about the new thing is another rule's conclusion.
- **It takes no lock a writer holds while committing,** since a commit
  may run the forward step on its own thread.
- **A node is never deleted by a rule.** When the conclusion ends, or
  the rule is retired, the thing stays; a later conclusion finds it.

## 4. What goes wrong, and what happens

Each refuses the run as rule refusals do: nothing is written, and the
report says why.

| Case | Refusal |
|---|---|
| No maker for the namespace | `:thing-maker`, naming the namespace |
| The maker signals, returns something that is not that thing, or makes it in a transaction of its own | `:thing-maker`, with its text |
| A part that is not a string, an integer or a namespace, or an empty key | `:rule` |
| `thing-key` in a rule that reads its own conclusions | at compile |

The last could make things from things without end, so it is not
allowed until something needs it. The check follows claim goals at any
nesting; it cannot see a body that finds the made nodes themselves,
which makes one more generation at each run (review, 2026-12-23).

**Two writers making the same thing at once.** A source's key is unique,
so the second commit fails. That is not the rule's fault, and in a
forward step the conclusion would be lost until the next full run. The
run is tried again and finds the node; after three tries it is refused.

## 5. Where it touches the engine

- **Compile** (`rules/compile.lisp`, `query/guard.lisp`): `thing-key` is
  admitted in rule text alone, as `now` is, and checked in the head.
- **Both places a run constructs a conclusion** (`%reconcile-claims` and
  `%round-delta`, `rules/run.lisp`), through one function. It remembers
  each thing found or made in the transaction, so a thing with many
  conclusions is looked up once.
- **Re-deriving one conclusion.** When a premise is lost the engine
  binds the head's variables from the stored key and runs the body for
  that conclusion alone (`%head-goals`). A `thing-key` is split back
  into its parts, so this stays a small read and not a full run.
- **The report** counts the nodes made.
- No stored record changes: a rule is stored as text already.

## 6. Approaches

1. **The head spells the key, and that says what is made (chosen
   here).** One construct answers both questions. Its cost is one new
   word in a rule's head.
2. **A list on the rule of the namespaces it makes, and a body goal
   that joins strings.** It needs a new slot on every stored rule, the
   list and the head can disagree, and a joined string cannot be split
   back, so losing a premise would cost a full run.
3. **Any rule makes any thing whose namespace has a maker.** Nothing to
   declare, but a rule with a wrong variable quietly makes things, and
   the key must still be built somehow.

## 7. Not in this unit

- One rule still concludes one fact. A consumer whose incident has an
  `open` fact, an `about` link and a severity writes three rules with
  one body, and each spells the same key. What that costs is measured
  where such a consumer is built.
- `thing-key` in a rule's body, or in a query.
- A conclusion stored before this, with a key and no node: its consumer
  makes the node and runs `link-claim-endpoints`.

## 8. How it is judged

- **Tests:** each way into the write, for a unary, a property and a link
  conclusion, with the made thing as subject and as object: `run-rule`,
  `run-rules`, a forward step, a lost premise, a merging rule, a
  `:stated` rule, and a rule that shares a recursive stratum. Then a
  conclusion that ends and returns, a retired rule, two writers at once,
  a retried transaction, and every row of section 4. Forward and full
  runs must leave the same nodes.
- **Cost:** the rules bench, before and after by turns. Rules that make
  nothing must cost what they do now. New case: a rule making 20,000
  things, against the same conclusions over things already there.
- The rules, spacetime and main suites on SBCL, and the coverage of the
  changed lines. ECL and CCL as this repository's rules have them.
