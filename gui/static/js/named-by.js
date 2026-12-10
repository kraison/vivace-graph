// "Named by" (design 4, GH #581): the slots a type's nodes are named
// by, as tick boxes under Find's form.  The ticked ones are the
// person's choice for the type in this browser (names.js), else the
// type's default as the stats give it (namedBy).  A change is kept
// at once and ONRENAMED(typeName) told, so everything is renamed.

function el(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text !== undefined) node.textContent = text;
  return node;
}

export function createNamedBy({ buttonEl, popEl, names, onRenamed }) {
  let graph = null;
  let type = null;       // the stats' entry for the type in Find

  const slotsOf = () => type.allSlots || type.slots || [];

  // What names the type now.  A kept slot the type lacks counts for
  // nothing: the server ignores it too.
  function naming() {
    const all = slotsOf();
    const chosen = (names.chosen(graph, type.name) || [])
      .filter((slot) => all.includes(slot));
    return chosen.length > 0 ? chosen : (type.namedBy || []);
  }

  function label() {
    buttonEl.textContent = type
      ? `${naming().join(", ") || "its first text"} ▾` : "";
  }

  // SLOTS is the new choice; an empty one, or null, forgets it.
  // The boxes are made again, so the keyboard is put back on what
  // was pressed: AGAIN finds it among the new ones.
  function choose(slots, again) {
    names.set(graph, type.name, slots);
    label();
    render();
    const pressed = again();
    if (pressed) pressed.focus();
    onRenamed(type.name);
  }

  const boxOf = (slot) => Array.from(popEl.querySelectorAll("input"))
    .find((box) => box.dataset.slot === slot);

  function render() {
    popEl.textContent = "";
    if (!type) return;
    const now = naming();
    popEl.appendChild(el("div", "dim",
      `Name a ${type.name} by these slots, in the order ticked:`));
    for (const slot of slotsOf()) {
      const line = el("label");
      const box = el("input");
      box.type = "checkbox";
      box.dataset.slot = slot;
      box.checked = now.includes(slot);
      // Ticking adds the slot at the end; the first change starts
      // from what was ticked.
      box.addEventListener("change", () => {
        choose(box.checked ? now.concat([slot])
               : now.filter((s) => s !== slot), () => boxOf(slot));
      });
      line.append(box, ` ${slot}`);
      popEl.appendChild(line);
    }
    if (now.length === 0) {
      popEl.appendChild(el("div", "dim",
        `None is ticked: a ${type.name} is named by its first slot ` +
        "that holds text."));
    }
    const acts = el("div", "acts");
    const reset = el("button", null, "Use the default");
    reset.type = "button";
    reset.id = "named-default";
    reset.addEventListener("click", () => choose(
      null, () => popEl.querySelector("#named-default")));
    const done = el("button", null, "Done");
    done.type = "button";
    done.id = "named-done";
    done.addEventListener("click", () => { popEl.hidden = true; });
    acts.append(reset, done);
    popEl.appendChild(acts);
  }

  // The type picked in Find changed, or its entry did; null for none.
  function show(graphName, entry) {
    graph = graphName;
    type = entry;
    popEl.hidden = true;
    buttonEl.parentNode.hidden = !entry;
    label();
  }

  buttonEl.addEventListener("click", () => {
    if (!type) return;
    popEl.hidden = !popEl.hidden;
    if (!popEl.hidden) render();
  });

  return { show };
}
