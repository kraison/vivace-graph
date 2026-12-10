// Copying (design 3.4, GH #582): "Copy id" and "Copy address" put
// text on the clipboard and a line says so for a moment.  A page
// served over plain http, or a frame without the permission, has no
// clipboard to write: the older way is tried, and where that fails
// too the line holds the text in a field, selected, for the person's
// own copy, until it is dismissed.

const SHOWN_MS = 1400;

export function createClip({ toastEl }) {
  let timer = null;

  function say(text) {
    toastEl.textContent = text;
    toastEl.classList.remove("by-hand");
    toastEl.hidden = false;
    clearTimeout(timer);
    timer = setTimeout(() => { toastEl.hidden = true; }, SHOWN_MS);
  }

  // Nothing could copy: the text in a field, with the keyboard on
  // it and all of it selected, and a button that puts it away.
  function byHand(text) {
    clearTimeout(timer);
    toastEl.textContent = "";
    toastEl.classList.add("by-hand");
    const field = document.createElement("input");
    field.type = "text";
    field.readOnly = true;
    field.value = text;
    field.size = Math.min(text.length, 48);
    field.setAttribute("aria-label", "Copy this by hand");
    const close = document.createElement("button");
    close.type = "button";
    close.className = "icon";
    close.textContent = "×";
    close.setAttribute("aria-label", "Dismiss");
    close.addEventListener("click", () => { toastEl.hidden = true; });
    toastEl.append(field, close);
    toastEl.hidden = false;
    field.focus();
    field.select();
  }

  // document.execCommand: deprecated, and the one way left without
  // a secure context.
  function older(text) {
    const area = document.createElement("textarea");
    area.value = text;
    area.setAttribute("readonly", "");
    area.className = "off-page";
    document.body.appendChild(area);
    area.select();
    let done = false;
    try {
      done = document.execCommand("copy");
    } catch {
      done = false;
    }
    area.remove();
    return done;
  }

  // WHAT is what was copied, for the line: "Id", "Address".
  async function copy(text, what) {
    let done = false;
    try {
      await navigator.clipboard.writeText(text);
      done = true;
    } catch {
      done = older(text);
    }
    if (done) say(`${what} copied`);
    else byHand(text);
  }

  return { copy };
}
