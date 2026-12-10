// Copying (design 3.4, GH #582): "Copy id" and "Copy address" put
// text on the clipboard and a line says so for a moment.  A page
// served over plain http, or a frame without the permission, has no
// clipboard to write: the older way is tried, and where that fails
// too the line shows the text itself, to be copied by hand, until
// it is clicked.

const SHOWN_MS = 1400;

export function createClip({ toastEl }) {
  let timer = null;

  function say(text, stays) {
    toastEl.textContent = text;
    toastEl.classList.toggle("by-hand", Boolean(stays));
    toastEl.hidden = false;
    clearTimeout(timer);
    if (!stays) {
      timer = setTimeout(() => { toastEl.hidden = true; }, SHOWN_MS);
    }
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
    else say(text, true);
  }

  toastEl.addEventListener("click", () => { toastEl.hidden = true; });

  return { copy };
}
