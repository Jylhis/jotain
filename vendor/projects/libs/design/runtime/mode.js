// Mode, contrast and density runtime helper (Jylhis.mode, Jylhis.contrast,
// Jylhis.density). No dependencies, no network. Choices are remembered in
// localStorage (every access is guarded) and the helper follows
// prefers-color-scheme and prefers-contrast until a choice is made.
// A page that already writes data-mode, data-contrast or data-density keeps
// that attribute until the matching set() call.
const KEY_MODE = "jylhis-mode";
const KEY_CONTRAST = "jylhis-contrast";
const KEY_DENSITY = "jylhis-density";

const doc = typeof document === "undefined" ? null : document.documentElement;
const win = typeof window === "undefined" ? null : window;

const read = (key) => {
  try {
    return win.localStorage.getItem(key);
  } catch {
    return null;
  }
};
const write = (key, value) => {
  try {
    if (value === null) win.localStorage.removeItem(key);
    else win.localStorage.setItem(key, value);
  } catch {
    // Storage blocked: the choice lasts for this page only.
  }
};
const query = (q) =>
  win && win.matchMedia ? win.matchMedia(q) : { matches: false, addEventListener() {} };
const listen = (mql, fn) => {
  if (mql.addEventListener) mql.addEventListener("change", fn);
  else if (mql.addListener) mql.addListener(fn);
};

const dark = query("(prefers-color-scheme: dark)");
const more = query("(prefers-contrast: more)");

// A fixed attribute set by the page is left alone until set() is called.
const preset = (attr) => (doc ? doc.hasAttribute(attr) : false);
const managed = {
  mode: !preset("data-mode"),
  contrast: !preset("data-contrast"),
  density: !preset("data-density"),
};

let modeChoice = null; // "light" | "dark" | null (system)
let contrastChoice = null; // "more" | null (system)

const resolvedMode = () => modeChoice || (dark.matches ? "dark" : "light");

function applyMode() {
  if (!doc || !managed.mode) return;
  const m = resolvedMode();
  // color-scheme comes from the [data-mode] rules in tokens.css, so print keeps
  // Paper polarity; an inline style here would outrank it.
  doc.setAttribute("data-mode", m);
}
function applyContrast() {
  if (!doc || !managed.contrast) return;
  if (contrastChoice === "more" || (!contrastChoice && more.matches)) doc.setAttribute("data-contrast", "more");
  else doc.removeAttribute("data-contrast");
}

export const mode = {
  get() {
    if (doc && !managed.mode) {
      const a = doc.getAttribute("data-mode");
      if (a === "light" || a === "dark") return a;
    }
    return resolvedMode();
  },
  set(value) {
    if (value !== "light" && value !== "dark" && value !== "system") return;
    managed.mode = true;
    modeChoice = value === "system" ? null : value;
    write(KEY_MODE, modeChoice);
    applyMode();
  },
  toggle() {
    mode.set(mode.get() === "dark" ? "light" : "dark");
  },
};

export const contrast = {
  get() {
    return doc && doc.getAttribute("data-contrast") === "more" ? "more" : "default";
  },
  set(value) {
    if (value !== "more" && value !== "system") return;
    managed.contrast = true;
    contrastChoice = value === "more" ? "more" : null;
    write(KEY_CONTRAST, contrastChoice);
    applyContrast();
  },
};

export const density = {
  get() {
    return (doc && doc.getAttribute("data-density")) || "default";
  },
  set(value) {
    if (!doc) return;
    managed.density = true;
    if (value === "compact" || value === "comfortable") {
      doc.setAttribute("data-density", value);
      write(KEY_DENSITY, value);
    } else {
      doc.removeAttribute("data-density");
      write(KEY_DENSITY, null);
    }
  },
};

if (doc) {
  const m = read(KEY_MODE);
  if (m === "light" || m === "dark") modeChoice = m;
  if (read(KEY_CONTRAST) === "more") contrastChoice = "more";
  const d = read(KEY_DENSITY);
  if (d && managed.density) density.set(d);
  applyMode();
  applyContrast();
  listen(dark, applyMode);
  listen(more, applyContrast);
}
