// platform-pairs.mjs — the colour pairs that the generated platform files put on screen,
// read back from the emitted text. A role table says what a pair should be; this says what
// each tool gets. One reader per format returns [what, foreground, background, kind], where
// kind is "text" or "mark" (a border, a ring or a cursor, WCAG 2.2 SC 1.4.11).
import { TARGETS, contrast, emitGtkCss, fillTemplate, templateRoles } from "./emit.mjs";
import { TERMINAL } from "./terminal.mjs";
import { baseMode } from "./tokens.mjs";

const HEX = "#[0-9a-fA-F]{6}";
const text = (what, fg, bg) => [what, fg, bg, "text"];
const mark = (what, fg, bg) => [what, fg, bg, "mark"];

const keyValues = (body, pattern) => Object.fromEntries([...body.matchAll(pattern)].map((m) => [m[1], m[2]]));
const need = (map, key) => {
  if (!map[key]) throw new Error(`no colour "${key}"`);
  return map[key];
};

const KVANTUM = [
  ["window.text.color", ["window.color", "inactive.window.color"]],
  ["text.color", ["base.color", "inactive.base.color", "alt.base.color"]],
  ["button.text.color", ["button.color", "light.color", "mid.light.color"]],
  ["tooltip.text.color", ["tooltip.base.color"]],
  ["highlight.text.color", ["highlight.color"]],
  ["progress.indicator.text.color", ["highlight.color"]],
  ["inactive.highlight.text.color", ["inactive.highlight.color"]],
  ["link.color", ["window.color", "base.color", "alt.base.color"]],
  ["link.visited.color", ["window.color", "base.color", "alt.base.color"]],
];
const kvantum = (body) => {
  const c = keyValues(body, new RegExp(`^([a-z.]+)=(${HEX})$`, "gm"));
  return [
    ...KVANTUM.flatMap(([fg, grounds]) => grounds.map((bg) => text(`${fg} on ${bg}`, need(c, fg), need(c, bg)))),
    ...["window.color", "base.color"].map((bg) => mark(`mid.color on ${bg}`, need(c, "mid.color"), need(c, bg))),
  ];
};

// The rules of a CSS-like file as [selector, declarations], comments removed.
const rules = (body) =>
  [...body.replace(/\/\*[\s\S]*?\*\//g, "").matchAll(/([^{};]+)\{([^{}]*)\}/g)].map(([, selector, block]) => [
    selector.trim().replace(/\s+/g, " "),
    keyValues(block, /([a-z-]+)\s*:\s*([^;]+);/g),
  ]);

const waybar = (body) => {
  const all = rules(body);
  const bar = all.find(([s]) => s === "window#waybar")[1];
  const pairs = [mark("bar rule", bar["border-bottom"].match(HEX)[0], bar.background)];
  for (const [selector, d] of all) {
    const ground = d.background?.startsWith("#") ? d.background : bar.background;
    const ink = d.color ?? (d.background?.startsWith("#") ? bar.color : undefined);
    if (ink) pairs.push(text(selector, ink, ground));
    const outline = d.outline?.match(HEX);
    if (outline) pairs.push(mark(selector, outline[0], ground));
  }
  return pairs;
};

const ROFI_SUBTLE = /^(inputbar|prompt|entry|message|textbox)/;
const rofi = (body) => {
  const all = rules(body);
  const vars = all.find(([s]) => s === "*")[1];
  const value = (v) => (v?.startsWith("@") ? vars[v.slice(1)] : v);
  const pairs = [];
  for (const [selector, d] of all) {
    if (selector === "*") continue;
    const own = value(d["background-color"]);
    const ground = own?.startsWith("#") ? own : vars[ROFI_SUBTLE.test(selector) ? "bg-subtle" : "bg-raised"];
    for (const key of ["text-color", "placeholder-color"])
      if (value(d[key])?.startsWith("#")) pairs.push(text(`${selector} ${key}`, value(d[key]), ground));
    if (value(d["border-color"])?.startsWith("#"))
      pairs.push(mark(`${selector} border`, value(d["border-color"]), ground));
  }
  return pairs;
};

const mako = (body) => {
  const sections = body.split(/^\[(.+)\]$/m);
  const base = keyValues(sections[0], /^([a-z-]+)=(.+)$/gm);
  const pairs = [];
  for (let i = 0; i < sections.length; i += 2) {
    const name = i ? sections[i - 1] : "default";
    const d = { ...base, ...keyValues(sections[i], /^([a-z-]+)=(.+)$/gm) };
    const bg = d["background-color"];
    pairs.push(text(`${name} text`, d["text-color"], bg), mark(`${name} border`, d["border-color"], bg));
    pairs.push(text(`${name} text on progress`, d["text-color"], d["progress-color"].match(HEX)[0]));
    for (const [, ink] of d.format.matchAll(new RegExp(`foreground='(${HEX})'`, "g")))
      pairs.push(text(`${name} span`, ink, bg));
  }
  return pairs;
};

const gtk = (body) => {
  const c = {};
  for (const [, name, hex] of body.matchAll(new RegExp(`@define-color (\\w+)\\s+(${HEX});`, "g"))) c[name] = hex;
  const pairs = Object.keys(c)
    .filter((k) => k.endsWith("_bg_color") && c[k.replace("_bg_", "_fg_")])
    .map((k) => text(`${k.replace("_bg_", "_fg_")} on ${k}`, c[k.replace("_bg_", "_fg_")], c[k]));
  for (const bg of ["window_bg_color", "view_bg_color", "sidebar_bg_color"]) {
    for (const ink of ["accent_color", "error_color", "warning_color", "success_color"])
      pairs.push(text(`${ink} on ${bg}`, need(c, ink), need(c, bg)));
    for (const line of ["focus_ring_color", "borders"]) pairs.push(mark(`${line} on ${bg}`, need(c, line), need(c, bg)));
  }
  return pairs;
};

// Faces that draw lines or whitespace marks and hold no text to read.
const EMACS_DECOR = /^(whitespace-|indent-bars|.*-separator|vertical-border|window-divider|fill-column-indicator|org-hide|org-indent)/;
const EMACS_BAR = /^(mode-line-|doom-modeline-)/;
const emacs = (body) => {
  const ink = keyValues(body, new RegExp(`^\\s+(?:\\(let \\()?\\(([a-z-]+)\\s+"(${HEX})"\\)`, "gm"));
  const bg = need(ink, "bg");
  const pairs = [mark("cursor", need(ink, "cursor"), bg)];
  for (const [, face, spec] of body.matchAll(/^ {3}`\(([a-z0-9-]+)\s+([\s\S]*?)(?=^ {3}(?:`\(|;;)|^ '|^\s*$)/gm)) {
    const fg = /:foreground ,([a-z-]+)/.exec(spec)?.[1];
    if (!fg || EMACS_DECOR.test(face)) continue;
    const own = /:background ,([a-z-]+)/.exec(spec)?.[1];
    pairs.push(text(face, need(ink, fg), own ? need(ink, own) : EMACS_BAR.test(face) ? need(ink, "bg-subtle") : bg));
  }
  for (const [, word, hex] of body.matchAll(new RegExp(`\\("([A-Z]+)"\\s+\\. "(${HEX})"\\)`, "g")))
    pairs.push(text(`hl-todo ${word}`, hex, bg));
  return pairs;
};

const bat = (body) => {
  const c = keyValues(body, new RegExp(`<key>(\\w+)</key>\\s*<string>(${HEX})</string>`, "g"));
  const [head, ...scopes] = body.split("<key>scope</key>");
  const g = keyValues(head, new RegExp(`<key>(\\w+)</key>\\s*<string>(${HEX})</string>`, "g"));
  const pairs = ["foreground", "gutterForeground"].map((k) => text(k, need(g, k), need(g, "background")));
  pairs.push(text("selected text", g.foreground, need(g, "selection")), mark("caret", need(g, "caret"), g.background));
  for (const s of scopes) {
    const fg = new RegExp(`<key>foreground</key>\\s*<string>(${HEX})</string>`).exec(s)?.[1];
    const own = new RegExp(`<key>background</key>\\s*<string>(${HEX})</string>`).exec(s)?.[1];
    if (fg) pairs.push(text(/<string>([^<]*)</.exec(s)[1], fg, own ?? c.background));
  }
  return pairs;
};

const ghostty = (body) => {
  const c = keyValues(body, new RegExp(`^([a-z-]+)\\s*= (${HEX})$`, "gm"));
  return [
    text("foreground", c.foreground, c.background),
    text("selection", c["selection-foreground"], c["selection-background"]),
    mark("cursor", c["cursor-color"], c.background),
  ];
};

const fzf = (body) => {
  const c = keyValues(body, new RegExp(`([a-z+]+):(${HEX})`, "g"));
  return [
    ...["fg", "hl", "info", "marker", "prompt", "spinner", "header"].map((k) => text(k, need(c, k), c.bg)),
    ...["fg+", "hl+", "pointer"].map((k) => text(k, need(c, k), need(c, "bg+"))),
    mark("border", need(c, "border"), c.bg),
  ];
};

// The hand-written files name ANSI slots. A pair is the slot on the terminal background. A
// slot on another slot is an error, because no theme promises that contrast.
const SLOT_NAMES = ["black", "red", "green", "yellow", "blue", "magenta", "cyan", "white"];
const slotRole = (n) => `ansi-${n > 7 ? "bright-" : ""}${SLOT_NAMES[n % 8]}`;
export const dircolors = (body, roles) =>
  body.split("\n").flatMap((line) => {
    const m = /^([^#\s]\S*)\s+([\d;]+)/.exec(line);
    if (!m || m[1] === "TERM") return [];
    return m[2].split(";").map(Number).flatMap((n) => {
      if ((n >= 40 && n <= 47) || (n >= 100 && n <= 107)) throw new Error(`dircolors ${m[1]} sets a background slot`);
      const slot = n >= 30 && n <= 37 ? n - 30 : n >= 90 && n <= 97 ? n - 82 : -1;
      return slot < 0 ? [] : [text(m[1], roles[slotRole(slot)], roles.bg)];
    });
  });
export const starship = (body, roles) => {
  const live = body.replace(/^\s*#.*$/gm, "");
  if (/\bbg:/.test(live)) throw new Error("starship sets a background");
  const styles = [...live.matchAll(/style = "([^"]*)"/g), ...live.matchAll(/\]\(([a-z- ]+)\)/g)].map((m) => m[1]);
  return styles.flatMap((s) => s.split(" ")).filter((s) => `ansi-${s}` in roles)
    .map((s) => text(`style ${s}`, roles[`ansi-${s}`], roles.bg));
};

const READERS = { rofi, kvantum, mako, waybar, bat, emacs };
const folder = (path) => path.replace("_reference/", "").split("/")[1];

// Every pair of one mode as { file, what, fg, bg, kind }. `read` returns a tracked file.
export const platformPairs = (core, theme, mode, read) => {
  const roles = templateRoles(theme, mode);
  const out = [];
  // A reader that finds nothing has lost its format, so it fails instead of passing.
  const covered = (file, fn) => {
    try {
      const pairs = fn();
      if (!pairs.length) throw new Error("no colour pairs found");
      out.push(...pairs.map(([what, fg, bg, kind]) => ({ file, what, fg, bg, kind })));
    } catch (e) {
      throw new Error(`${file}: ${e.message}`);
    }
  };
  for (const [ref] of TARGETS) {
    const reader = READERS[folder(ref)];
    if (reader) covered(ref, () => reader(fillTemplate(read(ref), core, theme, mode)));
  }
  covered("platforms/gtk", () => gtk(emitGtkCss(theme, mode)));
  for (const [pattern, emit] of TERMINAL) {
    if (folder(pattern) === "ghostty") covered(pattern, () => ghostty(emit(theme, mode)));
    if (folder(pattern) === "shell") covered(pattern, () => fzf(emit(theme, mode)));
  }
  covered("platforms/shell/dircolors", () => dircolors(read("platforms/shell/dircolors"), roles));
  covered("platforms/shell/starship.toml", () => starship(read("platforms/shell/starship.toml"), roles));
  return out;
};

const FLOORS = { text: { base: 4.5, more: 7 }, mark: { base: 3, more: 3 } };
export const pairProblems = (pairs, mode) => {
  const contrastMode = baseMode(mode) !== mode;
  return pairs.flatMap(({ file, what, fg, bg, kind }) => {
    const floor = FLOORS[kind][contrastMode ? "more" : "base"];
    const ratio = contrast(fg, bg);
    return ratio >= floor ? [] : [`${file}: ${what}, ${fg} on ${bg} = ${ratio.toFixed(2)}:1, wants ${floor}:1 (${mode})`];
  });
};

// Window focus shows in the border colour alone, so a contrast mode may not bring the two
// borders closer together than its base mode does.
export const hyprlandProblems = (core, theme, mode, read) => {
  const ref = "platforms/_reference/hyprland/jylhis.lua";
  const step = (m) => {
    const c = keyValues(fillTemplate(read(ref), core, theme, m), /(\w+)_border\s*= "rgba\((\w{6})ff\)"/g);
    return contrast(`#${need(c, "active")}`, `#${need(c, "inactive")}`);
  };
  const [own, base] = [step(mode), step(baseMode(mode))];
  return own >= base ? [] : [`${ref}: active against inactive border is ${own.toFixed(2)}:1 in ${mode}, below ${base.toFixed(2)}:1 in ${baseMode(mode)}`];
};
