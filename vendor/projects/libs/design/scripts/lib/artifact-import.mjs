// artifact-import.mjs: the pure parts of tokens-import.mjs. Parsers for the CSS
// forms the artifact holds, and the one table that maps artifact names to DTCG paths.

// Theme ids in palette order, retaining support for the legacy two-theme lists.
export const THEME_ID_SETS = [
  ["light", "dark"],
  ["paper", "amber"],
  ["light", "dark", "light-contrast", "dark-contrast"],
  ["paper", "amber", "paper-contrast", "amber-contrast"],
];

const round4 = (n) => Math.round(n * 1e4) / 1e4;
export const colorValue = ({ hex, alpha }) => ({
  colorSpace: "srgb",
  components: [1, 3, 5].map((i) => round4(parseInt(hex.slice(i, i + 2), 16) / 255)),
  ...(alpha === undefined ? {} : { alpha }),
  hex,
});

// An unsigned decimal: digits, with an optional fraction, or a bare fraction.
const NUMBER = String.raw`(?:\d+(?:\.\d+)?|\.\d+)`;
const RGBA = new RegExp(
  String.raw`^rgba?\(\s*(\d+)\s*,\s*(\d+)\s*,\s*(\d+)\s*(?:,\s*(${NUMBER})\s*)?\)$`,
);
const DIM = new RegExp(`^(-?${NUMBER})(px|rem|ch|em)?$`);
const hex2 = (n) => Math.round(n).toString(16).padStart(2, "0");
// "#rrggbb", "#rgb", or (when alpha is allowed) "rgb()"/"rgba()" → {hex, alpha?}, else null.
export const parseColor = (text, allowRgba = false) => {
  const s = String(text).trim().toLowerCase();
  if (/^#[0-9a-f]{6}$/.test(s)) return { hex: s };
  if (/^#[0-9a-f]{3}$/.test(s)) return { hex: `#${[...s.slice(1)].map((c) => c + c).join("")}` };
  const m = allowRgba && RGBA.exec(s);
  if (!m) return null;
  const alpha = m[4] === undefined ? undefined : Number(m[4]);
  if ([m[1], m[2], m[3]].some((c) => Number(c) > 255)) return null;
  if (alpha !== undefined && !(Number.isFinite(alpha) && alpha >= 0 && alpha <= 1)) return null;
  return { hex: `#${hex2(m[1])}${hex2(m[2])}${hex2(m[3])}`, ...(alpha === 1 ? {} : { alpha }) };
};

// A dimension in px, rem, ch or em (letter-spacing). A bare 0 means 0px.
export const parseDim = (text) => {
  const m = DIM.exec(String(text).trim());
  if (!m || (!m[2] && Number(m[1]) !== 0)) return null;
  const value = Number(m[1]);
  return Number.isFinite(value) ? { value, unit: m[2] ?? "px" } : null;
};
const px = (d) => (d.unit === "rem" ? d.value * 16 : d.value);
// px and rem compare by value at 16px per rem; other units must match exactly.
export const sameDim = (a, b) =>
  a.unit === b.unit ? a.value === b.value : ["px", "rem"].every((u) => [a, b].some((d) => d.unit === u)) && px(a) === px(b);
export const showDim = (d) => `${d.value}${d.unit}`;

// "0 8px 24px rgba(0, 0, 0, 0.6), ..." → DTCG shadow layers, or null.
export const parseShadow = (text) => {
  const layers = [];
  for (const layer of String(text).split(/,(?![^(]*\))/)) {
    const m = /^(.*?)\s*(rgba?\([^)]*\)|#[0-9a-f]{3,6})\s*$/i.exec(layer.trim());
    const color = m && parseColor(m[2], true);
    const lens = m?.[1].split(/\s+/).map(parseDim);
    if (!color || !lens || lens.length < 3 || lens.length > 4 || lens.includes(null)) return null;
    const [offsetX, offsetY, blur, spread = { value: 0, unit: "px" }] = lens;
    layers.push({ color: colorValue(color), offsetX, offsetY, blur, spread });
  }
  return layers;
};
// Comparable form of a shadow: numbers only, so spelling does not matter.
export const shadowKey = (layers) =>
  JSON.stringify(
    layers.map((l) => [l.offsetX, l.offsetY, l.blur, l.spread].map(px).concat(l.color.hex, l.color.alpha ?? 1)),
  );

// A CSS font stack → its family names, or null. A name holds letters, digits, spaces and
// hyphens only, so nothing in it can end the declaration it is written into.
export const parseStack = (text) => {
  const names = String(text).split(",").map((n) => /^(["']?)([\w -]+)\1$/.exec(n.trim())?.[2].trim());
  return names.every(Boolean) ? names : null;
};

// Names whose value follows other tokens: reported against the repo, never written.
const DERIVED = /^(code-|scrim$|syntax-tag$)|-foreground$/;

// Artifact colour name (with or without "color-") → what the repo does with it.
// { derived: true } | { path: [...] } (a DTCG path under the mode file) | { unknown: true }.
// `has(path)` tells whether the path exists in the sources; roles are never created.
export const colorTarget = (name, has) => {
  const n = name.replace(/^color-/, "");
  if (n === "primary-foreground") return has(["color", "on-primary"]) ? { path: ["color", "on-primary"] } : { unknown: true };
  if (DERIVED.test(n)) return { derived: true };
  const ansi = /^ansi-(\d+)$/.exec(n);
  if (ansi) {
    const names = ["black", "red", "green", "yellow", "blue", "magenta", "cyan", "white",
      "bright-black", "bright-red", "bright-green", "bright-yellow", "bright-blue",
      "bright-magenta", "bright-cyan", "bright-white"];
    const path = ["ansi", names[Number(ansi[1])]];
    return has(path) ? { path } : { unknown: true };
  }
  const table = [
    [/^syntax-(.+)$/, (m) => ["syntax", m[1]]],
    [/^status-(.+)$/, (m) => ["status", m[1]]],
    [/^chart-(\d+|ink)$/, (m) => ["chart", m[1]]],
    [/^(halftone-dot|highlight|highlight-strong|hairline)$/, (m) => ["overlay", m[1]]],
  ];
  for (const [re, to] of table) {
    const m = re.exec(n);
    if (m) return has(to(m)) ? { path: to(m), overlay: to(m)[0] === "overlay" } : { unknown: true };
  }
  return has(["color", n]) ? { path: ["color", n] } : { unknown: true };
};
