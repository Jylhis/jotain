// validate-tokens.mjs — schema, grouping, WCAG contrast, and CSS var resolution
// for the theming framework (tokens/*.tokens.json + the generated tokens.css).
// Usage: bun scripts/validate-tokens.mjs [-h | --help] [--version]
const { readFileSync } = globalThis.process.getBuiltinModule("node:fs");
import {
  TARGETS,
  claimContrast,
  contrast,
  emitGtkCss,
  gtkContrastTail,
  hexToRgb,
  roleMap,
  templateProblems,
  templateRoles,
} from "./lib/emit.mjs";
import { at, load, version } from "./lib/source.mjs";
import { hexToOklch, oklabFromHex } from "./lib/color.mjs";
import { MODES } from "./lib/tokens.mjs";
import { BASE16 } from "./lib/terminal.mjs";
import { paletteProblems } from "./lib/palette-checks.mjs";
import {
  descriptionProblems,
  hexComponentProblems,
  keyParityProblems,
  primitiveSourceProblems,
} from "./lib/source-checks.mjs";

const deltaE = (a, b) => {
  const [x, y] = [oklabFromHex(a), oklabFromHex(b)];
  return Math.hypot(x.L - y.L, x.a - y.a, x.b - y.b);
};

// `url(` to its matching `)`: a quoted argument ends at its closing quote, and a `)` inside
// the quotes or after a backslash does not close the span.
const blankUrls = (text) => {
  let out = "";
  for (let i = 0; i < text.length; ) {
    const open = /url\(/gi;
    open.lastIndex = i;
    const m = open.exec(text);
    if (!m) return out + text.slice(i);
    let j = m.index + m[0].length;
    while (j < text.length && text[j] !== ")") {
      const c = text[j];
      if (c === '"' || c === "'") {
        j++;
        while (j < text.length && text[j] !== c) j += text[j] === "\\" ? 2 : 1;
      } else if (c === "\\") j++;
      j++;
    }
    const end = Math.min(j + 1, text.length);
    out += text.slice(i, m.index) + " ".repeat(end - m.index);
    i = end;
  }
  return out;
};

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "validate-tokens.mjs — validate tokens/*.tokens.json + tokens.css.\nUsage: bun scripts/validate-tokens.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}

let errors = 0;
const err = (m) => {
  console.error(`ERROR: ${m}`);
  errors++;
};
const HEX = /^#[0-9a-f]{6}$/i;
// A colour written out in a template: any hex length CSS accepts, or a colour function.
const LITERAL_COLOUR =
  /#(?:[0-9a-fA-F]{8}|[0-9a-fA-F]{6}|[0-9a-fA-F]{3,4})(?![0-9A-Za-z_-])|\b(?:rgba?|hsla?)\(\s*[0-9.]/gi;

// The token files as written, for the checks that read them before alias resolution.
const SOURCE_FILES = ["base", "light", "dark", "light-contrast", "dark-contrast"];
const sourceText = Object.fromEntries(
  SOURCE_FILES.map((f) => [f, readFileSync(at(`tokens/${f}.tokens.json`), "utf8")]),
);
const sources = Object.fromEntries(
  Object.entries(sourceText).map(([f, text]) => [f, JSON.parse(text)]),
);
// tokens-import rewrites these files with JSON.stringify; any other form shows as a diff.
for (const [f, text] of Object.entries(sourceText))
  if (text !== JSON.stringify(sources[f], null, 2) + "\n")
    err(`tokens/${f}.tokens.json is not in JSON.stringify(x, null, 2) form (1.0 for 1?)`);
for (const check of [
  hexComponentProblems,
  keyParityProblems,
  primitiveSourceProblems,
  descriptionProblems,
])
  for (const problem of check(sources)) err(problem);

const { core, theme } = load();
const themes = { jylhis: theme };

// every colour role belongs to exactly one group; no group claims an unknown role
const grouped = new Map();
for (const [g, def] of Object.entries(core.groups))
  for (const r of def.members) {
    if (grouped.has(r)) err(`role "${r}" claimed by groups "${grouped.get(r)}" and "${g}"`);
    grouped.set(r, g);
  }

// One hex, one primitive per context: roles alias primitives (the `palette` group) or, by stated
// meaning, other roles, so marchyo's hex-to-role map still sees one value per role. Near-duplicate
// inks, names, dead inks and the colour-vision floor of the status colours are checked here too.
for (const problem of paletteProblems(theme)) err(problem);

for (const [slug, t] of Object.entries(themes)) {
  const roles = roleMap(t);
  // shadowFloat + destructive defined in both modes.
  for (const mode of MODES) {
    if (!HEX.test(t.palette?.destructive?.[mode] || ""))
      err(
        `${slug}: palette.destructive.${mode} is not a 6-digit hex (${t.palette?.destructive?.[mode]})`,
      );
    if (
      typeof t.shadowFloat?.[mode] !== "string" ||
      (!t.shadowFloat[mode].includes("box-shadow") && !/rgba?\(|\dpx/.test(t.shadowFloat[mode]))
    )
      err(`${slug}: shadowFloat.${mode} is not a shadow value`);
  }
  // One corner (7.0): the scale is none and default, and nothing else.
  for (const r of Object.keys(core.radii))
    if (!["none", "default", "notes"].includes(r)) err(`core.radii.${r}: a second corner radius`);
  for (const r of ["none", "default"])
    if (!core.radii[r]) err(`core.radii.${r} missing`);
  for (const [role, e] of Object.entries(roles)) {
    for (const mode of MODES) {
      if (!HEX.test(e[mode] || ""))
        err(`${slug}: ${role}.${mode} is not a 6-digit hex (${e[mode]})`);
    }
    if (!grouped.has(role) && !t.ansi.some((a) => a.name === role))
      err(`${slug}: role "${role}" is not registered in any base.tokens.json group`);
  }
  for (const r of grouped.keys()) {
    if (core.groups.spectrum.members.includes(r)) {
      if (!t.ansi.some((a) => a.name === r)) err(`${slug}: missing ANSI slot "${r}"`);
    } else if (!roles[r]) err(`${slug}: group member "${r}" is not defined by the theme`);
  }
  if (t.ansi.length !== 16) err(`${slug}: ANSI palette must have 16 slots, has ${t.ansi.length}`);
  // ANSI 11: the accent slot carries the signal in Amber only. In Paper the
  // signal is red and stays rare, so slot 11 is a true dark yellow that tools
  // colouring by ANSI name never paint red.
  const a11 = t.ansi.find((a) => a.name === "bright-yellow");
  if (a11) {
    if (a11.dark !== t.palette.primary.dark)
      err(`${slug}: ANSI 11 (${a11.dark}) must equal primary (${t.palette.primary.dark}) in dark mode`);
    const h = hexToOklch(a11.light).H;
    if (a11.light === t.palette.primary.light || h < 60 || h > 110)
      err(`${slug}: ANSI 11 (${a11.light}) must be a yellow (hue 60–110°), not primary, in light mode`);
    if (contrast(a11.light, t.palette.bg.light) < 4.5)
      err(`${slug}: ANSI 11 (${a11.light}) is below 4.5:1 on bg in light mode`);
  }
  // ANSI 15 (bright white) is the strongest terminal ink, and base16 consumers
  // paint base07 there: both hold body AAA (7:1) on bg and agree.
  const a15 = t.ansi.find((a) => a.name === "bright-white");
  const base07 = roles[BASE16[7]];
  for (const mode of MODES) {
    for (const [what, hex] of [
      ["ANSI 15", a15?.[mode]],
      [`base07 (${BASE16[7]})`, base07?.[mode]],
    ]) {
      const ratio = HEX.test(hex || "") ? contrast(hex, t.palette.bg[mode]) : 0;
      if (ratio < 7) err(`${slug}: ${what} on bg (${mode}) = ${ratio.toFixed(2)}:1, needs ≥ 7:1`);
    }
    if (!mode.endsWith("-contrast") && a15 && base07 && a15[mode].toLowerCase() !== base07[mode].toLowerCase())
      err(`${slug}: base07 (${base07[mode]}) must equal ANSI 15 (${a15[mode]}) in ${mode} mode`);
  }
  // The signal and the error red sit close in hue; keep them apart in OKLab.
  for (const mode of MODES) {
    const d = deltaE(t.palette.primary[mode], t.status["status-err"][mode]);
    if (d < 0.08) err(`${slug}: primary and status-err too close in ${mode} (ΔE ${d.toFixed(3)})`);
  }
  // A claim with a tint measures fg on fg-at-tint over the ground (Alert bodies).
  for (const c of t.contrast || []) {
    if (c.tint !== undefined && !(c.tint > 0 && c.tint < 1))
      err(`${slug}: contrast ${c.fg} on ${c.bg} (${c.mode}) has tint ${c.tint}, not in (0, 1)`);
    const measured = claimContrast(c, roles, t.palette);
    const on = c.tint ? `${c.tint * 100}% ${c.fg} tint over ${c.bg}` : c.bg;
    if (measured < c.min)
      err(
        `${slug}: contrast ${c.fg} on ${on} (${c.mode}) = ${measured.toFixed(2)}:1, ` +
          `claims ≥ ${c.min}:1`,
      );
  }
  for (const mode of MODES.filter((m) => m.endsWith("-contrast"))) {
    for (const [role, value] of Object.entries(roles)) {
      const border = /^border(-strong)?$/.test(role);
      const text = /^(text(-heading|-muted)?|label|link|syn-.+|status-.+)$/.test(role);
      if (!border && !text) continue;
      // Layers add claims to the base mode's; the strongest one is the floor.
      const floor = Math.max(
        0,
        ...t.contrast
          .filter((c) => c.mode === mode && c.fg === role && c.bg === "bg")
          .map((c) => c.min),
      );
      if (!floor) err(mode + ": missing contrast floor for " + role);
      else if (floor < (border ? 4.5 : 7) &&
        (!role.startsWith("syn-") || !value.modeNotes?.[mode]?.includes("below AAA")))
        err(mode + ": undocumented below-AAA floor for " + role);
    }
  }
  for (const [role, p] of Object.entries(t.pairs || {}))
    for (const mode of MODES) {
      const fg = p.modeFg?.[mode] ?? p.fg;
      const measured = contrast(roles[fg][mode], t.palette[role][mode]);
      const claimed = t.contrast.filter((c) => c.mode === mode && c.fg === fg && c.bg === role);
      const floor = claimed.length ? Math.max(...claimed.map((c) => c.min)) : Math.max(p.min, 7);
      const min = mode.endsWith("-contrast") ? floor : p.min;
      if (measured < min)
        err(
          `${slug}: pair ${p.fg} on ${role} (${mode}) = ${measured.toFixed(2)}:1, claims ≥ ${min}:1`,
        );
    }
}

// Platform templates: colours are placeholders, never literal hexes, and every
// placeholder names a role or a dimension that the tokens define.
for (const [ref] of TARGETS) {
  const text = readFileSync(at(ref), "utf8");
  for (const [lit] of blankUrls(text).matchAll(LITERAL_COLOUR))
    err(`${ref}: literal ${lit}; name the role as {{token:<role>}}`);
  for (const mode of MODES)
    for (const [raw, problem] of templateProblems(text, core, theme, mode))
      err(`${ref}: ${raw} ${problem} (${mode})`);
}

// The GTK template fills to each mode's sheet byte for byte, before the tail of a contrast
// sheet: marchyo's runtime theme layer recolours GTK by filling it instead of swapping hexes.
{
  const tpl = emitGtkCss(theme, "template");
  for (const mode of MODES) {
    const roles = templateRoles(theme, mode);
    const filled = tpl
      .replace(/\{\{shade\}\}/g, () => {
        const [r, g, b] = hexToRgb(roles.text);
        return `rgba(${r}, ${g}, ${b}, 0.08)`;
      })
      .replace(/\{\{token:([a-z0-9-]+)\}\}/g, (_, role) => roles[role]);
    if (filled + gtkContrastTail(theme, mode) !== emitGtkCss(theme, mode))
      err(`gtk template does not fill to the ${mode} sheet`);
  }
}

// tokens.css: every var() it references must be defined in it
const css = readFileSync(at("tokens.css"), "utf8");
const defined = new Set([...css.matchAll(/(--[a-z0-9-]+)\s*:/g)].map((m) => m[1]));
for (const [, ref] of css.matchAll(/var\((--[a-z0-9-]+)/g))
  if (!defined.has(ref)) err(`tokens.css references undefined ${ref}`);
// The mode scope rule sits in ds.base, and ds.base is the first rule, so it is
// the lowest layer: unlayered rules and later layers (utilities) beat it.
const firstRule = css.replace(/\/\*[\s\S]*?\*\//g, "").trim().split(/[;{]/)[0];
if (firstRule.trim() !== "@layer ds.base")
  err(`tokens.css must open with "@layer ds.base;", opens with "${firstRule.trim()}"`);
if (!/@layer ds\.base \{\s*:where\(\[data-mode\]\) \{/.test(css))
  err("tokens.css: the :where([data-mode]) scope rule is not inside @layer ds.base");

if (errors) {
  console.error(`${errors} error(s)`);
  process.exit(1);
}
console.log("ok — tokens validated");
