// tokens-import.mjs — take token edits made in the Design System artifact back
// into the DTCG sources. Platform templates name roles, so they follow.
// Usage: bun scripts/tokens-import.mjs <artifact tokens.json> [--dry-run]
//   <artifact tokens.json>  the artifact's project/tokens.json (list-shaped).
//   --dry-run               report the changes, write nothing.
// Theme ids are light,dark or paper,amber, optionally followed by their contrast ids.
// Names may or may not carry "color-".
// Imports seeds only: colours (colour roles, syntax, status, chart, ramp steps and the
// overlay inks), spacing, radius (radius, radius-none), borderWidth, layout,
// the control box (control-h, touch-min) and halftone field, zIndex,
// shadow-float and type.style. A name whose DTCG target does not exist is
// reported as unknown: structure changes are code changes, so roles are
// never created. Derived tokens (foregrounds, code-*, syntax-tag, scrim) and
// aliased values are compared with the repo and reported, never written.
// Run the generator and the validators after.
const { readFileSync, writeFileSync } = globalThis.process.getBuiltinModule("node:fs");
const { join } = globalThis.process.getBuiltinModule("node:path");
import { load, root, version } from "./lib/source.mjs";
import { MODES, baseMode } from "./lib/tokens.mjs";
import { aliasChain, aliasPath, mergeDocs, resolveValue } from "./lib/resolve.mjs";
import { primitiveName } from "./lib/color.mjs";
import { cssVars } from "./lib/artifact.mjs";
import {
  THEME_ID_SETS,
  colorTarget,
  colorValue,
  parseColor,
  parseDim,
  parseShadow,
  sameDim,
  shadowKey,
  showDim,
} from "./lib/artifact-import.mjs";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "tokens-import.mjs — apply Design System artifact token edits to tokens/*.tokens.json.\n" +
      "Usage: bun scripts/tokens-import.mjs <artifact tokens.json> [--dry-run] [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
const input = args.find((a) => !a.startsWith("--"));
if (!input) {
  console.error(
    "tokens-import.mjs: missing <artifact tokens.json>\n" +
      "Usage: bun scripts/tokens-import.mjs <artifact tokens.json> [--dry-run]\n" +
      "Example: bun scripts/tokens-import.mjs ~/Downloads/tokens.json --dry-run",
  );
  process.exit(2);
}
const dry = args.includes("--dry-run");
const fail = (msg) => {
  console.error(`tokens-import.mjs: ${msg}`);
  process.exit(1);
};

const file = (m) => join(root, "tokens", `${m}.tokens.json`);
const original = Object.fromEntries(["base", ...MODES].map((m) => [m, readFileSync(file(m), "utf8")]));
const src = Object.fromEntries(Object.entries(original).map(([m, text]) => [m, JSON.parse(text)]));
const repo = (() => {
  const { core, theme } = load();
  return cssVars(core, theme);
})();

const changes = [];
const unknown = [];
const derived = [];
const at = (doc, path) => path.reduce((node, key) => node?.[key], doc);
const tokenAt = (doc, path) => {
  const node = at(doc, path);
  return node && "$value" in node ? node : undefined;
};
// The literal colour a token holds in a mode, following aliases.
const modeDoc = (mode) => mode.endsWith("-contrast")
  ? mergeDocs(src[baseMode(mode)], src[mode]) : src[mode];
const modeToken = (mode, path) => tokenAt(modeDoc(mode), path);
const colorOf = (mode, value) => resolveValue(value, [modeDoc(mode), src.base]);
const showColor = ({ hex, alpha }) => (alpha === undefined ? hex : `${hex}/${alpha}`);
// A role holds no colour of its own: it aliases a primitive (the `palette` group) or, by
// meaning, another role. An incoming colour that differs from a role's value in a context is
// applied by the role's chain:
//   a role-to-role hop             reported, nothing written (the role follows its target);
//   a colour a visible primitive holds   the role is rebound to that primitive;
//   a role alone on its primitive  the primitive takes the new colour (a rename may follow);
//   a shared primitive             reported, nothing written.
// Colours are queued and roles that hold a primitive directly go first, so a role that follows
// another is compared with its target's incoming value whatever order the artifact lists them in.
const pending = [];
const refused = [];
const setColor = (path, mode, next) => pending.push({ path, mode, next });
const PRIMITIVE = "palette.";
const ROLE_GROUPS = ["color", "syntax", "status", "chart", "ansi"];
const chainOf = (mode, path) =>
  aliasChain(modeToken(mode, path).$value, [modeDoc(mode), src.base]).hops;
// The visible primitives of a context as name → colour.
const primitives = (mode) =>
  Object.entries(modeDoc(mode).palette ?? {}).filter(([k, v]) => !k.startsWith("$") && v.$value);
// Every role path whose chain ends at primitive `name`, per context that sees it.
const endingAt = (mode, name) =>
  MODES.filter((m) => baseMode(m) === baseMode(mode) && modeDoc(m).palette?.[name]).flatMap((m) =>
    ROLE_GROUPS.flatMap((g) =>
      Object.entries(modeDoc(m)[g] ?? {})
        .filter(([k, v]) => !k.startsWith("$") && v?.$value !== undefined)
        .map(([k]) => [m, `${g}.${k}`]),
    ).filter(([m2, p]) => chainOf(m2, p.split(".")).at(-1) === `${PRIMITIVE}${name}`),
  );
const sameHex = (a, b) => a.hex.toLowerCase() === b.hex.toLowerCase();
const setToken = (mode, path, patch) => {
  const group = path.slice(0, -1).reduce((doc, key) => (doc[key] ??= {}), src[mode]);
  // A contrast file is a sparse override: keep only what it already states, never the inherited
  // claims and metadata that modeDoc merged in.
  group[path.at(-1)] = { ...tokenAt(src[mode], path), ...patch };
};
const applyColor = ({ path, mode, next }) => {
  const node = modeToken(mode, path);
  const was = colorOf(mode, node.$value);
  if (was.hex === next.hex && (was.alpha ?? 1) === (next.alpha ?? 1)) return;
  const label = `${path.join(".")} (${mode})`;
  const move = `${showColor(was)} → ${showColor(next)}`;
  const hops = chainOf(mode, path);
  if (!hops.length) {
    changes.push(`${label}: ${move}`);
    return setToken(mode, path, { $value: colorValue(next) });
  }
  if (hops.length > 1 || !hops[0].startsWith(PRIMITIVE))
    return refused.push(`${label}: ${move}; it follows {${hops[0]}}, change that role`);
  const name = hops[0].slice(PRIMITIVE.length);
  const held = primitives(mode).find(([, v]) => sameHex(v.$value, next));
  if (held) {
    changes.push(`${label}: ${move}, now palette.${held[0]}`);
    return setToken(mode, path, { $value: `{${PRIMITIVE}${held[0]}}` });
  }
  const own = path.join(".");
  // A role that reaches the primitive through this role (an alias of it) is shared too.
  const shared = endingAt(mode, name).filter(([, p]) => p !== own);
  // The same role in a sibling context moves with the primitive, so it must be importing the
  // same colour.
  const sibling = endingAt(mode, name).filter(([m, p]) => p === own && m !== mode);
  const agrees = ([m]) =>
    pending.some((c) => c.mode === m && c.path.join(".") === own && sameHex(c.next, next));
  if (shared.length || !sibling.every(agrees))
    return refused.push(`${label}: ${move}; shared primitive palette.${name}: change it by hand`);
  const file = src[baseMode(mode)].palette?.[name] ? baseMode(mode) : mode;
  const renamed = primitiveName(next.hex);
  const rename = renamed === name ? "" : `; rename palette.${name} to palette.${renamed} by hand`;
  changes.push(`${label}: ${move}, written to palette.${name}${rename}`);
  setToken(file, ["palette", name], { $value: colorValue(next) });
};

const art = JSON.parse(readFileSync(input, "utf8"));
const ids = (art.color?.themes ?? []).map((t) => t.id);
const idSet = THEME_ID_SETS.find((s) => s.join() === ids.join());
if (!idSet) {
  const want = THEME_ID_SETS.map((s) => s.join(", ")).join(" or ");
  fail(`expected themes ${want}, got ${ids.join(", ")}`);
}
const modes = MODES.slice(0, idSet.length);
const idOf = Object.fromEntries(modes.map((m, i) => [m, idSet[i]]));
// A mode the artifact does not state is undefined: the repo keeps its value, whatever the other
// modes hold.
const pick = (value, mode) => (typeof value === "object" ? value[idOf[mode]] : value);

// A value as the artifact holds it in a mode; {name} follows the artifact's own tokens.
const byName = new Map((art.color?.tokens ?? []).map((t) => [t.name.replace(/^color-/, ""), t]));
const artValue = (token, mode, depth = 0) => {
  const raw = pick(token.value, mode);
  if (raw === undefined) return { raw, alias: false };
  const ref = aliasPath(raw);
  if (!ref) return { raw, alias: false };
  const next = byName.get(ref.replace(/^color-/, ""));
  if (!next || depth > 8) fail(`${token.name}: alias {${ref}} has no target in the artifact`);
  return { raw: artValue(next, mode, depth + 1).raw, alias: true };
};
const norm = (s) => String(s).toLowerCase().replace(/\s+/g, "");
const sameColor = (a, b) => {
  const [x, y] = [parseColor(a, true), parseColor(b, true)];
  return x && y ? x.hex === y.hex && (x.alpha ?? 1) === (y.alpha ?? 1) : norm(a) === norm(b);
};

const has = (path) => at(src.light, path) !== undefined;
for (const t of art.color?.tokens ?? []) {
  const target = colorTarget(t.name, has);
  const cssName = `color-${t.name.replace(/^color-/, "")}`;
  if (target.derived && !repo.light.has(cssName)) target.unknown = true;
  if (target.unknown) {
    unknown.push(t.name);
    continue;
  }
  for (const m of modes) {
    const { raw, alias } = artValue(t, m);
    if (raw === undefined) continue;
    if (target.derived || alias) {
      const mine = target.path
        ? showColor(colorOf(m, modeToken(m, target.path).$value))
        : repo[m].get(cssName);
      if (!sameColor(raw, mine)) derived.push(`${t.name} (${m}): artifact ${raw}, repo ${mine}`);
      continue;
    }
    const color = parseColor(raw, target.overlay);
    if (!color) {
      const forms = target.overlay ? "hex or rgba()" : "6-digit hex or #rgb";
      fail(`${t.name} (${m}) is not a ${forms}: ${raw}`);
    }
    setColor(target.path, m, color);
  }
}
const order = pending.map((c) => [chainOf(c.mode, c.path).length, c]).sort((a, b) => a[0] - b[0]);
for (const [, c] of order) applyColor(c);

// Dimension families: artifact section → [source group, name prefix].
const DIMS = {
  spacing: ["space", "space-"],
  radius: ["radius", "radius-"],
  borderWidth: ["border", "border-"],
  layout: ["layout", "layout-"],
};
const importDim = (path, name, text) => {
  const node = tokenAt(src.base, path);
  const next = parseDim(text);
  if (!node || !next) return unknown.push(name);
  const label = path.join(".");
  const was = resolveValue(node.$value, [src.base]);
  if (sameDim(was, next)) return;
  if (aliasPath(node.$value)) return derived.push(`${label}: artifact ${text}, repo ${showDim(was)}`);
  changes.push(`${label}: ${showDim(was)} → ${text}`);
  node.$value = next;
};
// Artifact names the repo files elsewhere: the one corner, the control box (the
// default density tier and the coarse-pointer floor) and the halftone field.
const NAMED = {
  radius: ["radius", "default"],
  "radius-none": ["radius", "none"],
  "control-h": ["density", "default", "control-h"],
  "touch-min": ["density", "coarse-pointer-floor"],
  "halftone-pitch": ["texture", "halftone-pitch"],
  "halftone-dot-radius": ["texture", "halftone-dot-radius"],
};
for (const [family, [group, prefix]] of Object.entries(DIMS))
  for (const t of art[family]?.tokens ?? []) {
    const key = t.name.startsWith(prefix) ? t.name.slice(prefix.length) : t.name;
    importDim(NAMED[t.name] ?? [group, key], t.name, t.value);
  }

for (const t of art.zIndex?.tokens ?? []) {
  const node = tokenAt(src.base, ["z", t.name.replace(/^z-/, "")]);
  const next = Number(t.value);
  if (!node || !Number.isInteger(next)) unknown.push(t.name);
  else if (node.$value !== next) {
    changes.push(`z.${t.name.slice(2)}: ${node.$value} → ${next}`);
    node.$value = next;
  }
}

// Only the float shadow is a seed; the raised and keycap shadows are structure.
for (const t of art.shadow?.tokens ?? []) {
  if (t.name !== "shadow-float") {
    unknown.push(t.name);
    continue;
  }
  for (const m of modes) {
    const text = pick(t.value, m);
    if (text === undefined) continue;
    const layers = parseShadow(text);
    if (!layers) fail(`${t.name} (${m}) is not a list of "x y blur [spread] color" layers: ${text}`);
    if (shadowKey(parseShadow(repo[m].get("shadow-float"))) === shadowKey(layers)) continue;
    changes.push(`shadow.float (${m}): ${repo[m].get("shadow-float")} → ${text}`);
    src[m].shadow ??= {};
    src[m].shadow.float = { ...tokenAt(src[m], ["shadow", "float"]), $value: layers };
  }
}

// type.style.<name> is a typography token; the group exists once the sources define it.
// Only the keys the artifact states: an absent key leaves the repo's value alone.
const styleParts = (s) => ({
  ...(s.fontSize === undefined ? {} : { fontSize: parseDim(s.fontSize) }),
  ...(s.lineHeight === undefined ? {} : { lineHeight: s.lineHeight }),
  ...(s.fontWeight === undefined ? {} : { fontWeight: s.fontWeight }),
  ...(s.letterSpacing === undefined ? {} : { letterSpacing: parseDim(s.letterSpacing) }),
});
const zero = { value: 0, unit: "px" };
const showStyle = (v, ls) => `${showDim(v.fontSize)}/${v.lineHeight}/${v.fontWeight}${ls}`;
for (const g of art.type?.groups ?? [])
  for (const s of g.styles ?? []) {
    const node = tokenAt(src.base, ["type", "style", s.name]);
    const next = styleParts(s);
    // An unparsable size or tracking is reported, never written as null.
    if (!node || next.fontSize === null || next.letterSpacing === null) {
      unknown.push(`type.style.${s.name}`);
      continue;
    }
    const was = node.$value;
    const wasLs = was.letterSpacing ?? zero;
    const same =
      (next.fontSize === undefined || sameDim(was.fontSize, next.fontSize)) &&
      (next.lineHeight === undefined || was.lineHeight === next.lineHeight) &&
      (next.fontWeight === undefined || was.fontWeight === next.fontWeight) &&
      (next.letterSpacing === undefined || sameDim(wasLs, next.letterSpacing));
    if (same) continue;
    const ls = (d) => (d ? `/${showDim(d)}` : "");
    const now = { ...was, ...next };
    changes.push(
      `type.style.${s.name}: ${showStyle(was, ls(was.letterSpacing))} → ${showStyle(now, ls(now.letterSpacing))}`,
    );
    node.$value = { ...was, ...next };
  }

for (const c of changes) console.log(c);
for (const d of derived) console.log(`derived, not written: ${d}`);
for (const r of refused) console.log(`not written: ${r}`);
if (unknown.length) console.log(`unknown, not imported: ${unknown.join(", ")}`);
if (!changes.length) {
  console.log("no changes");
  process.exit(0);
}
if (dry) process.exit(0);

for (const m of ["base", ...MODES]) {
  const text = JSON.stringify(src[m], null, 2) + "\n";
  if (text !== original[m]) writeFileSync(file(m), text);
}

console.log("next: just generate && just validate");
