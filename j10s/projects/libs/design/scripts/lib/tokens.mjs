// tokens.mjs — read the DTCG 2025.10 token sources into the generator's model.
// Sources: tokens/jylhis.resolver.json names base.tokens.json (mode-free) and
// one file per mode, then sparse contrast overrides. Seeds and role metadata are stated
// on the light tokens; dark files carry values only, plus what is truly
// per-mode (x256 slots, contrast claims). Vendor data the format has no place
// for lives under $extensions["com.jylhis"].
//
// The model is { core, theme }: `core` holds structure (spacing, type, motion,
// density …), `theme` holds colour roles as { role: { light, dark, … } }.
// Emitters and validators read only the model, never the JSON files.

import { aliasChain, aliasPath, mergeDocs, resolveDoc, resolveValue } from "./resolve.mjs";

export const EXT = "com.jylhis";
export const BASE_MODES = ["light", "dark"];
export const MODES = [...BASE_MODES, "light-contrast", "dark-contrast"];
export const baseMode = (mode) => mode.split("-")[0];
// The 16 ANSI slots in terminal order; nix/palette.nix keeps the same list.
export const ANSI_SLOTS = [
  "black",
  "red",
  "green",
  "yellow",
  "blue",
  "magenta",
  "cyan",
  "white",
  "bright-black",
  "bright-red",
  "bright-green",
  "bright-yellow",
  "bright-blue",
  "bright-magenta",
  "bright-cyan",
  "bright-white",
];

const ext = (node) => node?.$extensions?.[EXT] ?? {};
const tokensOf = (group) =>
  Object.entries(group ?? {}).filter(([k, v]) => !k.startsWith("$") && v && "$value" in v);
const groupsOf = (group) =>
  Object.entries(group ?? {}).filter(([k, v]) => !k.startsWith("$") && v && !("$value" in v));

export const dim = (v) => (typeof v === "string" ? v : `${v.value}${v.unit}`);
const hexOf = (v) => v.hex;
const alias = (s) => /^\{(.+)\}$/.exec(s)?.[1];
// Alias paths to the CSS custom properties tokens.css declares.
export const cssVar = (path) => {
  const [head, ...rest] = path.split(".");
  const name = { space: "space", color: "color", radius: "radius" }[head];
  if (!name) throw new Error(`no CSS variable for alias {${path}}`);
  if (path === "radius.default") return "var(--radius)";
  return `var(--${name}-${rest.join("-")})`;
};
const famStack = (list) => list.map((f) => (/\s/.test(f) ? `"${f}"` : f)).join(", ");
const bezier = (b) => `cubic-bezier(${b.join(", ")})`;

// Role sections: DTCG group → legacy role key.
const SECTIONS = {
  palette: { group: "color", key: (k) => k },
  syntax: { group: "syntax", key: (k) => `syn-${k}` },
  status: { group: "status", key: (k) => `status-${k}` },
  chart: { group: "chart", key: (k) => `chart-${k}` },
};
export const roleToPath = (role) => {
  if (role.startsWith("syn-")) return `syntax.${role.slice(4)}`;
  if (role.startsWith("status-")) return `status.${role.slice(7)}`;
  if (role.startsWith("chart-")) return `chart.${role.slice(6)}`;
  return `color.${role}`;
};
const pathToRole = (path) => {
  const [g, k] = path.split(".");
  const sec = Object.values(SECTIONS).find((s) => s.group === g);
  if (!sec) throw new Error(`not a colour role: {${path}}`);
  return sec.key(k);
};

const shadowCss = (layers) =>
  layers
    .map((l) => {
      const c = l.color;
      const rgb = c.components.map((x) => Math.round(x * 255)).join(", ");
      const geo = [l.offsetX, l.offsetY, l.blur].map((d) => (d.value === 0 ? "0" : dim(d)));
      if (l.spread && l.spread.value !== 0) geo.push(dim(l.spread));
      return `${l.inset ? "inset " : ""}${geo.join(" ")} rgba(${rgb}, ${c.alpha ?? 1})`;
    })
    .join(", ");

// Aliased tokens per mode, as role → role. Colour roles take their generator
// key (syn-*, status-*); other paths (ansi.<slot>, shadow.*) stay as paths.
const roleOrPath = (p) =>
  Object.values(SECTIONS).some((s) => p.startsWith(`${s.group}.`)) ? pathToRole(p) : p;
const aliasRoles = (aliases) =>
  Object.fromEntries(Object.entries(aliases).map(([f, t]) => [roleOrPath(f), roleOrPath(t)]));

const overlayRgba = ({ components, alpha }) =>
  `rgba(${components.map((x) => Math.round(x * 255)).join(", ")}, ${alpha ?? 1})`;

// The token at `path` in a mode's resolved document, or an error naming the role and the mode.
const needToken = (doc, path, mode) => {
  const tok = path.split(".").reduce((n, key) => n?.[key], doc);
  if (!tok || typeof tok !== "object" || !("$value" in tok))
    throw new Error(`role "${roleOrPath(path)}" (${path}) is missing in mode ${mode}`);
  return tok;
};

const buildTheme = (base, modes, aliases) => {
  const meta = ext(base).theme;
  const theme = { meta, palette: {}, scrimAlpha: {}, syntax: {}, status: {}, chart: {}, ansi: [] };
  theme.aliases = Object.fromEntries(MODES.map((m) => [m, aliasRoles(aliases[m])]));
  const contrast = [];
  for (const [section, { group, key }] of Object.entries(SECTIONS)) {
    for (const [k, tok] of tokensOf(modes.light[group])) {
      const role = key(k);
      const { x256, contrast: _c, ...rest } = ext(tok);
      const entry = Object.fromEntries(
        MODES.map((m) => [m, hexOf(needToken(modes[m], `${group}.${k}`, m).$value)]),
      );
      Object.assign(entry, rest);
      if (tok.$description) entry.notes = tok.$description;
      entry.modeNotes = Object.fromEntries(MODES.filter((m) => modes[m][group][k].$description)
        .map((m) => [m, modes[m][group][k].$description]));
      const x = {};
      for (const m of MODES) {
        const slot = ext(modes[m][group][k]).x256;
        if (slot) x[m] = slot;
      }
      if (Object.keys(x).length) entry.x256 = x;
      theme[section][role] = entry;
    }
  }
  // Notes and metadata keep the legacy key order: values first, then the rest.
  for (const m of MODES) {
    const scrim = modes[m].color.scrim.$value;
    theme.scrimAlpha[m] = scrim.alpha ?? 1;
  }
  const named = tokensOf(modes.light.ansi).map(([name]) => name);
  const unknown = named.filter((n) => !ANSI_SLOTS.includes(n));
  if (unknown.length) throw new Error(`unknown ANSI slot: ${unknown.join(", ")}`);
  for (const name of ANSI_SLOTS) {
    const light = needToken(modes.light, `ansi.${name}`, "light");
    theme.ansi.push({
      name,
      ...Object.fromEntries(
        MODES.map((m) => [m, hexOf(needToken(modes[m], `ansi.${name}`, m).$value)]),
      ),
      role: light.$description,
    });
  }
  theme.pairs = {};
  for (const [role, tok] of tokensOf(base.foreground))
    theme.pairs[role] = {
      fg: pathToRole(alias(tok.$value)),
      modeFg: Object.fromEntries(MODES.filter((m) => aliases[m][`foreground.${role}`])
        .map((m) => [m, pathToRole(aliases[m][`foreground.${role}`])])),
      min: ext(tok).min,
      label: tok.$description,
    };
  for (const m of MODES)
    for (const [section, { group, key }] of Object.entries(SECTIONS))
      for (const [k, tok] of tokensOf(modes[m][group]))
        for (const c of ext(tok).contrast ?? []) {
          const bg = pathToRole(alias(c.on));
          const tint = c.tint ? { tint: c.tint } : {};
          contrast.push({ fg: key(k), bg, mode: m, min: c.min, ...tint, section });
        }
  theme.contrast = contrast.map(({ section: _s, ...c }) => c);
  // Alpha overlay inks (the halftone dot): per-mode rgba, owned by no role.
  theme.overlay = {};
  for (const [k, tok] of tokensOf(modes.light.overlay))
    theme.overlay[k] = {
      ...Object.fromEntries(MODES.map((m) => [m, overlayRgba(modes[m].overlay[k].$value)])),
      ...(tok.$description ? { notes: tok.$description } : {}),
    };
  theme.shadowFloat = Object.fromEntries(
    MODES.map((m) => [m, shadowCss(modes[m].shadow.float.$value)]),
  );
  return theme;
};

const notes = (group) => (group?.$description ? { notes: group.$description } : {});
// Dimensions of a group; an alias takes its target's literal value.
const dims = (group, keyOf = (k) => k, docs = []) =>
  Object.fromEntries(
    tokensOf(group).map(([k, t]) => [keyOf(k), dim(resolveValue(t.$value, docs))]),
  );
const camel = (k) => k.replace(/-(\w)/g, (_, c) => c.toUpperCase());
// A density alias must name a token that exists; the CSS variable it becomes comes from its path.
const densityValue = (v, docs) => {
  if (typeof v !== "string" || !alias(v)) return dim(v);
  resolveValue(v, docs);
  return cssVar(alias(v));
};

const buildCore = (base, version) => {
  const e = ext(base);
  const T = e.typography;
  const font = Object.fromEntries(
    tokensOf(base.font).map(([k, t]) => {
      const [family, ...fallback] = resolveValue(t.$value, [base]);
      return [k, { family, fallback: famStack(fallback) }];
    }),
  );
  const typography = {};
  for (const [k, v] of Object.entries(T.roles)) typography[k] = { ...font[k], ...v };
  typography.tuiFallback = T.tuiFallback;
  typography.styles = {};
  for (const [k, t] of tokensOf(base.type.style)) {
    const { fontFamily, fontSize, fontWeight, lineHeight, letterSpacing } = t.$value;
    const fluid = ext(t).fluid;
    typography.styles[k] = {
      family: aliasPath(fontFamily).replace(/^font\./, ""),
      fontSize: dim(fontSize),
      lineHeight,
      fontWeight,
      ...(letterSpacing ? { letterSpacing: dim(letterSpacing) } : {}),
      // A fluid style keeps its minimum in fontSize, so targets without clamp() read the minimum.
      ...(fluid ? { fluidSize: `clamp(${dim(fontSize)}, ${fluid.preferred}, ${fluid.max})` } : {}),
    };
  }
  // Deprecated --type-scale-N: index N names the style it aliases.
  typography.scaleAliases = T.scaleAliases;
  typography.scale = T.scaleAliases.map((n) => parseFloat(typography.styles[n].fontSize));
  typography.scaling = {
    ...T.scaling,
    readableFloor: dim(base.type["readable-min"].$value),
    absoluteFloor: dim(base.type.floor.$value),
  };
  typography.notes = T.notes;

  const density = {};
  for (const [tier, g] of groupsOf(base.density)) {
    const d = {};
    for (const [k, t] of tokensOf(g)) d[camel(k)] = densityValue(t.$value, [base]);
    if (g.space) d.space = dims(g.space, (k) => k, [base]);
    density[tier] = d;
  }
  density.coarsePointerFloor = dim(base.density["coarse-pointer-floor"].$value);
  density.tui = ext(base.density).tui;
  Object.assign(density, notes(base.density));

  const motion = {};
  for (const [k, t] of tokensOf(base.motion)) {
    const { duration, timingFunction } = resolveValue(t.$value, [base]);
    motion[k] = {
      duration: dim(duration),
      css: bezier(timingFunction),
      hypr: timingFunction.join(","),
    };
    if (t.$description) motion[k].notes = t.$description;
  }
  const num = (group) => Object.fromEntries(tokensOf(group).map(([k, t]) => [k, t.$value]));
  const desktop = Object.fromEntries(
    tokensOf(base.desktop).map(([k, t]) => {
      const v = resolveValue(t.$value, [base]);
      return [camel(k), typeof v === "number" ? v : dim(v)];
    }),
  );
  return {
    meta: { ...e.meta, version },
    groups: e.groups,
    typography,
    spacing: dims(base.space),
    layout: dims(base.layout, camel),
    texture: { ...dims(base.texture, camel), ...notes(base.texture) },
    radii: { ...dims(base.radius, (k) => k, [base]), ...notes(base.radius) },
    breakpoints: { ...dims(base.breakpoint), ...notes(base.breakpoint) },
    zIndex: { ...num(base.z), ...notes(base.z) },
    borderWidth: { ...dims(base.border), ...notes(base.border) },
    focus: { ...dims(base.focus), ...notes(base.focus) },
    density,
    desktop,
    motion,
    sound: e.sound,
  };
};

// The resolver's `resolutionOrder` names sets and modifiers; a set contributes the base
// document, a modifier contributes the files of the context for the mode, in order.
const pointer = (resolver, ref) => {
  const node = ref.startsWith("#/")
    ? ref.slice(2).split("/").reduce((n, k) => n?.[k], resolver)
    : undefined;
  if (!node) throw new Error(`resolver: ${ref} names nothing`);
  return node;
};
export const resolveMode = (resolver, readJson, mode) => {
  let base = {};
  let layer = {};
  let afterModifier = false;
  for (const { $ref } of resolver.resolutionOrder) {
    const node = pointer(resolver, $ref);
    if (node.sources) {
      for (const s of node.sources) {
        const doc = readJson(s.$ref);
        base = mergeDocs(base, doc);
        // A set listed after a modifier overrides it: its tokens join the layer.
        if (afterModifier) layer = mergeDocs(layer, doc);
      }
    } else if (node.contexts) {
      const files = node.contexts[mode];
      if (!files) throw new Error(`resolver: ${$ref} has no context "${mode}"`);
      for (const f of files) layer = mergeDocs(layer, readJson(f.$ref));
      afterModifier = true;
    }
  }
  return { base, layer };
};

// The primitives of a merged mode document: { name: { hex, ramp? } }. They live in the DTCG
// group `palette`; the model's `theme.palette` holds the colour roles, not these.
const primitivesOf = (merged) =>
  Object.fromEntries(
    tokensOf(merged.palette).map(([name, tok]) => [
      name,
      { hex: hexOf(tok.$value), ...(ext(tok).ramp ? { ramp: ext(tok).ramp } : {}) },
    ]),
  );

// Every colour role and ANSI slot of a mode, as role key → alias paths followed to the literal.
const chainsOf = (merged, base) => {
  const docs = [merged, base];
  const chains = {};
  for (const { group, key } of Object.values(SECTIONS))
    for (const [k, tok] of tokensOf(merged[group]))
      chains[key(k)] = aliasChain(tok.$value, docs).hops;
  for (const [name, tok] of tokensOf(merged.ansi))
    chains[`ansi.${name}`] = aliasChain(tok.$value, docs).hops;
  return chains;
};

// readJson(path) → parsed JSON, paths relative to tokens/.
export const loadTokens = (readJson, version) => {
  const resolver = readJson("jylhis.resolver.json");
  const merged = Object.fromEntries(MODES.map((m) => [m, resolveMode(resolver, readJson, m)]));
  const { base } = merged[MODES[0]];
  const resolved = Object.fromEntries(
    MODES.map((m) => [m, resolveDoc(merged[m].layer, [base])]),
  );
  const modes = Object.fromEntries(MODES.map((m) => [m, resolved[m].doc]));
  const aliases = Object.fromEntries(MODES.map((m) => [m, resolved[m].aliases]));
  const theme = buildTheme(base, modes, aliases);
  theme.primitives = Object.fromEntries(MODES.map((m) => [m, primitivesOf(merged[m].layer)]));
  theme.chains = Object.fromEntries(MODES.map((m) => [m, chainsOf(merged[m].layer, base)]));
  // The file that defines each primitive: its base mode's, or the contrast layer's own.
  theme.primitiveSource = Object.fromEntries(
    MODES.map((m) => [
      m,
      Object.fromEntries(
        Object.keys(theme.primitives[m]).map((name) => [
          name,
          name in theme.primitives[baseMode(m)] ? baseMode(m) : m,
        ]),
      ),
    ]),
  );
  return { core: buildCore(base, version), theme };
};
