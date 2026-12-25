import { MODES, baseMode } from "./tokens.mjs";
// emit.mjs — pure generation logic for the Jylhis theming framework.
// No IO, no node deps: usable from bun (scripts/generate.mjs) and the browser.
// Inputs: the { core, theme } model from tokens.mjs.

export const hexToRgb = (h) => {
  const s = h.replace("#", "");
  const v =
    s.length === 3
      ? s
          .split("")
          .map((c) => c + c)
          .join("")
      : s;
  return [0, 2, 4].map((i) => parseInt(v.slice(i, i + 2), 16));
};
const chan = (c) => {
  const s = c / 255;
  return s <= 0.04045 ? s / 12.92 : Math.pow((s + 0.055) / 1.055, 2.4);
};
export const luminance = (h) => {
  const [r, g, b] = hexToRgb(h);
  return 0.2126 * chan(r) + 0.7152 * chan(g) + 0.0722 * chan(b);
};
export const contrast = (a, b) => {
  const l1 = luminance(a),
    l2 = luminance(b);
  const [hi, lo] = l1 > l2 ? [l1, l2] : [l2, l1];
  return (hi + 0.05) / (lo + 0.05);
};
export const round2 = (n) => Math.round(n * 100) / 100;
// fg at alpha a flattened over bg, as color-mix(in srgb, fg a, transparent) renders.
export const mixHex = (fg, bg, a) => {
  const [x, y] = [hexToRgb(fg), hexToRgb(bg)];
  const ch = (c, i) => Math.round(c * a + y[i] * (1 - a)).toString(16).padStart(2, "0");
  return "#" + x.map(ch).join("");
};
// A contrast claim measured as stated: fg on its ground, or on a tint of fg over
// that ground when the claim names one (the Alert body: status at 10%).
export const claimContrast = (c, roles, palette) => {
  const fg = roles[c.fg][c.mode];
  const ground = palette[c.bg][c.mode];
  return contrast(fg, c.tint ? mixHex(fg, ground, c.tint) : ground);
};

// Every colour role of a theme as { role: { light, dark } }, palette+syntax+status flattened.
export const roleMap = (t) => {
  const out = {};
  for (const section of ["palette", "syntax", "status", "chart"])
    for (const [k, v] of Object.entries(t[section] || {})) out[k] = v;
  return out;
};

const rgba = (hex, a) => {
  const [r, g, b] = hexToRgb(hex);
  return `rgba(${r}, ${g}, ${b}, ${a})`;
};

// ── tokens.css ──────────────────────────────────────────────────────────────
const colorBlock = (t, mode) => {
  const p = t.palette,
    s = t.syntax,
    st = t.status,
    L = [];
  const v = (r) => p[r][mode];
  L.push(
    "  /* Background */",
    `  --color-bg: ${v("bg")};`,
    `  --color-bg-subtle: ${v("bg-subtle")};`,
  );
  L.push(
    "  /* Surface */",
    `  --color-surface: ${v("surface")};`,
    `  --color-surface-raised: ${v("surface-raised")};`,
  );
  L.push(
    "  /* Text */",
    `  --color-text: ${v("text")};`,
    `  --color-text-muted: ${v("text-muted")};`,
    `  --color-text-heading: ${v("text-heading")};`,
    `  --color-text-faint: ${v("text-faint")};`,
    "  /* Frame: field names, table heads, keys (ochre by day, amber by night) */",
    `  --color-label: ${v("label")};`,
  );
  L.push(
    "  /* Primary: the one signal per page (SBB red by day, amber by night) */",
    `  --color-primary: ${v("primary")};`,
    `  --color-primary-hi: ${v("primary-hi")};`,
    `  --color-primary-lo: ${v("primary-lo")};`,
    `  --color-primary-edge: ${v("primary-edge")};`,
    "  /* Links and focus */",
    `  --color-link: ${v("link")};`,
    `  --color-link-underline-hover: ${v("link-underline-hover")};`,
    `  --color-focus-ring: ${v("focus-ring")};`,
    `  --color-selection-bg: ${v("selection-bg")};`,
    `  --color-cursor: ${v("cursor")};`,
    // Per mode block, not only :root: a custom property resolves its var() where
    // it is declared, so a :root ring would keep the page ring in a scoped panel.
    "  --focus-ring: var(--focus-ring-width) solid var(--color-focus-ring);",
  );
  if (p["destructive"]) L.push(`  --color-destructive: ${v("destructive")};`);
  if (p["destructive-face"]) L.push(`  --color-destructive-face: ${v("destructive-face")};`);
  L.push(
    "  /* Borders */",
    `  --color-border: ${v("border")};`,
    `  --color-border-strong: ${v("border-strong")};`,
    `  --color-rule: ${v("rule")};`,
    "  /* Bevel: pressable controls only */",
    `  --color-bevel-face: ${v("bevel-face")};`,
    `  --color-bevel-hi: ${v("bevel-hi")};`,
    `  --color-bevel-lo: ${v("bevel-lo")};`,
    `  --color-bevel-edge: ${v("bevel-edge")};`,
  );
  L.push(
    "  /* Code */",
    `  --color-code-bg: ${v("bg-subtle")};`,
    `  --color-code-text: ${v("text")};`,
    `  --color-code-border: ${v("border")};`,
  );
  L.push("  /* Syntax */");
  for (const [k, e] of Object.entries(s))
    L.push(`  --color-${k.replace("syn-", "syntax-")}: ${e[mode]};`);
  L.push(`  --color-syntax-tag: ${s["syn-type"][mode]};`);
  L.push("  /* Syntax emphasis — themes may carry meaning in weight/style instead of hue */");
  for (const [k, e] of Object.entries(s)) {
    const b = k.replace("syn-", "syntax-");
    L.push(`  --${b}-weight: ${e.weight || 400}; /* @kind other */`);
    L.push(`  --${b}-style: ${e.style || "normal"}; /* @kind other */`);
  }
  L.push("  /* Status */");
  for (const [k, e] of Object.entries(st)) L.push(`  --color-${k}: ${e[mode]};`);
  L.push("  /* Chart: the Du Bois palette, inside charts only */");
  for (const [k, e] of Object.entries(t.chart || {})) L.push(`  --color-${k}: ${e[mode]};`);
  if (t.shadowFloat) L.push(`  --shadow-float: ${t.shadowFloat[mode]}; /* @kind shadow */`);
  // Foreground pairs. The accent pairs stay in the tokens for the desktop
  // targets; the web has no accent variables since 7.0.
  for (const [role, pr] of Object.entries(t.pairs || {}))
    if (!role.startsWith("accent")) L.push(`  --color-${role}-foreground: ${p[pr.modeFg?.[mode] ?? pr.fg][mode]};`);
  L.push(`  --color-scrim: ${rgba(v("scrim"), (t.scrimAlpha || {})[mode] ?? 0.45)};`);
  for (const [k, e] of Object.entries(t.overlay || {})) L.push(`  --color-${k}: ${e[mode]};`);
  return L.join("\n");
};

// The radius variables: none and the one default corner.
export const radiusLines = (radii) => [
  "  --radius-none: " + radii.none + ";",
  "  --radius: " + radii.default + ";",
];

// The type styles: size, line height, weight and letter spacing per style plus
// a --type-<name> font shorthand (--font-<name> would collide with the families).
const typeStyleLines = (T) => {
  const L = [];
  for (const [n, s] of Object.entries(T.styles)) {
    const size = s.fluidSize ?? s.fontSize;
    L.push(`  --type-${n}-size: ${size};`);
    L.push(`  --type-${n}-line-height: ${s.lineHeight}; /* @kind other */`);
    L.push(`  --type-${n}-weight: ${s.fontWeight}; /* @kind other */`);
    if (s.letterSpacing) L.push(`  --type-${n}-letter-spacing: ${s.letterSpacing};`);
    const short = `${s.fontWeight} ${size}/${s.lineHeight} var(--font-${s.family})`;
    L.push(`  --type-${n}: ${short}; /* @kind other */`);
  }
  return L;
};

export const emitTokensCss = (core, def) => {
  const T = core.typography,
    out = [];
  out.push(
    "/*",
    " * tokens.css — GENERATED from tokens/*.tokens.json. Do not edit by hand.",
    ' * Modes: data-mode="light|dark" on <html> picks one; with no data-mode the',
    " * page follows the OS (prefers-color-scheme). Print is always light.",
    " */",
    "",
    // Declared first so it is the lowest layer: unlayered rules and any layer
    // a consumer declares later (utility classes) win over the scope rule.
    "@layer ds.base;",
    "",
  );
  out.push(`/* ${def.meta.name} — ${def.meta.modes.light} (default) */`);
  out.push(":root {", "  color-scheme: light;");
  out.push(colorBlock(def, "light"));
  out.push("  /* Spacing */");
  for (const [k, v] of Object.entries(core.spacing)) out.push(`  --space-${k}: ${v};`);
  out.push("  /* Layout */");
  out.push(
    `  --layout-max: ${core.layout.max};`,
    `  --layout-measure: ${core.layout.measure};`,
    `  --layout-rail: ${core.layout.rail};`,
    `  --layout-rail-collapsed: ${core.layout.railCollapsed};`,
    `  --layout-header-height: ${core.layout.headerHeight};`,
    `  --layout-header-height-compact: ${core.layout.headerHeightCompact};`,
    `  --layout-content-max: ${core.layout.contentMax};`,
    `  --layout-margin-width: ${core.layout.marginWidth};`,
    `  --layout-gap: ${core.layout.gap};`,
    `  --layout-padding-mobile: ${core.layout.paddingMobile};`,
  );
  out.push("  /* Radii: one corner */", ...radiusLines(core.radii));
  out.push("  /* Border widths */");
  for (const [k, v] of Object.entries(core.borderWidth))
    if (k !== "notes") out.push(`  --border-${k}: ${v};`);
  out.push("  /* Drawn parts of components */");
  for (const [k, v] of Object.entries(core.parts))
    if (k !== "notes") out.push(`  --part-${k}: ${v};${typeof v === "number" ? " /* @kind other */" : ""}`);
  out.push("  /* Z-index layers */");
  for (const [k, v] of Object.entries(core.zIndex))
    if (k !== "notes") out.push(`  --z-${k}: ${v}; /* @kind other */`);
  out.push(
    `  /* Breakpoints — reference only; @media rules repeat these literally: sm ${core.breakpoints.sm} · md ${core.breakpoints.md} */`,
  );
  out.push(
    `  --breakpoint-sm: ${core.breakpoints.sm};`,
    `  --breakpoint-md: ${core.breakpoints.md};`,
  );
  out.push("  /* Font families */");
  out.push(`  --font-display: "${T.display.family}", ${T.display.fallback};`);
  out.push(`  --font-body: "${T.body.family}", ${T.body.fallback};`);
  out.push(`  --font-prose: "${T.prose.family}", ${T.prose.fallback};`);
  out.push(`  --font-mono: "${T.mono.family}", ${T.mono.fallback};`);
  if (T.numeric) out.push(`  --font-numeric: "${T.numeric.family}", ${T.numeric.fallback};`);
  out.push("  --font-heading: var(--font-display);");
  out.push("  /* Type styles */", ...typeStyleLines(T));
  out.push("  /* Type scaling floors */");
  out.push(
    `  --type-readable-min: ${T.scaling.readableFloor};`,
    `  --type-floor: ${T.scaling.absoluteFloor};`,
  );
  out.push(
    "  /* Texture: the halftone field */",
    `  --halftone-pitch: ${core.texture.halftonePitch};`,
    `  --halftone-dot-radius: ${core.texture.halftoneDotRadius};`,
  );
  out.push("  /* Density — the default box; density.css owns the full axis */");
  const dd = core.density.default;
  out.push(
    `  --cell-h: ${dd.cellH};`,
    `  --control-h: ${dd.controlH};`,
    `  --touch-min: ${dd.touchMin};`,
  );
  out.push("  /* Focus ring */");
  out.push(
    `  --focus-ring-width: ${core.focus.width};`,
    `  --focus-ring-offset: ${core.focus.offset};`,
  );
  out.push("  /* Transitions */");
  for (const [k, m] of Object.entries(core.motion))
    out.push(`  --transition-${k}: ${m.duration} ${m.css}; /* @kind other */`);
  out.push("}", "");
  out.push(
    "/* Coarse pointers get the touch floor, as in density.css */",
    "@media (pointer: coarse) {",
    "  :root {",
    `    --cell-h: ${core.density.coarsePointerFloor};`,
    `    --control-h: ${core.density.coarsePointerFloor};`,
    `    --touch-min: ${core.density.coarsePointerFloor};`,
    "  }",
    "}",
    "",
  );
  out.push(`/* ${def.meta.name} — ${def.meta.modes.dark} */`);
  const dark = colorBlock(def, "dark");
  const indent = (text) => text.replace(/^/gm, "  ");
  out.push('[data-mode="dark"] {', "  color-scheme: dark;", dark, "}", "");
  // Either mode scopes to any subtree: a light panel inside a dark page.
  out.push(`/* ${def.meta.name} — ${def.meta.modes.light}, scoped */`);
  out.push('[data-mode="light"] {', "  color-scheme: light;", colorBlock(def, "light"), "}", "");
  // `color` inherits as a resolved value, so a scoped subtree would keep the
  // page's ink on the page's ground. :where() keeps it at zero specificity and
  // the ds.base layer puts it under every unlayered or later-layered rule.
  out.push("/* A mode scope paints its own ink and ground; any rule overrides it */");
  out.push(
    "@layer ds.base {",
    "  :where([data-mode]) {",
    "    color: var(--color-text);",
    "    background-color: var(--color-bg);",
    "  }",
    "}",
    "",
  );
  // No explicit mode: follow the OS. :root:not([data-mode]) outranks :root.
  out.push(`/* ${def.meta.modes.dark} when the page sets no mode and the OS prefers dark */`);
  out.push(
    "@media (prefers-color-scheme: dark) {",
    "  :root:not([data-mode]) {",
    "    color-scheme: dark;",
    indent(dark),
    "  }",
    "}",
    "",
  );
  // Paper prints: a page printed from dark mode takes the light values.
  out.push("/* Print — paper is always the light mode */");
  out.push(
    "@media print {",
    '  :root:not([data-mode]),',
    '  [data-mode="dark"] {',
    "    color-scheme: light;",
    indent(colorBlock(def, "light")),
    "  }",
    "}",
    "",
  );
  out.push(emitContrastCss((mode) => colorBlock(def, mode)));
  return out.join("\n");
};

// ── tokens-data.js ──────────────────────────────────────────────────────────
const themeData = (t) => {
  const roles = roleMap(t);
  const grounds = new Set([
    "bg",
    "bg-subtle",
    "surface",
    "surface-raised",
    "scrim",
    "border",
    "border-strong",
    "selection-bg",
    "cursor",
    "accent-subtle",
  ]);
  const tag = (r) => (r >= 7 ? "AAA" : r >= 4.5 ? "AA" : "fail");
  const swatchContrast = Object.fromEntries(MODES.map((m) => [m, {}]));
  for (const mode of MODES)
    for (const [role, v] of Object.entries(roles)) {
      if (grounds.has(role)) continue;
      const ratio = round2(contrast(v[mode], t.palette.bg[mode]));
      swatchContrast[mode][role] = { ratio, tag: tag(ratio) };
    }
  const contrastPairs = (t.contrast || []).map((c) => ({
    ...c,
    measured: round2(claimContrast(c, roles, t.palette)),
  }));
  return {
    meta: t.meta,
    palette: t.palette,
    syntax: t.syntax,
    status: t.status,
    chart: t.chart,
    overlay: t.overlay,
    shadowFloat: t.shadowFloat,
    ansi: t.ansi,
    pairs: t.pairs,
    swatchContrast,
    contrastPairs,
  };
};
export const emitTokensData = (core, theme) => {
  const { meta: defMeta, ...def } = themeData(theme);
  const data = {
    ...def,
    meta: { ...core.meta, theme: "jylhis", themeMeta: defMeta },
    groups: core.groups,
    typography: core.typography,
    spacing: core.spacing,
    layout: core.layout,
    texture: core.texture,
    radii: core.radii,
    breakpoints: core.breakpoints,
    zIndex: core.zIndex,
    borderWidth: core.borderWidth,
    parts: core.parts,
    focus: core.focus,
    density: core.density,
    motion: core.motion,
  };
  return (
    "// tokens-data.js — GENERATED from tokens/*.tokens.json. Do not edit by hand.\n" +
    "// Single theme: top level IS the theme. Includes contrastPairs + swatchContrast.\n" +
    "export const tokens = " +
    JSON.stringify(data, null, 2) +
    ";\n"
  );
};

// ── density.css ─────────────────────────────────────────────────────────────
// The data-density axis: three scopes on <html> (comfortable, default,
// compact). Only the box changes; type size does not. Row and control heights
// are the tokens components read (--cell-h, --control-h); the spacing steps
// below md are remapped with them. Values come from base.tokens.json#density.
export const emitDensityCss = (core) => {
  const d = core.density;
  const box = (tier) => {
    const t = d[tier];
    return [
      `  --cell-h: ${t.cellH};`,
      `  --control-h: ${t.controlH};`,
      `  --touch-min: ${t.touchMin};`,
      `  --density-gutter: ${t.gutter};`,
      `  --density-row-gap: ${t.rowGap};`,
    ];
  };
  const L = [];
  L.push(
    "/*",
    " * density.css — the data-density axis.",
    " *",
    " * Three scopes on <html>: comfortable, default, compact. Only the box changes;",
    " * type size does not. Row and control heights are the tokens components read",
    " * (--cell-h, --control-h); the spacing steps below md are remapped with them,",
    " * because a tighter row with the same gutters just looks cramped.",
    " *",
    " * 40px is the default floor and 32px the absolute one. 44px is the floor a",
    " * coarse pointer gets in place of the compact box, the guideline drawn for",
    " * imprecise thumbs on glass. Default rows are full-width with the whole row",
    " * as the target, and 40px buys a visible extra row on a phone.",
    " */",
    "",
  );
  // Every scope states every remapped step, a tier's own value or else the default's, so a scope
  // nested in another tier (compact inside comfortable) does not inherit the outer tier's steps.
  const steps = (tier) =>
    Object.entries({ ...d.default.space, ...d[tier].space }).map(([k, v]) => `  --space-${k}: ${v};`);
  L.push(":root,", '[data-density="default"] {', ...box("default"), ...steps("default"), "}", "");
  L.push('[data-density="comfortable"] {', ...box("comfortable"));
  L.push(...steps("comfortable"));
  L.push("}", "");
  L.push('[data-density="compact"] {', ...box("compact"));
  L.push(...steps("compact"));
  L.push("}", "");
  L.push(
    "/* Coarse pointers get the touch floor at default and compact density,",
    "   whatever the attribute says; comfortable is already above it. */",
    "@media (pointer: coarse) {",
    '  :root:not([data-density="comfortable"]),',
    '  [data-density="default"],',
    '  [data-density="compact"] {',
    `    --cell-h: ${d.coarsePointerFloor};`,
    `    --control-h: ${d.coarsePointerFloor};`,
    `    --touch-min: ${d.coarsePointerFloor};`,
    "  }",
    "}",
    "",
  );
  return L.join("\n");
};

// ── gtk.css ─────────────────────────────────────────────────────────────────
// GTK3/4 Adwaita override, emitted per (theme, mode) polarity. Top-level
// @define-color only: GTK3 cannot parse custom properties, and GTK4 user CSS
// loads after the theme, so a .dark custom-prop block can never win. Polarity
// is chosen at install time by picking the file.
// mode "template" emits the same sheet with {{token:<role>}} and {{shade}}
// placeholders (platforms/gtk/jylhis.css.in): filling it with a mode's hexes
// gives that mode's sheet byte for byte, which is how marchyo's runtime theme
// layer recolours GTK without mapping hexes back to roles. A contrast sheet is the
// same fill with gtkContrastTail after it.
export const emitGtkCss = (t, mode) => {
  const tpl = mode === "template";
  const v = (r) => (tpl ? `{{token:${r}}}` : roleMap(t)[r][mode]);
  const fg = v("bg"); // foreground-on-fill is the opposite ground
  // A fill's label is its declared foreground pair (design(7) constraint 4).
  const on = (r) => v(t.pairs[r].fg);
  const shade = tpl ? "{{shade}}" : rgba(v("text"), 0.08);
  const L = [];
  L.push(
    `/* Jylhis GTK 3 / GTK 4 theme overrides — ${t.meta.name}`,
    // No "/*" inside this comment: GTK's CSS parser warns on it in every
    // GTK app.
    " * GENERATED from tokens/<set>.tokens.json. Do not edit by hand.",
    " * Install as ~/.config/gtk-3.0/gtk.css AND ~/.config/gtk-4.0/gtk.css",
    " * for the polarity this file carries (GTK has no runtime variant switch",
    " * for user CSS). Pair it with the matching gsettings color-scheme:",
    " * prefer-light for jylhis-light.css, prefer-dark for jylhis-dark.css.",
    " */",
    "",
  );
  L.push(
    "@define-color accent_color          " + v("accent") + ";",
    "@define-color accent_bg_color       " + v("accent") + ";",
    "@define-color accent_fg_color       " + on("accent") + ";",
    "@define-color accent_hover          " + v("accent-hover") + ";",
    "@define-color focus_ring_color      " + v("focus-ring") + ";",
    "",
  );
  // Irreversible actions take `destructive`, never status red (constraint 7);
  // error_* below stays the status colour.
  L.push(
    "@define-color destructive_color     " + v("destructive") + ";",
    "@define-color destructive_bg_color  " + v("destructive") + ";",
    "@define-color destructive_fg_color  " + on("destructive") + ";",
    "@define-color success_color         " + v("status-ok") + ";",
    "@define-color success_bg_color      " + v("status-ok") + ";",
    "@define-color success_fg_color      " + fg + ";",
    "@define-color warning_color         " + v("status-warn") + ";",
    "@define-color warning_bg_color      " + v("status-warn") + ";",
    "@define-color warning_fg_color      " + fg + ";",
    "@define-color error_color           " + v("status-err") + ";",
    "@define-color error_bg_color        " + v("status-err") + ";",
    "@define-color error_fg_color        " + fg + ";",
    "",
  );
  L.push(
    "@define-color window_bg_color        " + v("bg") + ";",
    "@define-color window_fg_color        " + v("text") + ";",
    "@define-color view_bg_color          " + v("surface-raised") + ";",
    "@define-color view_fg_color          " + v("text") + ";",
    "@define-color headerbar_bg_color     " + v("surface") + ";",
    "@define-color headerbar_fg_color     " + v("text-heading") + ";",
    "@define-color headerbar_border_color " + v("border") + ";",
    "@define-color sidebar_bg_color       " + v("bg-subtle") + ";",
    "@define-color sidebar_fg_color       " + v("text") + ";",
    "@define-color card_bg_color          " + v("surface-raised") + ";",
    "@define-color popover_bg_color       " + v("surface-raised") + ";",
    "",
  );
  // libadwaita fills every named colour a sheet leaves out with stock grey,
  // which shows in unfocused windows, dialogs and the overview.
  L.push(
    "@define-color headerbar_backdrop_color         " + v("bg") + ";",
    "@define-color headerbar_shade_color            " + shade + ";",
    "@define-color sidebar_backdrop_color           " + v("bg-subtle") + ";",
    "@define-color sidebar_shade_color              " + shade + ";",
    "@define-color sidebar_border_color             " + v("border") + ";",
    "@define-color secondary_sidebar_bg_color       " + v("surface") + ";",
    "@define-color secondary_sidebar_fg_color       " + v("text") + ";",
    "@define-color secondary_sidebar_backdrop_color " + v("surface") + ";",
    "@define-color secondary_sidebar_shade_color    " + shade + ";",
    "@define-color secondary_sidebar_border_color   " + v("border") + ";",
    "@define-color card_fg_color                    " + v("text") + ";",
    "@define-color card_shade_color                 " + shade + ";",
    "@define-color popover_fg_color                 " + v("text") + ";",
    "@define-color popover_shade_color              " + shade + ";",
    "@define-color dialog_bg_color                  " + v("surface-raised") + ";",
    "@define-color dialog_fg_color                  " + v("text") + ";",
    "@define-color thumbnail_bg_color               " + v("surface-raised") + ";",
    "@define-color thumbnail_fg_color               " + v("text") + ";",
    "@define-color overview_bg_color                " + v("bg-subtle") + ";",
    "@define-color overview_fg_color                " + v("text") + ";",
    "",
  );
  L.push(
    "@define-color borders          " + v("border") + ";",
    "@define-color shade_color      " + shade + ";",
    "",
  );
  L.push(GTK_WIDGET_RULES);
  // GTK_WIDGET_RULES ends with its own newline; strip it here so the final
  // '+ \n' leaves exactly one EOF newline (the repo's end-of-file-fixer
  // contract — a trailing blank line made every generate run dirty).
  return L.join("\n").replace(/\n$/, "") + "\n" + (tpl ? "" : gtkContrastTail(t, mode));
};

// What a contrast sheet changes beyond the colour values: the wider focus ring, and a fill
// label that the mode pairs with another role. Empty for the base modes. GTK takes the last
// @define-color of a name.
export const gtkContrastTail = (t, mode) => {
  if (baseMode(mode) === mode) return "";
  const label = (r) => t.pairs[r].modeFg?.[mode];
  const defines = [["accent", "accent_fg_color"], ["destructive", "destructive_fg_color"]]
    .filter(([r]) => label(r))
    .map(([r, name]) => `@define-color ${name} ${roleMap(t)[label(r)][mode]};`);
  return ["", "/* More contrast */", ...defines,
    `${GTK_FOCUS.map((w) => `${w}:focus`).join(",\n")},\nrow:focus {`,
    `    outline-width: ${CONTRAST_WIDTHS.focus};`, "}", ""].join("\n");
};

// The widgets that take the ring outside their box. The ring rule names :focus, because GTK 3
// has no :focus-visible and drops a rule that uses it.
const GTK_FOCUS = ["button", "switch", "checkbutton", "radiobutton", "textview"];

// Polarity-free widget rules: every colour goes through @define-color or a
// GTK color function (shade/alpha), so the same text serves light and dark.
// No -gtk-icon-style here: "regular" swaps every symbolic icon for the icon
// theme's fixed-colour artwork, which GTK cannot recolour to the text colour.
// The focus ring names its widgets: a bare * also rings popovers and the text
// node inside an entry, on top of the ring the toolkit theme already draws.
const GTK_WIDGET_RULES = `/* ────────────────────────────────────
   Focus — design-components(7) Keyboard
   ──────────────────────────────────── */

${GTK_FOCUS.map((w) => `${w}:focus`).join(",\n")} {
    outline: 2px solid @focus_ring_color;
    outline-offset: 2px;
}

/* Inside the row, so the focused row differs from a selected one */
row:focus {
    outline: 2px solid @focus_ring_color;
    outline-offset: -2px;
}

/* GTK 4 only: a pointer press moves the focus without a ring. GTK 3 draws an outline for
 * keyboard focus only. It drops this rule and logs one parser warning. */
${[...GTK_FOCUS, "row"].map((w) => `${w}:focus:not(:focus-visible)`).join(",\n")} {
    outline: none;
}

/* ────────────────────────────────────
   Selected — the universal language
   ──────────────────────────────────── */

row:selected,
treeview:selected,
list > row:selected,
.navigation-sidebar > row:selected {
    background: alpha(@accent_color, 0.15);
    color: @window_fg_color;
    box-shadow: inset 3px 0 0 @accent_color;
    border-radius: 0;
}

/* ────────────────────────────────────
   Buttons — flatten, warm
   ──────────────────────────────────── */

button {
    transition: background 150ms cubic-bezier(0.25, 0.1, 0.25, 1);
}

button.suggested-action,
button.default {
    background: @accent_color;
    color: @accent_fg_color;
    border: 1px solid transparent;
}

button.suggested-action:hover {
    background: shade(@accent_color, 0.92);
}

button.destructive-action {
    background: @destructive_color;
    color: @destructive_fg_color;
    border: 1px solid transparent;
}

/* ────────────────────────────────────
   Entry / input
   ──────────────────────────────────── */

entry {
    background: @view_bg_color;
}

/* ────────────────────────────────────
   Links — same as web
   ──────────────────────────────────── */

*:link,
button.link,
button:link > label {
    color: @accent_color;
    text-decoration-color: @accent_color;
}

*:link:hover,
button.link:hover,
button:link:hover > label {
    color: shade(@accent_color, 0.85);
}

/* ────────────────────────────────────
   Switches / checkbuttons
   ──────────────────────────────────── */

switch:checked {
    background: @accent_color;
}

check:checked,
radio:checked {
    background: @accent_color;
    color: @accent_fg_color;
}

/* ────────────────────────────────────
   Scrollbar
   ──────────────────────────────────── */

scrollbar slider {
    background: @borders;
    min-width: 8px;
    min-height: 8px;
}

scrollbar slider:hover {
    background: @window_fg_color;
}

/* ────────────────────────────────────
   Nautilus path bar
   ──────────────────────────────────── */

.nautilus-pathbar {
    background-color: @sidebar_bg_color;
}
`;

// "jylhis-light-contrast", "JylhisLightContrast" and "Jylhis Light Contrast".
const capitals = (mode) => mode.split("-").map((x) => x[0].toUpperCase() + x.slice(1));
const modeNames = (t, mode) => ({
  slug: `jylhis-${mode}`,
  name: `Jylhis${capitals(mode).join("")}`,
  label: `${t.meta.name} ${capitals(mode).join(" ")}`,
});

// The contrast variants also draw wider lines (design(7) More contrast). Border steps and the
// focus ring that this list leaves out keep their base width.
export const CONTRAST_WIDTHS = { hairline: "2px", rule: "2px", bevel: "2px", focus: "3px" };

// ── Plymouth ────────────────────────────────────────────────────────────────
// A script theme per mode, drawn as text with no image files: the mark on bg, the passphrase
// prompt and the boot messages. Plymouth's script API takes colours as 0-1 floats, so the
// values come from the tokens here and a palette change cannot leave them behind.
// Plymouth finds a theme as <name>/<name>.plymouth and needs absolute paths in it.
export const plymouthRgb = (hex) =>
  hexToRgb(hex)
    .map((c) => (c / 255).toFixed(3))
    .join(", ");
export const emitPlymouthTheme = (t, mode) => {
  const { slug, label } = modeNames(t, mode);
  const dir = `/usr/share/plymouth/themes/${slug}`;
  return [
    `# ${label}. GENERATED from tokens/*.tokens.json. Do not edit by hand.`,
    "[Plymouth Theme]",
    `Name=${label}`,
    `Description=Jylhis design system, ${mode} mode. Text only, no images.`,
    "ModuleName=script",
    "",
    "[script]",
    `ImageDir=${dir}`,
    `ScriptFile=${dir}/${slug}.script`,
    "",
  ].join("\n");
};
export const emitPlymouthScript = (t, mode) => {
  const rgb = (r) => plymouthRgb(t.palette[r][mode]);
  return `# ${modeNames(t, mode).label}. GENERATED from tokens/*.tokens.json. Do not edit by hand.
#
# The mark on bg, with no image assets: every colour is a token. The fonts are names that
# Plymouth resolves in the initrd. Without IBM Plex Mono there it uses the boot font.

Window.SetBackgroundTopColor(${rgb("bg")});
Window.SetBackgroundBottomColor(${rgb("bg")});

# The mark: jy in text-heading, the chevron in primary. 42pt is 56px at 96 dpi.
jy.image = Image.Text("jy ", ${rgb("text-heading")}, 1, "IBM Plex Mono 42");
chevron.image = Image.Text("❯", ${rgb("primary")}, 1, "IBM Plex Mono 42");
jy.sprite = Sprite(jy.image);
chevron.sprite = Sprite(chevron.image);
mark.x = Window.GetWidth() / 2 - (jy.image.GetWidth() + chevron.image.GetWidth()) / 2;
mark.y = Window.GetHeight() / 2 - jy.image.GetHeight();
jy.sprite.SetPosition(mark.x, mark.y, 1);
chevron.sprite.SetPosition(mark.x + jy.image.GetWidth(),
                           mark.y + (jy.image.GetHeight() - chevron.image.GetHeight()) / 2, 1);

# One line of centered text under the mark.
prompt.sprite = Sprite();
answer.sprite = Sprite();
message.sprite = Sprite();

fun show_line(sprite, text, y, red, green, blue) {
  image = Image.Text(text, red, green, blue, 1, "IBM Plex Mono 12");
  sprite.SetImage(image);
  sprite.SetPosition(Window.GetWidth() / 2 - image.GetWidth() / 2, y, 1);
  sprite.SetOpacity(1);
}
prompt.y = Window.GetHeight() / 2 + 48;
answer.y = prompt.y + 32;
message.y = Window.GetHeight() - 64;

# The passphrase: the prompt of the system in text-muted, one bullet per character in text.
fun display_password(text, bullets) {
  show_line(prompt.sprite, text, prompt.y, ${rgb("text-muted")});
  line = "›";
  for (i = 0; i < bullets; i++) line = line + "•";
  show_line(answer.sprite, line, answer.y, ${rgb("text")});
}
Plymouth.SetDisplayPasswordFunction(display_password);

fun display_question(text, entry) {
  show_line(prompt.sprite, text, prompt.y, ${rgb("text-muted")});
  show_line(answer.sprite, "› " + entry, answer.y, ${rgb("text")});
}
Plymouth.SetDisplayQuestionFunction(display_question);

fun display_normal() {
  prompt.sprite.SetOpacity(0);
  answer.sprite.SetOpacity(0);
}
Plymouth.SetDisplayNormalFunction(display_normal);

fun display_message(text) {
  show_line(message.sprite, text, message.y, ${rgb("text")});
}
Plymouth.SetDisplayMessageFunction(display_message);

fun hide_message(text) {
  message.sprite.SetOpacity(0);
}
Plymouth.SetHideMessageFunction(hide_message);
`;
};

// ── platform templates ──────────────────────────────────────────────────────
// A platform target is one committed template in platforms/_reference/, filled per mode:
//   {{token:<role>}}      the role's colour in the mode (the matugen syntax marchyo also reads)
//   {{base:<role>}}       its colour in the base mode, light or dark
//   {{dim:<group>.<key>}} a number of tokens/base.tokens.json: px, ms or a count, no unit
//   {{slug}} {{name}} {{label}}   jylhis-light, JylhisLight, Jylhis Light
// Roles are the generator's keys (bg, syn-keyword, status-err, chart-1) and ansi-<slot>. A
// colour filter picks the form: none → #rrggbb, |bare → rrggbb, |gpl → "RRR GGG BBB".
const PLACEHOLDER = /\{\{(?:(token|base):([a-z0-9-]+)(?:\|([a-z]+))?|dim:([a-zA-Z.-]+)|(slug|name|label))\}\}/g;
export const templateRoles = (theme, mode) => {
  const out = {};
  for (const [role, e] of Object.entries(roleMap(theme))) out[role] = e[mode];
  for (const a of theme.ansi) out[`ansi-${a.name}`] = a[mode];
  return out;
};
const FILTERS = {
  hex: (h) => h,
  bare: (h) => h.slice(1),
  gpl: (h) => hexToRgb(h).map((c) => String(c).padStart(3)).join(" "),
};
// Lengths as px numbers at a 16px root, times as ms, counts as they are.
const plainNumber = (v) => {
  if (typeof v === "number") return v;
  const m = /^(\d*\.?\d+)(px|rem|ms)$/.exec(v ?? "");
  return m ? Number(m[1]) * (m[2] === "rem" ? 16 : 1) : undefined;
};
const templateDims = (core, mode) => {
  const contrast = baseMode(mode) === mode ? {} : CONTRAST_WIDTHS;
  const groups = {
    border: { ...core.borderWidth, ...contrast },
    desktop: core.desktop,
    radius: core.radii,
    type: Object.fromEntries(Object.entries(core.typography.styles).map(([k, s]) => [k, s.fontSize])),
  };
  return Object.fromEntries(Object.entries(groups).flatMap(([g, values]) =>
    Object.entries(values).flatMap(([k, v]) => {
      const n = plainNumber(v);
      return n === undefined ? [] : [[`${g}.${k}`, n]];
    })));
};
// Every {{…}} in a template, checked: [text, problem] for each malformed one
// (bad syntax, unknown filter, role or dimension).
export const templateProblems = (text, core, theme, mode) => {
  const roles = templateRoles(theme, mode);
  const dims = templateDims(core, mode);
  return [...text.matchAll(/\{\{[^{}]*(\}\})?/g)].flatMap(([raw, closed]) => {
    if (!closed) return [[raw, "is an unterminated placeholder"]];
    const m = new RegExp(`^${PLACEHOLDER.source}$`).exec(raw);
    if (!m) return [[raw, "is not a placeholder of scripts/lib/emit.mjs"]];
    const [, , role, filter, dim] = m;
    if (filter && !FILTERS[filter]) return [[raw, `names unknown filter |${filter}`]];
    if (role && !(role in roles)) return [[raw, "names an unknown role"]];
    if (dim && !(dim in dims)) return [[raw, "names an unknown dimension"]];
    return [];
  });
};
export const fillTemplate = (text, core, theme, mode) => {
  const [bad] = templateProblems(text, core, theme, mode);
  if (bad) throw new Error(`template placeholder ${bad[0]} ${bad[1]}`);
  const roles = { token: templateRoles(theme, mode), base: templateRoles(theme, baseMode(mode)) };
  const dims = templateDims(core, mode);
  const names = modeNames(theme, mode);
  return text.replace(PLACEHOLDER, (_, set, role, filter = "hex", dim, name) =>
    set ? FILTERS[filter](roles[set][role].toLowerCase()) : dim ? String(dims[dim]) : names[name],
  );
};

// Template registry: [template, outPattern]. In a pattern {m} is the mode and {P} the
// PascalCase name (JylhisLight).
export const TARGETS = [
  ["platforms/_reference/rofi/jylhis.rasi", "platforms/rofi/jylhis-{m}.rasi"],
  ["platforms/_reference/hyprland/jylhis.lua", "platforms/hyprland/jylhis-{m}.lua"],
  ["platforms/_reference/gimp/jylhis.gpl", "platforms/gimp/jylhis-{m}.gpl"],
  ["platforms/_reference/kvantum/Jylhis.kvconfig", "platforms/kvantum/{P}/{P}.kvconfig"],
  ["platforms/_reference/mako/config", "platforms/mako/config-{m}"],
  ["platforms/_reference/waybar/style.css", "platforms/waybar/style-{m}.css"],
  ["platforms/_reference/bat/jylhis.tmTheme", "platforms/bat/jylhis-{m}.tmTheme"],
  ["platforms/_reference/emacs/jylhis-theme.el", "platforms/emacs/jylhis-{m}-theme.el"],
];
export const outPath = (pattern, mode) =>
  pattern.replaceAll("{m}", mode).replaceAll("{P}", `Jylhis${capitals(mode).join("")}`);

// The metric-matched fallback @font-face rules of a manifest, as lines.
export const emitFontFallbackFaces = (manifest) =>
  manifest
    .filter((f) => f.subset === "fallback")
    .flatMap((f) => [
      "@font-face {",
      `  font-family: "${f.family}";`,
      `  src: ${f.local.map((n) => `local("${n}")`).join(", ")};`,
      `  size-adjust: ${f.sizeAdjust}%;`,
      `  ascent-override: ${f.ascentOverride}%;`,
      `  descent-override: ${f.descentOverride}%;`,
      `  line-gap-override: ${f.lineGapOverride}%;`,
      "}",
    ]);

// fonts.css from fonts/manifest.json: one @font-face per entry, sorted for
// stable output. A latin-ext entry sorts before latin. Entries with subset "fallback" have no
// file: they become metric-matched local() faces that keep the layout still while the web font
// loads. Put "<family> Fallback" after the family in a font stack to use one.
export const emitFontsCss = (manifest) => {
  const manifestAll = manifest;
  manifest = manifest.filter((f) => f.subset !== "fallback");
  const key = (f) => [f.family, f.weight.padStart(4, "0"), f.style, f.subset === "latin" ? 1 : 0].join("|");
  const faces = [...manifest].sort((a, b) => (key(a) < key(b) ? -1 : key(a) > key(b) ? 1 : 0));
  const families = [...new Set(faces.map((f) => f.family))];
  const L = [
    "/*",
    " * fonts.css: self-hosted fonts (all OFL; see fonts/LICENSE-*.txt).",
    " * Generated by scripts/generate.mjs from fonts/manifest.json. Do not edit.",
    ...families.map((fam) => {
      const w = [...new Set(faces.filter((f) => f.family === fam).map((f) => f.weight))];
      return ` *   ${fam}: ${w.join(", ")}`;
    }),
    " *",
    " * woff2 files built by nix/webfonts.nix (just fonts): Fira Sans and IBM Plex",
    " * Mono subset from nixpkgs, variable Jost and Newsreader from @fontsource-variable.",
    " * Latin only; it covers Finnish (ä ö å Ä Ö Å) and Š š Ž ž. Other scripts fall back.",
    " * The \"<family> Fallback\" faces at the end are local() system fonts scaled to the metrics of",
    " * the web font (size-adjust and the ascent, descent and line-gap overrides).",
    " */",
  ];
  for (const f of faces) {
    L.push(
      "@font-face {",
      `  font-family: "${f.family}";`,
      `  font-style: ${f.style};`,
      "  font-display: swap;",
      `  font-weight: ${f.weight};`,
      `  src: url("./fonts/${f.file}") format("woff2");`,
      `  unicode-range: ${f.unicodeRange};`,
      "}",
    );
  }
  L.push(...emitFontFallbackFaces(manifestAll));
  return L.join("\n") + "\n";
};

// Contrast is independent of mode, and a nested [data-mode] scope takes the contrast palette of
// its own mode. Screen-only dark selection leaves print on Paper.
export const emitContrastCss = (block, classModes = false) => {
  const out = [];
  const emit = (selector, mode) => out.push(selector + " {", block(mode),
    ...Object.entries(CONTRAST_WIDTHS).map(([k, w]) => `  --border-${k}: ${w};`),
    `  --focus-ring-width: ${CONTRAST_WIDTHS.focus};`, "}");
  const palettes = (root) => {
    emit(root, "light-contrast");
    out.push(root + " :where(a) { text-decoration-thickness: 3px; }",
      root + " .ds-halftone { background-image: none; }");
    out.push("@media screen {");
    emit(root + '[data-mode="dark"]' + (classModes ? ", " + root + ".dark" : ""), "dark-contrast");
    out.push("}", "@media screen and (prefers-color-scheme: dark) {");
    emit(root + ":not([data-mode])" + (classModes ? ":not(.light):not(.dark)" : ""), "dark-contrast");
    out.push("}");
    // A scope inside the page picks its own mode, so it needs its own contrast palette.
    const scope = (mode) =>
      `${root} [data-mode="${mode}"]` + (classModes ? `, ${root} .${mode}` : "");
    out.push("@media screen {");
    emit(scope("dark"), "dark-contrast");
    out.push("}");
    emit(scope("light"), "light-contrast");
    if (classModes) {
      out.push("@media print {");
      emit(root + ":not([data-mode]):not(.light):not(.dark)", "light-contrast");
      out.push("}");
    }
  };
  palettes(':root[data-contrast="more"]');
  out.push("@media (prefers-contrast: more) {");
  palettes(":root:not([data-contrast])");
  out.push("}");
  return out.join("\n");
};
