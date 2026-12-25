// shadcn.mjs — the shadcn/ui token sheet for Tailwind consumers, from the theme.
// Tailwind reads colours as hsl(var(--token) / <alpha-value>), so every colour
// is a bare "H S% L%" triplet. Consumers: platforms/shadcn/tailwind-preset.js and the sites
// that import platforms/shadcn/tokens.css.
import { emitContrastCss, hexToRgb, mixHex, radiusLines } from "./emit.mjs";

const hsl = (hex) => {
  const [r, g, b] = hexToRgb(hex).map((c) => c / 255);
  const max = Math.max(r, g, b);
  const min = Math.min(r, g, b);
  const l = (max + min) / 2;
  const d = max - min;
  let h = 0;
  let s = 0;
  if (d) {
    s = d / (1 - Math.abs(2 * l - 1));
    if (max === r) h = ((g - b) / d) % 6;
    else if (max === g) h = (b - r) / d + 2;
    else h = (r - g) / d + 4;
    h = (h * 60 + 360) % 360;
  }
  const f = (n) => Math.round(n * 10) / 10;
  return `${f(h)} ${f(s * 100)}% ${f(l * 100)}%`;
};

const block = (t, mode, tint) => {
  const r = {};
  for (const s of ["palette", "syntax", "status", "chart"])
    for (const [k, e] of Object.entries(t[s] ?? {})) r[k] = e[mode];
  const v = (role) => hsl(r[role]);
  const lines = {
    "shadcn semantic": {
      background: v("bg"),
      foreground: v("text"),
      card: v("surface-raised"),
      "card-foreground": v("text"),
      popover: v("surface-raised"),
      "popover-foreground": v("text"),
      primary: v("accent"),
      "primary-foreground": v("bg"),
      "primary-hover": v("accent-hover"),
      secondary: v("surface"),
      "secondary-foreground": v("text"),
      muted: v("bg-subtle"),
      "muted-foreground": v("text-muted"),
      accent: v("accent-subtle"),
      "accent-foreground": v("accent-hover"),
      destructive: v("destructive"),
      "destructive-foreground": v(t.pairs.destructive.modeFg?.[mode] ?? t.pairs.destructive.fg),
      border: v("border"),
      input: v("border-strong"),
      ring: v("focus-ring"),
    },
    "Jylhis extensions": {
      heading: v("text-heading"),
      faint: v("text-faint"),
      "border-strong": v("border-strong"),
      scrim: v("scrim"),
      // the one red: opt in with bg-signal for the single primary action
      signal: v("primary"),
      "signal-foreground": v("on-primary"),
      // retired in 4.0; aliases keep existing Tailwind classes compiling
      brand: v("accent"),
      decorator: v("border-strong"),
      contour: v("text-muted"),
    },
    status: Object.fromEntries(
      ["err", "warn", "ok", "info"].flatMap((k) => [
        [`status-${k}`, v(`status-${k}`)],
        [`status-${k}-bg`, hsl(mixHex(r[`status-${k}`], r.bg, tint))],
      ]),
    ),
    charts: {
      "chart-1": v("chart-1"),
      "chart-2": v("chart-2"),
      "chart-3": v("chart-3"),
      "chart-4": v("chart-4"),
      "chart-5": v("chart-5"),
      "scrim-alpha": String(t.scrimAlpha[mode]),
    },
  };
  return Object.entries(lines)
    .map(([title, vars]) => [`  /* ${title} */`, ...Object.entries(vars).map(([k, x]) => `  --${k}: ${x};`)].join("\n"))
    .join("\n");
};

export const emitShadcn = (core, t, fonts) =>
  [
    "/*",
    " * platforms/shadcn/tokens.css — GENERATED from tokens/*.tokens.json. Do not edit by hand.",
    " *",
    " * The Jylhis theme on the shadcn/ui token names, as bare HSL triplets for",
    " * Tailwind (hsl(var(--token) / <alpha-value>)). Self-contained: pair it with",
    " * fonts.css + fonts/. Paper (light) is :root; Amber (dark) is .dark and",
    ' * [data-mode="dark"]. With neither a mode class nor data-mode, the page',
    " * follows the OS (prefers-color-scheme). Print is always light. See design(7).",
    " */",
    "",
    "/* Paper (light) */",
    ":root {",
    "  color-scheme: light;",
    block(t, "light", 0.1),
    "  /* radii: one corner */",
    ...radiusLines(core.radii),
    "  /* font families */",
    ...Object.entries(fonts).map(([k, x]) => `  --font-${k}: ${x};`),
    "  --font-heading: var(--font-display);",
    "  /* type floors and the density box (tokens.css carries the same) */",
    `  --type-readable-min: ${core.typography.scaling.readableFloor};`,
    `  --type-floor: ${core.typography.scaling.absoluteFloor};`,
    `  --control-h: ${core.density.default.controlH};`,
    `  --touch-min: ${core.density.default.touchMin};`,
    "}",
    "",
    "/* Coarse pointers get the touch floor, as in density.css */",
    "@media (pointer: coarse) {",
    "  :root {",
    `    --control-h: ${core.density.coarsePointerFloor};`,
    `    --touch-min: ${core.density.coarsePointerFloor};`,
    "  }",
    "}",
    "",
    "/* Amber (dark) */",
    ".dark,",
    '[data-mode="dark"] {',
    "  color-scheme: dark;",
    block(t, "dark", 0.12),
    "}",
    "",
    "/* Paper (light), scoped: a light panel inside a dark page */",
    ".light,",
    '[data-mode="light"] {',
    "  color-scheme: light;",
    block(t, "light", 0.1),
    "}",
    "",
    "/* Amber (dark) when the page sets no mode and the OS prefers dark */",
    "@media (prefers-color-scheme: dark) {",
    "  :root:not([data-mode]):not(.light):not(.dark) {",
    "    color-scheme: dark;",
    block(t, "dark", 0.12).replace(/^/gm, "  "),
    "  }",
    "}",
    "",
    "/* Print — paper is always the light mode */",
    "@media print {",
    "  :root:not([data-mode]):not(.light):not(.dark),",
    "  .dark,",
    '  [data-mode="dark"] {',
    "    color-scheme: light;",
    block(t, "light", 0.1).replace(/^/gm, "  "),
    "  }",
    "}",
    emitContrastCss((mode) => block(t, mode, mode.startsWith("light") ? 0.1 : 0.12), true),
    ...MARKER,
    "",
  ].join("\n");

// Highlighted menu, option and command rows carry the 3px marker of the system: the accent-subtle
// ground alone is too close to the popover for a state cue.
const MARKER = [
  "",
  "/* The highlighted row of a menu, a select or a command list */",
  ':where([role^="menuitem"], [role="option"])[data-highlighted],',
  '[cmdk-item][data-selected="true"] {',
  "  box-shadow: inset 3px 0 0 hsl(var(--foreground));",
  "}",
];

// Standalone per-variant sheets for consumers that select a theme at build time.
export const emitShadcnVariant = (core, theme, fonts, mode) => [
  "/* Generated from tokens/*.tokens.json. Do not edit by hand. */",
  ":root {",
  "  color-scheme: " + mode.split("-")[0] + ";",
  block(theme, mode, mode.startsWith("light") ? 0.1 : 0.12),
  ...radiusLines(core.radii),
  ...Object.entries(fonts).map(([k, x]) => "  --font-" + k + ": " + x + ";"),
  "  --font-heading: var(--font-display);",
  "}",
  ...MARKER,
  "",
].join("\n");
