// terminal.mjs — terminal palettes emitted straight from the token roles.
// Ghostty, the kernel console, base16 and fzf carry nothing but role colours,
// so they are built from the theme, not recoloured from a reference file: a
// palette change cannot leave them behind.

const title = (mode) => `Jylhis ${mode.split("-").map((x) => x[0].toUpperCase() + x.slice(1)).join(" ")}`;
const header = (mode, what) => `${title(mode)} — ${what}. GENERATED from tokens/*.tokens.json.`;

const roles = (t, mode) => {
  const v = {};
  for (const s of ["palette", "syntax", "status"])
    for (const [k, e] of Object.entries(t[s])) v[k] = e[mode];
  return v;
};
const ansi = (t, mode) => t.ansi.map((a) => a[mode]);
const bare = (h) => h.replace("#", "");

export const emitGhostty = (t, mode) => {
  const r = roles(t, mode);
  return [
    `# ${header(mode, "Ghostty colour theme")}`,
    `# Install as ~/.config/ghostty/themes/jylhis-${mode}; select with \`theme = jylhis-${mode}\`.`,
    "# Slots 0–15 are the token ANSI palette; slot 11 is the accent in dark mode only.",
    "",
    ...ansi(t, mode).map((h, i) => `palette = ${i}=${h}`),
    "",
    `background           = ${r.bg}`,
    `foreground           = ${r.text}`,
    `cursor-color         = ${r.cursor}`,
    `cursor-text          = ${r.bg}`,
    `selection-background = ${r["selection-bg"]}`,
    `selection-foreground = ${r.text}`,
    "",
  ].join("\n");
};

// The kernel TTY paints slot 0 as its background, so slots 0/7/15 take the
// semantic grounds and inks instead of the ANSI inversion slots.
export const ttyPalette = (t, mode) => {
  const r = roles(t, mode);
  const slots = ansi(t, mode);
  slots[0] = r.bg;
  slots[7] = r.text;
  slots[15] = r["text-heading"];
  return slots;
};

export const emitConsole = (t, mode) =>
  [
    `# ${header(mode, "Linux console (TTY) palette")}`,
    "#",
    `#   imports = [ "\${pkgs.jylhis-themes}/share/jylhis/console/jylhis-${mode}.nix" ];`,
    "#",
    "# Slots 0/7/15 are bg / text / text-heading: the TTY paints slot 0 as its",
    "# background. The other slots are the token ANSI palette.",
    "",
    "{",
    "  console.colors = [",
    ...ttyPalette(t, mode).map((h) => `    "${bare(h)}"`),
    "  ];",
    "}",
    "",
  ].join("\n");

// base16 slot → role, by role and not by hue (design-desktop(7)). base16 has
// no slot for the signal, so primary stays out. base00..base07 run from the
// ground to the strongest ink (tinted-theming styling.md); consumers paint
// base07 as ANSI 15, bright white, so it is text-heading, the token ANSI 15,
// and never a ground. validate-tokens.mjs holds it at 7:1 on bg. The same
// mapping marchyo's theme slots use.
export const BASE16 = [
  "bg",
  "bg-subtle",
  "selection-bg",
  "text-faint",
  "text-muted",
  "text",
  "text-heading",
  "text-heading",
  "status-err",
  "syn-number",
  "status-warn",
  "syn-string",
  "syn-type",
  "syn-function",
  "syn-keyword",
  "syn-docstring",
];
export const emitBase16 = (t, mode) => {
  const r = roles(t, mode);
  return [
    `# ${header(mode, "base16 scheme")}`,
    `slug: "jylhis-${mode}"`,
    `name: "${title(mode)}"`,
    `scheme: "${title(mode)}"`,
    'author: "Markus Jylhankangas (https://jylhis.com)"',
    `variant: "${mode.split("-")[0]}"`,
    ...BASE16.map((role, i) => `base0${i.toString(16).toUpperCase()}: "${bare(r[role])}"`),
    "",
  ].join("\n");
};

export const emitFzf = (t, mode) => {
  const r = roles(t, mode);
  const colors = {
    fg: r.text,
    bg: r.bg,
    // Links are blue, so a match is marked by weight and underline, not hue.
    hl: `${r.text}:underline:bold`,
    "fg+": r["text-heading"],
    "bg+": r["selection-bg"],
    "hl+": `${r["text-heading"]}:underline:bold`,
    info: r["text-muted"],
    marker: r["status-ok"],
    prompt: r.text,
    spinner: r["text-muted"],
    pointer: r.rule,
    header: r["text-muted"],
    border: r.border,
    separator: r.border,
    gutter: r.bg,
  };
  const opts = Object.entries(colors)
    .map(([k, v]) => `${k}:${v}`)
    .join(",");
  return [
    `# ${header(mode, "fzf colours")}`,
    `# Source from your shell profile: source ~/.config/fzf/jylhis-${mode}.sh`,
    "",
    `export FZF_DEFAULT_OPTS="$FZF_DEFAULT_OPTS --color=${opts}"`,
    "",
  ].join("\n");
};

export const TERMINAL = [
  ["platforms/ghostty/jylhis-{m}", emitGhostty],
  ["platforms/console/jylhis-{m}.nix", emitConsole],
  ["platforms/base16/jylhis-{m}.yaml", emitBase16],
  ["platforms/shell/fzf-{m}.sh", emitFzf],
];

// ── Charm (Go) ──────────────────────────────────────────────────────────────
const GO_FIELDS = [
  ["Bg", "bg"],
  ["BgSubtle", "bg-subtle"],
  ["Surface", "surface"],
  ["SurfaceRaised", "surface-raised"],
  ["Text", "text"],
  ["TextMuted", "text-muted"],
  ["TextHeading", "text-heading"],
  ["TextFaint", "text-faint"],
  ["Accent", "accent"],
  ["AccentHover", "accent-hover"],
  ["Brand", "accent"],
  ["Primary", "primary"],
  ["OnPrimary", "on-primary"],
  ["Link", "link"],
  ["Rule", "rule"],
  ["FocusRing", "focus-ring"],
  ["Border", "border"],
  ["BorderStrong", "border-strong"],
  ["Decorator", "text-faint"],
  ["SynKeyword", "syn-keyword"],
  ["SynString", "syn-string"],
  ["SynNumber", "syn-number"],
  ["SynFunction", "syn-function"],
  ["SynType", "syn-type"],
  ["SynBuiltin", "syn-builtin"],
  ["SynVariable", "syn-variable"],
  ["SynTag", "syn-type"],
  ["SynComment", "syn-comment"],
  ["SynDocstring", "syn-docstring"],
  ["StatusErr", "status-err"],
  ["StatusWarn", "status-warn"],
  ["StatusOk", "status-ok"],
  ["StatusInfo", "status-info"],
];
const KEY_WIDTH = Math.max(...GO_FIELDS.map(([f]) => f.length + 1), "ANSI:".length);
const goPalette = (t, mode) => {
  const r = roles(t, mode);
  const a = ansi(t, mode).map((h) => `"${h}"`);
  return [
    `var ${({light: "sheet", dark: "field", "light-contrast": "sheetContrast", "dark-contrast": "fieldContrast"})[mode]} = Palette{`,
    ...GO_FIELDS.map(([f, role]) => `\t${`${f}:`.padEnd(KEY_WIDTH)} "${r[role]}",`),
    "\tANSI: [16]string{",
    `\t\t${a.slice(0, 8).join(", ")},`,
    `\t\t${a.slice(8).join(", ")},`,
    "\t},",
    "}",
  ].join("\n");
};
export const emitCharmPalette = (t) => `// Package jylhis is the Jylhis design system for Charm TUIs.
//
// GENERATED from tokens/*.tokens.json by scripts/generate.mjs. Do not edit by hand.
//
// It exposes the Jylhis palette as lipgloss colors and provides ready-made
// styles for common components (titles, borders, help, selected items, kbd
// hints, status). Works standalone or inside Bubble Tea.
//
// Usage:
//
//	import "github.com/jylhis/design/platforms/charm/jylhis"
//
//	t := jylhis.NewTheme(jylhis.Sheet) // or jylhis.Field
//	fmt.Println(t.Title.Render("Notes"))
//
// For auto light/dark against the terminal background, use
// jylhis.Detect(os.Stdin, os.Stdout) or pair with Bubble Tea's
// tea.BackgroundColorMsg (see bubbletea.go).
package jylhis

import (
\t"image/color"

\t"charm.land/lipgloss/v2"
)

// Mode selects the light (Sheet) or dark (Field) variant.
type Mode int

const (
\tSheet         Mode = iota // light — Paper
\tField                     // dark, Amber
\tSheetContrast             // light, more contrast
\tFieldContrast             // dark, more contrast
)

// Palette is the raw Jylhis palette for one mode.
// Values are hex strings; convert to lipgloss.Color with lipgloss.Color(p.Accent).
type Palette struct {
\tBg, BgSubtle, Surface, SurfaceRaised          string
\tText, TextMuted, TextHeading, TextFaint       string
\tAccent, AccentHover, Brand                    string
\tPrimary, OnPrimary, Link, Rule, FocusRing     string
\tBorder, BorderStrong, Decorator               string
\tSynKeyword, SynString, SynNumber, SynFunction string
\tSynType, SynBuiltin, SynVariable, SynTag      string
\tSynComment, SynDocstring                      string
\tStatusErr, StatusWarn, StatusOk, StatusInfo   string
\tANSI                                          [16]string
}

${goPalette(t, "light")}

${goPalette(t, "dark")}

${goPalette(t, "light-contrast")}

${goPalette(t, "dark-contrast")}

// PaletteFor returns the raw palette for a mode.
func PaletteFor(m Mode) Palette {
\tswitch m {
\tcase Field:
\t\treturn field
\tcase SheetContrast:
\t\treturn sheetContrast
\tcase FieldContrast:
\t\treturn fieldContrast
\t}
\treturn sheet
}

// C is a convenience wrapper: lipgloss color from a hex string in the palette.
func C(hex string) color.Color { return lipgloss.Color(hex) }
`;
