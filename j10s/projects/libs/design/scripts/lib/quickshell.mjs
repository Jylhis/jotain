// quickshell.mjs — the Quickshell token singleton, emitted from the token model.
// Colours are per-mode maps of camelCase roles; lengths are px at a 16px rem.
import { MODES } from "./tokens.mjs";

export const REM = 16;
const SECTIONS = ["palette", "syntax", "status", "chart"];
const IDENT = /^[A-Za-z_$][A-Za-z0-9_$]*$/;

export const camel = (k) => k.replace(/-(\w)/g, (_, c) => c.toUpperCase());
const key = (k) => (IDENT.test(k) && k !== "default" ? k : JSON.stringify(k));
const round = (n) => Number(n.toFixed(4));

const px = (v) => {
  const m = /^(-?[\d.]+)(px|rem|ms)$/.exec(v);
  if (!m) throw new Error(`quickshell: cannot convert "${v}" to a number`);
  return round(m[2] === "rem" ? parseFloat(m[1]) * REM : parseFloat(m[1]));
};
const lengths = (o) =>
  Object.fromEntries(Object.entries(o).filter(([k]) => k !== "notes").map(([k, v]) => [k, px(v)]));

export const roleNames = (theme) =>
  SECTIONS.flatMap((s) => Object.keys(theme[s])).map(camel);

export const colorMap = (theme, mode) =>
  Object.fromEntries(
    SECTIONS.flatMap((s) => Object.entries(theme[s]).map(([role, e]) => [camel(role), e[mode]])),
  );

const literal = (v, depth) => {
  const pad = "    ".repeat(depth + 1);
  const end = "    ".repeat(depth);
  if (Array.isArray(v)) return `[${v.join(", ")}]`;
  if (v !== null && typeof v === "object") {
    const inline = Object.values(v).every((x) => x === null || typeof x !== "object" || Array.isArray(x));
    const entries = Object.entries(v).map(([k, x]) => `${key(k)}: ${literal(x, depth + 1)}`);
    if (inline && entries.join(", ").length < 60) return `{ ${entries.join(", ")} }`;
    return `{\n${entries.map((e) => `${pad}${e}`).join(",\n")}\n${end}}`;
  }
  return typeof v === "string" ? JSON.stringify(v) : String(v);
};
const prop = (name, value) => `    readonly property var ${name}: (${literal(value, 1)})`;

export const density = (core) => {
  const d = core.density;
  return Object.fromEntries(
    ["default", "comfortable", "compact"].map((tier) => {
      const t = d[tier];
      const space = { ...lengths(core.spacing), ...(t.space ? lengths(t.space) : {}) };
      const spaceOf = (v) => {
        const m = /^var\(--space-(.+)\)$/.exec(v);
        return m ? space[m[1]] : px(v);
      };
      return [tier, {
        cellH: px(t.cellH),
        controlH: px(t.controlH),
        touchMin: px(t.touchMin),
        gutter: spaceOf(t.gutter),
        rowGap: spaceOf(t.rowGap),
        space,
      }];
    }),
  );
};

// Letter spacing in px; an em value scales with the style's (minimum) size.
const spacingPx = (s) =>
  s.letterSpacing.endsWith("em") && !s.letterSpacing.endsWith("rem")
    ? +(parseFloat(s.letterSpacing) * px(s.fontSize)).toFixed(3)
    : px(s.letterSpacing);

export const typeStyles = (core) =>
  Object.fromEntries(
    Object.entries(core.typography.styles).map(([k, s]) => [camel(k), {
      family: core.typography[s.family].family,
      size: px(s.fontSize),
      lineHeight: s.lineHeight,
      weight: s.fontWeight,
      letterSpacing: s.letterSpacing ? spacingPx(s) : 0,
    }]),
  );

export const desktop = (core) =>
  Object.fromEntries(
    Object.entries(core.desktop).map(([k, v]) => [k, typeof v === "number" ? v : px(v)]),
  );

export const motion = (core) =>
  Object.fromEntries(
    Object.entries(core.motion).map(([k, m]) => [camel(k), {
      duration: px(m.duration),
      curve: [...m.hypr.split(",").map(Number), 1, 1],
    }]),
  );

// The halftone field: pitch and dot radius in px, and the dot ink per mode as rgb bytes
// plus its alpha, from texture.* and overlay.halftone-dot.
export const halftone = (core, theme) => {
  const ink = Object.fromEntries(
    MODES.map((m) => {
      const parts = /^rgba\((\d+), (\d+), (\d+), ([\d.]+)\)$/.exec(theme.overlay["halftone-dot"][m]);
      if (!parts) throw new Error(`quickshell: bad halftone-dot overlay for ${m}`);
      return [camel(m), { rgb: [Number(parts[1]), Number(parts[2]), Number(parts[3])], alpha: Number(parts[4]) }];
    }),
  );
  return { pitch: px(core.texture.halftonePitch), dotRadius: px(core.texture.halftoneDotRadius), ink };
};

export const emitQuickshell = (core, theme) => {
  const modeProps = MODES.map((m) => prop(camel(m), colorMap(theme, m)));
  const props = [
    "    readonly property int rem: 16",
    prop("fonts", Object.fromEntries(
      ["display", "body", "mono"].map((k) => [k, core.typography[k].family]),
    )),
    prop("type", typeStyles(core)),
    prop("space", lengths(core.spacing)),
    prop("radius", lengths(Object.fromEntries(
      Object.entries(core.radii).filter(([k]) => k === "none" || k === "default"),
    ))),
    prop("border", Object.fromEntries(
      Object.entries(lengths(core.borderWidth)).map(([k, v]) => [camel(k), v]),
    )),
    prop("density", density(core)),
    prop("desktop", desktop(core)),
    prop("motion", motion(core)),
    prop("scrimAlpha", theme.scrimAlpha),
    prop("halftone", halftone(core, theme)),
  ];
  return [
    "// Tokens.qml — GENERATED from tokens/*.tokens.json by scripts/generate.mjs. Do not edit.",
    "pragma Singleton",
    "import QtQuick",
    "",
    "QtObject {",
    ...modeProps,
    `    readonly property var modes: ({ ${MODES.map((m) => `${key(m)}: ${camel(m)}`).join(", ")} })`,
    ...props,
    "}",
    "",
  ].join("\n");
};

export const emitQmldir = () => "singleton Tokens 1.0 Tokens.qml\n";
