// floors.mjs — the floors design(7) promises, stated outside the token files. A contrast claim
// lives beside the value it describes, so deleting or lowering one would hide a regression; this
// table measures the resolved colours whatever the tokens claim. Pure, no IO.

import { claimContrast, contrast, roleMap } from "./emit.mjs";
import { oklabFromHex } from "./color.mjs";
import { ANSI_SLOTS, MODES, baseMode } from "./tokens.mjs";

const SHEET = ["bg", "bg-subtle", "surface", "surface-raised"];
const CODE = ["bg", "bg-subtle"];

// { roles, on, min, more }: `min` holds in Paper and Amber, `more` in their contrast variants.
// `mode` limits a row to Paper or Amber, `tint` measures a role on its own tint over the ground.
export const FLOORS = [
  { roles: ["text", "text-heading"], on: SHEET, min: 7, more: 7 },
  { roles: ["text-muted"], on: [...SHEET, "selection-bg"], min: 4.5, more: 7 },
  { roles: ["label", "link", "accent", "accent-hover"], on: SHEET, min: 4.5, more: 7 },
  { roles: ["destructive"], on: SHEET, min: 4.5, more: 7 },
  { roles: ["text-faint", "primary"], on: SHEET, min: 3, more: 3 },
  { roles: ["cursor", "link-underline-hover"], on: ["bg"], min: 3, more: 3 },
  { roles: ["focus-ring"], on: SHEET, min: 3, more: 4.5 },
  { roles: ["border", "border-strong", "rule", "bevel-edge"], on: SHEET, min: 3, more: 4.5 },
  // One lit or shaded edge carries a control and a field; the other is the light itself.
  { roles: ["bevel-lo"], mode: "light", on: SHEET, min: 3, more: 4.5 },
  { roles: ["bevel-hi"], mode: "dark", on: SHEET, min: 3, more: 4.5 },
  { roles: ["status-err", "status-warn", "status-ok", "status-info"], on: SHEET, min: 4.5, more: 7 },
  {
    roles: ["status-err", "status-warn", "status-ok", "status-info"],
    on: ["surface", "surface-raised"],
    tint: 0.1,
    min: 4.5,
    more: 4.5,
  },
  {
    roles: ["keyword", "string", "number", "function", "builtin", "type", "variable", "comment", "docstring"]
      .map((r) => `syn-${r}`),
    on: CODE,
    min: 4.5,
    more: 7,
  },
  {
    roles: ["keyword", "string", "number", "function", "builtin", "type", "variable", "comment", "docstring"]
      .map((r) => `syn-${r}`),
    on: ["selection-bg"],
    min: 4.5,
    more: 4.5,
  },
  { roles: ["chart-1", "chart-2", "chart-4"], on: ["bg"], min: 3, more: 3 },
  { roles: ["chart-ink"], on: ["bg"], min: 7, more: 7 },
];

// Colour roles and overlay inks that hold no floor, and why. A new role lands here or above.
const UNFLOORED = {
  "a ground; text on it is floored above or by its foreground pair": [
    "bg", "bg-subtle", "surface", "surface-raised", "selection-bg", "accent-subtle",
    "bevel-face", "destructive-face", "scrim",
  ],
  "ink of a filled key; its foreground pair is floored": ["on-primary"],
  "an edge of a key that its fill already carries": ["primary-hi", "primary-lo", "primary-edge"],
  "the light of the bevel; the other edge is floored in that mode": ["bevel-hi", "bevel-lo"],
  "a chart series below 3:1 on paper, always labelled directly": ["chart-3", "chart-5"],
  "a wash or a texture, never a line or a letter": [
    "highlight", "highlight-strong", "hairline", "halftone-dot",
  ],
};

// ANSI slots as text. Bright black is decoration in the base modes, and black is a background
// slot in Amber. In a contrast variant every slot that prints text holds AAA.
const ANSI_GROUNDS = CODE;
const ansiFloor = (slot, mode) => {
  if (slot === "black" && baseMode(mode) === "dark") return 0;
  if (mode.endsWith("-contrast")) return 7;
  return slot === "bright-black" ? 3 : 4.5;
};

// The larger of a pair's own floor and AAA in a contrast variant, less the documented exception:
// white on the Paper signal red stops at 6:1.
const PAIR_BELOW_AAA = { "light-contrast": { primary: 6 } };
export const pairFloor = (role, pair, mode) =>
  mode.endsWith("-contrast") ? (PAIR_BELOW_AAA[mode]?.[role] ?? Math.max(pair.min, 7)) : pair.min;

export const rowsFor = (mode) =>
  FLOORS.filter((row) => !row.mode || row.mode === baseMode(mode)).flatMap((row) =>
    row.roles.flatMap((fg) =>
      row.on.map((bg) => ({
        fg,
        bg,
        mode,
        min: mode.endsWith("-contrast") ? row.more : row.min,
        ...(row.tint ? { tint: row.tint } : {}),
      })),
    ),
  );

const nameOf = ({ fg, bg, mode, tint }) =>
  `${fg} on ${tint ? `its ${tint * 100}% tint over ` : ""}${bg} (${mode})`;

const contrastFloorProblems = (theme) => {
  const roles = roleMap(theme);
  const same = (a) => (b) => ["fg", "bg", "mode", "tint"].every((k) => a[k] === b[k]);
  return MODES.flatMap(rowsFor).flatMap((floor) => {
    if (!roles[floor.fg] || !roles[floor.bg]) return [`floor table: no role for ${nameOf(floor)}`];
    const out = [];
    const measured = claimContrast(floor, roles, theme.palette);
    if (!(measured >= floor.min))
      out.push(`${nameOf(floor)} = ${measured.toFixed(2)}:1, floor ${floor.min}:1`);
    const claim = theme.contrast.find(same(floor));
    if (claim && claim.min < floor.min)
      out.push(`${nameOf(floor)} claims ${claim.min}:1, below the floor ${floor.min}:1`);
    return out;
  });
};

// Every role is measured or listed as unmeasured, so a new role cannot arrive without a floor.
const coverageProblems = (theme) => {
  const known = new Set([...FLOORS.flatMap((f) => f.roles), ...Object.values(UNFLOORED).flat()]);
  return [...Object.keys(roleMap(theme)), ...Object.keys(theme.overlay)]
    .filter((role) => !known.has(role))
    .map((role) => `${role} has no contrast floor in scripts/lib/floors.mjs`);
};

const ansiProblems = (theme) =>
  MODES.flatMap((mode) =>
    ANSI_SLOTS.flatMap((slot) =>
      ANSI_GROUNDS.flatMap((bg) => {
        const hex = theme.ansi.find((a) => a.name === slot)?.[mode];
        const measured = hex ? contrast(hex, theme.palette[bg][mode]) : 0;
        const floor = ansiFloor(slot, mode);
        return measured < floor
          ? [`ANSI ${slot} on ${bg} (${mode}) = ${measured.toFixed(2)}:1, floor ${floor}:1`]
          : [];
      }),
    ),
  );

const pairProblems = (theme) => {
  const roles = roleMap(theme);
  return Object.entries(theme.pairs).flatMap(([role, pair]) =>
    MODES.flatMap((mode) => {
      const fg = pair.modeFg[mode] ?? pair.fg;
      const measured = contrast(roles[fg][mode], theme.palette[role][mode]);
      const claims = theme.contrast.filter((c) => c.mode === mode && c.fg === fg && c.bg === role);
      const floor = Math.max(pairFloor(role, pair, mode), ...claims.map((c) => c.min));
      return measured >= floor
        ? []
        : [`pair ${fg} on ${role} (${mode}) = ${measured.toFixed(2)}:1, floor ${floor}:1`];
    }),
  );
};

// Constraint 4: a ground that a control or a panel paints under text names its ink.
const PAIRED = ["bg-subtle", "surface", "surface-raised", "selection-bg", "bevel-face",
  "primary", "destructive", "destructive-face", "accent", "accent-hover"];
const pairCoverageProblems = (theme) =>
  PAIRED.filter((role) => !theme.pairs[role]).map((role) => `${role} has no foreground pair`);

// The three weights of ink stay apart with the hue removed.
export const INK_STEP = 0.05;
const INK_STEPS = ["text", "text-muted", "text-faint"];
const grayscaleProblems = (theme) =>
  MODES.flatMap((mode) =>
    INK_STEPS.slice(1).flatMap((role, i) => {
      const above = INK_STEPS[i];
      const step = Math.abs(
        oklabFromHex(theme.palette[above][mode]).L - oklabFromHex(theme.palette[role][mode]).L,
      );
      return step < INK_STEP
        ? [`${above} and ${role} (${mode}) are ${step.toFixed(3)} apart in lightness, floor ${INK_STEP}`]
        : [];
    }),
  );

export const contrastProblems = (theme) =>
  [
    contrastFloorProblems,
    coverageProblems,
    ansiProblems,
    pairProblems,
    pairCoverageProblems,
    grayscaleProblems,
  ].flatMap((check) => check(theme));

const inUnit = (value, unit) => {
  const m = new RegExp(`^(\\d*\\.?\\d+)${unit}$`).exec(value ?? "");
  return m ? Number(m[1]) : NaN;
};

// Control heights per density tier in px, the coarse-pointer floor, and the type floors in rem.
const CONTROL = { compact: 32, default: 40, comfortable: 44 };
const COARSE = 44;
const TYPE_FLOOR = 0.8125;
const READABLE = 0.875;
// Glanceable chrome may sit under the readable size, never under the type floor.
const CHROME_STYLES = ["label"];

export const sizeProblems = (core) => {
  const out = [];
  const atLeast = (what, value, unit, floor) => {
    if (!(inUnit(value, unit) >= floor)) out.push(`${what} is ${value}, floor ${floor}${unit}`);
  };
  for (const [tier, floor] of Object.entries(CONTROL))
    for (const [key, name] of [["cellH", "cell-h"], ["controlH", "control-h"], ["touchMin", "touch-min"]])
      atLeast(`density.${tier}.${name}`, core.density[tier]?.[key], "px", floor);
  atLeast("density.coarse-pointer-floor", core.density.coarsePointerFloor, "px", COARSE);
  atLeast("type.floor", core.typography.scaling.absoluteFloor, "rem", TYPE_FLOOR);
  atLeast("type.readable-min", core.typography.scaling.readableFloor, "rem", READABLE);
  for (const [name, style] of Object.entries(core.typography.styles))
    atLeast(`type.style.${name}`, style.fontSize, "rem", CHROME_STYLES.includes(name) ? TYPE_FLOOR : READABLE);
  atLeast("focus.width", core.focus.width, "px", 2);
  if (core.focus.width !== core.borderWidth.focus)
    out.push(`focus.width ${core.focus.width} and border.focus ${core.borderWidth.focus} differ`);
  const ms = (name) => inUnit(core.motion[name]?.duration, "ms");
  if (!(ms("surface-exit") < ms("surface-enter")))
    out.push(
      `motion.surface-exit ${core.motion["surface-exit"]?.duration} is not shorter than ` +
        `surface-enter ${core.motion["surface-enter"]?.duration}`,
    );
  return out;
};
