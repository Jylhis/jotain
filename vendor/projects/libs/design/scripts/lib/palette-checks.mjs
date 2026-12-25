// palette-checks.mjs — checks on the primitive layer (the DTCG group `palette`).
// Roles alias primitives; per context, one hex has one primitive. Each check takes the model
// from loadTokens and returns problem strings. Pure, no IO.
//
// The model's `theme.palette` holds the colour roles; the primitives are `theme.primitives`.

import { CVD_KINDS, oklabFromHex, primitiveName, simulate } from "./color.mjs";
import { BASE_MODES, MODES, baseMode } from "./tokens.mjs";

export const NEAR = 0.04;
export const RAMP_NEAR = 0.012;
export const RAMP_L_STEP = 0.01;
export const CVD_FLOOR = 0.05;
// The chart series hold a red, a green and a tan (1, 4 and 5) that come close for a dichromat. A
// chart labels its series directly, so that is allowed; the floor keeps them from getting closer.
export const CHART_CVD_FLOOR = 0.02;
export const RAMPS = ["ground", "ink"];
const STATUS = ["status-err", "status-warn", "status-ok", "status-info"];
const SERIES = ["chart-1", "chart-2", "chart-3", "chart-4", "chart-5"];
const PREFIX = "palette.";

const dist = (a, b) => Math.hypot(a.L - b.L, a.a - b.a, a.b - b.b);
const pairs = (list) => list.flatMap((a, i) => list.slice(i + 1).map((b) => [a, b]));

// The primitives some chain of the context ends at, and the chain problems found on the way.
export const primitivesInUse = (theme, mode) => {
  const used = new Set();
  const problems = [];
  for (const [role, hops] of Object.entries(theme.chains[mode])) {
    if (role === "scrim") continue;
    const last = hops.at(-1);
    if (!last) problems.push(`${mode}: ${role} holds a literal; alias a primitive`);
    else if (!last.startsWith(PREFIX)) problems.push(`${mode}: ${role} ends at ${last}, not a primitive`);
    else used.add(last.slice(PREFIX.length));
  }
  return { used, problems };
};

const known = (theme, mode, name) => theme.primitives[mode][name];

// Roles end at primitives that exist, and no two primitives in use hold one hex.
const chainProblems = (theme, mode) => {
  const { used, problems } = primitivesInUse(theme, mode);
  const owners = new Map();
  for (const name of [...used].sort()) {
    const prim = known(theme, mode, name);
    if (!prim) {
      problems.push(`${mode}: palette.${name} is not defined`);
      continue;
    }
    const hex = prim.hex.toLowerCase();
    if (owners.has(hex)) problems.push(`${mode}: palette.${owners.get(hex)} and palette.${name} both hold ${hex}`);
    else owners.set(hex, name);
  }
  return problems;
};

// OKLab distance under 0.04 between two primitives in use is an error. Two primitives of one
// ramp (a deliberate elevation or ink step) need 0.012 and an OKLab L step of 0.01.
const nearProblems = (theme, mode) => {
  const names = [...primitivesInUse(theme, mode).used].filter((n) => known(theme, mode, n)).sort();
  const lab = (n) => oklabFromHex(known(theme, mode, n).hex);
  return pairs(names).flatMap(([a, b]) => {
    const [pa, pb] = [known(theme, mode, a), known(theme, mode, b)];
    const ramp = pa.ramp && pa.ramp === pb.ramp;
    const [la, lb] = [lab(a), lab(b)];
    const d = dist(la, lb);
    const label = `palette.${a} ${pa.hex} and palette.${b} ${pb.hex}`;
    if (d < (ramp ? RAMP_NEAR : NEAR))
      return [`${mode}: near-duplicate ${label}: OKLab ${d.toFixed(3)} < ${ramp ? RAMP_NEAR : NEAR}`];
    if (ramp && Math.abs(la.L - lb.L) < RAMP_L_STEP)
      return [`${mode}: ramp ${pa.ramp}: ${label} differ in L by less than ${RAMP_L_STEP}`];
    return [];
  });
};

// A primitive defined in a mode file is used in that mode or its contrast variant; one defined
// in a contrast layer is used in that context.
const deadProblems = (theme) =>
  MODES.flatMap((mode) => {
    const usedHere = primitivesInUse(theme, mode).used;
    const variant = BASE_MODES.includes(mode) ? primitivesInUse(theme, `${mode}-contrast`).used : new Set();
    return Object.keys(theme.primitives[mode])
      .filter((n) => theme.primitiveSource[mode][n] === mode)
      .filter((n) => !usedHere.has(n) && !variant.has(n))
      .map((n) => `${mode}: palette.${n} is defined but no role uses it`);
  });

const nameProblems = (theme) =>
  MODES.flatMap((mode) =>
    Object.entries(theme.primitives[mode])
      .filter(([name]) => theme.primitiveSource[mode][name] === mode)
      .filter(([name, p]) => primitiveName(p.hex) !== name)
      .map(([name, p]) => `${mode}: palette.${name} holds ${p.hex}; the naming rule says palette.${primitiveName(p.hex)}`),
  );

// A primitive's ramp is one of the two the near-duplicate check knows.
const rampProblems = (theme) =>
  MODES.flatMap((mode) =>
    Object.entries(theme.primitives[mode])
      .filter(([name, p]) => theme.primitiveSource[mode][name] === mode)
      .filter(([, p]) => p.ramp !== undefined && !RAMPS.includes(p.ramp))
      .map(([name, p]) => `${mode}: palette.${name} has ramp "${p.ramp}"; a ramp is one of ${RAMPS.join(", ")}`),
  );

// Status colours, and more loosely the chart series, stay apart for people who do not see red or
// green.
const visionProblems = (theme, mode) => [
  ...apart(theme.status, STATUS, CVD_FLOOR, mode),
  ...apart(theme.chart, SERIES, CHART_CVD_FLOOR, mode),
];
const apart = (roles, names, floor, mode) =>
  pairs(names).flatMap(([a, b]) =>
    CVD_KINDS.flatMap((kind) => {
      const d = dist(simulate(roles[a][mode], kind), simulate(roles[b][mode], kind));
      return d < floor
        ? [`${mode}: ${a} and ${b} are ${d.toFixed(3)} apart under ${kind}, floor ${floor}`]
        : [];
    }),
  );

// A contrast layer keeps every ground its base mode claims for a role.
const groundProblems = (theme) => {
  const key = (c) => `${c.fg} on ${c.bg}${c.tint ? ` at ${c.tint}` : ""}`;
  return MODES.filter((m) => !BASE_MODES.includes(m)).flatMap((mode) => {
    const mine = new Set(theme.contrast.filter((c) => c.mode === mode).map(key));
    return theme.contrast
      .filter((c) => c.mode === baseMode(mode))
      .filter((c) => !mine.has(key(c)))
      .map((c) => `${mode}: claim ${key(c)} of ${baseMode(mode)} is missing`);
  });
};

export const paletteProblems = (theme) => [
  ...MODES.flatMap((m) => [...chainProblems(theme, m), ...nearProblems(theme, m), ...visionProblems(theme, m)]),
  ...deadProblems(theme),
  ...nameProblems(theme),
  ...rampProblems(theme),
  ...groundProblems(theme),
];
