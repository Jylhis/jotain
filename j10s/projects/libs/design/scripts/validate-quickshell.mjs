#!/usr/bin/env bun
// Checks platforms/quickshell/Tokens.qml against the resolved tokens: every colour
// role and value per mode, no extra role, no hex literal outside the mode maps, and
// the desktop, motion and density values (density aliases resolved per tier).
import { readFileSync } from "node:fs";
import { at, load } from "./lib/source.mjs";
import { MODES } from "./lib/tokens.mjs";
import { camel, colorMap, halftone, roleNames } from "./lib/quickshell.mjs";

if (process.argv.includes("--help") || process.argv.includes("-h")) {
  console.log("validate-quickshell.mjs — check the values of platforms/quickshell/Tokens.qml.\nUsage: bun scripts/validate-quickshell.mjs [-h | --help] [--version]");
  process.exit(0);
}
if (process.argv.includes("--version")) {
  console.log(load().core.meta.version);
  process.exit(0);
}

const { theme } = load();
const qml = readFileSync(at("platforms/quickshell/Tokens.qml"), "utf8");
const expected = roleNames(theme).sort();
const errors = [];

const mapBody = (mode) => {
  const m = new RegExp(`readonly property var ${camel(mode)}: \\(\\{\\n([\\s\\S]*?)\\n    \\}\\)`).exec(qml);
  return m ? m[1] : null;
};

let outside = qml;
for (const mode of MODES) {
  const body = mapBody(mode);
  if (body === null) {
    errors.push(`mode map "${mode}" is missing`);
    continue;
  }
  outside = outside.replace(body, "");
  const lines = body.split("\n").map((l) => /^\s+(\w+): "#[0-9a-f]{6}",?$/.exec(l));
  if (lines.some((l) => !l)) errors.push(`mode "${mode}" has an entry that is not a role: hex pair`);
  const have = lines.filter(Boolean).map((l) => l[1]);
  if (new Set(have).size !== have.length) errors.push(`mode "${mode}" repeats a role`);
  for (const r of expected) if (!have.includes(r)) errors.push(`mode "${mode}" lacks role "${r}"`);
  for (const r of have) if (!expected.includes(r)) errors.push(`mode "${mode}" has unknown role "${r}"`);
}
if (/#[0-9a-fA-F]{3,8}\b/.test(outside)) errors.push("a hex literal sits outside the mode maps");

const num = (v) => {
  const m = /^(-?[\d.]+)(px|rem|ms)$/.exec(v);
  if (!m) return v;
  return Number((m[2] === "rem" ? parseFloat(m[1]) * 16 : parseFloat(m[1])).toFixed(4));
};

const literal = (name) => {
  const m = new RegExp(`readonly property var ${name}: \\(([\\s\\S]*?)\\)\\n`).exec(qml);
  return m ? new Function(`return (${m[1]})`)() : undefined;
};

const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);
const compare = (label, got, want) => {
  if (!same(got, want)) {
    errors.push(`${label}: emitted ${JSON.stringify(got)}, expected ${JSON.stringify(want)}`);
  }
};

const sorted = (o) => Object.fromEntries(Object.entries(o).sort(([a], [b]) => (a < b ? -1 : 1)));
for (const mode of MODES) {
  const got = literal(camel(mode));
  if (got) compare(`mode "${mode}" colours`, sorted(got), sorted(colorMap(theme, mode)));
}

const { core } = load();
compare("desktop", literal("desktop"), Object.fromEntries(
  Object.entries(core.desktop).map(([k, v]) => [k, num(v)]),
));
compare("motion", literal("motion"), Object.fromEntries(
  Object.entries(core.motion).map(([k, m]) => [camel(k), {
    duration: num(m.duration),
    curve: [...m.hypr.split(",").map(Number), 1, 1],
  }]),
));

const scale = (o) => Object.fromEntries(
  Object.entries(o).filter(([k]) => k !== "notes").map(([k, v]) => [k, num(v)]),
);
compare("space", literal("space"), scale(core.spacing));
const tiers = {};
for (const tier of ["default", "comfortable", "compact"]) {
  const t = core.density[tier];
  const space = { ...scale(core.spacing), ...(t.space ? scale(t.space) : {}) };
  const alias = (v) => {
    const m = /^var\(--space-(.+)\)$/.exec(v);
    return m ? space[m[1]] : num(v);
  };
  tiers[tier] = {
    cellH: num(t.cellH),
    controlH: num(t.controlH),
    touchMin: num(t.touchMin),
    gutter: alias(t.gutter),
    rowGap: alias(t.rowGap),
    space,
  };
}
compare("density", literal("density"), tiers);
const field = literal("halftone");
compare("halftone pitch", field?.pitch, num(core.texture.halftonePitch));
compare("halftone dot radius", field?.dotRadius, num(core.texture.halftoneDotRadius));
compare("halftone ink", field?.ink, halftone(core, theme).ink);

if (errors.length) {
  for (const e of errors) console.error(`validate-quickshell: ${e}`);
  process.exit(1);
}
console.log(`quickshell: ${expected.length} roles in ${MODES.length} modes`);
