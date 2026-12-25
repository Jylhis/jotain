#!/usr/bin/env bun
// validate-platforms.mjs — measure the colour pairs that the platform files put on screen.
// Usage: bun scripts/validate-platforms.mjs [-h | --help] [--version]
import { hyprlandProblems, pairProblems, platformPairs } from "./lib/platform-pairs.mjs";
import { at, load, version } from "./lib/source.mjs";
import { MODES } from "./lib/tokens.mjs";
const { readFileSync } = globalThis.process.getBuiltinModule("node:fs");

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "validate-platforms.mjs — measure the colour pairs of the desktop, editor and shell files.\n" +
      "Text wants 4.5:1, or 7:1 in the contrast modes. Borders, rings and cursors want 3:1.\n" +
      "Usage: bun scripts/validate-platforms.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
if (args.length) {
  console.error(`validate-platforms.mjs: unknown argument ${args[0]}`);
  process.exit(1);
}

const { core, theme } = load();
const read = (path) => readFileSync(at(path), "utf8");
const problems = [];
let count = 0;
for (const mode of MODES) {
  const pairs = platformPairs(core, theme, mode, read);
  count += pairs.length;
  problems.push(...pairProblems(pairs, mode), ...hyprlandProblems(core, theme, mode, read));
}
if (problems.length) {
  for (const p of problems) console.error(`ERROR: ${p}`);
  process.exit(1);
}
console.log(`ok — ${count} platform colour pairs measured`);
