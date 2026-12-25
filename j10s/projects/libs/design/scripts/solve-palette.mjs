// solve-palette.mjs — solve colour roles to the contrast they must hold.
// Usage: bun scripts/solve-palette.mjs [--dry-run] [-h | --help] [--version]
//   --dry-run  print the solved values, write nothing.
// Most roles are seeds set by hand (or imported from the Design System
// artifact). A role listed in SOLVE keeps its hue and chroma, and its OKLCH
// lightness moves until the named ink on it reaches the target ratio. A role holds no colour
// of its own: the solver follows its alias chain to the primitive (the `palette` group) and
// solves that. It refuses a chain with a role-to-role hop, and a change to a primitive that
// another role also ends at (a value that already holds is not a change). The result is written into tokens/<mode>.tokens.json.
// Platform templates name roles, so they follow. Run the generator and the validators after.
const { readFileSync, writeFileSync } = globalThis.process.getBuiltinModule("node:fs");
const { join } = globalThis.process.getBuiltinModule("node:path");
import { load, root, version } from "./lib/source.mjs";
import { colorValue } from "./lib/artifact-import.mjs";
import { contrast, roleMap } from "./lib/emit.mjs";
import { hexToOklch, primitiveName, solveLightness } from "./lib/color.mjs";
import { MODES, baseMode } from "./lib/tokens.mjs";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "solve-palette.mjs — solve colour roles to their contrast targets.\n" +
      "Usage: bun scripts/solve-palette.mjs [--dry-run] [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}

// mode → role → [ink role, ratio, side of the ink the role sits on].
const SOLVE = {
  // Amber selection: muted text keeps 4.7:1 on the selected row.
  dark: { "selection-bg": ["text-muted", 4.7, "darker"] },
};

const fail = (msg) => {
  console.error(`solve-palette.mjs: ${msg}`);
  process.exit(1);
};
const file = (m) => join(root, "tokens", `${m}.tokens.json`);

// The primitive a role holds directly in `mode` and the roles that also end at it (through the
// role or not), or a failure naming why the role cannot be solved.
const primitiveOf = (theme, mode, role) => {
  const hops = theme.chains[mode][role];
  if (!hops) fail(`${mode}: no role ${role}`);
  if (hops.length !== 1 || !hops[0].startsWith("palette."))
    fail(`${mode} ${role} follows ${hops.join(" → ") || "a literal"}; solve the role it ends at`);
  const name = hops[0].slice("palette.".length);
  // Contexts that see the primitive: the mode and its contrast variant.
  const sharedWith = [];
  for (const m of MODES.filter((x) => baseMode(x) === mode && name in theme.primitives[x]))
    for (const [other, chain] of Object.entries(theme.chains[m]))
      if (other !== role && chain.at(-1) === hops[0]) sharedWith.push(`${m} ${other}`);
  return { name, sharedWith };
};

const { theme } = load();
const dry = args.includes("--dry-run");
let changed = 0;
for (const [mode, roles] of Object.entries(SOLVE)) {
  const before = changed;
  const doc = JSON.parse(readFileSync(file(mode), "utf8"));
  const hexOf = (role) => roleMap(theme)[role][mode];
  for (const [role, [ink, target, side]] of Object.entries(roles)) {
    const { name, sharedWith } = primitiveOf(theme, mode, role);
    const node = doc.palette[name];
    const { H, C } = hexToOklch(node.$value.hex);
    const r = solveLightness(hexOf(ink), H, C, target, side, contrast);
    if (!r) fail(`${mode}: no ${side} ${role} reaches ${target}:1 under ${ink}`);
    const ratio = contrast(hexOf(ink), r.hex).toFixed(2);
    console.log(`${mode} ${role}: palette.${name} ${node.$value.hex} → ${r.hex} (${ink} ${ratio}:1)`);
    if (r.hex !== node.$value.hex) {
      if (sharedWith.length)
        fail(`${mode}: ${sharedWith[0]} also ends at palette.${name}; it is shared, change it by hand`);
      changed++;
      const renamed = primitiveName(r.hex);
      if (renamed !== name) console.log(`rename palette.${name} to palette.${renamed} by hand`);
    }
    node.$value = colorValue({ hex: r.hex });
  }
  if (!dry && changed > before) writeFileSync(file(mode), JSON.stringify(doc, null, 2) + "\n");
}
if (!changed) console.log("no changes");
console.log("next: just generate && just validate");
