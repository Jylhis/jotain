// validate-a11y-css.mjs — CSS accessibility checks: every file that animates
// carries a prefers-reduced-motion guard; outline:none only with a
// :focus-visible replacement.
// Usage: bun scripts/validate-a11y-css.mjs [-h | --help] [--version]
import { hasUniversalMotionGuard } from "./lib/css-scan.mjs";
import { at, version } from "./lib/source.mjs";
const { readFileSync, readdirSync, statSync } = globalThis.process.getBuiltinModule("node:fs");
const { join } = globalThis.process.getBuiltinModule("node:path");

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "validate-a11y-css.mjs — reduced-motion + focus-visible checks on project CSS.\nUsage: bun scripts/validate-a11y-css.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}

const files = [];
let errors = 0;
const err = (f, m) => {
  console.error(`ERROR: ${f}: ${m}`);
  errors++;
};
const collect = (dir) => {
  try {
    for (const f of readdirSync(at(dir))) {
      const p = join(dir, f);
      if (statSync(at(p)).isDirectory()) {
        if (!p.includes("_reference") && !p.includes("node_modules")) collect(p);
      } else if (f.endsWith(".css")) files.push(p);
    }
  } catch (e) {
    if (e.code !== "ENOENT") err(dir, `cannot read: ${e.message}`);
  }
};
for (const f of readdirSync(at())) if (f.endsWith(".css")) files.push(f);
collect("components");
collect("platforms/shadcn");
collect("platforms/gtk");

// The universal prefers-reduced-motion guard in colors_and_type.css neutralises
// motion across every first-party surface (a `* { transition-duration: … !important }`
// block imported by styles.css), so component CSS need not each repeat
// it. If that block is ever removed, this check fails loudly rather than silently
// leaving those surfaces unguarded.
const guardSrc = "colors_and_type.css";
let universalGuard = false;
try {
  universalGuard = hasUniversalMotionGuard(readFileSync(at(guardSrc), "utf8"));
} catch (e) {
  if (e.code !== "ENOENT") err(guardSrc, `cannot read: ${e.message}`);
}
if (!universalGuard)
  err(
    guardSrc,
    "universal prefers-reduced-motion guard (`* { transition-duration: … !important }`) is missing — first-party motion is no longer neutralised",
  );

for (const f of files) {
  const t = readFileSync(at(f), "utf8");
  const animates = /(^|[^-])(animation|transition)\s*:/m.test(t);
  const guarded = /prefers-reduced-motion/.test(t);
  // tokens.css only defines duration custom properties; motion.css owns its guard;
  // platforms/* are generated; first-party component CSS and elements.css (which
  // always loads beside it) are covered by the one universal guard in
  // colors_and_type.css (checked above).
  const firstPartyCovered =
    universalGuard && (f.startsWith("components") || f === "elements.css");
  const exempt = f === "tokens.css" || f.startsWith("platforms/") || firstPartyCovered;
  if (animates && !guarded && !exempt)
    err(f, "declares animation/transition without a prefers-reduced-motion guard");
  if (/outline\s*:\s*none/.test(t) && !/:focus-visible/.test(t))
    err(f, "outline: none without a :focus-visible replacement");
  // Shadow doctrine: one elevation token. --shadow-float is for what leaves
  // the flow (design(7) Elevation). Inset rings are outlines drawn as shadows.
  // Platforms (generated recolors) and tokens.css (the token definition) are out of scope.
  if (f !== "tokens.css" && !f.startsWith("platforms/")) {
    for (const m of t.matchAll(/(?:^|[{;])\s*box-shadow\s*:\s*([^;}]+)/gm)) {
      const v = m[1].trim();
      if (v === "none" || v.startsWith("inset") || /--shadow-float\b/.test(v)) continue;
      err(f, `box-shadow "${v.slice(0, 40)}" is not a --shadow-* token`);
    }
  }
}
if (errors) {
  console.error(`${errors} error(s) across ${files.length} files`);
  process.exit(1);
}
console.log(`ok — ${files.length} CSS files pass`);
