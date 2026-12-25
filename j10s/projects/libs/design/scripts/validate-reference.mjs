// validate-reference.mjs — the generated blocks of the manual pages match the tokens and icons.
// Usage: bun scripts/validate-reference.mjs [-h | --help] [--version]
import { at, load, version } from "./lib/source.mjs";
import { planPages } from "./lib/reference.mjs";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "validate-reference.mjs — fail when a generated block of a manual page is stale.\nUsage: bun scripts/validate-reference.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
if (args.length) {
  console.error(
    `validate-reference.mjs: unknown option ${args[0]}\nUsage: bun scripts/validate-reference.mjs [-h | --help] [--version]`,
  );
  process.exit(2);
}

const { plans, problems } = planPages(at(), load());
for (const { page, current, next } of plans)
  if (current !== next) problems.push(`${page}: a generated block is stale; run just generate`);

if (problems.length) {
  console.error(problems.map((p) => `ERROR: ${p}`).join("\n"));
  process.exit(1);
}
console.log(`generated blocks current (${plans.length} pages)`);
