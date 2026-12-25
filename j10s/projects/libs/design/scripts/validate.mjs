#!/usr/bin/env bun
// Run the design generation determinism gate and every static validator.
import { spawnSync } from "node:child_process";
import { existsSync, mkdtempSync, readFileSync, readdirSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { markedPages } from "./lib/reference.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
const packageJson = JSON.parse(readFileSync(join(root, "package.json"), "utf8"));
const validators = [
  "validate-tokens",
  "validate-reference",
  "validate-quickshell",
  "validate-platforms",
  "validate-a11y-html",
  "validate-a11y-css",
  "validate-cli-conventions",
  "validate-artifact-export",
];

const TRACKED_GENERATED = [
  "fonts.css",
  "platforms/charm/jylhis/palette.go",
  "platforms/shadcn/tokens.css",
  "platforms/gtk/jylhis-light.css",
  "platforms/gtk/jylhis-dark.css",
  "platforms/gtk/jylhis.css.in",
  ...["light-contrast", "dark-contrast"].map((m) => `platforms/gtk/jylhis-${m}.css`),
  ...["light", "dark", "light-contrast", "dark-contrast"].flatMap((m) =>
    ["plymouth", "script"].map((ext) => `platforms/plymouth/jylhis-${m}/jylhis-${m}.${ext}`)),
  "platforms/quickshell/Tokens.qml",
  "platforms/quickshell/qmldir",
  "platforms/mako/config",
  "platforms/waybar/style.css",
];

if (process.argv.includes("--help") || process.argv.includes("-h")) {
  console.log(
    "validate.mjs — run the design generation and validation gates.\n" +
      "Usage: bun scripts/validate.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (process.argv.includes("--version")) {
  console.log(packageJson.version);
  process.exit(0);
}
if (process.argv.length > 2) {
  console.error("validate.mjs: unknown argument");
  process.exit(1);
}

function run(command, args, quiet = false) {
  const result = spawnSync(command, args, {
    cwd: root,
    stdio: quiet ? ["ignore", "ignore", "inherit"] : "inherit",
  });
  if (result.error) throw new Error(`cannot run ${command}: ${result.error.message}`);
  if (result.status !== 0) {
    throw new Error(`${command} ${args.join(" ")} exited with status ${result.status}`);
  }
}

const walk = (dir) =>
  readdirSync(dir, { withFileTypes: true }).flatMap((e) =>
    e.isDirectory() ? walk(join(dir, e.name)) : [join(dir, e.name)],
  );

const hasGitAbove = (dir) =>
  existsSync(join(dir, ".git")) || (dirname(dir) !== dir && hasGitAbove(dirname(dir)));

// A generated file that git tracks must be listed in TRACKED_GENERATED, or nothing checks it for
// staleness. Outside a git work tree (a Nix build, which has no git either) there is nothing to
// compare; any other git failure fails the check.
function checkTrackedGeneratedListed(generatedDir, tracked) {
  if (!hasGitAbove(root)) return;
  const files = walk(generatedDir).map((f) => relative(generatedDir, f));
  const inside = spawnSync("git", ["rev-parse", "--is-inside-work-tree"], {
    cwd: root,
    encoding: "utf8",
  });
  if (inside.status !== 0 && /not a git repository/i.test(inside.stderr ?? "")) return;
  if (inside.error || inside.status !== 0)
    throw new Error(`git rev-parse failed: ${inside.error?.message ?? inside.stderr.trim()}`);
  if (inside.stdout.trim() !== "true") return;
  const r = spawnSync("git", ["ls-files", "-z", "--", ...files], { cwd: root, encoding: "utf8" });
  if (r.error || r.status !== 0)
    throw new Error(`git ls-files failed: ${r.error?.message ?? r.stderr.trim()}`);
  const unlisted = r.stdout.split("\0").filter((f) => f && !tracked.includes(f));
  if (unlisted.length)
    throw new Error(`tracked generated files missing from TRACKED_GENERATED: ${unlisted.join(", ")}`);
}

function checkGenerationDeterminism() {
  const temp = mkdtempSync(join(tmpdir(), "jylhis-design-validate-"));
  try {
    const first = join(temp, "first");
    const second = join(temp, "second");
    run(process.execPath, ["scripts/generate.mjs", "--out", first], true);
    run(process.execPath, ["scripts/generate.mjs", "--out", second], true);
    run("diff", ["-r", first, second]);
    // A manual page that holds a generated block is tracked output too.
    const tracked = [...TRACKED_GENERATED, ...markedPages(root)];
    checkTrackedGeneratedListed(first, tracked);
    // Generated files that stay tracked (Go modules, GTK, Mako and Waybar users
    // fetch them from git) must match what the sources generate now.
    for (const path of tracked) run("diff", ["-u", path, join(first, path)]);
  } finally {
    rmSync(temp, { recursive: true, force: true });
  }
}

// Nix text with `#` comments blanked; strings are skipped as units.
const nixCode = (text) => {
  let out = "";
  for (let i = 0; i < text.length; ) {
    if (text[i] === '"') {
      let j = i + 1;
      while (j < text.length && text[j] !== '"') j += text[j] === "\\" ? 2 : 1;
      out += text.slice(i, j + 1);
      i = j + 1;
    } else if (text[i] === "#") {
      const end = text.indexOf("\n", i);
      i = end === -1 ? text.length : end;
    } else out += text[i++];
  }
  return out;
};

// The body of `meta = { ... }` without its nested attrsets.
const metaBody = (code) => {
  const open = /\bmeta\s*=\s*\{/.exec(code);
  if (!open) return undefined;
  let depth = 1;
  let body = "";
  for (let i = open.index + open[0].length; i < code.length && depth > 0; i++) {
    if (code[i] === '"') {
      const end = code.indexOf('"', i + 1);
      if (depth === 1) body += code.slice(i, end + 1);
      i = end;
    } else if (code[i] === "{") depth++;
    else if (code[i] === "}") depth--;
    else if (depth === 1) body += code[i];
  }
  return body;
};

// project.nix stays a literal attrset, so its version is read as text. A tree without a
// package.nix beside it is not a project (a copy outside the kernel) and has nothing to compare.
function checkVersionParity() {
  let text;
  try {
    text = readFileSync(join(root, "project.nix"), "utf8");
  } catch (e) {
    if (e.code !== "ENOENT") throw e;
    if (existsSync(join(root, "package.nix"))) throw new Error("project.nix is missing");
    return;
  }
  const nix = /\bversion\s*=\s*"([^"]+)"\s*;/.exec(metaBody(nixCode(text)) ?? "")?.[1];
  if (nix === undefined) throw new Error('project.nix has no literal `version = "..."` in meta');
  if (nix !== packageJson.version)
    throw new Error(`project.nix version ${nix} differs from package.json ${packageJson.version}`);
}

try {
  checkVersionParity();
  checkGenerationDeterminism();
  run(process.execPath, ["scripts/generate.mjs", "--out", "."], true);
  for (const validator of validators) run(process.execPath, [`scripts/${validator}.mjs`]);
} catch (error) {
  console.error(`validate.mjs: ${error.message}`);
  process.exit(1);
}
