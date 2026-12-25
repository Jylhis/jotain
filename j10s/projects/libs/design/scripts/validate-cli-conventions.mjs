// validate-cli-conventions.mjs — every bun and shell script in scripts/ follows
// design-terminal(7) Terminal tools: --help, --version, errors to stderr, exit codes.
// Usage: bun scripts/validate-cli-conventions.mjs [-h | --help] [--version]
import { at, version } from "./lib/source.mjs";
const { readFileSync, readdirSync } = globalThis.process.getBuiltinModule("node:fs");
const { spawnSync } = globalThis.process.getBuiltinModule("node:child_process");

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "validate-cli-conventions.mjs — CLI convention checks on scripts/*.mjs and scripts/*.sh.\nUsage: bun scripts/validate-cli-conventions.mjs [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}

let errors = 0;
const err = (f, m) => {
  console.error(`ERROR: ${f}: ${m}`);
  errors++;
};
const allScripts = readdirSync(at("scripts")).filter((f) => f.endsWith(".mjs") || f.endsWith(".sh"));
const scripts = allScripts.filter((f) => f.endsWith(".mjs"));
for (const f of scripts) {
  const p = `scripts/${f}`;
  const t = readFileSync(at(p), "utf8");
  if (!t.includes("--help")) err(p, "does not implement --help");
  if (!t.includes("--version")) err(p, "does not implement --version");
  if (!/console\.error/.test(t)) err(p, "never writes to stderr (errors must go to stderr)");
  if (!/process\.exit\(1\)|process\.exit\(dirty|exitCode/.test(t) && !/generate/.test(f))
    err(p, "has no non-zero exit path");
}
// A script that mentions a flag may still ignore it: run each one. Each probe runs in a fresh
// temp dir and its own process group; a timeout kills the whole group.
const { mkdtempSync, rmSync } = globalThis.process.getBuiltinModule("node:fs");
const { tmpdir } = globalThis.process.getBuiltinModule("node:os");
const { join } = globalThis.process.getBuiltinModule("node:path");
const { spawn } = globalThis.process.getBuiltinModule("node:child_process");

// DESIGN_CLI_TIMEOUT_MS lets a test shorten the limit.
const LIMIT = Number(process.env.DESIGN_CLI_TIMEOUT_MS) || 20000;
const interpreter = (script) => (script.endsWith(".sh") ? "bash" : process.execPath);
const probe = (script, flags, ms = LIMIT) =>
  new Promise((resolve) => {
    const cwd = mkdtempSync(join(tmpdir(), "design-cli-"));
    const child = spawn(interpreter(script), [at("scripts", script), ...flags], {
      cwd,
      detached: true,
      stdio: ["ignore", "pipe", "pipe"],
    });
    let stdout = "";
    let stderr = "";
    let timedOut = false;
    child.stdout.on("data", (d) => (stdout += d));
    child.stderr.on("data", (d) => (stderr += d));
    const timer = setTimeout(() => {
      timedOut = true;
      try {
        process.kill(-child.pid, "SIGKILL");
      } catch {
        // the group is already gone
      }
    }, ms);
    const done = (status) => {
      clearTimeout(timer);
      rmSync(cwd, { recursive: true, force: true });
      resolve({ status, stdout, stderr, timedOut });
    };
    child.on("error", () => done(null));
    child.on("close", (code) => done(code));
  });

for (const f of allScripts) {
  let help = "";
  for (const flag of ["--help", "-h", "--version"]) {
    const r = await probe(f, [flag]);
    const out = r.stdout.trim();
    if (flag === "--help") help = out;
    if (r.timedOut) err(`scripts/${f}`, `${flag} timed out`);
    else if (r.status !== 0) err(`scripts/${f}`, `${flag} exits ${r.status}`);
    else if (!out) err(`scripts/${f}`, `${flag} prints nothing to stdout`);
    else if (flag === "--version" && !/^\d+\.\d+\.\d+/.test(out))
      err(`scripts/${f}`, `--version prints "${out.slice(0, 40)}", not a version`);
    else if (flag === "-h" && out !== help) err(`scripts/${f}`, "-h prints other text than --help");
    else if (flag === "--help" && !out.includes(f))
      err(`scripts/${f}`, "--help does not name the script");
    else if (flag === "--help" && !/^usage:/im.test(out))
      err(`scripts/${f}`, "--help has no Usage: line");
  }
  // A required argument (a <placeholder> outside brackets) must fail with exit 2 and a usage
  // line on stderr when it is missing. A script without one has nothing to probe.
  const usage = /^usage:.*$/im.exec(help)?.[0].replace(/\[[^\]]*\]/g, "");
  if (usage && /<[^>]+>/.test(usage)) {
    const m = await probe(f, []);
    if (m.status !== 2) err(`scripts/${f}`, `no argument exits ${m.status}, not 2`);
    else if (!/^usage:/im.test(m.stderr))
      err(`scripts/${f}`, "no argument prints no Usage: line to stderr");
  }
}
if (errors) {
  console.error(`${errors} error(s) across ${allScripts.length} scripts`);
  process.exit(1);
}
console.log(`ok — ${allScripts.length} scripts follow the CLI conventions`);
