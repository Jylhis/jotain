import { cpSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";

export const project = resolve(import.meta.dir, "..");

// A copy of scripts/, tokens/ and package.json in a temp dir, with `extra` files written over it.
// Scripts resolve paths against their own location, so the copy is a separate project root.
export const makeTree = (extra: Record<string, string> = {}, copy: string[] = []) => {
  const dir = mkdtempSync(join(tmpdir(), "design-test-"));
  const skip = ["component-tests", "node_modules", "lineage"];
  try {
    for (const p of ["scripts", "tokens", "package.json", ...copy])
      cpSync(join(project, p), join(dir, p), {
        recursive: true,
        filter: (src) => !skip.some((s) => src.endsWith(`/${s}`)),
      });
    for (const [p, body] of Object.entries(extra)) {
      mkdirSync(dirname(join(dir, p)), { recursive: true });
      writeFileSync(join(dir, p), body);
    }
  } catch (e) {
    rmSync(dir, { recursive: true, force: true });
    throw e;
  }
  return dir;
};

export const drop = (dir: string) => rmSync(dir, { recursive: true, force: true });

// Run `bun scripts/<script>` of a tree from a directory that is not the tree.
export const run = (
  tree: string,
  script: string,
  args: string[] = [],
  env: Record<string, string | undefined> = {},
) => {
  const r = Bun.spawnSync([process.execPath, join(tree, "scripts", script), ...args], {
    cwd: tmpdir(),
    env: { ...process.env, ...env },
  });
  return { status: r.exitCode, out: r.stdout.toString(), err: r.stderr.toString() };
};
