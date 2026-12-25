import { afterEach, expect, test } from "bun:test";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { roleMap } from "./lib/emit.mjs";
import { load } from "./lib/source.mjs";
import { project } from "./test-support.ts";

const dirs: string[] = [];
afterEach(() => dirs.splice(0).forEach((d) => rmSync(d, { recursive: true, force: true })));

const MODES = ["light", "dark", "light-contrast", "dark-contrast"];
const jsSide = () => {
  const { theme } = load();
  const out: Record<string, string> = {};
  for (const [role, v] of Object.entries(roleMap(theme)) as [string, any][])
    for (const m of MODES) out[`${m}/${role}`] = v[m];
  for (const a of theme.ansi as any[]) for (const m of MODES) out[`${m}/ansi.${a.name}`] = a[m];
  return out;
};
const check = (nix?: Record<string, string>) => {
  const args = ["bash", `${project}/scripts/check-nix-palette.sh`];
  if (nix) {
    const dir = mkdtempSync(join(tmpdir(), "nix-palette-"));
    dirs.push(dir);
    writeFileSync(`${dir}/nix.json`, JSON.stringify(nix));
    args.push("--nix-json", `${dir}/nix.json`);
  }
  const r = Bun.spawnSync(args, { cwd: tmpdir() });
  return { status: r.exitCode, out: r.stdout.toString(), err: r.stderr.toString() };
};

test("--version prints the package version", () => {
  const v = Bun.spawnSync(["bash", `${project}/scripts/check-nix-palette.sh`, "--version"]);
  const want = JSON.parse(readFileSync(`${project}/package.json`, "utf8")).version;
  expect(v.exitCode).toBe(0);
  expect(v.stdout.toString().trim()).toBe(want);
});

test("both sides hold the same keys; an extra or a missing key fails", () => {
  const js = jsSide();
  expect(check(js).status).toBe(0);
  const retired = { ...js, "light/brand": "#000000" };
  expect(check(retired).status).toBe(1);
  const extra = { ...js, "light/surprise": "#000000" };
  const r = check(extra);
  expect(r.status).toBe(1);
  expect(r.err).toContain("light/surprise");
  const [first] = Object.keys(js);
  const { [first]: _gone, ...short } = js;
  expect(check(short).status).toBe(1);
});
