import { expect, test } from "bun:test";
import { existsSync, readFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { fontFiles } from "./lib/artifact.mjs";
import { emitFontFallbackFaces } from "./lib/emit.mjs";

const manifest = JSON.parse(readFileSync(`${import.meta.dir}/../fonts/manifest.json`, "utf8"));

test("the artifact lists every font slice, latin-ext included, and each file exists", () => {
  const files = fontFiles(manifest).map(([, file]) => file);
  expect(files).toContain("newsreader-latin-ext-wght-normal.woff2");
  expect(files).toContain("jost-latin-ext-wght-normal.woff2");
  for (const f of files) expect(existsSync(`${import.meta.dir}/../fonts/${f}`)).toBe(true);
  expect(files.length).toBe(manifest.filter((f: { file: string | null }) => f.file).length);
});

test("the artifact carries a fallback face for every family the font stacks name", () => {
  const css = emitFontFallbackFaces(manifest).join("\n");
  for (const family of ["Jost", "Fira Sans", "Newsreader", "IBM Plex Mono"])
    expect(css).toContain(`font-family: "${family} Fallback";`);
  expect(css).toContain("size-adjust:");
});

test("the exporter writes the fallback faces into bundle.css", () => {
  const mandoc = spawnSync("mandoc", ["-V"]);
  if (mandoc.error) return;
  const out = `${process.env.TMPDIR ?? "/tmp"}/artifact-fonts-${process.pid}`;
  const r = spawnSync(process.execPath, ["scripts/artifact-export.mjs", "--out", out], {
    cwd: `${import.meta.dir}/..`,
    encoding: "utf8",
  });
  expect(r.status).toBe(0);
  expect(readFileSync(`${out}/project/components/bundle.css`, "utf8")).toContain(
    'font-family: "Newsreader Fallback"',
  );
  expect(existsSync(`${out}/project/fonts/newsreader-latin-ext-wght-italic.woff2`)).toBe(true);
  spawnSync("rm", ["-rf", out]);
});

test("the font pin updaters rebuild through just fonts and never copy raw files into fonts/", () => {
  for (const f of ["update-jost.sh", "update-newsreader.sh"]) {
    const sh = readFileSync(`${import.meta.dir}/../nix/${f}`, "utf8");
    expect(sh).toContain("just fonts && just generate");
    expect(sh).not.toMatch(/cp .*fonts\//);
  }
});
