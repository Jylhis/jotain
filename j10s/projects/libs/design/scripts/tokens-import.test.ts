import { afterEach, expect, test } from "bun:test";
import { readFileSync, statSync, utimesSync, writeFileSync } from "node:fs";
import { loadTokens } from "./lib/tokens.mjs";
import { drop, makeTree, project, run } from "./test-support.ts";

const trees: string[] = [];
afterEach(() => trees.splice(0).forEach(drop));

const FOUR = [
  { id: "paper" },
  { id: "amber" },
  { id: "paper-contrast" },
  { id: "amber-contrast" },
];
const TWO = FOUR.slice(0, 2);
const FILES = ["base", "light", "dark", "light-contrast", "dark-contrast"].map(
  (m) => `tokens/${m}.tokens.json`,
);

// A copy of the tree, every token file dated long ago, and an artifact file beside it.
const setup = (artifact: unknown) => {
  const t = makeTree();
  trees.push(t);
  const old = new Date(2020, 0, 1);
  for (const f of FILES) utimesSync(`${t}/${f}`, old, old);
  writeFileSync(`${t}/artifact.json`, JSON.stringify(artifact));
  return t;
};
const touched = (t: string) =>
  FILES.filter((f) => statSync(`${t}/${f}`).mtime.getFullYear() !== 2020).map((f) =>
    f.replace(/^tokens\/|\.tokens\.json$/g, ""),
  );
const importer = (t: string, ...flags: string[]) =>
  run(t, "tokens-import.mjs", [`${t}/artifact.json`, ...flags]);

test("a mode the artifact leaves out stays unchanged, never filled from light", () => {
  const bg = { paper: "#ffffff", amber: "#0b0b0b" };
  const t = setup({ color: { themes: FOUR, tokens: [{ name: "bg", value: bg }] } });
  const r = importer(t);
  expect(r.status).toBe(0);
  expect(r.out).toContain("color.bg (light):");
  expect(r.out).not.toContain("(light-contrast)");
  expect(r.out).not.toContain("(dark-contrast)");
  expect(touched(t)).toEqual(["light"]);
});

test("a type style that omits keys keeps the repo's values for them", () => {
  const base = JSON.parse(readFileSync(`${project}/tokens/base.tokens.json`, "utf8"));
  const name = Object.keys(base.type.style).find((k) => !k.startsWith("$"))!;
  const was = base.type.style[name].$value;
  const styles = [{ name, fontSize: "9rem" }];
  const t = setup({ color: { themes: TWO, tokens: [] }, type: { groups: [{ styles }] } });
  const r = importer(t);
  expect(r.status).toBe(0);
  const now = JSON.parse(readFileSync(`${t}/tokens/base.tokens.json`, "utf8")).type.style[name];
  expect(now.$value.fontSize).toEqual({ value: 9, unit: "rem" });
  expect(now.$value.lineHeight).toEqual(was.lineHeight);
  expect(now.$value.fontWeight).toEqual(was.fontWeight);
  expect(r.out).not.toContain("undefined");
  expect(touched(t)).toEqual(["base"]);
});

test("nothing is written when nothing changed, or on a dry run", () => {
  const sample = `${project}/scripts/fixtures/artifact-v3-sample.json`;
  const same = JSON.parse(readFileSync(sample, "utf8"));
  const t = setup(same);
  expect(importer(t).out).toContain("no changes");
  expect(touched(t)).toEqual([]);
  const edited = structuredClone(same);
  edited.color.tokens[0].value.paper = "#ffffff";
  writeFileSync(`${t}/artifact.json`, JSON.stringify(edited));
  expect(importer(t, "--dry-run").status).toBe(0);
  expect(touched(t)).toEqual([]);
  expect(importer(t).status).toBe(0);
  expect(touched(t)).toEqual(["light"]);
});

test("a two-theme artifact leaves the contrast files alone", () => {
  const bg = { paper: "#ffffff", amber: "#0b0b0b" };
  const t = setup({ color: { themes: TWO, tokens: [{ name: "bg", value: bg }] } });
  importer(t);
  expect(touched(t)).toEqual(["light"]);
});

test("a contrast import writes a sparse override and leaves the resolved claims alone", () => {
  const value = { "amber-contrast": "#fefefe" };
  const t = setup({ color: { themes: FOUR, tokens: [{ name: "status-ok", value }] } });
  const count = () =>
    loadTokens((p: string) => JSON.parse(readFileSync(`${t}/tokens/${p}`, "utf8")), "0.0.0")
      .theme.contrast.length;
  const before = count();
  const r = importer(t);
  expect(r.status).toBe(0);
  expect(r.out).toContain("status.ok (dark-contrast)");
  const file = JSON.parse(readFileSync(`${t}/tokens/dark-contrast.tokens.json`, "utf8"));
  const own = JSON.parse(readFileSync(`${project}/tokens/dark-contrast.tokens.json`, "utf8"));
  expect(file.palette["green-85"].$value.hex).toBe("#fefefe");
  expect(file.status.ok).toEqual(own.status.ok);
  expect(count()).toBe(before);
});

const colorImport = (tokens: unknown[]) => {
  const t = setup({ color: { themes: TWO, tokens } });
  return { t, r: importer(t) };
};
const doc = (t: string, mode: string) =>
  JSON.parse(readFileSync(`${t}/tokens/${mode}.tokens.json`, "utf8"));

test("a role never takes a literal: a role that follows another is reported, not written", () => {
  const { t, r } = colorImport([{ name: "syntax-comment", value: { paper: "#123456", amber: "#654321" } }]);
  expect(r.out).toContain("not written: syntax.comment (light)");
  expect(r.out).toContain("it follows {color.text-muted}");
  expect(touched(t)).toEqual([]);
});

test("a colour another primitive holds rebinds the role to that primitive", () => {
  const light = JSON.parse(readFileSync(`${project}/tokens/light.tokens.json`, "utf8"));
  const label = light.palette["ochre-49"].$value.hex;
  const { t, r } = colorImport([{ name: "primary", value: { paper: label } }]);
  expect(r.out).toContain("color.primary (light)");
  expect(r.out).toContain("now palette.ochre-49");
  expect(doc(t, "light").color.primary.$value).toBe("{palette.ochre-49}");
});

test("a role alone on its primitive moves the primitive and names the rename", () => {
  const { t, r } = colorImport([{ name: "primary-edge", value: { paper: "#7a0000" } }]);
  expect(r.out).toContain("written to palette.red-29");
  expect(r.out).toContain("rename palette.red-29 to palette.red-36 by hand");
  expect(doc(t, "light").palette["red-29"].$value.hex).toBe("#7a0000");
  expect(doc(t, "light").color["primary-edge"].$value).toBe("{palette.red-29}");
});

test("a shared primitive is reported and left alone", () => {
  const { t, r } = colorImport([{ name: "text-faint", value: { amber: "#746a5c" } }]);
  expect(r.out).toContain("shared primitive palette.warm-54: change it by hand");
  expect(touched(t)).toEqual([]);
});

test("a type style that gives only a weight or a line height is applied", () => {
  const base = JSON.parse(readFileSync(`${project}/tokens/base.tokens.json`, "utf8"));
  const name = Object.keys(base.type.style).find((k) => !k.startsWith("$"))!;
  const was = base.type.style[name].$value;
  const styles = [{ name, fontWeight: was.fontWeight === 700 ? 600 : 700, lineHeight: 1.9 }];
  const t = setup({ color: { themes: TWO, tokens: [] }, type: { groups: [{ styles }] } });
  const r = importer(t);
  expect(r.status).toBe(0);
  expect(r.out).not.toContain("unknown");
  const now = JSON.parse(readFileSync(`${t}/tokens/base.tokens.json`, "utf8")).type.style[name];
  expect(now.$value.fontWeight).toBe(styles[0].fontWeight);
  expect(now.$value.lineHeight).toBe(1.9);
  expect(now.$value.fontSize).toEqual(was.fontSize);
});

test("every script treats -h as --help and runs no action", () => {
  for (const script of ["solve-palette.mjs", "generate.mjs", "tokens-import.mjs"]) {
    const t = makeTree();
    trees.push(t);
    const dark = `${t}/tokens/dark.tokens.json`;
    const before = readFileSync(dark, "utf8");
    const a = run(t, script, ["-h"]);
    const b = run(t, script, ["--help"]);
    expect([script, a.status, a.out]).toEqual([script, 0, b.out]);
    expect(readFileSync(dark, "utf8")).toBe(before);
  }
});

test("a primitive another role reaches through the edited role is shared and not written", () => {
  const label = { paper: "#7a0000", amber: "#ffb000" };
  const t = setup({ color: { themes: TWO, tokens: [{ name: "label", value: label }] } });
  const r = importer(t);
  expect(r.out).toContain("shared primitive palette.ochre-49");
  expect(touched(t)).toEqual([]);
});
