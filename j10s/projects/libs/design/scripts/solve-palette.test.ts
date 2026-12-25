import { afterEach, expect, test } from "bun:test";
import { readFileSync, statSync, utimesSync, writeFileSync } from "node:fs";
import { drop, makeTree, run } from "./test-support.ts";

const trees: string[] = [];
afterEach(() => trees.splice(0).forEach(drop));

const dated = (t: string) => {
  const old = new Date(2020, 0, 1);
  utimesSync(`${t}/tokens/dark.tokens.json`, old, old);
};
const written = (t: string) =>
  statSync(`${t}/tokens/dark.tokens.json`).mtime.getFullYear() !== 2020;

test("a solved palette that already holds is not rewritten", () => {
  const t = makeTree();
  trees.push(t);
  expect(run(t, "solve-palette.mjs").status).toBe(0);
  dated(t);
  const r = run(t, "solve-palette.mjs");
  expect(r.status).toBe(0);
  expect(r.out).toContain("no changes");
  expect(written(t)).toBe(false);
});

test("a primitive another role follows through the solved role is refused, not rewritten", () => {
  const t = makeTree();
  trees.push(t);
  const path = `${t}/tokens/dark.tokens.json`;
  const doc = JSON.parse(readFileSync(path, "utf8"));
  doc.palette["warm-32"].$value.hex = "#ffffff";
  writeFileSync(path, JSON.stringify(doc, null, 2) + "\n");
  dated(t);
  const r = run(t, "solve-palette.mjs");
  expect(r.status).toBe(1);
  expect(r.err).toContain("shared");
  expect(written(t)).toBe(false);
});
