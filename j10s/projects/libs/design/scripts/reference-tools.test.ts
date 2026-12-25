import { expect, test } from "bun:test";
import { readdirSync, mkdtempSync } from "node:fs";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { drop, makeTree, run } from "./test-support";
import { markedPages } from "./lib/reference.mjs";

const B = ".\\\" BEGIN GENERATED ";
const E = ".\\\" END GENERATED ";
const copy = ["design.7", "design-terminal.7", "icons", "fonts/manifest.json", "platforms/_reference"];

test("a page with a generated block is a tracked page", () => {
  const tree = makeTree({ "other.7": `${B}z-scale\n${E}z-scale\n`, "plain.7": ".Dd x\n" }, copy);
  try {
    expect(markedPages(tree)).toEqual(["design-terminal.7", "design.7", "other.7"]);
  } finally {
    drop(tree);
  }
});

test("check-tokens removes its temp directory when generation fails", () => {
  const scratch = mkdtempSync(join(tmpdir(), "ct-scratch-"));
  const tree = makeTree({ "tokens/base.tokens.json": "{" }, copy);
  try {
    const r = run(tree, "check-tokens.ts", [tree], { TMPDIR: scratch });
    expect(r.status).toBe(2);
    expect(readdirSync(scratch).filter((f) => f.startsWith("check-tokens-"))).toEqual([]);
  } finally {
    drop(tree);
    drop(scratch);
  }
});

test("make-bundle fails when components/ holds no component source", () => {
  const tree = makeTree({ "components/Empty/preview.html": "", "runtime/mode.js": "" });
  try {
    const r = run(tree, "make-bundle.mjs", ["--out", join(tree, "x.js")]);
    expect(r.status).toBe(1);
    expect(r.err).toContain("no component sources");
  } finally {
    drop(tree);
  }
});
