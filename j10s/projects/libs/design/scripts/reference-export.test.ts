import { expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { drop, makeTree, project, run } from "./test-support";
import { markdownTable, renderBlocks } from "./lib/reference.mjs";
import { load } from "./lib/source.mjs";

const page = readFileSync(join(project, "design.7"), "utf8");
const copy = ["design.7", "design-terminal.7", "icons", "fonts/manifest.json", "platforms/_reference"];
const staleZ = page.replace(".It Ql --z-modal Ta 50", ".It Ql --z-modal Ta 51");

test("markdownTable turns a column list into a table", () => {
  const md = markdownTable(renderBlocks(load(), ["a"])["z-scale"]);
  expect(md.split("\n")[0]).toBe("| **Token** | **Value** |");
  expect(md).toContain("| `--z-modal` | 50 |");
});

test("artifact-export stops on a stale block", () => {
  const tree = makeTree({ "design.7": staleZ }, [...copy.filter((c) => c !== "fonts/manifest.json"), "fonts", "components"]);
  try {
    const r = run(tree, "artifact-export.mjs", ["--out", join(tree, "art")]);
    expect(r.status).toBe(1);
    expect(r.err).toContain("a generated block is stale");
  } finally {
    drop(tree);
  }
});

