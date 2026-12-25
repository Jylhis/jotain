import { expect, test } from "bun:test";
import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { drop, makeTree, project, run } from "./test-support";
import {
  ansiMap,
  parsePage,
  renderBlocks,
  spaceScale,
  typeScale,
} from "./lib/reference.mjs";
import { load } from "./lib/source.mjs";

const page = readFileSync(join(project, "design.7"), "utf8");
const copy = ["design.7", "design-terminal.7", "icons", "fonts/manifest.json", "platforms/_reference"];
const B = ".\\\" BEGIN GENERATED ";
const E = ".\\\" END GENERATED ";
const swap = (text: string, from: string, to: string) => {
  expect(text).toContain(from);
  return text.replace(from, to);
};
const withPage = (text: string, fn: (tree: string) => void) => {
  const tree = makeTree({ "design.7": text }, copy);
  try {
    fn(tree);
  } finally {
    drop(tree);
  }
};
const staleZ = swap(page, ".It Ql --z-modal Ta 50", ".It Ql --z-modal Ta 51");

test("a current page passes validate-reference", () => {
  withPage(page, (t) => expect(run(t, "validate-reference.mjs").status).toBe(0));
});

test("a stale block fails validate-reference", () => {
  withPage(staleZ, (t) => {
    const r = run(t, "validate-reference.mjs");
    expect(r.status).toBe(1);
    expect(r.err).toContain("design.7: a generated block is stale");
  });
});

test("a token change makes the block stale", () => {
  const tree = makeTree(
    {
      "tokens/base.tokens.json": swap(
        readFileSync(join(project, "tokens/base.tokens.json"), "utf8"),
        '"modal": {\n      "$value": 50',
        '"modal": {\n      "$value": 55',
      ),
    },
    copy,
  );
  try {
    const r = run(tree, "validate-reference.mjs");
    expect(r.status).toBe(1);
    expect(r.err).toContain("stale");
  } finally {
    drop(tree);
  }
});

test("a block missing from every page fails validate-reference", () => {
  const without = page.replace(new RegExp(`^\\.\\\\" (BEGIN|END) GENERATED z-scale$`, "gm"), "");
  expect(without).not.toBe(page);
  withPage(without, (t) => {
    const r = run(t, "validate-reference.mjs");
    expect(r.status).toBe(1);
    expect(r.err).toContain('"z-scale" is not in exactly one page');
  });
});

test("an unknown option exits 2 with usage", () => {
  const r = run(project, "validate-reference.mjs", ["--nope"]);
  expect(r.status).toBe(2);
  expect(r.err).toContain("Usage:");
});

const malformed: Record<string, (p: string) => string> = {
  reversed: (p) => swap(p, `${B}z-scale\n`, `${E}z-scale\n`).replace(`\n${E}z-scale\n.Pp`, `\n${B}z-scale\n.Pp`),
  unpaired: (p) => swap(p, `\n${E}z-scale`, "\n"),
  nested: (p) => swap(p, `${B}z-scale\n`, `${B}z-scale\n${B}icons\n`),
  duplicate: (p) => swap(p, `\n${E}z-scale\n`, `\n${E}z-scale\n${B}z-scale\n${E}z-scale\n`),
  unknown: (p) => swap(p, `${B}z-scale\n`, `${B}constructor\n`).replace(`${E}z-scale`, `${E}constructor`),
  crlf: (p) => swap(p, `${B}z-scale\n`, `${B}z-scale\r\n`),
  swapped: (p) => {
    const a = p.indexOf(`${B}type-scale`);
    const aEnd = p.indexOf(`${E}type-scale`) + `${E}type-scale`.length;
    const b = p.indexOf(`${B}space-scale`);
    const bEnd = p.indexOf(`${E}space-scale`) + `${E}space-scale`.length;
    return p.slice(0, a) + p.slice(b, bEnd) + p.slice(aEnd, b) + p.slice(a, aEnd) + p.slice(bEnd);
  },
};
for (const [name, bad] of Object.entries(malformed))
  test(`a ${name} marker page fails validate-reference and generate writes nothing`, () => {
    const text = bad(page);
    withPage(text, (t) => {
      const v = run(t, "validate-reference.mjs");
      expect(v.status).toBe(1);
      const g = run(t, "generate.mjs");
      expect(g.status).toBe(1);
      expect(readFileSync(join(t, "design.7"), "utf8")).toBe(text);
      expect(existsSync(join(t, "tokens.css"))).toBe(false);
    });
  });

test("a page whose only markers are invalid is an error, not no blocks", () => {
  const only = `.Dd today\n${E}z-scale\n${B}z-scale\n`;
  withPage(only, (t) => expect(run(t, "validate-reference.mjs").status).toBe(1));
});

test("a block named like an object property is unknown", () => {
  const known = renderBlocks(load(), ["a"]);
  const p = parsePage(`${B}constructor\n${E}constructor\n`, "x.7", known);
  expect(p.problems.join()).toContain('unknown generated block "constructor"');
});

test("generate rewrites a stale block and a second run changes nothing", () => {
  withPage(staleZ, (t) => {
    expect(run(t, "generate.mjs").status).toBe(0);
    const after = readFileSync(join(t, "design.7"), "utf8");
    expect(after).toBe(page);
    expect(run(t, "generate.mjs").status).toBe(0);
    expect(readFileSync(join(t, "design.7"), "utf8")).toBe(after);
    expect(run(t, "validate-reference.mjs").status).toBe(0);
  });
});

test("generate --out leaves the source page alone and is byte-stable", () => {
  withPage(staleZ, (t) => {
    const a = join(t, "out-a");
    const b = join(t, "out-b");
    expect(run(t, "generate.mjs", ["--out", a]).status).toBe(0);
    expect(run(t, "generate.mjs", ["--out", b]).status).toBe(0);
    expect(readFileSync(join(t, "design.7"), "utf8")).toBe(staleZ);
    expect(readFileSync(join(a, "design.7"), "utf8")).toBe(page);
    expect(readFileSync(join(b, "design.7"), "utf8")).toBe(page);
  });
});

test("a page that is already current is not written again", () => {
  withPage(page, (t) => {
    const r = run(t, "generate.mjs");
    expect(r.out).not.toContain("design.7");
  });
});

const model = () => structuredClone(load());

test("cells are escaped for mdoc", () => {
  const m = model();
  m.core.typography.mono.family = "A Ta B";
  m.core.typography.display.family = "A\\&B";
  const t = typeScale(m.core);
  expect(t).toContain("A \\&Ta B");
  expect(t).toContain("A\\e&B");
  m.core.typography.body.family = "A\tB";
  expect(() => typeScale(m.core)).toThrow("tab or newline");
});

test("readers throw instead of guessing", () => {
  const m = model();
  delete m.theme.aliases.light["ansi.red"];
  expect(() => ansiMap(m.theme)).toThrow("ANSI slot 1 (red)");
  const s = model();
  s.core.spacing.sm = "8px";
  expect(() => spaceScale(s.core)).toThrow("--space-sm");
  const f = model();
  f.core.typography.styles.statement.fluidSize = "clamp(1rem, calc(1rem + 2vw), 3rem)";
  expect(() => typeScale(f.core)).toThrow("statement");
  expect(spaceScale(load().core)).toContain("Pixels at 16px");
});

