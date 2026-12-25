import { afterEach, expect, test } from "bun:test";
import { mkdirSync, readFileSync, rmSync, symlinkSync, writeFileSync } from "node:fs";
import { dirname } from "node:path";
import { drop, makeTree, project, run } from "./test-support.ts";

const GUARD =
  "@media (prefers-reduced-motion: reduce) { * { transition-duration: 0s !important; } }";
const trees: string[] = [];
const tree = (extra: Record<string, string> = {}, copy: string[] = []) => {
  const t = makeTree(extra, copy);
  trees.push(t);
  return t;
};
afterEach(() => trees.splice(0).forEach(drop));

test("validators resolve paths against the project root, not the working directory", () => {
  const t = tree({
    "colors_and_type.css": GUARD,
    "components/A/preview.html": '<img src="a.png">',
  });
  const css = run(t, "validate-a11y-css.mjs");
  expect(css.status).toBe(0);
  const html = run(t, "validate-a11y-html.mjs");
  expect(html.status).toBe(1);
  expect(html.err).toContain("components/A/preview.html");
  expect(run(t, "validate-cli-conventions.mjs").out).toContain("follow the CLI conventions");
});

const media = (rule: string) => `@media (prefers-reduced-motion: reduce) { ${rule} }`;

test("a11y-css needs a reduced-motion block whose selector list holds *", () => {
  const narrow = media(".x { transition-duration: 0s !important; }");
  const outside = `.x { transition-duration: 0s !important; }\n${media("* { color: red; }")}`;
  for (const css of [narrow, outside]) {
    const r = run(tree({ "colors_and_type.css": css }), "validate-a11y-css.mjs");
    expect(r.status).toBe(1);
    expect(r.err).toContain("universal prefers-reduced-motion guard");
  }
  const list = media("*, ::before { transition-duration: 0s !important; }");
  expect(run(tree({ "colors_and_type.css": list }), "validate-a11y-css.mjs").status).toBe(0);
});

test("a11y-css fails on a read error other than ENOENT", () => {
  const t = tree({ "colors_and_type.css": GUARD, "components/x.css": "a{}" });
  rmSync(`${t}/components/x.css`);
  symlinkSync(`${t}/components/x.css`, `${t}/components/x.css`);
  const r = run(t, "validate-a11y-css.mjs");
  expect(r.status).toBe(1);
  expect(r.err).toContain("cannot read");
});

test("a11y-html flags an icon-only button without a name", () => {
  const page = (b: string) => ({ "components/A/preview.html": `<div>${b}</div>` });
  const bad = run(tree(page('<button><svg></svg></button>')), "validate-a11y-html.mjs");
  expect(bad.status).toBe(1);
  expect(bad.err).toContain("<button> with no text");
  for (const ok of ['<button aria-label="Close"><svg></svg></button>', "<button>Save</button>"])
    expect(run(tree(page(ok)), "validate-a11y-html.mjs").status).toBe(0);
});

test("a11y-html ties a status colour to its own element", () => {
  const style = "style=\"color: var(--color-status-err)\"";
  const far = `<span ${style}>x</span><p>this page mentions an error elsewhere</p>`;
  const bad = run(tree({ "components/A/preview.html": far }), "validate-a11y-html.mjs");
  expect(bad.status).toBe(1);
  expect(bad.err).toContain("status colour with no glyph or word");
  const ok = run(tree({ "components/A/preview.html": `<span ${style}>✕ failed</span>` }),
    "validate-a11y-html.mjs");
  expect(ok.status).toBe(0);
});

test("cli-conventions runs each script with --help and --version", () => {
  const ignores =
    '// --help --version\nconsole.error("x");\nif (!process.argv[2]) process.exit(1);\n';
  const t = tree({ "scripts/ignores.mjs": `${ignores}process.exit(3);\n` });
  const r = run(t, "validate-cli-conventions.mjs");
  expect(r.status).toBe(1);
  expect(r.err).toContain("scripts/ignores.mjs: --help exits 3");
  expect(r.err).toContain("scripts/ignores.mjs: --version exits 3");
});

test("artifact-export validation fails without mandoc unless DESIGN_SKIP_MANDOC=1", () => {
  const empty = tree();
  const env = { PATH: `${empty}/none`, CI: "", NIX_BUILD_TOP: "", DESIGN_SKIP_MANDOC: "" };
  const missing = run(empty, "validate-artifact-export.mjs", [], env);
  expect(missing.status).toBe(1);
  expect(missing.err).toContain("mandoc not on PATH");
  expect(missing.err).toContain("DESIGN_SKIP_MANDOC=1");
  const skip = run(empty, "validate-artifact-export.mjs", [], { ...env, DESIGN_SKIP_MANDOC: "1" });
  expect(skip.status).toBe(0);
  expect(skip.out).toContain("SKIPPED (DESIGN_SKIP_MANDOC=1): mandoc not on PATH");
  const nix = run(empty, "validate-artifact-export.mjs", [], {
    ...env,
    DESIGN_SKIP_MANDOC: "1",
    NIX_BUILD_TOP: "/build",
  });
  expect(nix.status).toBe(1);
  expect(nix.err).toContain("A Nix build must provide mandoc");
}, 60_000);

test("validate fails on a tracked generated file outside TRACKED_GENERATED", () => {
  const t = tree({ "density.css": "/* tracked by mistake */\n" }, ["platforms", "fonts"]);
  const git = (...a: string[]) => Bun.spawnSync(["git", ...a], { cwd: t });
  git("init", "-q");
  git("add", "density.css");
  const r = run(t, "validate.mjs");
  expect(r.status).toBe(1);
  expect(r.err).toContain("missing from TRACKED_GENERATED: density.css");
});

test("a11y-css accepts only an effective universal guard", () => {
  const D = "transition-duration: 0s !important;";
  const bad: Record<string, string> = {
    "string and comment": media(`/* * { ${D} } */ .x { content: "* { ${D} }"; }`),
    "custom property": media(`* { --transition-duration: 0s !important; }`),
    "nested conditional": media(`* { @media (min-width: 1px) { ${D} } }`),
    "star inside :is": media(`.panel :is(.a, *, .b) { ${D} }`),
    "print only": `@media print and (prefers-reduced-motion: reduce) { * { ${D} } }`,
    "one query without reduce": `@media (prefers-reduced-motion: reduce), screen { * { ${D} } }`,
    "not reduce": `@media not (prefers-reduced-motion: reduce) { * { ${D} } }`,
    "or branch without reduce": `@media (prefers-reduced-motion: reduce) or (min-width: 1px) { * { ${D} } }`,
    "non-zero duration": media(`* { transition-duration: 1s !important; }`),
    "one non-zero in a list": media(`* { transition-duration: 0s, 2s !important; }`),
    "empty value": media(`* { animation-duration: !important; }`),
  };
  for (const [name, css] of Object.entries(bad)) {
    const r = run(tree({ "colors_and_type.css": css }), "validate-a11y-css.mjs");
    expect([name, r.status]).toEqual([name, 1]);
  }
  const good: Record<string, string> = {
    layer: `@layer base { ${media(`*, *::before { animation-duration: 0s !important; }`)} }`,
    "layer statement": `@layer a;\n${GUARD}`,
    "near zero ms": media(`* { animation-duration: 0.01ms !important; transition-duration: 0.001s !important; }`),
    "brace in content": `.q::before { content: "{"; }\n${GUARD}`,
  };
  for (const [name, css] of Object.entries(good)) {
    const r = run(tree({ "colors_and_type.css": css }), "validate-a11y-css.mjs");
    expect([name, r.status]).toEqual([name, 0]);
  }
});

const previewCopy = (name: string, edit: (s: string) => string) => {
  const src = readFileSync(`${project}/components/${name}/preview.html`, "utf8");
  const out = edit(src);
  expect(out).not.toBe(src);
  return tree({ [`components/${name}/preview.html`]: out });
};

test("a11y-html reads h() and createElement calls in the real previews", () => {
  const html = (t: string) => run(t, "validate-a11y-html.mjs");
  expect(html(tree({ "components/Button/preview.html": readFileSync(
    `${project}/components/Button/preview.html`, "utf8") })).status).toBe(0);
  const noLabel = previewCopy("Button", (s) => s.replace('"aria-label": "Menu"', 'x: 1'));
  expect(html(noLabel).err).toContain("<button> with no text and no label");
  const noText = previewCopy("Tooltip", (s) => s.replace(', "aria-label": "Copy"', ""));
  expect(html(noText).err).toContain("<button> with no text and no label");
  const call = (src: string) =>
    html(
      tree({
        "components/A/preview.html": `<script>const h = React.createElement;\n${src}</script>`,
      }),
    );
  expect(call('h("img", { src: "a.png" })').err).toContain("<img> without alt");
  expect(call('h("img", { src: "a.png", alt: "" })').status).toBe(0);
  expect(call('h("input", { type: "text" })').err).toContain("unlabelled <input>");
  expect(call('h("input", { type: "text", "aria-label": "Name" })').status).toBe(0);
  expect(call('h("label", null, "Name", h("input", { type: "text" }))').status).toBe(0);
  expect(call('React.createElement(Button, { variant: "icon" }, h(Icon, { name: "x" }))').status)
    .toBe(1);
});

test("a11y-html reads single-quoted tags, whole keys, label htmlFor and skips comments", () => {
  const html = (src: string) =>
    run(
      tree({
        "components/A/preview.html": `<script>const h = React.createElement;\n${src}</script>`,
      }),
      "validate-a11y-html.mjs",
    );
  expect(html("h('img', { src: 'a.png' })").err).toContain("<img> without alt");
  expect(html("h('img', { src: 'a.png', salt: 'x' })").err).toContain("<img> without alt");
  expect(html("h('img', { src: 'a.png', 'alt': 'x' })").status).toBe(0);
  expect(html("h('button', { 'data-aria-label': 'x' })").err).toContain("<button> with no text");
  expect(html("h('button', { 'aria-label': 'x' })").status).toBe(0);
  expect(html("h('input', { id: 'a' }), h('div', { htmlFor: 'a' })").err)
    .toContain("unlabelled <input>");
  expect(html("h('input', { id: 'a' }), h('label', { htmlFor: 'a' }, 'Name')").status).toBe(0);
  expect(html("h('input', { id: '(' })").err).toContain("unlabelled <input>");
  expect(html("// h('img', { src: 'a.png' })\n/* h('img', {}) */ h('p', null, 'x')").status)
    .toBe(0);
  expect(html("h('a', { href: 'http://x.test' }), h('img', { src: 'a.png' })").err)
    .toContain("<img> without alt");
});

test("a11y-html takes a cue from children and removes the whole status token name", () => {
  const page = (body: string) =>
    run(tree({ "components/A/preview.html": body }), "validate-a11y-html.mjs");
  const call = (src: string) => page(`<script>const h = React.createElement;\n${src}</script>`);
  const st = 'style: { color: "var(--color-status-err)" }';
  expect(call(`h("span", { title: "success", ${st} }, "text")`).status).toBe(1);
  expect(call(`h("span", { ${st} }, "\u2717 text")`).status).toBe(0);
  expect(call(`h("span", { ${st} }, "error")`).status).toBe(0);
  expect(call(`h(L, { items: [{ color: "var(--color-status-err)", glyph: "\u2715" }] })`).status)
    .toBe(0);
  expect(page('<span style="color: var(--color-status-ok-info)">text</span>').status).toBe(1);
  expect(page('<span title="success" style="color: var(--color-status-err)">text</span>').status)
    .toBe(1);
  expect(page('<span style="color: var(--color-status-err)">\u2717 text</span>').status).toBe(0);
});

test("a11y-html finds the status cue outside the token name and past quoted braces", () => {
  const noGlyph = previewCopy("Terminal", (s) => s.replaceAll('"✓"', '""'));
  const r = run(noGlyph, "validate-a11y-html.mjs");
  expect(r.status).toBe(1);
  expect(r.err).toContain("status colour with no glyph or word");
  const brace =
    'h("span", { title: "}", style: { color: "var(--color-status-err)" } }, "text")';
  const page = `<script>const h = React.createElement;\n${brace}</script>`;
  expect(run(tree({ "components/A/preview.html": page }), "validate-a11y-html.mjs").status)
    .toBe(1);
});

test("cli-conventions probes in a temp dir, needs a named usage help and kills a hang", () => {
  const body = (help: string) =>
    `// --help --version\nconsole.error("x");\nif (!process.argv[2]) process.exit(1);\n` +
    `if (process.argv[2] === "--version") { console.log("1.0.0"); process.exit(0); }\n` +
    `if (!process.cwd().includes("design-cli-")) process.exit(3);\n${help}\nprocess.exit(0);\n`;
  const t = tree({
    "scripts/anon.mjs": body('console.log("Usage: bun scripts/other.mjs");'),
    "scripts/nousage.mjs": body('console.log("nousage.mjs does things");'),
    "scripts/good.mjs": body('console.log("good.mjs: x\\nUsage: bun scripts/good.mjs");'),
    "scripts/noh.mjs":
      `// --help --version\nconsole.error("x");\nconst a = process.argv[2];\n` +
      `if (a === "--version") { console.log("1.0.0"); process.exit(0); }\n` +
      `if (a === "--help") { console.log("noh.mjs\\nUsage: bun scripts/noh.mjs"); process.exit(0); }\n` +
      `process.exit(1);\n`,
    "scripts/req.mjs":
      `// --help --version\nconst a = process.argv[2];\n` +
      `if (a === "--version") { console.log("1.0.0"); process.exit(0); }\n` +
      `if (a === "--help" || a === "-h") { console.log("req.mjs\\nUsage: bun scripts/req.mjs <file>"); ` +
      `process.exit(0); }\nconsole.error("req.mjs: missing <file>"); process.exit(2);\n`,
    "scripts/hang.mjs": `// --help --version\nconsole.error("x");\n` +
      `import { spawn } from "node:child_process";\n` +
      `spawn("sleep", ["30"], { stdio: "inherit" });\nsetInterval(() => {}, 1000);\n` +
      `// process.exit(1)\n`,
  });
  const t0 = Date.now();
  const r = run(t, "validate-cli-conventions.mjs", [], { DESIGN_CLI_TIMEOUT_MS: "1500" });
  expect(Date.now() - t0).toBeLessThan(20000);
  expect(r.err).toContain("scripts/anon.mjs: --help does not name the script");
  expect(r.err).toContain("scripts/nousage.mjs: --help has no Usage: line");
  expect(r.err).toContain("scripts/hang.mjs: --help timed out");
  expect(r.err).toContain("scripts/noh.mjs: -h exits 1");
  expect(r.err).toContain("scripts/req.mjs: no argument prints no Usage: line to stderr");
  expect(r.err).not.toContain("scripts/good.mjs");
}, 30000);

test("validate skips the tracked check outside a work tree and fails other git errors", () => {
  const outside = tree({}, ["platforms", "fonts"]);
  const ok = run(outside, "validate.mjs", [], { GIT_CEILING_DIRECTORIES: dirname(outside) });
  expect(ok.err).not.toContain("git rev-parse failed");
  const git = (...a: string[]) => Bun.spawnSync(["git", ...a], { cwd: outside });
  git("init", "-q");
  writeFileSync(`${outside}/.git/index`, "garbage");
  const bad = run(outside, "validate.mjs");
  expect(bad.status).toBe(1);
  expect(bad.err).toContain("git ls-files failed");
});

test("validate runs without git outside a work tree, as in a Nix build", () => {
  const outside = tree({}, ["platforms", "fonts"]);
  const bin = `${outside}/.bin`;
  mkdirSync(bin);
  symlinkSync(process.execPath, `${bin}/bun`);
  symlinkSync(Bun.which("diff") ?? "", `${bin}/diff`);
  const r = run(outside, "validate.mjs", [], { PATH: bin });
  expect(r.err).not.toContain("git");
});

test("validate fails when project.nix and package.json carry different versions", () => {
  const nix = (v: string) => `{ meta = { name = "design"; version = "${v}"; }; }\n`;
  const pkg = JSON.parse(readFileSync(`${project}/package.json`, "utf8")).version;
  const bad = run(tree({ "project.nix": nix("0.0.1") }), "validate.mjs");
  expect(bad.status).toBe(1);
  expect(bad.err).toContain(`project.nix version 0.0.1 differs from package.json ${pkg}`);
  const none = run(tree({ "project.nix": "{ }\n" }), "validate.mjs");
  expect(none.err).toContain("project.nix has no literal");
  const same = run(tree({ "project.nix": nix(pkg) }), "validate.mjs");
  expect(same.err).not.toContain("project.nix");
});

test("validate reads the version in meta and needs project.nix in a project", () => {
  const pkg = JSON.parse(readFileSync(`${project}/package.json`, "utf8")).version;
  const nested =
    `{ # version = "${pkg}";\n  other = { version = "${pkg}"; };\n` +
    `  meta = { name = "d"; version = "0.0.2"; };\n}\n`;
  const bad = run(tree({ "project.nix": nested }), "validate.mjs");
  expect(bad.err).toContain(`project.nix version 0.0.2 differs from package.json ${pkg}`);
  const outer = tree({ "project.nix": `{ version = "${pkg}"; meta = { }; }\n` });
  const outside = run(outer, "validate.mjs");
  expect(outside.err).toContain("project.nix has no literal");
  const project1 = run(tree({ "package.nix": "{ }\n" }), "validate.mjs");
  expect(project1.status).toBe(1);
  expect(project1.err).toContain("project.nix is missing");
  expect(run(tree(), "validate.mjs").err).not.toContain("project.nix is missing");
});
