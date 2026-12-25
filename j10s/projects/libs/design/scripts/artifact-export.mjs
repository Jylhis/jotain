// artifact-export.mjs — build the Design System artifact's files from the tree.
// Usage: bun scripts/artifact-export.mjs [--out <dir>] [-h | --help] [--version]
//   --out  write the files under <dir>/project/ (default: .artifact/).
// Writes tokens.json (list-shaped, values exactly as tokens.css declares them), the
// page's tokens.css compiled from it, README.md (the usage rules of design.7 and its
// companion pages through mandoc -Tmarkdown), philosophy.md, desktop.md, the fonts,
// components/bundle.js, bundle.css, index.d.ts, one README.md + preview.html per
// component and assets/Icons/README.md. The icons go to <dir>/uploads/Icons/: the page
// keeps pictures as uploads, so they are uploaded, not sent as files. The
// artifact's own index (project/design-system.json) is neither written nor
// removed: it belongs to the artifact, so an export into an existing artifact
// folder keeps it (scripts/lib/artifact.mjs). scripts/tokens-import.mjs is the way back.
const { readFileSync, writeFileSync, mkdirSync, readdirSync, copyFileSync, existsSync, rmSync } =
  globalThis.process.getBuiltinModule("node:fs");
const { join, dirname } = globalThis.process.getBuiltinModule("node:path");
const { spawnSync } = globalThis.process.getBuiltinModule("node:child_process");
import { load, root, version } from "./lib/source.mjs";
import { emitDensityCss, emitFontFallbackFaces, emitTokensCss } from "./lib/emit.mjs";
import { planPages, withTablePlaceholders } from "./lib/reference.mjs";
import {
  artifactTokensCss,
  buildTokens,
  clearProject,
  consumerSection,
  cssVars,
  fontFiles,
} from "./lib/artifact.mjs";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "artifact-export.mjs — build the Design System artifact files.\n" +
      "Usage: bun scripts/artifact-export.mjs [--out <dir>] [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
const outIdx = args.indexOf("--out");
const out = outIdx === -1 ? join(root, ".artifact") : args[outIdx + 1];
if (!out) {
  console.error("artifact-export.mjs: --out requires a directory");
  process.exit(2);
}
const run = (cmd, argv, opts = {}) => {
  const r = spawnSync(cmd, argv, { cwd: root, encoding: "utf8", ...opts });
  if (r.error || r.status !== 0) {
    console.error(`artifact-export.mjs: ${cmd} failed: ${r.error?.message ?? r.stderr}`);
    process.exit(1);
  }
  return r.stdout;
};

const project = join(out, "project");
clearProject(project);
const put = (p, body) => {
  mkdirSync(dirname(join(project, p)), { recursive: true });
  writeFileSync(join(project, p), body);
};
const src = (p) => readFileSync(join(root, p), "utf8");
const { core, theme } = load();

// ── tokens.json ─────────────────────────────────────────────────────────────
const sha = spawnSync("git", ["rev-parse", "--short", "HEAD"], { cwd: root, encoding: "utf8" }).stdout?.trim();
const manifest = JSON.parse(readFileSync(join(root, "fonts", "manifest.json"), "utf8"));
const FONTS = fontFiles(manifest);
for (const [, file] of FONTS) {
  mkdirSync(join(project, "fonts"), { recursive: true });
  copyFileSync(join(root, "fonts", file), join(project, "fonts", file));
}
const base = JSON.parse(src("tokens/base.tokens.json"));
const date = new Date().toISOString().slice(0, 10);
const tokens = buildTokens({ core, theme, fonts: FONTS, sha, date, base });
put("tokens.json", JSON.stringify(tokens, null, 2) + "\n");

// ── README.md: the contract, rendered ───────────────────────────────────────
// mandoc quotes literals as '`x`'; Markdown wants `x`.
// A stale generated block stops the export, so the README never pairs new tokens with old rows.
// mandoc shows a column list as indented code; the tables are put back as Markdown tables.
const reference = planPages(root, { core, theme });
const stale = reference.plans.filter((p) => p.current !== p.next).map((p) => `${p.page}: a generated block is stale`);
if (reference.problems.length || stale.length) {
  console.error(`artifact-export.mjs: ${[...reference.problems, ...stale].join("; ")}; run just generate`);
  process.exit(1);
}
const renderPage = (name) => {
  const plan = reference.plans.find((p) => p.page === name);
  const { source, tables } = plan
    ? withTablePlaceholders(plan.next, name, reference.known)
    : { source: src(name), tables: {} };
  const mdocFile = join(out, `${name}.readme`);
  writeFileSync(mdocFile, source);
  let md = run("mandoc", ["-Tmarkdown", mdocFile]).replace(/'`([^`\n]*)`'/g, "`$1`");
  rmSync(mdocFile);
  for (const [key, table] of Object.entries(tables))
    md = md.replace(new RegExp(`^\\t*${key}$`, "m"), `\n${table}\n`);
  return md;
};
mkdirSync(out, { recursive: true });
// The README holds the usage rules only: design.7 without its maintainer sections, then the
// companion pages. The philosophy and the desktop are sections of their own.
const MAINTAINER = ["Sources", "Aliases and ownership", "Token guard", "Changing a token"];
const README = [
  consumerSection(renderPage("design.7"), { drop: MAINTAINER }),
  consumerSection(renderPage("design-components.7"), { title: "Components" }),
  consumerSection(renderPage("design-terminal.7"), { title: "Terminal" }),
  consumerSection(renderPage("design-voice.7"), { title: "Voice" }),
];
const CONSUMING = [
  "---",
  "## Consuming this system (generated — do not edit)",
  "- Tokens: `project/tokens.json` is the source the page edits; `project/tokens.css` declares " +
    "every token as a `--name` custom property per theme (`data-theme` on the root) and " +
    "carries the `@font-face` rules for `project/fonts/`.",
  "- Components: load `project/tokens.css`, then `project/components/bundle.css`, React 18, and " +
    "`project/components/bundle.js`, which assigns `window.Jylhis`. Props are in " +
    "`project/components/index.d.ts`; each component's guide is `project/components/<Name>/README.md`.",
  "- Fonts: Jost (display), Fira Sans (body), Newsreader (prose) and IBM Plex Mono (mono, numeric), " +
    "all under `project/fonts/`.",
];
put("README.md", [...README, CONSUMING.join("\n\n")].join("\n\n") + "\n");
put("philosophy.md", consumerSection(renderPage("design-philosophy.7"), { title: "Philosophy" }) + "\n");
put("desktop.md", consumerSection(renderPage("design-desktop.7"), { title: "Desktop" }) + "\n");
// The system's tokens.css is generated (and git-ignored), so it is built here from the
// loaded tokens rather than read: a clean checkout and the Nix check have none.
put("tokens.css", artifactTokensCss(tokens, "Jylhis", { base: emitTokensCss(core, theme) }));

// ── icons ───────────────────────────────────────────────────────────────────
// The page shows assets as images, so the icons are uploads, not files: they go to
// <out>/uploads/Icons/ for the person who syncs to upload. Their README is a file.
const ICONS = readdirSync(join(root, "icons")).filter((f) => f.endsWith(".svg")).sort();
// Only the set this export writes: other uploads in an existing folder stay.
rmSync(join(out, "uploads", "Icons"), { recursive: true, force: true });
mkdirSync(join(out, "uploads", "Icons"), { recursive: true });
for (const f of ICONS) copyFileSync(join(root, "icons", f), join(out, "uploads", "Icons", f));
put(
  "assets/Icons/README.md",
  "# Icons\n\n" +
    "Stroked SVG set for Jylhis: 24px grid, 1.75px stroke, square caps, mitred joins, no fills. " +
    "The files stroke with `currentColor`, which an image cannot inherit, so the tiles here draw " +
    "in black. In UI, use the `Icon` component: it inlines the markup, so each icon takes the " +
    "colour of its text in both modes.\n\n" +
    `Set (${ICONS.length}): ${ICONS.map((f) => f.replace(/\.svg$/, "")).join(", ")}. ` +
    "Status icons always pair with a word. Add new icons on the same grid and stroke; " +
    "no filled or duotone variants.\n",
);

// ── components ──────────────────────────────────────────────────────────────
const bundleOut = join(out, "_ds_bundle.js");
run(process.execPath, ["scripts/make-bundle.mjs", "--out", bundleOut]);
const comps = readdirSync(join(root, "components"))
  .filter((d) => existsSync(join(root, "components", d, `${d}.d.ts`)))
  .sort();
const header = { format: 4, namespace: "Jylhis", components: comps.map((name) => ({ name })) };
put("components/bundle.js", `/* @ds-bundle: ${JSON.stringify(header)} */\n` + readFileSync(bundleOut, "utf8").replace(/^\/\/[^\n]*\n/, ""));
rmSync(bundleOut);

const { light } = cssVars(core, theme);
const composites = [...light].filter(([n]) => n === "font-heading" || n === "focus-ring" || n.startsWith("transition-"));
put(
  "components/bundle.css",
  [
    // The fallback faces the font stacks name; the web fonts come from tokens.json type.fonts.
    emitFontFallbackFaces(manifest).join("\n"),
    // [data-mode] too: --focus-ring resolves its accent per mode scope.
    `:root,\n[data-mode] {\n${composites.map(([n, v]) => `  --${n}: ${v};`).join("\n")}\n}`,
    src("colors_and_type.css").replace(/^@import[^\n]*\n/gm, ""),
    src("elements.css"),
    emitDensityCss(core),
    src("motion.css"),
    src("components/components.css"),
  ].join("\n"),
);

const docOf = (dts) =>
  [...dts.matchAll(/\/\*\*\s*((?:(?!\*\/)[\s\S])*?)\s*\*\/\s*export declare function (\w+)/g)].map((m) => [
    m[2],
    m[1].replace(/\s*\n\s*\*\s?/g, " "),
  ]);
let index = 'import * as React from "react";\n';
for (const c of comps) {
  const dts = src(`components/${c}/${c}.d.ts`);
  index += `\n// ── ${c}\n${dts.replace(/^import[^\n]*\n/gm, "").trim()}\n`;
  const fns = docOf(dts);
  let md = `# ${c}\n\n${fns.find(([n]) => n === c)?.[1] ?? ""}\n`;
  for (const [, name, body] of dts.matchAll(/export interface (\w+)[^{]*\{([\s\S]*?)\n\}/g)) {
    const rows = [...body.matchAll(/(?:\/\*\*\s*((?:(?!\*\/)[\s\S])*?)\s*\*\/\s*)?\n\s*(\w+)(\??):\s*([^;]+);/g)];
    if (!rows.length) continue;
    md += `\n## ${name}\n\n| prop | type | notes |\n| --- | --- | --- |\n`;
    const cell = (s) => (s ?? "").replace(/\s*\n\s*\*\s?/g, " ").replace(/\s+/g, " ").replace(/\|/g, "\\|");
    for (const [, doc, prop, opt, t] of rows) md += `| \`${prop}${opt}\` | \`${cell(t)}\` | ${cell(doc)} |\n`;
  }
  const more = fns.filter(([n]) => n !== c);
  if (more.length) md += `\n## Also exported\n\n${more.map(([n, d]) => `- \`${n}\` — ${d}`).join("\n")}\n`;
  put(`components/${c}/README.md`, md);
  put(`components/${c}/preview.html`, src(`components/${c}/preview.html`));
}
// The mode/contrast/density helper is not a component: its types follow.
index += `\n// ── runtime\n${src("runtime/mode.d.ts").trim()}\n`;
put("components/index.d.ts", index);
put("components/Cover/preview.html", src("components/Cover/preview.html"));
// Elements is a page, not a bundle export: bare HTML under elements.css.
put("components/Elements/preview.html", src("components/Elements/preview.html"));
put(
  "components/Elements/README.md",
  "# Elements\n\nEvery standard HTML element styled with no class names, from elements.css. " +
    "Each rule sits inside `:where()`, so it has zero specificity and any class or component wins. " +
    "`styles.css` and this bundle include it; a site on `colors_and_type.css` alone imports " +
    "`elements.css` next to it.\n",
);
console.log(`wrote ${project} (${comps.length} components, ${tokens.color.tokens.length} colours)`);
