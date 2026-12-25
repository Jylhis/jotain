// generate.mjs — regenerate every theme target from the DTCG sources in tokens/.
// Usage: bun scripts/generate.mjs [--out <dir>]
//   --out  write every generated file under <dir> (created if missing) instead
//          of the repo tree. Two runs from the same sources must agree
//          byte-for-byte — that determinism gate (justfile's generate-check,
//          package.nix's checks.generated, CI's validate.yml) replaces the
//          retired --check mode.
// tokens/jylhis.resolver.json names the sources: base (structure) + light/dark (values).
// Platform targets fill the placeholder templates in platforms/_reference/.
// It also rewrites the `BEGIN GENERATED` blocks of the *.7 pages (scripts/lib/reference.mjs).
const { readFileSync, writeFileSync, mkdirSync, existsSync, renameSync } = globalThis.process.getBuiltinModule("node:fs");
const { dirname, join } = globalThis.process.getBuiltinModule("node:path");
import { at, load, version } from "./lib/source.mjs";
import {
  emitTokensCss,
  emitTokensData,
  emitGtkCss,
  emitDensityCss,
  emitPlymouthTheme,
  emitPlymouthScript,
  emitFontsCss,
  TARGETS,
  fillTemplate,
  outPath,
} from "./lib/emit.mjs";
import { TERMINAL, emitCharmPalette } from "./lib/terminal.mjs";
import { planPages } from "./lib/reference.mjs";
import { emitQuickshell, emitQmldir } from "./lib/quickshell.mjs";
import { emitShadcn, emitShadcnVariant } from "./lib/shadcn.mjs";

import { MODES } from "./lib/tokens.mjs";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "generate.mjs — regenerate tokens.css, density.css, tokens-data.js and platforms/* from the DTCG sources in tokens/.\nUsage: bun scripts/generate.mjs [--out <dir>] [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
const outIdx = args.indexOf("--out");
const outDir = outIdx === -1 ? at() : args[outIdx + 1];
if (!outDir) {
  console.error("--out requires a directory argument");
  process.exit(1);
}
mkdirSync(outDir, { recursive: true });

const { core, theme } = load();

// Manual pages: the generated blocks (scripts/lib/reference.mjs) follow the tokens and the icon set.
// Every page is checked before anything is written; a page is written only when its bytes change.
const { problems, plans } = planPages(at(), { core, theme });
if (problems.length) {
  console.error(problems.join("\n"));
  process.exit(1);
}

const put = (path, content) => {
  const target = join(outDir, path);
  mkdirSync(dirname(target), { recursive: true });
  writeFileSync(target, content);
  console.log(`wrote ${target}`);
};

put("tokens.css", emitTokensCss(core, theme));
put("density.css", emitDensityCss(core));
// Tracked: fonts.css ships from the source tree (scripts/validate.mjs TRACKED_GENERATED).
put("fonts.css", emitFontsCss(JSON.parse(readFileSync(at("fonts/manifest.json"), "utf8"))));
put("tokens-data.js", emitTokensData(core, theme));
// The component bundle is built separately (Bun bundler, not emit.mjs):
// scripts/make-bundle.mjs compiles components/*/*.jsx into _ds_bundle.js.

// Each platform target is its template filled once per mode.
// Mako and Waybar read config / style.css by default: those names carry the
// light file and stay tracked for consumers that hard-code them.
const DEFAULT_NAME = {
  "platforms/mako/config-{m}": "platforms/mako/config",
  "platforms/waybar/style-{m}.css": "platforms/waybar/style.css",
};
for (const [ref, pattern] of TARGETS) {
  const template = readFileSync(at(ref), "utf8");
  for (const mode of MODES) {
    const text = fillTemplate(template, core, theme, mode);
    put(outPath(pattern, mode), text);
    if (mode === "light" && DEFAULT_NAME[pattern]) put(DEFAULT_NAME[pattern], text);
  }
}

for (const [pattern, emit] of TERMINAL)
  for (const mode of MODES) put(outPath(pattern, mode), emit(theme, mode));

put("platforms/charm/jylhis/palette.go", emitCharmPalette(theme));
const stack = (r) => `"${core.typography[r].family}", ${core.typography[r].fallback}`;
put(
  "platforms/shadcn/tokens.css",
  emitShadcn(core, theme, { display: stack("display"), body: stack("body"), mono: stack("mono") }),
);

for (const mode of MODES)
  put(`platforms/shadcn/tokens-${mode}.css`, emitShadcnVariant(core, theme,
    { display: stack("display"), body: stack("body"), mono: stack("mono") }, mode));

// Quickshell: one singleton holding every mode, plus the qmldir that registers it.
put("platforms/quickshell/Tokens.qml", emitQuickshell(core, theme));
put("platforms/quickshell/qmldir", emitQmldir());

// GTK: emitted per mode — no reference, direct from tokens.
for (const mode of MODES)
  put(`platforms/gtk/jylhis-${mode}.css`, emitGtkCss(theme, mode));
// The same sheet with role placeholders, for marchyo's runtime theme layer.
put("platforms/gtk/jylhis.css.in", emitGtkCss(theme, "template"));
// Legacy shared name: jylhis-light, for consumers that import platforms/gtk/gtk.css.
put("platforms/gtk/gtk.css", emitGtkCss(theme, "light"));

// Plymouth: emitted per mode from tokens (colours are 0-1 floats, not hex).
for (const mode of MODES) {
  const stem = `platforms/plymouth/jylhis-${mode}/jylhis-${mode}`;
  put(`${stem}.plymouth`, emitPlymouthTheme(theme, mode));
  put(`${stem}.script`, emitPlymouthScript(theme, mode));
}

for (const { page, current, next } of plans) {
  const target = join(outDir, page);
  if (existsSync(target) && readFileSync(target, "utf8") === next) continue;
  const tmp = `${target}.tmp-${process.pid}`;
  writeFileSync(tmp, next);
  renameSync(tmp, target);
  console.log(`wrote ${target}${current === next ? "" : " (blocks rewritten)"}`);
}
