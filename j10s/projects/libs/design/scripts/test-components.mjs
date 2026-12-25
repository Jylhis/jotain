// test-components.mjs: behaviour tests of components/*/*.jsx in a DOM.
// React and happy-dom come from node_modules (devDependencies; `just test-deps`), so a
// missing install fails early in the justfile instead of fetching during the test.
// `bun test` does not auto-install, so this script is its own small runner.
// Usage: bun scripts/test-components.mjs [<filter>] [-h | --help] [--version]
//   <filter>   run only tests whose name contains this text
import { version } from "./lib/source.mjs";
import { readdirSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const args = process.argv.slice(2);
if (args.includes("--help") || args.includes("-h")) {
  console.log(
    "test-components.mjs: component behaviour tests in happy-dom.\n" +
      "Usage: bun scripts/test-components.mjs [<filter>] [-h | --help] [--version]",
  );
  process.exit(0);
}
if (args.includes("--version")) {
  console.log(version());
  process.exit(0);
}
const filter = args.find((a) => !a.startsWith("-")) ?? "";

const here = dirname(fileURLToPath(import.meta.url));
const { GlobalRegistrator } = await import("@happy-dom/global-registrator");
GlobalRegistrator.register({ url: "http://localhost/", width: 1024, height: 768 });
// React binds reportError when it loads; route it to the running test.
globalThis.reportError = (e) => (globalThis.dsReportError ?? console.error)(e);
const React = (await import("react")).default;
globalThis.React = React;
globalThis.IS_REACT_ACT_ENVIRONMENT = true;

// Components read React off the global (as in the bundle); their JSX imports
// resolve to this one React, never a second auto-installed copy.
Bun.plugin({
  name: "react-global",
  setup(build) {
    const components = join(here, "..", "components");
    build.onResolve({ filter: /^react(\/jsx-(dev-)?runtime)?$/ }, (a) =>
      a.importer.startsWith(components) ? { path: a.path, namespace: "react-global" } : undefined,
    );
    build.onLoad({ filter: /.*/, namespace: "react-global" }, () => ({
      loader: "js",
      contents: `const R = globalThis.React;
const el = (t, p, k) => R.createElement(t, k === undefined ? p : { ...p, key: k });
export const jsx = el, jsxs = el, jsxDEV = el;
export const Fragment = R.Fragment;
export default R;`,
    }));
  },
});

const { tests } = await import("./component-tests/harness.mjs");
const dir = join(here, "component-tests");
for (const f of readdirSync(dir).sort()) {
  if (f.endsWith(".dom.mjs")) await import(pathToFileURL(join(dir, f)).href);
}

let failed = 0;
let ran = 0;
for (const { name, fn } of tests) {
  if (!name.includes(filter)) continue;
  ran++;
  try {
    await fn();
    console.log(`ok    ${name}`);
  } catch (e) {
    failed++;
    console.error(`FAIL  ${name}\n      ${String(e?.stack ?? e).split("\n").join("\n      ")}`);
  }
}
await GlobalRegistrator.unregister();
if (!ran) {
  console.error(`test-components: no test matches "${filter}"`);
  process.exit(1);
}
if (failed) {
  console.error(`${failed} of ${ran} component tests failed`);
  process.exit(1);
}
console.log(`ok: ${ran} component tests`);
