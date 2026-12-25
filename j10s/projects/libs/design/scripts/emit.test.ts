import { expect, test } from "bun:test";
import { emitContrastCss, emitDensityCss } from "./lib/emit.mjs";
import { load } from "./lib/source.mjs";

const rule = (css: string, selector: string) => {
  const i = css.indexOf(`${selector} {`);
  return i === -1 ? undefined : css.slice(i, css.indexOf("}", i));
};
const block = (mode: string) => `  --palette: ${mode};`;

test("contrast palettes reach nested [data-mode] scopes, under both triggers", () => {
  const css = emitContrastCss(block);
  const forced = rule(css, ':root[data-contrast="more"] [data-mode="dark"]');
  expect(forced).toContain("--palette: dark-contrast;");
  expect(rule(css, ':root[data-contrast="more"] [data-mode="light"]')).toContain(
    "--palette: light-contrast;",
  );
  const media = css.slice(css.indexOf("@media (prefers-contrast: more)"));
  expect(rule(media, ':root:not([data-contrast]) [data-mode="dark"]')).toContain("dark-contrast");
  expect(rule(media, ':root:not([data-contrast]) [data-mode="light"]')).toContain("light-contrast");
});

test("class modes get nested scopes too", () => {
  const css = emitContrastCss(block, true);
  const root = ':root[data-contrast="more"]';
  expect(css).toContain(`${root} [data-mode="dark"], ${root} .dark {`);
  expect(css).toContain(`${root} [data-mode="light"], ${root} .light {`);
});

test("a nested dark scope is a screen rule, so print stays on Paper", () => {
  const css = emitContrastCss(block);
  const at = css.indexOf(':root[data-contrast="more"] [data-mode="dark"]');
  expect(css.slice(css.lastIndexOf("@media", at), at)).toStartWith("@media screen {");
});

test("every density scope states every remapped spacing step", () => {
  const css = emitDensityCss(load().core);
  for (const tier of ["comfortable", "compact"]) {
    const body = rule(css, `[data-density="${tier}"]`)!;
    for (const step of ["2xs", "xs", "sm", "md"]) expect(body).toContain(`--space-${step}:`);
  }
  expect(rule(css, '[data-density="compact"]')).toContain("--space-2xs: 0.125rem;");
});
