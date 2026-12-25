// Exercise the generated selectors with each independent mode and contrast axis.
import { assert, equal, test } from "./harness.mjs";
import { load } from "../lib/source.mjs";
import { emitTokensCss } from "../lib/emit.mjs";
import { emitShadcn } from "../lib/shadcn.mjs";

const { core, theme } = load();
const sheets = [
  [emitTokensCss(core, theme), "--color-text", "#0f0e0c", "#ffffff", "#22201c", "#f2ede4"],
  [emitShadcn(core, theme, {}), "--foreground", "40 11.1% 5.3%", "0 0% 100%", "40 9.7% 12.2%", "38.6 35% 92.2%"],
];

// Happy DOM has no prefers-contrast device setting. Flatten active media rules,
// then let its CSS engine apply the actual selectors and cascade unchanged.
const mediaMatches = (query, dark, more, print) =>
  (!query.includes("screen") || !print) &&
  (!query.includes("print") || print) &&
  (!query.includes("prefers-color-scheme: dark") || dark) &&
  (!query.includes("prefers-contrast: more") || more);
const activeCss = (rules, dark, more, print) => [...rules].map((rule) => {
  if (rule.media)
    return mediaMatches(rule.conditionText, dark, more, print)
      ? activeCss(rule.cssRules, dark, more, print) : "";
  return rule.selectorText ? rule.cssText : "";
}).join("\n");

test("contrast: explicit choices, OS fallback and print select independent palettes", () => {
  const html = document.documentElement;
  const attributes = ["data-mode", "data-contrast"];
  const saved = attributes.map((name) => html.getAttribute(name));
  try {
    for (const [css, property, light, darkInk, standardLight, standardDark] of sheets) {
      const sheet = new CSSStyleSheet();
      sheet.replaceSync(css.replace("@layer ds.base;", ""));
      assert(sheet.cssRules.length > 0, "generated CSS did not parse");
      for (const mode of [null, "light", "dark"])
        for (const contrast of [null, "standard", "more"])
          for (const osDark of [false, true])
            for (const osMore of [false, true])
              for (const print of [false, true]) {
                for (const [name, value] of [["data-mode", mode], ["data-contrast", contrast]])
                  value === null ? html.removeAttribute(name) : html.setAttribute(name, value);
                const style = document.createElement("style");
                style.textContent = activeCss(sheet.cssRules, osDark, osMore, print);
                document.head.append(style);
                try {
                  const isDark = !print && (mode === "dark" || (mode === null && osDark));
                  const more = contrast === "more" || (contrast === null && osMore);
                  const expected = more ? (isDark ? darkInk : light)
                    : (isDark ? standardDark : standardLight);
                  equal(getComputedStyle(html).getPropertyValue(property).trim(), expected,
                    JSON.stringify({ property, mode, contrast, osDark, osMore, print }));
                } finally {
                  style.remove();
                }
              }
    }
  } finally {
    attributes.forEach((name, i) => saved[i] === null
      ? html.removeAttribute(name) : html.setAttribute(name, saved[i]));
  }
});
