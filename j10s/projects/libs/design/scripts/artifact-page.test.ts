import { expect, test } from "bun:test";
import { artifactTokensCss, consumerSection } from "./lib/artifact.mjs";

const page = [
  "DESIGN-X(7) - Miscellaneous Information Manual",
  "",
  "# NAME",
  "",
  "**design-x** - a page",
  "",
  "# DESCRIPTION",
  "",
  "Intro.",
  "",
  "## X",
  "",
  "Rule.",
  "",
  "## Changing a token",
  "",
  "Run just generate.",
  "",
  "## Shape",
  "",
  "Square.",
  "",
  "# FILES",
  "",
  "*tokens/*",
  "",
  "Nixpkgs - December 16, 2026",
].join("\n");

test("consumerSection keeps the DESCRIPTION body and drops maintainer sections", () => {
  const md = consumerSection(page, { drop: ["Changing a token"] });
  expect(md).toBe("Intro.\n\n## X\n\nRule.\n\n## Shape\n\nSquare.");
});

test("consumerSection titles a page and folds a first subsection that repeats the title", () => {
  expect(consumerSection(page, { title: "X" })).toStartWith("# X\n\nIntro.\n\nRule.");
  expect(() => consumerSection("# NAME\n\nx", { title: "Y" })).toThrow();
});

test("artifactTokensCss lays tokens out as the page compiles them", () => {
  const css = artifactTokensCss(
    {
      color: {
        themes: [{ id: "light" }, { id: "dark" }, { id: "dark-contrast" }],
        tokens: [
          { name: "bg", value: { light: "#fff", dark: "#000", "dark-contrast": "#000" } },
          { name: "ink", value: "#111" },
          { name: "link", value: { light: "{ink}", dark: "#eee" } },
        ],
      },
      spacing: { tokens: [{ name: "space-sm", value: "8px" }] },
      type: {
        fonts: [{ family: "Jost", file: "fonts/j.woff2", weight: "100 900", style: "normal" }],
        families: { display: '"Jost", sans-serif' },
        groups: [{ name: "Display", family: "display", styles: [{ name: "h1", fontSize: "2rem", lineHeight: 1.1, fontWeight: 500 }] }],
      },
    },
    "Acme",
    {
      base: [
        ":root {\n  --bg: #fff;\n  --type-h1: 500 2rem/1.1 var(--font-display);\n}",
        ':root[data-contrast="more"] {\n  --bg: #000;\n  --border-hairline: 2px;\n}',
        ':root[data-contrast="more"] :where(a) { text-decoration-thickness: 3px; }',
      ].join("\n"),
    },
  );
  expect(css.split("\n")[0]).toBe("/* Acme — generated from tokens.json */");
  // The system's stylesheet goes in whole, under the page's switch.
  expect(css).toContain('@layer ds.tokens {\n:root {\n  --space-sm: 8px;\n  --font-display: "Jost", sans-serif;\n}\n\n:root {\n  --bg: #fff;');
  expect(css).toContain('@media screen {\n[data-theme="light"] {\n  color-scheme: light;\n  --bg: #fff;\n  --ink: #111;\n  --link: var(--ink);\n}');
  expect(css).toContain('[data-theme="dark"] {\n  color-scheme: dark;\n  --bg: #000;\n  --link: #eee;\n}');
  // A contrast theme takes the structure of more contrast as well as its colours.
  expect(css).toContain('[data-theme="dark-contrast"] {\n  color-scheme: dark;\n  --bg: #000;\n  --border-hairline: 2px;\n}');
  expect(css).toContain('[data-theme$="-contrast"] :where(a) { text-decoration-thickness: 3px; }');
  expect(css).toContain(".h1 {\n  font-family: var(--font-display);");
  expect(css).toContain('src: url("fonts/j.woff2") format("woff2");');
});
