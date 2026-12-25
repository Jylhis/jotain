import { afterEach, expect, test } from "bun:test";
import { readFileSync, writeFileSync } from "node:fs";
import { load } from "./lib/source.mjs";
import { dircolors, pairProblems, platformPairs, starship } from "./lib/platform-pairs.mjs";
import { emitGtkCss, emitPlymouthScript, emitPlymouthTheme, fillTemplate } from "./lib/emit.mjs";
import { MODES } from "./lib/tokens.mjs";
import { drop, makeTree, project, run } from "./test-support.ts";

const trees: string[] = [];
afterEach(() => trees.splice(0).forEach(drop));

const { core, theme } = load();
const read = (p: string) => readFileSync(`${project}/${p}`, "utf8");

// The run of the validator with one text replaced in one platform file.
const withEdit = (path: string, from: string, to: string) => {
  expect(read(path)).toContain(from);
  const t = makeTree({}, ["platforms"]);
  trees.push(t);
  writeFileSync(`${t}/${path}`, read(path).replace(from, to));
  return run(t, "validate-platforms.mjs");
};

test("the tracked platform files pass, and every reader finds its pairs", () => {
  const t = makeTree({}, ["platforms"]);
  trees.push(t);
  expect(run(t, "validate-platforms.mjs").status).toBe(0);
  const files = new Set(platformPairs(core, theme, "light", read).map((p) => p.file.split("/").find((d) => !/^(platforms|_reference)$/.test(d))));
  expect([...files].sort()).toEqual(
    ["bat", "emacs", "ghostty", "gtk", "kvantum", "mako", "rofi", "shell", "waybar"],
  );
});

test("a weak pair in each template is rejected", () => {
  const ref = "platforms/_reference";
  const cases: [string, string, string][] = [
    [`${ref}/kvantum/Jylhis.kvconfig`, "button.text.color={{token:text}}", "button.text.color={{token:text-faint}}"],
    [`${ref}/waybar/style.css`, "color: {{token:label}}", "color: {{token:text-faint}}"],
    [`${ref}/rofi/jylhis.rasi`, "text-muted:   {{token:text-muted}}", "text-muted:   {{token:text-faint}}"],
    [`${ref}/mako/config`, "progress-color=over {{token:selection-bg}}", "progress-color=over {{token:accent}}"],
    [`${ref}/emacs/jylhis-theme.el`, "(shadow              ((,class :foreground ,fg-muted)))", "(shadow              ((,class :foreground ,fg-faint)))"],
    [`${ref}/bat/jylhis.tmTheme`, "{{token:text-muted}}", "{{token:text-faint}}"],
    ["platforms/shell/dircolors", ".lock   00;37", ".lock   00;90"],
  ];
  for (const [path, from, to] of cases) {
    const r = withEdit(path, from, to);
    expect(`${path} ${r.status}`).toBe(`${path} 1`);
    expect(r.err).toContain(path);
  }
});

test("a contrast border that weakens window focus is rejected", () => {
  const r = withEdit("platforms/_reference/hyprland/jylhis.lua", "{{base:border|bare}}", "{{token:border|bare}}");
  expect(r.status).toBe(1);
  expect(r.err).toContain("active against inactive border");
});

test("a slot on a slot, a prompt background and a reader without pairs are errors", () => {
  expect(() => dircolors("STICKY 37;44", {})).toThrow("background slot");
  expect(() => starship('style = "bg:red"', {})).toThrow("background");
  const r = withEdit("platforms/_reference/waybar/style.css", "window#waybar {", "window.bar {");
  expect(r.status).toBe(1);
});

test("the contrast modes want 7:1 for text", () => {
  const pair = [{ file: "f", what: "w", fg: "#5e574c", bg: "#f4efe4", kind: "text" }];
  expect(pairProblems(pair, "light")).toEqual([]);
  expect(pairProblems(pair, "light-contrast")).toHaveLength(1);
});

test("placeholders fill names, base-mode colours and lengths", () => {
  const fill = (text: string, mode: string) => fillTemplate(text, core, theme, mode);
  expect(fill("{{slug}} {{name}} {{label}}", "dark-contrast")).toBe(
    "jylhis-dark-contrast JylhisDarkContrast Jylhis Dark Contrast",
  );
  expect(fill("{{base:border}}", "light-contrast")).toBe(fill("{{token:border}}", "light"));
  expect(fill("{{dim:desktop.launcherWidth}} {{dim:border.focus}}", "light")).toBe("640 2");
  expect(fill("{{dim:border.focus}}", "light-contrast")).toBe("3");
  expect(() => fill("{{dim:border.none}}", "light")).toThrow("unknown dimension");
});

test("GTK rules hold for GTK 3, and a contrast sheet widens the ring", () => {
  for (const mode of MODES) {
    const css = emitGtkCss(theme, mode);
    expect(css).toMatch(/button:focus,[^{]*\{\s*outline: 2px solid @focus_ring_color/);
    expect(css.includes("outline-width: 3px")).toBe(mode.endsWith("-contrast"));
  }
  expect(emitGtkCss(theme, "dark-contrast")).toContain("@define-color destructive_fg_color #0b0b0b;");
});

test("each Plymouth theme has absolute paths and can ask for a passphrase", () => {
  for (const mode of MODES) {
    const dir = `/usr/share/plymouth/themes/jylhis-${mode}`;
    expect(emitPlymouthTheme(theme, mode)).toContain(`ScriptFile=${dir}/jylhis-${mode}.script`);
    expect(emitPlymouthScript(theme, mode)).toContain("Plymouth.SetDisplayPasswordFunction");
  }
});
