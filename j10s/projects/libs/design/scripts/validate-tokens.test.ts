import { afterEach, expect, test } from "bun:test";
import { readFileSync, writeFileSync } from "node:fs";
import { ANSI_SLOTS } from "./lib/tokens.mjs";
import { drop, makeTree, project, run } from "./test-support.ts";

const trees: string[] = [];
afterEach(() => trees.splice(0).forEach(drop));

const REF = "platforms/_reference/rofi/jylhis.rasi";
const read = (p: string) => readFileSync(`${project}/${p}`, "utf8");

// A copy of the project with the generated CSS in place, then `files` written over it.
const tree = (files: Record<string, string> = {}) => {
  const t = makeTree({}, ["platforms", "fonts"]);
  trees.push(t);
  const g = run(t, "generate.mjs");
  if (g.status !== 0) throw new Error(g.err);
  for (const [p, body] of Object.entries(files)) writeFileSync(`${t}/${p}`, body);
  return t;
};
const validate = (t: string) => run(t, "validate-tokens.mjs");

test("the tracked tokens validate", () => {
  expect(validate(tree()).status).toBe(0);
});

test("template colour literals of every CSS form are rejected", () => {
  for (const lit of ["#abc", "#abcd", "#aabbcc", "#aabbccdd", "rgb(1, 2, 3)", "hsl(0 0% 0%)"]) {
    const r = validate(tree({ [REF]: `${read(REF)}\n/* ${lit} */\n` }));
    expect(r.status).toBe(1);
    expect(r.err).toContain(`literal ${lit.split("(")[0]}`);
  }
});

test("an unterminated {{token: placeholder is rejected", () => {
  for (const bad of ["{{token:bg", "{{token:bg}", "{{token:bg|bare"]) {
    const r = validate(tree({ [REF]: `${read(REF)}\n${bad}\n` }));
    expect(r.status).toBe(1);
    expect(r.err).toContain("unterminated placeholder");
  }
});

const edit = (file: string, fn: (doc: any) => void) => {
  const doc = JSON.parse(read(`tokens/${file}.tokens.json`));
  fn(doc);
  return { [`tokens/${file}.tokens.json`]: JSON.stringify(doc, null, 2) + "\n" };
};

test("a hex that disagrees with its components is rejected", () => {
  const r = validate(tree(edit("dark", (d) => (d.palette["gray-15"].$value.hex = "#0c0b0b"))));
  expect(r.status).toBe(1);
  expect(r.err).toContain("dark: palette.gray-15 components[0]");
});

test("a key in one mode file only is rejected, with its path", () => {
  const stray = edit("dark", (d) => (d.color["bg-extra"] = structuredClone(d.color.bg)));
  const r = validate(tree(stray));
  expect(r.err).toContain("dark: color.bg-extra is not defined in base or light");
  const gone = edit("dark", (d) => delete d.color["bg-subtle"]);
  expect(validate(tree(gone)).err).toContain("light: color.bg-subtle is not defined in dark");
  const contrast = edit("light-contrast", (d) => (d.color.nope = structuredClone(d.color.text)));
  expect(validate(tree(contrast)).err).toContain("light-contrast: color.nope");
});

test("a role or an ANSI slot that holds a literal is rejected", () => {
  const files = edit("dark", (d) => {
    d.ansi.red.$value = structuredClone(d.palette["gray-15"].$value);
    d.color.bg.$value = structuredClone(d.palette["gray-15"].$value);
  });
  const r = validate(tree(files));
  expect(r.status).toBe(1);
  expect(r.err).toContain("dark: ansi.red holds a literal; alias a primitive");
  expect(r.err).toContain("dark: bg holds a literal; alias a primitive");
});

test("a role that ends at a token outside the palette group is rejected", () => {
  const files = edit("dark", (d) => (d.color["text-muted"].$value = "{color.scrim}"));
  expect(validate(tree(files)).err).toContain("dark: text-muted ends at color.scrim, not a primitive");
});

test("two primitives with one hex, or too close in OKLab, are rejected", () => {
  const same = edit("dark", (d) => (d.palette["red-75"].$value = structuredClone(d.palette["red-71"].$value)));
  expect(validate(tree(same)).err).toContain("palette.red-71 and palette.red-75 both hold #ff6a5a");
  const near = edit("dark", (d) => {
    const v = d.palette["red-75"].$value;
    (v.hex = "#ff6a5b"), (v.components = [1, 0.4157, 0.3569]);
  });
  expect(validate(tree(near)).err).toContain("near-duplicate palette.red-71 #ff6a5a and palette.red-75 #ff6a5b");
});

test("ramp members need 0.012 and the others 0.04", () => {
  const files = edit("dark", (d) => {
    const v = d.palette["warm-21"].$value;
    (v.hex = "#151311"), (v.components = [0.0824, 0.0745, 0.0667]);
  });
  const r = validate(tree(files));
  expect(r.err).toContain("palette.warm-18 #141210 and palette.warm-21 #151311: OKLab");
  expect(r.err).toContain("< 0.012");
});

test("a ramp other than ground or ink is rejected", () => {
  const files = edit("dark", (d) => (d.palette["warm-21"].$extensions["com.jylhis"].ramp = "elevation"));
  expect(validate(tree(files)).err).toContain(
    'dark: palette.warm-21 has ramp "elevation"; a ramp is one of ground, ink',
  );
});

test("a primitive no role uses, a wrong name and a repeated base name are rejected", () => {
  const dead = edit("dark", (d) => (d.palette["gray-50"] = structuredClone(d.palette["gray-0"])));
  expect(validate(tree(dead)).err).toContain("dark: palette.gray-50 is defined but no role uses it");
  const named = edit("dark", (d) => {
    const v = d.palette["teal-69"].$value;
    (v.hex = "#00c89f"), (v.components = [0, 0.7843, 0.6235]);
  });
  expect(validate(tree(named)).err).toContain("palette.teal-69 holds #00c89f; the naming rule says");
  const repeat = edit("dark-contrast", (d) => (d.palette["warm-21"] = structuredClone(doc("dark").palette["warm-21"])));
  expect(validate(tree(repeat)).err).toContain("dark-contrast: palette.warm-21 is already defined in dark");
});

test("status colours must stay apart under colour blindness", () => {
  const files = edit("dark", (d) => (d.status.ok.$value = "{palette.red-71}"));
  expect(validate(tree(files)).err).toContain("dark: status-err and status-ok are 0.000 apart under deuteranopia");
});

test("a contrast layer may not drop a ground its base mode claims", () => {
  const files = edit("light-contrast", (d) => {
    const list = d.color["border-strong"].$extensions["com.jylhis"].contrast;
    list.splice(1, 1);
  });
  expect(validate(tree(files)).err).toContain("light-contrast: claim border-strong on bg-subtle of light is missing");
});

test("a description that quotes a different alpha or hex is rejected", () => {
  const alpha = edit("light", (d) => (d.overlay.hairline.$description += " (dark 33%)"));
  expect(validate(tree(alpha)).err).toContain("overlay.hairline quotes 33%");
  const hex = edit("light", (d) => (d.color.bg.$description = "paper, #123456"));
  expect(validate(tree(hex)).err).toContain("color.bg description quotes #123456");
});

const generate = (files: Record<string, unknown>) => {
  const t = makeTree({}, ["platforms", "fonts"]);
  trees.push(t);
  for (const [p, doc] of Object.entries(files))
    writeFileSync(`${t}/tokens/${p}.tokens.json`, JSON.stringify(doc, null, 2));
  return run(t, "generate.mjs");
};
const doc = (name: string) => JSON.parse(read(`tokens/${name}.tokens.json`));

test("a density alias with no target token fails generation", () => {
  const base = doc("base");
  const [, tier]: any = Object.entries(base.density).find(
    ([k, v]: any) => !k.startsWith("$") && !v.$value,
  );
  const key = Object.keys(tier).find((k) => typeof tier[k]?.$value === "string")!;
  tier[key].$value = "{space.nope}";
  const r = generate({ base });
  expect(r.status).not.toBe(0);
  expect(r.err).toContain("alias {space.nope} has no target token");
});

test("a mode without a role names the role and the mode", () => {
  const dark = doc("dark");
  delete dark.color["bg-subtle"];
  const r = generate({ dark });
  expect(r.status).not.toBe(0);
  expect(r.err).toContain('role "bg-subtle" (color.bg-subtle) is missing in mode dark');
});

test("ANSI slots come from the fixed list, in the order of nix/palette.nix", () => {
  const light = doc("light");
  light.ansi.mauve = light.ansi.red;
  expect(generate({ light }).err).toContain("unknown ANSI slot: mauve");
  const nix = read("nix/palette.nix");
  const listed = [...nix.slice(nix.indexOf("ansiNames")).matchAll(/"([a-z-]+)"/g)].map((m) => m[1]);
  expect(listed.slice(0, 16)).toEqual(ANSI_SLOTS);
});

test("a token file that JSON.stringify would rewrite is rejected", () => {
  const text = read("tokens/dark.tokens.json").replace('"colorSpace"', '"colorSpace" ');
  const r = validate(tree({ "tokens/dark.tokens.json": text }));
  expect(r.err).toContain("tokens/dark.tokens.json is not in JSON.stringify");
});

test("template colour functions match in any case, and url() text is not scanned", () => {
  const upper = validate(tree({ [REF]: `${read(REF)}\n/* RGBA(1, 2, 3, 1) */\n` }));
  expect(upper.status).toBe(1);
  expect(upper.err).toContain("literal RGBA");
  const link = validate(tree({ [REF]: `${read(REF)}\n/* url(data:image/svg+xml,#abcdef) */\n` }));
  expect(link.status).toBe(0);
  const paren = validate(tree({ [REF]: `${read(REF)}\n/* url("x).svg#abcdef") */\n` }));
  expect(paren.status).toBe(0);
  const after = validate(tree({ [REF]: `${read(REF)}\n/* url(a) #abcdef */\n` }));
  expect(after.err).toContain("literal #abcdef");
});

test("a colour component that is not a number in 0..1 is rejected", () => {
  for (const bad of ["0.5", 1.2, -0.1, null]) {
    const files = edit("dark", (d) => (d.palette["gray-15"].$value.components[0] = bad));
    const r = validate(tree(files));
    expect(r.status).toBe(1);
    expect(r.err).toContain("dark: palette.gray-15 components[0]");
  }
});

test("a dark or contrast layer may not override a token only base defines", () => {
  const base = doc("base");
  const light = doc("light");
  const only = Object.keys(base.space).find(
    (k) => !k.startsWith("$") && !(light.space && k in light.space),
  )!;
  for (const file of ["dark", "light-contrast", "dark-contrast"]) {
    const files = edit(file, (d) => ((d.space ??= {})[only] = structuredClone(base.space[only])));
    const r = validate(tree(files));
    expect(r.status).toBe(1);
    expect(r.err).toContain(`${file}: space.${only} is defined only in base`);
  }
});
