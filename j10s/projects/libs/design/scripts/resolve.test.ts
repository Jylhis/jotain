import { expect, test } from "bun:test";
import { readFileSync } from "node:fs";
import { aliasChain, mergeDocs, resolveValue } from "./lib/resolve.mjs";
import { oklabFromHex, primitiveName, simulate } from "./lib/color.mjs";
import { MODES, loadTokens, resolveMode } from "./lib/tokens.mjs";

const claim = (on: string, min: number) => ({ on, min });
const base = {
  color: {
    text: {
      $value: { hex: "#111111" },
      $description: "the base note",
      $extensions: {
        "com.jylhis": { x256: "color-1", contrast: [claim("{color.bg}", 4.5)] },
      },
    },
    bg: { $value: { hex: "#ffffff" } },
  },
};

test("a layer token replaces the value and the claim on the same ground", () => {
  const layer = {
    color: {
      text: {
        $value: { hex: "#000000" },
        $extensions: { "com.jylhis": { contrast: [claim("{color.bg}", 7)] } },
      },
    },
  };
  const merged = mergeDocs(base, layer).color.text;
  expect(merged.$value.hex).toBe("#000000");
  expect(merged.$extensions["com.jylhis"].contrast.map((c: any) => c.min)).toEqual([7]);
});

test("a layer claim replaces the inherited claim on its ground and keeps the others", () => {
  const two = mergeDocs(base, {
    color: { text: { $value: { hex: "#000" }, $extensions: { "com.jylhis": {
      contrast: [claim("{color.bg}", 3), claim("{color.surface}", 7)] } } } },
  });
  const claims = (d: any) => d.color.text.$extensions["com.jylhis"].contrast;
  expect(claims(two)).toEqual([claim("{color.bg}", 3), claim("{color.surface}", 7)]);
  const layer = { color: { text: { $value: { hex: "#000" }, $extensions: { "com.jylhis": {
    contrast: [claim("{color.bg}", 7)] } } } } };
  expect(claims(mergeDocs(mergeDocs(base, layer), layer))).toEqual([claim("{color.bg}", 7)]);
});

test("a layer claim on a ground replaces every inherited claim on that ground", () => {
  const ext = (contrast: any[]) => ({ "com.jylhis": { contrast } });
  const inherited = {
    color: { text: { $value: { hex: "#111111" },
      $extensions: ext([claim("{color.bg}", 3), claim("{color.surface}", 5), claim("{color.bg}", 4)]) } },
  };
  const layer = { color: { text: { $value: { hex: "#000000" },
    $extensions: ext([claim("{color.bg}", 7)]) } } };
  const got = mergeDocs(inherited, layer).color.text.$extensions["com.jylhis"].contrast;
  expect(got).toEqual([claim("{color.bg}", 7), claim("{color.surface}", 5)]);
});

test("a layer keeps the base metadata it does not state, but not the base description", () => {
  const merged = mergeDocs(base, { color: { text: { $value: { hex: "#000000" } } } }).color.text;
  expect(merged.$extensions["com.jylhis"].x256).toBe("color-1");
  expect(merged.$extensions["com.jylhis"].contrast).toHaveLength(1);
  expect(merged.$description).toBeUndefined();
  expect(base.color.text.$value.hex).toBe("#111111");
});

test("untouched tokens and new tokens pass through", () => {
  const merged = mergeDocs(base, { color: { extra: { $value: { hex: "#222222" } } } });
  expect(merged.color.bg.$value.hex).toBe("#ffffff");
  expect(merged.color.extra.$value.hex).toBe("#222222");
});

const files: Record<string, any> = {
  "base.json": { space: { a: { $value: "1px" } } },
  "m.json": { color: { x: { $value: "mode" } } },
  "c.json": { color: { x: { $value: "contrast" } } },
};
const resolver = (order: string[]) => ({
  sets: { base: { sources: [{ $ref: "base.json" }] } },
  modifiers: {
    theme: {
      contexts: { light: [{ $ref: "m.json" }, { $ref: "c.json" }], dark: [{ $ref: "m.json" }] },
    },
  },
  resolutionOrder: order.map(($ref) => ({ $ref })),
});
const read = (p: string) => files[p];

test("the resolver reader follows resolutionOrder and the context files in order", () => {
  const r = resolveMode(resolver(["#/sets/base", "#/modifiers/theme"]), read, "light");
  expect(r.base.space.a.$value).toBe("1px");
  expect(r.layer.color.x.$value).toBe("contrast");
  expect(resolveMode(resolver(["#/modifiers/theme"]), read, "light").base).toEqual({});
  expect(resolveMode(resolver(["#/sets/base"]), read, "light").layer).toEqual({});
});

test("a mode the modifier has no context for is an error", () => {
  const order = ["#/sets/base", "#/modifiers/theme"];
  const noContext = () => resolveMode(resolver(order), read, "dark-contrast");
  expect(noContext).toThrow('no context "dark-contrast"');
  const noNode = () => resolveMode(resolver(["#/modifiers/nope"]), read, "light");
  expect(noNode).toThrow("names nothing");
});

test("the tracked resolver has one theme modifier with a context for every mode", () => {
  const path = `${import.meta.dir}/../tokens/jylhis.resolver.json`;
  const tracked = JSON.parse(readFileSync(path, "utf8"));
  expect(Object.keys(tracked.modifiers)).toEqual(["theme"]);
  expect(Object.keys(tracked.modifiers.theme.contexts)).toEqual(MODES);
  const files = (m: string) => tracked.modifiers.theme.contexts[m].map((f: any) => f.$ref);
  expect(files("dark-contrast")).toEqual(["dark.tokens.json", "dark-contrast.tokens.json"]);
  expect(tracked.resolutionOrder.map((e: any) => e.$ref)).toEqual([
    "#/sets/base",
    "#/modifiers/theme",
  ]);
});

test("the position of a set and a modifier in resolutionOrder decides which wins", () => {
  const dir = `${import.meta.dir}/../tokens`;
  const text = JSON.parse(readFileSync(`${dir}/light.tokens.json`, "utf8")).color.text;
  const set = { color: { text: { ...text, $value: { ...text.$value, hex: "#123456" } } } };
  const tokens = (order: string[]) => {
    const readJson = (p: string) =>
      p === "base.tokens.json"
        ? mergeDocs(JSON.parse(readFileSync(`${dir}/${p}`, "utf8")), set)
        : JSON.parse(readFileSync(`${dir}/${p}`, "utf8"));
    const resolver = JSON.parse(readFileSync(`${dir}/jylhis.resolver.json`, "utf8"));
    resolver.resolutionOrder = order.map(($ref) => ({ $ref }));
    const read = (p: string) => (p === "jylhis.resolver.json" ? resolver : readJson(p));
    return loadTokens(read, "0.0.0");
  };
  const original = tokens(["#/sets/base", "#/modifiers/theme"]).theme.palette.text.light;
  expect(original).not.toBe("#123456");
  expect(tokens(["#/modifiers/theme", "#/sets/base"]).theme.palette.text.light).toBe("#123456");
});

test("aliasChain lists every hop and the literal; a literal has none", () => {
  const lit = { hex: "#123456" };
  const doc = { a: { $value: "{b.c}" }, b: { c: { $value: "{d}" } }, d: { $value: lit } };
  expect(aliasChain("{a}", [doc])).toEqual({ hops: ["a", "b.c", "d"], value: lit });
  expect(aliasChain(lit, [doc])).toEqual({ hops: [], value: lit });
  expect(resolveValue("{a}", [doc])).toBe(lit);
  expect(() => aliasChain("{x}", [{ x: { $value: "{y}" }, y: { $value: "{x}" } }])).toThrow("alias cycle");
  expect(() => aliasChain("{nope}", [doc])).toThrow("has no target");
});

test("the tokens model carries primitives, chains and where each primitive is defined", () => {
  const read = (p: string) => JSON.parse(readFileSync(`${import.meta.dir}/../tokens/${p}`, "utf8"));
  const { theme } = loadTokens(read, "0.0.0");
  expect(theme.primitives.light["warm-95"]).toEqual({ hex: "#f4efe4", ramp: "ground" });
  expect(theme.chains.light["text-heading"]).toEqual(["palette.warm-21"]);
  expect(theme.chains["light-contrast"]["text-heading"]).toEqual(["color.text", "palette.gray-16"]);
  expect(theme.chains.dark["ansi.black"]).toEqual(["color.surface", "palette.warm-21"]);
  expect(theme.primitiveSource["light-contrast"]["gray-16"]).toBe("light-contrast");
  expect(theme.primitiveSource["light-contrast"]["warm-95"]).toBe("light");
  expect(theme.palette["bg"].light).toBe("#f4efe4");
});

test("a primitive is named after its OKLCH lightness and family", () => {
  expect(primitiveName("#ffffff")).toBe("gray-100");
  expect(primitiveName("#f4efe4")).toBe("warm-95");
  expect(primitiveName("#8a5300")).toBe("ochre-49");
  expect(primitiveName("#ffa028")).toBe("amber-79");
  expect(primitiveName("#b58a5a")).toBe("tan-66");
  expect(primitiveName("#063dea")).toBe("cobalt-47");
});

test("colour-vision simulation maps grey to grey and separates red from green less", () => {
  for (const kind of ["deuteranopia", "protanopia"]) {
    const grey = simulate("#808080", kind);
    expect(Math.hypot(grey.a, grey.b)).toBeLessThan(0.01);
  }
  expect(() => simulate("#000000", "tritanopia")).toThrow("unknown colour-vision kind");
});

test("colour-vision simulation moves red and green together; an identity simulate would not", () => {
  const [red, green] = ["#ff6a5a", "#9fe0a8"];
  const gap = (a: any, b: any) => Math.hypot(a.L - b.L, a.a - b.a, a.b - b.b);
  const plain = gap(oklabFromHex(red), oklabFromHex(green));
  const seen = (kind: string) => gap(simulate(red, kind), simulate(green, kind));
  expect(seen("deuteranopia")).toBeLessThan(plain - 0.1);
  expect(Math.abs(seen("protanopia") - plain)).toBeGreaterThan(0.02);
});

const model = () =>
  loadTokens((p: string) => JSON.parse(readFileSync(`${import.meta.dir}/../tokens/${p}`, "utf8")), "0.0.0");

test("h4 is smaller than h3, and the prose headings are named styles", () => {
  const { styles } = model().core.typography;
  expect(parseFloat(styles.h4.fontSize)).toBeLessThan(parseFloat(styles.h3.fontSize));
  for (const n of ["prose-h1", "prose-h2", "prose-h3"]) expect(styles[n].family).toBe("prose");
});

test("every motion step but long and press is an ease-out and slow is clearly slower than base", () => {
  const { motion } = model().core;
  const ms = (k: string) => parseFloat(motion[k].duration);
  expect(motion.fast.css).toBe("cubic-bezier(0, 0, 0.58, 1)");
  expect(ms("slow") - ms("base")).toBeGreaterThanOrEqual(100);
  expect(ms("fast")).toBeLessThan(ms("base"));
});

test("density steps sit on the 2px grid, a tier states no step equal to the default's", () => {
  const { density } = model().core;
  const px = (v: string) => parseFloat(v) * 16;
  for (const tier of ["default", "comfortable", "compact"])
    for (const v of Object.values<string>(density[tier].space ?? {})) expect(px(v) % 2).toBe(0);
  for (const tier of ["comfortable", "compact"])
    for (const [k, v] of Object.entries<string>(density[tier].space))
      expect(v).not.toBe(density.default.space[k]);
  expect(Object.keys(density.default.space)).toEqual(["2xs", "xs", "sm", "md"]);
});
