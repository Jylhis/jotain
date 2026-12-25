// source-checks.mjs — checks on the raw DTCG token files (aliases are followed only to read a value).
// Each check takes parsed documents and returns problem strings.

import { mergeDocs, resolveValue } from "./resolve.mjs";

const isToken = (n) => n !== null && typeof n === "object" && "$value" in n;

// Every token of a document as [path, token].
export const tokenPaths = (doc, path = "") =>
  Object.entries(doc ?? {}).flatMap(([k, v]) => {
    if (k.startsWith("$") || v === null || typeof v !== "object" || Array.isArray(v)) return [];
    const here = path ? `${path}.${k}` : k;
    return isToken(v) ? [[here, v]] : tokenPaths(v, here);
  });

const isRatio = (n) => typeof n === "number" && n > 1 && n <= 21;

// A contrast claim holds a ground, a ratio and at most a tint. A misspelt `min` would compare
// with undefined and pass, so any other key and any other value is an error.
export const claimProblems = (docs) =>
  Object.entries(docs).flatMap(([file, doc]) =>
    tokenPaths(doc).flatMap(([path, tok]) => {
      const own = tok.$extensions?.["com.jylhis"] ?? {};
      const out = [];
      if (path.startsWith("foreground.") && file === "base" && !isRatio(own.min))
        out.push(`${file}: ${path} has min ${JSON.stringify(own.min)}, not a ratio in (1, 21]`);
      if (own.contrast === undefined) return out;
      if (!Array.isArray(own.contrast)) return [...out, `${file}: ${path} contrast is not a list`];
      for (const claim of own.contrast) {
        const where = `${file}: ${path} claim ${JSON.stringify(claim)}`;
        const unknown = Object.keys(claim ?? {}).filter((k) => !["on", "min", "tint"].includes(k));
        if (unknown.length) out.push(`${where} has unknown key ${unknown.join(", ")}`);
        if (!isRatio(claim?.min)) out.push(`${where} has no min in (1, 21]`);
        if (!/^\{color\.[\w-]+\}$/.test(claim?.on ?? "")) out.push(`${where} names no ground in \`on\``);
        if (claim?.tint !== undefined && !(claim.tint > 0 && claim.tint < 1))
          out.push(`${where} has a tint outside (0, 1)`);
      }
      return out;
    }),
  );

const channel = (hex, i) => parseInt(hex.slice(1 + 2 * i, 3 + 2 * i), 16);

// `hex` and `components` describe one colour: each component, scaled to 8 bits, rounds to
// the hex channel.
export const hexComponentProblems = (docs) =>
  Object.entries(docs).flatMap(([file, doc]) =>
    tokenPaths(doc).flatMap(([path, tok]) => {
      const v = tok.$value;
      if (v === null || typeof v !== "object" || !("hex" in v)) return [];
      if (!/^#[0-9a-f]{6}$/i.test(v.hex)) return [`${file}: ${path} hex "${v.hex}" is not #rrggbb`];
      if (!Array.isArray(v.components) || v.components.length !== 3)
        return [`${file}: ${path} has a hex but no three components`];
      return v.components.flatMap((c, i) => {
        if (typeof c !== "number" || !(c >= 0 && c <= 1))
          return [`${file}: ${path} components[${i}] ${JSON.stringify(c)} is not a number in 0..1`];
        return Math.round(c * 255) === channel(v.hex, i)
          ? []
          : [`${file}: ${path} components[${i}] ${c} is not hex ${v.hex}`];
      });
    }),
  );

// The primitives (group `palette`) are per-mode inks: light and dark each name their own, and
// parity covers the roles that alias them.
const PRIMITIVE = /^palette\./;

// Token paths: light and dark hold the same tokens, and every file (the sparse contrast ones
// too) names only tokens that base or light define, and never overrides one only base defines.
export const keyParityProblems = (docs) => {
  const keys = (f) => new Set(tokenPaths(docs[f]).map(([p]) => p).filter((p) => !PRIMITIVE.test(p)));
  const light = keys("light");
  const known = new Set([...light, ...keys("base")]);
  // The generator reads foreground pairs per mode (modeFg), so those may be overridden.
  const baseOnly = new Set(
    [...keys("base")].filter((p) => !light.has(p) && !p.startsWith("foreground.")),
  );
  const out = [];
  for (const [file] of Object.entries(docs)) {
    if (file === "light" || file === "base") continue;
    const mine = keys(file);
    for (const p of mine) {
      if (!known.has(p)) out.push(`${file}: ${p} is not defined in base or light`);
      else if (baseOnly.has(p))
        out.push(`${file}: ${p} is defined only in base, which the generator alone reads`);
    }
    if (file === "dark")
      for (const p of light) if (!mine.has(p)) out.push(`light: ${p} is not defined in dark`);
  }
  return out;
};

// Primitives: base holds none, and a contrast layer adds its own inks without redefining one of
// its base mode's.
export const primitiveSourceProblems = (docs) => {
  const names = (f) => new Set(tokenPaths(docs[f]).map(([p]) => p).filter((p) => PRIMITIVE.test(p)));
  const out = [];
  for (const p of names("base")) out.push(`base: ${p} is a colour; base holds none`);
  for (const mode of ["light", "dark"]) {
    const mine = names(mode);
    for (const p of names(`${mode}-contrast`))
      if (mine.has(p)) out.push(`${mode}-contrast: ${p} is already defined in ${mode}`);
  }
  return out;
};

// The documents a file's aliases resolve against: itself (a contrast layer over its mode), then base.
const lookupDocs = (docs, file) => {
  const mode = file.replace(/-contrast$/, "");
  const own = mode === file ? docs[file] : mergeDocs(docs[mode], docs[file]);
  return [own, docs.base];
};

// The value of a token with its alias followed; an alias that cannot be followed has none.
const literalOf = (tok, found) => {
  try {
    return resolveValue(tok.$value, found);
  } catch {
    return undefined;
  }
};

// A description that quotes a hex or an alpha must quote one of the token's own values.
export const descriptionProblems = (docs) => {
  const byPath = new Map();
  for (const [file, doc] of Object.entries(docs))
    for (const [path, tok] of tokenPaths(doc)) {
      const list = byPath.get(path) ?? [];
      list.push({ file, tok, value: literalOf(tok, lookupDocs(docs, file)) });
      byPath.set(path, list);
    }
  const out = [];
  for (const [path, entries] of byPath) {
    const values = entries.map((e) => e.value).filter((v) => v && typeof v === "object");
    const hexes = new Set(values.map((v) => v.hex?.toLowerCase()).filter(Boolean));
    const alphas = new Set(values.map((v) => v.alpha).filter((a) => a !== undefined));
    for (const { file, tok } of entries) {
      const text = tok.$description;
      if (typeof text !== "string") continue;
      for (const [h] of text.matchAll(/#[0-9a-f]{6}\b/gi))
        if (hexes.size && !hexes.has(h.toLowerCase()))
          out.push(`${file}: ${path} description quotes ${h}; it holds ${[...hexes].join(", ")}`);
      if (!alphas.size) continue;
      for (const [, p] of text.matchAll(/\b(\d+(?:\.\d+)?)%/g))
        if (![...alphas].some((a) => Math.abs(a * 100 - Number(p)) < 1e-6))
          out.push(`${file}: ${path} quotes ${p}%; alphas are ${[...alphas].join(", ")}`);
      for (const [d] of text.matchAll(/\b0\.\d+\b/g))
        if (![...alphas].some((a) => Math.abs(a - Number(d)) < 1e-6))
          out.push(`${file}: ${path} quotes ${d}; alphas are ${[...alphas].join(", ")}`);
    }
  }
  return out;
};
