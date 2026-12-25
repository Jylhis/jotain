// css-scan.mjs — a small CSS reader for the validators. Comments become blanks and string
// contents become filler first, so a brace, semicolon or declaration inside either is
// never syntax. The reduced-motion guard is read from the parsed structure.

const FILL = "\u0001";

export const mask = (css) => {
  let out = "";
  for (let i = 0; i < css.length; ) {
    const c = css[i];
    if (c === "/" && css[i + 1] === "*") {
      const end = css.indexOf("*/", i + 2);
      const stop = end === -1 ? css.length : end + 2;
      out += " ".repeat(stop - i);
      i = stop;
    } else if (c === '"' || c === "'") {
      let j = i + 1;
      while (j < css.length && css[j] !== c && css[j] !== "\n") j += css[j] === "\\" ? 2 : 1;
      const closed = css[j] === c;
      const stop = Math.min(j + (closed ? 1 : 0), css.length);
      out += c + FILL.repeat(Math.max(stop - i - (closed ? 2 : 1), 0)) + (closed ? c : "");
      i = stop;
    } else {
      out += c;
      i++;
    }
  }
  return out;
};

const closeOf = (s, open) => {
  let depth = 0;
  for (let i = open; i < s.length; i++) {
    if (s[i] === "{") depth++;
    else if (s[i] === "}" && --depth === 0) return i;
  }
  return s.length;
};

// Items of a block: { prelude, items, pos } for a rule, { prelude, items: null, pos } for a
// statement. `pos` is the offset of the prelude in the source; mask() keeps offsets.
export const parse = (s, base = 0) => {
  const out = [];
  let i = 0;
  let start = 0;
  let paren = 0;
  const push = (end, items) => {
    const prelude = s.slice(start, end).trim();
    const pos = base + start + s.slice(start, end).search(/\S|$/);
    if (prelude || items) out.push({ prelude, items, pos });
  };
  while (i < s.length) {
    const c = s[i];
    if (c === "(" || c === "[") paren++;
    else if (c === ")" || c === "]") paren = Math.max(paren - 1, 0);
    else if (c === ";" && paren === 0) {
      push(i, null);
      start = i + 1;
    } else if (c === "{") {
      const close = closeOf(s, i);
      push(i, parse(s.slice(i + 1, close), base + i + 1));
      i = close;
      start = close + 1;
    }
    i++;
  }
  push(s.length, null);
  return out;
};

export const splitTop = (text) => {
  const parts = [];
  let depth = 0;
  let from = 0;
  for (let i = 0; i < text.length; i++) {
    if ("([".includes(text[i])) depth++;
    else if (")]".includes(text[i])) depth--;
    else if (text[i] === "," && depth === 0) {
      parts.push(text.slice(from, i));
      from = i + 1;
    }
  }
  parts.push(text.slice(from));
  return parts.map((p) => p.trim());
};

const REDUCE = /\(\s*prefers-reduced-motion\s*:\s*reduce\s*\)/i;

// Every comma branch and every `or` branch must carry the reduce feature; `not` fails anywhere.
const reduceQuery = (q) =>
  !/\bnot\b/i.test(q) &&
  !/\bprint\b/i.test(q) &&
  q.split(/\bor\b/i).every((part) => REDUCE.test(part));

// 0, and anything up to 0.01ms, is zero: the near-zero values keep animation end events firing.
const isZeroTime = (v) => {
  const m = /^([0-9]*\.?[0-9]+)(ms|s)?$/i.exec(v.trim());
  if (!m) return false;
  const n = Number(m[1]);
  if (!m[2]) return n === 0;
  return (m[2].toLowerCase() === "s" ? n * 1000 : n) <= 0.01;
};

const DURATION = /^(transition|animation)-duration$/i;

const hasGuardDecl = (rule) =>
  rule.items.some((d) => {
    if (d.items) return false;
    const colon = d.prelude.indexOf(":");
    if (colon === -1) return false;
    if (!DURATION.test(d.prelude.slice(0, colon).trim())) return false;
    const value = d.prelude.slice(colon + 1);
    if (!/!\s*important\s*$/i.test(value)) return false;
    const times = splitTop(value.replace(/!\s*important\s*$/i, "")).filter((t) => t !== "");
    return times.length > 0 && times.every(isZeroTime);
  });

const find = (items, inReduce) => {
  for (const it of items) {
    if (!it.items) continue;
    const at = /^@([a-z-]+)\s*([\s\S]*)$/i.exec(it.prelude);
    if (!at) {
      if (inReduce && splitTop(it.prelude).includes("*") && hasGuardDecl(it)) return true;
    } else if (at[1].toLowerCase() === "layer") {
      if (find(it.items, inReduce)) return true;
    } else if (at[1].toLowerCase() === "media") {
      if (splitTop(at[2]).every(reduceQuery) && find(it.items, true)) return true;
    }
  }
  return false;
};

// True when a block with `prefers-reduced-motion: reduce` in every media query holds a rule
// with a selector exactly `*` and a direct transition- or animation-duration declaration
// marked !important. `@layer` wrappers are looked through; other at-rules are not.
export const hasUniversalMotionGuard = (source) => find(parse(mask(source)), false);
