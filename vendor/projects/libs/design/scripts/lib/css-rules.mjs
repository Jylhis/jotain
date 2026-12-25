// css-rules.mjs — rules of design(7) read from the parsed structure of a stylesheet: where
// the bevel may appear, and raw sizes. Each returns { line, message } entries.
import { mask, parse, splitTop } from "./css-scan.mjs";

const lineOf = (css, pos) => css.slice(0, pos).split("\n").length;

// Every declaration with the selectors and at-rules around it, outermost first.
const declarations = (items, context = []) =>
  items.flatMap((it) => {
    if (it.items) return declarations(it.items, [...context, it.prelude]);
    const colon = it.prelude.indexOf(":");
    if (colon === -1 || it.prelude.startsWith("@")) return [];
    const prop = it.prelude.slice(0, colon).trim();
    return [{ prop, value: it.prelude.slice(colon + 1).trim(), pos: it.pos, context }];
  });

const LENGTH =
  /(?<![\w.#-])[-+]?(\d*\.?\d+)(px|r?em|r?ch|r?ex|r?ic|r?lh|r?cap|p[tc]|[cm]m|in|q|[sld]?v(?:[whib]|min|max)|cq(?:[whib]|min|max))(?![\w-])/gi;
const FULL_VIEWPORT = /^[sld]?v(?:[whib]|min|max)$/;

// A length that names no choice: zero, one em or line of the element's own text, the viewport.
const isStructural = (n, unit) =>
  n === 0 ||
  (n === 1 && (unit === "em" || unit === "lh")) ||
  (n === 100 && FULL_VIEWPORT.test(unit));

// The unitless numbers that are a ratio, by property.
const ratios = (prop, value) => {
  const bare = (text) => /^\d*\.?\d+$/.test(text) && ![0, 1].includes(Number(text));
  const found = [...value.matchAll(/[*/]\s*(\d*\.\d+)(?![\w%.])/g)].map((m) => m[1]);
  if (["line-height", "opacity", "aspect-ratio"].includes(prop) && bare(value)) found.push(value);
  if (prop === "font") {
    const m = /\/\s*(\d+)(?![\w%.])/.exec(value);
    if (m && bare(m[1])) found.push(m[1]);
  }
  return found;
};

// Constraint 6: no size or ratio outside the tokens. A length literal, a decimal factor in
// calc(), and a unitless line-height, opacity or aspect-ratio are raw. @media and @container
// cannot read a custom property, so a length there must repeat a breakpoint token.
export const rawSizeProblems = (css, breakpoints) => {
  const items = parse(mask(css));
  const out = [];
  const add = (pos, message) => out.push({ line: lineOf(css, pos), message });
  for (const { prop, value, pos } of declarations(items)) {
    const raw = [...value.matchAll(LENGTH)]
      .filter(([, n, unit]) => !isStructural(Number(n), unit.toLowerCase()))
      .map(([lit]) => lit);
    for (const lit of [...raw, ...ratios(prop.toLowerCase(), value)])
      add(pos, `raw size ${lit} in ${prop}; name a token`);
  }
  const conditions = (list) => {
    for (const it of list) {
      if (!it.items) continue;
      if (/^@(media|container)\b/i.test(it.prelude))
        for (const [lit] of it.prelude.matchAll(LENGTH))
          if (!breakpoints.includes(lit))
            add(it.pos, `${it.prelude}: ${lit} is not a breakpoint token (${breakpoints.join(", ")})`);
      conditions(it.items);
    }
  };
  conditions(items);
  return out.sort((a, b) => a.line - b.line);
};

const BEVEL = /var\(\s*--(?:ds-bevel|color-bevel|color-primary-(?:hi|lo|edge)\b|border-bevel)[\w-]*/;

// What is pressed or typed into (design(7), Controls and the bevel). A new pressable or field
// adds its selector here; a panel, card or label never does.
const BEVELLED = [
  /^\.ds-btn(--[\w-]+)?(\[aria-pressed\])?$/,
  /^\.ds-kbd$/,
  /^\.ds-segmented__option(\.is-selected)?$/,
  /^\.ds-tabs__tab$/,
  /^\.ds-pager (a|\[aria-current\])$/,
  /^\.ds-navbar__toggle$/,
  /^\.ds-accordion__summary$/, // its mark is a key
  /^\.ds-field__input$/,
  /^\.ds-input--file$/,
  /^\.ds-check__input$/,
  /^\.ds-switch__track$/,
  /^\.ds-slider__input$/,
  // elements.css: bare elements, by tag or by input type.
  /^(kbd|button|input|textarea|select|summary)$/,
  /^\[type\]$/,
];

// The parts of a selector list that name an element: `:where()` and `:is()` around a whole
// selector are opened, then states, pseudo-elements and attribute values are dropped.
const plainSelectors = (list) =>
  splitTop(list).flatMap((selector) => {
    const wrapped = /^:(?:where|is)\(([\s\S]*)\)(?:::[\w-]+)?$/i.exec(selector);
    if (wrapped) return plainSelectors(wrapped[1]);
    let plain = selector;
    for (let before = ""; before !== plain; ) {
      before = plain;
      plain = plain.replace(/::?[\w-]+(\([^()]*\))?/g, "");
    }
    return [plain.replace(/\[\s*([\w-]+)[^\]]*\]/g, "[$1]").replace(/\s+/g, " ").trim()];
  });

const isBevelled = (selector) => {
  const parts = selector.split(/\s*[\s>+~]\s*/);
  return BEVELLED.some((re) => re.test(parts.at(-1)) || re.test(parts.slice(-2).join(" ")));
};

// A bevel says "press me" (or, inverted, "type here"), so only those rules may read one. The
// --ds-bevel-* shorthands are defined on the mode scope.
export const bevelProblems = (css) => {
  const out = [];
  for (const { prop, value, pos, context } of declarations(parse(mask(css)))) {
    const read = BEVEL.exec(value);
    if (!read) continue;
    const selector = context.findLast((c) => !c.startsWith("@")) ?? "";
    if (prop.startsWith("--ds-bevel-") && /^:root,\s*\[data-mode\]$/.test(selector)) continue;
    for (const plain of plainSelectors(selector))
      if (!isBevelled(plain))
        out.push({
          line: lineOf(css, pos),
          message: `${plain || selector} reads ${read[0].slice(4).trim()}, a bevel is for pressables and fields`,
        });
  }
  return out;
};
