// a11y-scan.mjs — static readers for validate-a11y-html: icon-only buttons and
// status colours that carry meaning without a glyph or word.

const GLYPH = /[✓✗✕△▪⑂◦!]|\b(error|warning|ok|info|fail|success)\b/i;
// Strip until nothing changes: one pass of a tag regex can leave a tag that the
// removal itself assembles (`<scr<a>ipt>`).
export const stripUntilStable = (text, re, by = "") => {
  for (let prev; prev !== text; ) [prev, text] = [text, text.replace(re, by)];
  return text;
};
const visibleText = (html) =>
  stripUntilStable(html, /<[^>]+>/g)
    .replace(/&[^;\s]+;/g, " ")
    .trim();

// Buttons with no visible text and no accessible name (aria-label, aria-labelledby, title).
export const unlabelledButtons = (html) =>
  [...html.matchAll(/<button\b([^>]*)>([\s\S]*?)<\/button>/gi)]
    .filter(([, attrs, inner]) => !/\b(aria-label(ledby)?|title)\s*=/.test(attrs))
    .filter(([, , inner]) => !visibleText(inner) && !/aria-label\s*=/.test(inner))
    .map(([tag]) => tag.slice(0, 60));

// The `h(...)`, `React.createElement(...)` calls of a script as { callee, tag, props, children,
// start, end }. Arguments are split at top-level commas; quotes and template strings are
// skipped as units.
const skipString = (text, i) => {
  const q = text[i];
  let j = i + 1;
  while (j < text.length && text[j] !== q) j += text[j] === "\\" ? 2 : 1;
  return j;
};

const splitArgs = (text, open) => {
  const args = [];
  let depth = 0;
  let from = open + 1;
  for (let i = open + 1; i < text.length; i++) {
    const c = text[i];
    if (c === '"' || c === "'" || c === "`") i = skipString(text, i);
    else if ("([{".includes(c)) depth++;
    else if (")]}".includes(c)) {
      if (depth === 0) {
        args.push(text.slice(from, i));
        return { args, end: i + 1 };
      }
      depth--;
    } else if (c === "," && depth === 0) {
      args.push(text.slice(from, i));
      from = i + 1;
    }
  }
  return undefined;
};

const CALL = /(?<![\w.$])(h|React\.createElement|createElement)\s*\(/g;

// Blanks `//` and `/* */` comments inside <script> blocks, keeping every offset. Strings are
// skipped as units, so a `//` in a URL string stays.
const blankComments = (code) => {
  let out = "";
  for (let i = 0; i < code.length; ) {
    const c = code[i];
    if (c === '"' || c === "'" || c === "`") {
      const end = Math.min(skipString(code, i) + 1, code.length);
      out += code.slice(i, end);
      i = end;
    } else if (c === "/" && (code[i + 1] === "/" || code[i + 1] === "*")) {
      const block = code[i + 1] === "*";
      let end = block ? code.indexOf("*/", i + 2) : code.indexOf("\n", i);
      end = end === -1 ? code.length : end + (block ? 2 : 0);
      out += code.slice(i, end).replace(/[^\n]/g, " ");
      i = end;
    } else {
      out += c;
      i++;
    }
  }
  return out;
};

const withoutScriptComments = (text) =>
  text.replace(/(<script\b[^>]*>)([\s\S]*?)(<\/script\b[^>]*>)/gi, (_, a, code, b) =>
    a + blankComments(code) + b,
  );

const doubleQuoted = (tag) => tag.replace(/^'([^'"`\\]*)'$/, '"$1"');

export const elementCalls = (source) => {
  const text = withoutScriptComments(source);
  const out = [];
  for (const m of text.matchAll(CALL)) {
    const parsed = splitArgs(text, m.index + m[0].length - 1);
    if (!parsed || !parsed.args.length) continue;
    const [rawTag, props = "", ...children] = parsed.args.map((a) => a.trim());
    const tag = doubleQuoted(rawTag);
    out.push({ tag, props, children, start: m.index, end: parsed.end });
  }
  return out;
};

const isIconCall = (child) => /^(h|React\.createElement)\s*\(\s*Icon\b/.test(child);
// A key matches whole: `salt` is not `alt` and `data-aria-label` is not `aria-label`.
const keyAt = (key) => `(?<![\\w$.-])(["']?)${key}\\1\\s*:`;
const hasName = (props) => new RegExp(keyAt("aria-label(?:ledby)?")).test(props);
const hasSpread = (props) => /\.\.\./.test(props);
const hasKey = (props, key) => new RegExp(keyAt(key)).test(props);
const propValue = (props, key) =>
  new RegExp(`${keyAt(key)}\\s*(["'])([^"']*)\\2`).exec(props)?.[3];
const hasText = (children) =>
  children.some((c) => c && !isIconCall(c) && !/^(null|undefined|false)$/.test(c));

// Problems in h()/createElement() calls: icon-only buttons without a name, images without
// alt and inputs without a label association.
export const elementProblems = (text) => {
  const calls = elementCalls(text);
  const labelCalls = calls.filter((c) => c.tag === '"label"');
  const forIds = new Set(labelCalls.map((l) => propValue(l.props, "htmlFor")).filter(Boolean));
  const labels = labelCalls.filter((c) => hasText(c.children));
  const out = [];
  for (const c of calls) {
    const where = text.slice(c.start, c.start + 60).replace(/\s+/g, " ");
    if (c.tag === '"button"' || c.tag === "Button") {
      if (!hasName(c.props) && !hasSpread(c.props) && !hasText(c.children))
        out.push(`<button> with no text and no label: ${where}`);
    } else if (c.tag === '"img"') {
      if (!hasKey(c.props, "alt") && !hasSpread(c.props))
        out.push(`<img> without alt: ${where}`);
    } else if (c.tag === '"input"') {
      if (/^(hidden|submit|button)$/.test(propValue(c.props, "type") ?? "")) continue;
      const id = propValue(c.props, "id");
      const labelled =
        hasName(c.props) ||
        hasSpread(c.props) ||
        (id && forIds.has(id)) ||
        labels.some((l) => l.start < c.start && c.end <= l.end);
      if (!labelled) out.push(`unlabelled <input>: ${where}`);
    }
  }
  return out;
};

// The groups ( ), { } and [ ] of a text as { open, close, type } spans.
const groups = (text) => {
  const out = [];
  const stack = [];
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (c === '"' || c === "'" || c === "`") {
      i = skipString(text, i);
      continue;
    }
    if ("({[".includes(c)) stack.push({ open: i, type: c });
    else if (")}]".includes(c) && stack.length) {
      const g = stack.pop();
      out.push({ ...g, close: i });
    }
  }
  return out;
};

const elementAround = (text, at) => {
  const start = text.lastIndexOf("<", at);
  if (start === -1 || text.lastIndexOf(">", at) > start) return undefined;
  const name = /^<([a-z][a-z0-9-]*)/i.exec(text.slice(start))?.[1];
  if (!name) return undefined;
  const re = new RegExp(`<(/?)${name}\\b[^>]*>`, "gi");
  re.lastIndex = start;
  let depth = 0;
  for (let m = re.exec(text); m; m = re.exec(text)) {
    depth += m[1] ? -1 : 1;
    if (depth === 0) return text.slice(start, m.index + m[0].length);
  }
  return text.slice(start);
};

// Where a status colour is used, the element or call that uses it must also
// hold a glyph or a word. Returns the offending snippets.
const TOKEN_NAME = /--color-status-[a-z0-9-]+/g;
const hasCue = (text) => GLYPH.test(text.replace(TOKEN_NAME, ""));
// Markup: the text between tags, not the attributes. A call: its children, not its props.
const markupCue = (element) => hasCue(visibleText(element));
const callCue = (call) => hasCue(call.children.join(" "));
// A data object inside the props (a legend item) may carry its glyph beside the colour; a word
// in a prop value is not a cue.
const GLYPH_CHAR = /[✓✗✕△▪⑂◦]/;

export const statusColourWithoutGlyph = (text) => {
  const styleBlocks = [...text.matchAll(/<style\b[\s\S]*?<\/style>/gi)].map((m) => [
    m.index,
    m.index + m[0].length,
  ]);
  const gs = groups(text);
  const calls = elementCalls(text);
  const bad = [];
  let inStyle = false;
  for (const m of text.matchAll(/--color-status-(err|warn|ok|info)/g)) {
    if (styleBlocks.some(([a, b]) => m.index >= a && m.index < b)) {
      inStyle = true;
      continue;
    }
    const element = elementAround(text, m.index);
    const call = calls
      .filter((c) => c.start < m.index && m.index < c.end)
      .sort((a, b) => a.end - a.start - (b.end - b.start))[0];
    if (element) {
      if (!markupCue(element)) bad.push(text.slice(Math.max(0, m.index - 20), m.index + 40));
      continue;
    }
    if (call) {
      const item = gs
        .filter((g) => g.type === "{" && g.open < m.index && m.index < g.close)
        .sort((a, b) => b.open - a.open)[0];
      const itemText = item ? text.slice(item.open, item.close + 1) : "";
      const ownProps = itemText.trim() === call.props;
      if (!callCue(call) && (ownProps || !GLYPH_CHAR.test(itemText)))
        bad.push(text.slice(Math.max(0, m.index - 20), m.index + 40));
      continue;
    }
    // Outside any markup or call: widen from the innermost group outward.
    let scope;
    const around = gs.filter(
      (g) =>
        g.open < m.index &&
        g.close > m.index &&
        g.type !== "[" &&
        !(g.type === "(" && text.slice(g.open - 3, g.open) === "var"),
    );
    around.sort((a, b) => b.open - a.open);
    for (const g of around) {
      scope = text.slice(g.open, g.close + 1);
      if (hasCue(scope) || g.type === "(") break;
    }
    if (!scope || !hasCue(scope)) bad.push(text.slice(Math.max(0, m.index - 20), m.index + 40));
  }
  // A colour defined in a <style> block names no element: the whole file must carry a glyph.
  if (inStyle && !markupCue(stripUntilStable(text, /<style\b[\s\S]*?<\/style\b[^>]*>/gi)))
    bad.push("<style> block");
  return bad;
};
