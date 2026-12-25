// reference.mjs — token facts of the manual pages, rewritten from the sources.
// A page holds a block between `.\" BEGIN GENERATED <name>` and `.\" END GENERATED <name>`;
// planPages replaces the body of each block and touches nothing else.
import { BASE16 } from "./terminal.mjs";
const { readFileSync, readdirSync } = globalThis.process.getBuiltinModule("node:fs");
const { join } = globalThis.process.getBuiltinModule("node:path");

const BEGIN = ".\\\" BEGIN GENERATED ";
const END = ".\\\" END GENERATED ";
const PAPER = "light";
const AMBER = "dark";
const ROOT_PX = 16;

// One mdoc cell. A cell is a string, or { v, ql: true } for a literal. Backslashes double, a quote
// becomes \(dq, and a word that mdoc reads as a macro (Ta, Sy, Ql) or a leading . or ' is
// protected with \&. A tab or newline cannot sit in a cell.
const word = (w) => {
  const e = w.replaceAll("\\", "\\e").replaceAll('"', "\\(dq");
  return /^[A-Z][a-z]{1,2}$/.test(w) || /^[.']/.test(w) ? `\\&${e}` : e;
};
const cellText = (c) => (typeof c === "string" ? c : c.v);
const cell = (c) => {
  const v = cellText(c);
  if (/[\t\n\r]/.test(v)) throw new Error(`generated cell has a tab or newline: ${JSON.stringify(v)}`);
  const text = v.split(" ").map(word).join(" ");
  return typeof c === "string" ? text : `Ql ${text}`;
};
const ql = (v) => ({ v: String(v), ql: true });

// One mdoc column list; widths come from the data so the output depends on the tokens alone.
const columns = (head, rows) => {
  const widths = head.map((_, i) =>
    [head, ...rows].reduce((w, r) => Math.max(w, cellText(r[i]).length), 0),
  );
  return [
    `.Bl -column ${widths.map((w) => `"${"x".repeat(w)}"`).join(" ")} -offset indent`,
    `.It ${head.map((h) => `Sy ${cell(h)}`).join(" Ta ")}`,
    ...rows.map((r) => `.It ${r.map(cell).join(" Ta ")}`),
    ".El",
  ].join("\n");
};

const px = (name, rem) => {
  if (!/^\d+(\.\d+)?rem$/.test(rem))
    throw new Error(`spacing token ${name} is "${rem}", not a plain rem value`);
  return `${Math.round(parseFloat(rem) * ROOT_PX * 100) / 100}px`;
};

const isRole = (path) => !path.startsWith("palette.");
const colourRole = (k) => !k.startsWith("ansi.") && !k.startsWith("foreground.");

export const aliasList = (theme) => {
  const keys = Object.keys(theme.aliases[PAPER]).filter(colourRole);
  for (const k of Object.keys(theme.aliases[AMBER]))
    if (colourRole(k) && !keys.includes(k)) keys.push(k);
  const target = (mode, k) => theme.aliases[mode][k];
  const rows = keys
    .filter((k) => [PAPER, AMBER].some((m) => target(m, k) && isRole(target(m, k))))
    .map((k) => [ql(k), ...[PAPER, AMBER].map((m) => (target(m, k) ? ql(target(m, k)) : "-"))]);
  return columns(["Role", "Paper", "Amber"], rows);
};

export const ansiTable = (theme) =>
  columns(
    ["Slot", "Name", "Paper", "Amber"],
    theme.ansi.map((a, i) => [String(i), a.name.replace("-", " "), ql(a[PAPER]), ql(a[AMBER])]),
  );

export const ansiMap = (theme) =>
  columns(
    ["Slot", "Paper", "Amber"],
    theme.ansi.map((a, i) => [
      String(i),
      ...[PAPER, AMBER].map((m) => {
        const t = theme.aliases[m][`ansi.${a.name}`];
        if (!t) throw new Error(`ANSI slot ${i} (${a.name}) has no alias in mode ${m}`);
        return ql(t);
      }),
    ]),
  );

export const base16Map = () =>
  columns(
    ["Slot", "Role"],
    BASE16.map((role, i) => [`base0${i.toString(16).toUpperCase()}`, ql(role)]),
  );

export const iconList = (names) => {
  const bad = names.filter((n) => !/^[a-z0-9]+(-[a-z0-9]+)*$/.test(n));
  if (bad.length) throw new Error(`icon names are not kebab-case: ${bad.join(", ")}`);
  const lines = [];
  for (let i = 0; i < names.length; i += 5) {
    const last = i + 5 >= names.length;
    lines.push(`.Li ${names.slice(i, i + 5).join(" , ")}${last ? " ." : " ,"}`);
  }
  return [`The set has ${names.length} icons:`, ...lines].join("\n");
};

const FLUID = /^clamp\(([^,()]+),([^,()]+),([^,()]+)\)$/;

export const typeScale = (core) => {
  const T = core.typography;
  const rows = Object.entries(T.styles).map(([name, s]) => {
    let size = s.fontSize;
    if (s.fluidSize) {
      const m = FLUID.exec(s.fluidSize);
      if (!m) throw new Error(`type style ${name}: "${s.fluidSize}" is not clamp(min, base, max)`);
      size = `${m[1].trim()} to ${m[3].trim()}`;
    }
    return [ql(name), T[s.family]?.family ?? s.family, String(s.fontWeight), size, String(s.lineHeight)];
  });
  return columns(["Style", "Family", "Weight", "Size", "Line height"], rows);
};

export const spaceScale = (core) =>
  columns(
    ["Token", "Size", `Pixels at ${ROOT_PX}px`],
    Object.entries(core.spacing).map(([k, v]) => [ql(`--space-${k}`), v, px(`--space-${k}`, v)]),
  );

export const zScale = (core) =>
  columns(
    ["Token", "Value"],
    Object.entries(core.zIndex)
      .filter(([, v]) => typeof v === "number")
      .map(([k, v]) => [ql(`--z-${k}`), String(v)]),
  );

// The order is the order of the blocks across design.7, design-maintenance.7 and design-terminal.7; a page keeps its blocks in this order.
export const renderBlocks = ({ core, theme }, icons) => ({
  aliases: aliasList(theme),
  "type-scale": typeScale(core),
  "space-scale": spaceScale(core),
  "z-scale": zScale(core),
  icons: iconList(icons),
  "ansi-table": ansiTable(theme),
  "ansi-map": ansiMap(theme),
  base16: base16Map(),
});

// Parse the markers of a page: { blocks: [{ name, begin, end }], problems }. Lines are 0-based.
// A page that holds any marker line must parse whole; CRLF is rejected.
export const parsePage = (text, file, known) => {
  const problems = [];
  const lines = text.split("\n");
  const blocks = [];
  const order = Object.keys(known);
  let open = null;
  lines.forEach((line, i) => {
    const isBegin = line.startsWith(BEGIN);
    const isEnd = line.startsWith(END);
    if (!isBegin && !isEnd) return;
    const where = `${file}:${i + 1}`;
    if (line.endsWith("\r")) return problems.push(`${where}: CRLF line ending on a marker; use LF`);
    const name = line.slice((isBegin ? BEGIN : END).length);
    if (isBegin) {
      if (open) problems.push(`${where}: BEGIN ${name} inside the block ${open.name}`);
      else if (!Object.hasOwn(known, name)) problems.push(`${where}: unknown generated block "${name}"`);
      else if (blocks.some((b) => b.name === name)) problems.push(`${where}: duplicate block "${name}"`);
      open = { name, begin: i };
    } else if (!open) problems.push(`${where}: END ${name} without BEGIN`);
    else {
      if (open.name !== name) problems.push(`${where}: END ${name} closes the block ${open.name}`);
      else blocks.push({ name, begin: open.begin, end: i });
      open = null;
    }
  });
  if (open) problems.push(`${file}:${open.begin + 1}: block ${open.name} has no END`);
  const idx = blocks.map((b) => order.indexOf(b.name));
  if (!problems.length && idx.some((n, i) => i && n < idx[i - 1]))
    problems.push(`${file}: blocks out of order; expected ${order.join(", ")}`);
  return { blocks, problems };
};

export const hasMarkers = (text) =>
  text.split("\n").some((l) => l.startsWith(BEGIN) || l.startsWith(END));

// The page text with every block body rewritten from `known`.
const rewrite = (text, blocks, known) => {
  const lines = text.split("\n");
  for (const b of [...blocks].reverse())
    lines.splice(b.begin + 1, b.end - b.begin - 1, ...known[b.name].split("\n"));
  return lines.join("\n");
};

// Every *.7 page of `dir` that holds a marker: { page, current, next } or problems. Nothing is
// written; the caller compares or writes. A block missing from every page, or present in two,
// is a problem.
export const planPages = (dir, model) => {
  const names = readdirSync(dir).filter((f) => f.endsWith(".7")).sort();
  const pages = names.map((page) => ({ page, text: readFileSync(join(dir, page), "utf8") }));
  const marked = pages.filter((p) => hasMarkers(p.text));
  if (!marked.length) return { plans: [], problems: [], known: {} };
  const icons = readdirSync(join(dir, "icons"))
    .filter((f) => f.endsWith(".svg"))
    .map((f) => f.slice(0, -4))
    .sort();
  const known = renderBlocks(model, icons);
  const problems = [];
  const plans = [];
  const seen = [];
  for (const { page, text } of marked) {
    const parsed = parsePage(text, page, known);
    problems.push(...parsed.problems);
    if (parsed.problems.length) continue;
    seen.push(...parsed.blocks.map((b) => b.name));
    plans.push({ page, current: text, next: rewrite(text, parsed.blocks, known) });
  }
  if (!problems.length)
    for (const name of Object.keys(known))
      if (seen.filter((n) => n === name).length !== 1)
        problems.push(`generated block "${name}" is not in exactly one page`);
  return { plans, problems, known };
};

// The *.7 pages of `dir` that hold a generated block.
export const markedPages = (dir) =>
  readdirSync(dir)
    .filter((f) => f.endsWith(".7") && hasMarkers(readFileSync(join(dir, f), "utf8")))
    .sort();

const unescape = (v) =>
  v.replaceAll("\\&", "").replaceAll("\\(dq", '"').replaceAll("\\e", "\\");
const mdCell = (c) => {
  const lit = c.startsWith("Ql ") ? c.slice(3) : c.startsWith("Sy ") ? c.slice(3) : c;
  const v = unescape(lit).replaceAll("|", "\\|");
  return c.startsWith("Ql ") ? `\`${v}\`` : c.startsWith("Sy ") ? `**${v}**` : v;
};

// A `.Bl -column` block body as a Markdown table, for renderers that show a column list as code.
export const markdownTable = (body) => {
  const rows = body
    .split("\n")
    .filter((l) => l.startsWith(".It "))
    .map((l) => l.slice(4).split(" Ta ").map(mdCell));
  const sep = rows[0].map(() => "---");
  return [rows[0], sep, ...rows.slice(1)].map((r) => `| ${r.join(" | ")} |`).join("\n");
};

// The page with each column-list block replaced by a placeholder paragraph, and the tables to
// put back after rendering: { source, tables: { placeholder: markdown } }.
export const withTablePlaceholders = (text, file, known) => {
  const { blocks, problems } = parsePage(text, file, known);
  if (problems.length) throw new Error(problems.join("\n"));
  const lines = text.split("\n");
  const tables = {};
  for (const b of [...blocks].reverse()) {
    if (!known[b.name].startsWith(".Bl -column")) continue;
    const key = `GENERATEDTABLE${b.name.replace(/[^a-z]/g, "")}`;
    tables[key] = markdownTable(known[b.name]);
    lines.splice(b.begin, b.end - b.begin + 1, ".Pp", key, ".Pp");
  }
  return { source: lines.join("\n"), tables };
};
