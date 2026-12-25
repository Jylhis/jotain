#!/usr/bin/env -S bun run
// Token guard: fails when consumer CSS, Astro, HTML or JSX/TSX under the given
// directories uses a design token (--color-*, --font-*, --type-scale-*, --space-*)
// that no definition in scope provides. See "Token guard" in design(7).
//
// A use is defined when one of these holds:
//   1. the generated tokens (tokens.css, density.css) define it;
//   2. a stylesheet the file @imports or links defines it;
//   3. the same file defines it earlier: a definition in a top-level rule or in
//      markup holds from there to the end of the file, a definition in a nested
//      block holds inside that block only.
// Usage: check-tokens.ts [--tokens CSS]... [--defs CSS]... [--allow NAME=REASON]... DIR...
//   --tokens CSS  use this stylesheet instead of the generated tokens (fast, for tests)
//   --defs CSS    also count this stylesheet's definitions as global (app-level aliases)
//   --allow N=WHY accept token N anywhere, with a mandatory reason
import { existsSync, mkdtempSync, readdirSync, readFileSync, rmSync, statSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";

// A name that continues into a template placeholder (`var(--space-${gap})`) is built at runtime
// and cannot be checked, so it is not a use.
const USE = /var\(\s*(--(?:color|font|type-scale|space)-[A-Za-z0-9-]*)(?![A-Za-z0-9-]|\$\{)/g;
const DEF = /(--[A-Za-z0-9-]+)["']?\s*:/g;
const FILES = /\.(css|astro|html|tsx|jsx)$/;
const SKIP = new Set(["node_modules", "dist", ".astro", ".git", "vendor"]);
const TRANSPARENT = /^@(media|supports|layer|container|scope|document)\b/;

type Event = { pos: number; kind: "use" | "def"; name: string };
type Block = { start: number; end: number; top: boolean };

const COMMENTS = /\/\*[\s\S]*?\*\/|<!--[\s\S]*?-->/g;
// Classes removed from the system, as whole class names: a use is always a failure.
const REMOVED = /(?<![\w-])(?:ds-syn-[a-z0-9-]+|ds-btn--secondary)(?![\w-])/g;

export function blank(text: string, re: RegExp): string {
  return text.replace(re, (m) => m.replace(/[^\n]/g, " "));
}

// Comments blanked. An HTML comment inside <script> or <style> is text of that block.
function uncomment(text: string): string {
  // The leftmost match wins, so a comment that mentions <script> never opens a block.
  const code = [...text.matchAll(/<!--[\s\S]*?-->|<(script|style)\b[^>]*>[\s\S]*?<\/\1>/gi)]
    .filter((m) => m[1])
    .map((m) => [m.index!, m.index! + m[0].length]);
  return text.replace(COMMENTS, (m, at: number) =>
    m.startsWith("<!--") && code.some(([a, b]) => at > a! && at < b!)
      ? m
      : m.replace(/[^\n]/g, " "),
  );
}

export function defsOf(text: string): Set<string> {
  return new Set([...uncomment(text).matchAll(DEF)].map((m) => m[1]!));
}

/** Uses of removed `.ds-*` classes in one file: [line, class]. */
export function removedClasses(text: string): [number, string][] {
  const clean = uncomment(text);
  return [...clean.matchAll(REMOVED)].map((m) => [
    clean.slice(0, m.index).split("\n").length,
    m[0],
  ]);
}

/** Ranges of text that is CSS: the whole file, or the <style> bodies of markup. */
function cssRanges(file: string, text: string): [number, number][] {
  if (file.endsWith(".css")) return [[0, text.length]];
  const out: [number, number][] = [];
  for (const m of text.matchAll(/<style\b[^>]*>([\s\S]*?)<\/style>/g)) {
    out.push([m.index! + m[0].indexOf(m[1]!), m.index! + m[0].indexOf(m[1]!) + m[1]!.length]);
  }
  return out;
}

/** Brace blocks of the CSS in [from, to): at-rules that only wrap rules are transparent. */
export function blocks(text: string, from: number, to: number): Block[] {
  const out: Block[] = [];
  const open: { start: number; at: boolean; rules: number }[] = [];
  let prelude = from;
  for (let i = from; i < to; i++) {
    const c = text[i];
    if (c === '"' || c === "'") {
      for (i++; i < to && text[i] !== c; i++) if (text[i] === "\\") i++;
    } else if (c === "{") {
      const head = text.slice(prelude, i).trim();
      const at = TRANSPARENT.test(head);
      const rules = open.length ? open[open.length - 1]!.rules + (at ? 0 : 1) : at ? 0 : 1;
      open.push({ start: i, at, rules });
      prelude = i + 1;
    } else if (c === "}") {
      const b = open.pop();
      if (b && !b.at) out.push({ start: b.start, end: i, top: b.rules === 1 });
      prelude = i + 1;
    } else if (c === ";") {
      prelude = i + 1;
    }
  }
  return out;
}

/** Stylesheets a file pulls in by relative path: CSS @import and <link href>. */
export function linked(file: string, text: string): string[] {
  const refs = [
    ...text.matchAll(/@import\s+(?:url\(\s*)?["']?([^"')\s;]+)/g),
    ...text.matchAll(/<link\b[^>]*\bhref=["']([^"']+\.css)["']/g),
  ].map((m) => m[1]!);
  return refs
    .filter((r) => !/^(https?:|\/\/|data:)/.test(r))
    .map((r) => (r.startsWith("/") ? r : resolve(dirname(file), r)))
    .filter((p) => existsSync(p) && statSync(p).isFile());
}

/** Undefined-token reports for one file: [line, token]. */
export function scan(
  file: string,
  text: string,
  global: Set<string>,
  imported: Set<string>,
): [number, string][] {
  const clean = uncomment(text);
  const ranges = cssRanges(file, clean);
  const bs = ranges.flatMap(([a, b]) => blocks(clean, a, b));
  const events: Event[] = [
    ...[...clean.matchAll(DEF)].map((m) => ({ pos: m.index!, kind: "def" as const, name: m[1]! })),
    ...[...clean.matchAll(USE)].map((m) => ({ pos: m.index!, kind: "use" as const, name: m[1]! })),
  ].sort((a, b) => a.pos - b.pos || (a.kind === "def" ? -1 : 1));

  const fileWide = new Set<string>();
  const scoped: { name: string; block: Block }[] = [];
  const bad: [number, string][] = [];
  for (const e of events) {
    const inner = bs
      .filter((b) => b.start < e.pos && e.pos < b.end)
      .sort((x, y) => y.start - x.start);
    if (e.kind === "def") {
      const mine = inner[0];
      if (!mine || mine.top) fileWide.add(e.name);
      if (mine && !mine.top) scoped.push({ name: e.name, block: mine });
      continue;
    }
    const ok =
      global.has(e.name) ||
      imported.has(e.name) ||
      fileWide.has(e.name) ||
      scoped.some((s) => s.name === e.name && inner.includes(s.block));
    if (!ok) bad.push([clean.slice(0, e.pos).split("\n").length, e.name]);
  }
  return bad;
}

function walk(dir: string): string[] {
  return readdirSync(dir, { withFileTypes: true }).flatMap((d) => {
    if (SKIP.has(d.name)) return [];
    const p = join(dir, d.name);
    return d.isDirectory() ? walk(p) : FILES.test(d.name) ? [p] : [];
  });
}

class TokenGenerationError extends Error {}

export function generatedTokens(): string[] {
  const out = mkdtempSync(join(tmpdir(), "check-tokens-"));
  try {
    const gen = join(import.meta.dir, "generate.mjs");
    const r = Bun.spawnSync(["bun", gen, "--out", out], {
      cwd: dirname(import.meta.dir),
      stdout: "ignore",
      stderr: "pipe",
    });
    if (r.exitCode !== 0) throw new TokenGenerationError(r.stderr.toString());
    return readdirSync(out)
      .filter((f) => f.endsWith(".css"))
      .map((f) => readFileSync(join(out, f), "utf8"));
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
}

function main(argv: string[]): number {
  const tokens: string[] = [];
  const extra: string[] = [];
  const allow = new Map<string, string>();
  const dirs: string[] = [];
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i]!;
    if (a === "--tokens") tokens.push(readFileSync(argv[++i] ?? "", "utf8"));
    else if (a === "--defs") extra.push(readFileSync(argv[++i] ?? "", "utf8"));
    else if (a === "--allow") {
      const [name, ...why] = (argv[++i] ?? "").split("=");
      if (!name || why.join("=").trim() === "") {
        console.error("--allow needs NAME=REASON");
        return 2;
      }
      allow.set(name, why.join("="));
    } else if (a.startsWith("-")) {
      console.error(`unknown option ${a}`);
      return 2;
    } else dirs.push(a);
  }
  if (dirs.length === 0) {
    console.error("usage: check-tokens.ts [--tokens CSS] [--defs CSS] [--allow N=WHY] DIR...");
    return 2;
  }
  let generated: string[] = [];
  if (!tokens.length) {
    try {
      generated = generatedTokens();
    } catch (e) {
      if (!(e instanceof TokenGenerationError)) throw e;
      console.error(`token generation failed:\n${e.message}`);
      return 2;
    }
  }
  const sheets = [...(tokens.length ? tokens : generated), ...extra];
  const global = new Set(sheets.flatMap((t) => [...defsOf(t)]));
  if (global.size === 0) {
    console.error("no tokens found");
    return 2;
  }
  let bad = 0;
  for (const dir of dirs) {
    if (!dir || !existsSync(dir) || !statSync(dir).isDirectory()) {
      console.error(`check-tokens: no such directory: ${dir}`);
      return 2;
    }
    for (const file of walk(dir)) {
      const text = readFileSync(file, "utf8");
      const sheets = linked(file, text).map((p) => readFileSync(p, "utf8"));
      const imported = new Set(sheets.flatMap((t) => [...defsOf(t)]));
      for (const [line, name] of removedClasses(text)) {
        console.log(`${file}:${line}: removed class ${name}`);
        bad++;
      }
      for (const [line, name] of scan(file, text, global, imported)) {
        if (allow.has(name)) continue;
        console.log(`${file}:${line}: undefined token ${name}`);
        bad++;
      }
    }
  }
  return bad > 0 ? 1 : 0;
}

if (import.meta.main) process.exit(main(process.argv.slice(2)));
