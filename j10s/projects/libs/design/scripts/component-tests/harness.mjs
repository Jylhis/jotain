// Shared helpers for scripts/test-components.mjs: a test registry, a React
// root in happy-dom, event shorthands, a minimal popover API and CSS lookups.
import { readFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { createRoot } from "react-dom/client";

export const tests = [];
const h = globalThis.React.createElement;
export { h };
export const act = (fn) => globalThis.React.act(fn);

export const root = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
export const component = (name) => import(join(root, "components", name, `${name}.jsx`));
export const css = (file) => readFileSync(join(root, file), "utf8");

// Each test runs on a clean body and fails on any React warning or on an
// error thrown in an event handler (React passes those to reportError).
export function test(name, fn) {
  tests.push({
    name,
    fn: async () => {
      const errors = [];
      const orig = console.error;
      console.error = (...a) => errors.push(a.map(String).join(" "));
      const onError = (e) => errors.push(String(e.error ?? e.message));
      window.addEventListener("error", onError);
      globalThis.dsReportError = (e) => errors.push(String(e?.stack ?? e));
      try {
        await fn();
      } finally {
        window.removeEventListener("error", onError);
        globalThis.dsReportError = null;
        console.error = orig;
        for (const r of mounted.splice(0)) await act(() => r.unmount());
        document.body.innerHTML = "";
      }
      if (errors.length) throw new Error(`console.error: ${errors[0]}`);
    },
  });
}

const mounted = [];
export async function render(element) {
  const container = document.createElement("div");
  document.body.append(container);
  const r = createRoot(container);
  mounted.push(r);
  await act(() => r.render(element));
  return { container, rerender: (el) => act(() => r.render(el)) };
}

export function assert(cond, msg) {
  if (!cond) throw new Error(msg);
}
export function equal(got, want, msg) {
  if (got !== want)
    throw new Error(`${msg}: got ${JSON.stringify(got)}, want ${JSON.stringify(want)}`);
}

export const key = (el, k, init = {}) =>
  act(() => {
    const init_ = { key: k, bubbles: true, cancelable: true, ...init };
    el.dispatchEvent(new KeyboardEvent("keydown", init_));
  });
export const pointer = (el, type, x, y) =>
  act(() => {
    const E = type === "click" ? MouseEvent : PointerEvent;
    el.dispatchEvent(new E(type, { bubbles: true, cancelable: true, clientX: x, clientY: y }));
  });
export const fire = (el, event) => act(() => el.dispatchEvent(event));
// Let queued events (happy-dom fires details toggle in a task) reach React.
export const settle = () => act(() => new Promise((r) => setTimeout(r, 0)));

// happy-dom has no popover API: show/hide/toggle with a toggle event and a
// :popover-open match, enough for the components' own logic.
const openSet = new WeakSet();
export const calls = { toggle: 0 };
// With defer.on a popover is open at once but its toggle event waits, as in a browser.
export const defer = { on: false, queue: [] };
function setOpen(el, open) {
  if (openSet.has(el) === open) return;
  if (open) openSet.add(el);
  else openSet.delete(el);
  const e = new Event("toggle");
  e.newState = open ? "open" : "closed";
  if (defer.on) defer.queue.push(() => el.dispatchEvent(e));
  else el.dispatchEvent(e);
}
const P = HTMLElement.prototype;
P.showPopover = function () {
  setOpen(this, true);
};
P.hidePopover = function () {
  setOpen(this, false);
};
P.togglePopover = function () {
  calls.toggle++;
  setOpen(this, !openSet.has(this));
};
const matches = Element.prototype.matches;
Element.prototype.matches = function (sel) {
  if (sel === ":popover-open") return openSet.has(this);
  return matches.call(this, sel);
};
export const isOpen = (el) => openSet.has(el);

// The index of the `}` that closes the `{` at `open`. Comments and strings are skipped, so a
// brace inside either is not counted; input that ends before the brace closes throws.
function closingBrace(text, open) {
  let depth = 0;
  for (let i = open; i < text.length; i++) {
    const c = text[i];
    if (c === "/" && text[i + 1] === "*") {
      const end = text.indexOf("*/", i + 2);
      if (end < 0) break;
      i = end + 1;
    } else if (c === '"' || c === "'") {
      for (i++; i < text.length && text[i] !== c; i++) if (text[i] === "\\") i++;
    } else if (c === "{") depth++;
    else if (c === "}" && --depth === 0) return i;
  }
  throw new Error(`no closing brace for the block at offset ${open}`);
}

// Combine declarations when a selector has separate frame and layout rules.
export function rule(text, selector) {
  const esc = selector.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
  const starts = [...text.matchAll(new RegExp(`(?:^|\\n)${esc}\\s*\\{`, "g"))];
  if (!starts.length) throw new Error(`no rule for ${selector}`);
  return starts
    .map((m) => {
      const open = m.index + m[0].length - 1;
      return text.slice(open + 1, closingBrace(text, open));
    })
    .join("\n");
}

// The bodies of every at-rule that starts with `header`, found by balanced braces. A missing
// header throws, so a reader cannot scan from -1 or into a later block; an occurrence that is not
// followed by its own `{` (a longer header, a mention in a comment) is not a block. Bodies are
// dedented by one level, so rule() finds their selectors.
export function blocks(text, header) {
  const out = [];
  for (let at = text.indexOf(header); at >= 0; at = text.indexOf(header, at + 1)) {
    const rest = text.slice(at + header.length);
    const gap = rest.match(/^\s*\{/);
    if (!gap) continue;
    const open = at + header.length + gap[0].length - 1;
    out.push(text.slice(open + 1, closingBrace(text, open)).replace(/\n  /g, "\n"));
  }
  if (!out.length) throw new Error(`no ${header} block`);
  return out;
}
