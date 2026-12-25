import { act, assert, blocks, component, css, equal, h, key, render, rule, test } from "./harness.mjs";

const { Navbar } = await component("Navbar");
const { IndexPanel, IndexButton, useIndexHotkey } = await component("IndexPanel");
const { Rail } = await component("Rail");

const links = [
  { href: "#a", label: "Work" },
  { href: "#b", label: "Notes" },
  { href: "#c", label: "About", number: "07" },
];
const cols = (extra = {}) => h(Navbar, { variant: "columns", links, current: "#b", ...extra });

test("Navbar columns: numerals, labels and aria-current", async () => {
  const { container } = await render(cols({ name: "Jylhis", tagline: "design" }));
  const nums = [...container.querySelectorAll(".ds-navbar__num")].map((n) => n.textContent);
  equal(nums.join(","), "01,02,07", "numerals");
  const current = container.querySelectorAll("[aria-current=page]");
  equal(current.length, 1, "current count");
  equal(current[0].getAttribute("href"), "#b", "current href");
  assert(container.querySelector(".ds-navbar__role"), "role line");
  assert(!container.querySelector(".is-compact"), "not compact");
});

test("Navbar columns: compact swaps the columns for the breadcrumb", async () => {
  const items = [{ label: "Home", href: "/" }, { label: "Notes" }];
  const { container } = await render(cols({ compact: true, breadcrumb: items }));
  assert(container.querySelector(".ds-navbar.is-compact"), "is-compact");
  assert(!container.querySelector(".ds-navbar__cols"), "columns still rendered");
  assert(container.querySelector(".ds-navbar__crumbs .ds-breadcrumb"), "breadcrumb slot");
});

test("Navbar: the default variant keeps its links", async () => {
  const { container } = await render(h(Navbar, { links, current: "#a" }));
  assert(container.querySelector(".ds-navbar__links"), "links list");
  assert(!container.querySelector(".ds-navbar--columns"), "no columns");
});

test("Navbar: the default variant keeps columns-only props off the DOM", async () => {
  const props = { name: "N", tagline: "t", compact: true, breadcrumb: [{ label: "A" }] };
  const { container } = await render(h(Navbar, { links, ...props }));
  const header = container.querySelector("header");
  for (const a of ["name", "tagline", "compact", "breadcrumb"]) {
    assert(!header.hasAttribute(a), `${a} attribute reached the DOM`);
  }
});

const items = [
  { href: "#0", number: "00", title: "Home", meta: "now" },
  { href: "#1", number: "01", title: "Work", current: true },
  { href: "#2", number: "02", title: "Notes" },
];
const panel = (open, onClose = () => {}) =>
  h(IndexPanel, { open, onClose, items, footer: h("span", null, "foot"), id: "ix" });

test("IndexPanel: closed holds nothing interactive", async () => {
  const { container } = await render(panel(false));
  const dlg = container.querySelector("dialog");
  assert(!dlg.open, "open while closed");
  assert(!dlg.hasAttribute("open"), "open attribute while closed");
  const dialogCss = rule(css("components/components.css"), ".ds-index");
  assert(!/display:/.test(dialogCss), "display on the dialog would show it while closed");
});

test("IndexPanel: clicking a row closes the dialog, calls onClose and onNavigate", async () => {
  let closed = 0;
  const seen = [];
  const onNavigate = (href, it, e) => {
    seen.push(href + "|" + it.href);
    e.preventDefault();
  };
  const tree = h(IndexPanel, { open: true, onClose: () => closed++, items, onNavigate });
  const { container } = await render(tree);
  const dlg = container.querySelector("dialog");
  await act(() => dlg.querySelectorAll(".ds-index__row")[2].click());
  equal(closed, 1, "onClose calls");
  assert(!dlg.open, "dialog still open");
  equal(seen.join(","), "#2|#2", "onNavigate href and item");
});

test("IndexPanel: open is a modal dialog with rows and a footer", async () => {
  const { container } = await render(panel(true));
  const dlg = container.querySelector("dialog");
  assert(dlg.open, "not open");
  equal(dlg.getAttribute("aria-label"), "Index", "label");
  equal(dlg.querySelectorAll(".ds-index__row").length, 3, "rows");
  equal(dlg.querySelector("[aria-current=page]").getAttribute("href"), "#1", "current row");
  assert(dlg.querySelector(".ds-index__footer"), "footer");
});

test("IndexPanel: Escape calls onClose once", async () => {
  let closed = 0;
  const { container } = await render(panel(true, () => closed++));
  const dlg = container.querySelector("dialog");
  await key(dlg.querySelector(".ds-index__row"), "Escape");
  equal(closed, 1, "onClose calls");
  assert(!dlg.open, "still open");
});

test("IndexPanel: arrows, Home and End move focus between rows", async () => {
  const { container } = await render(panel(true));
  const rows = [...container.querySelectorAll(".ds-index__row")];
  equal(document.activeElement, rows[1], "starts on the current row");
  await key(rows[1], "ArrowDown");
  equal(document.activeElement, rows[2], "ArrowDown");
  await key(rows[2], "ArrowUp");
  equal(document.activeElement, rows[1], "ArrowUp");
  await key(rows[1], "Home");
  equal(document.activeElement, rows[0], "Home");
  await key(rows[0], "End");
  equal(document.activeElement, rows[2], "End");
});

test("IndexButton: aria-expanded, aria-controls and the key hint", async () => {
  const { container } = await render(h(IndexButton, { open: true, controls: "ix" }));
  const b = container.querySelector("button");
  equal(b.getAttribute("aria-expanded"), "true", "expanded");
  equal(b.getAttribute("aria-controls"), "ix", "controls");
  equal(b.querySelector("kbd").textContent, "i", "hint");
});

function Hotkey({ onKey }) {
  useIndexHotkey(onKey);
  return h("div", null, h("input", { id: "f" }), h("div", { id: "ce", contentEditable: "true" }));
}

test("useIndexHotkey: i fires, typing in a field or modified keys do not", async () => {
  let n = 0;
  const { container } = await render(h(Hotkey, { onKey: () => n++ }));
  await key(document.body, "i");
  equal(n, 1, "on body");
  await key(container.querySelector("#f"), "i");
  equal(n, 1, "in input");
  await key(container.querySelector("#ce"), "i");
  equal(n, 1, "in contenteditable");
  await key(document.body, "i", { metaKey: true });
  equal(n, 1, "with meta");
  await key(document.body, "i", { repeat: true });
  equal(n, 1, "with a held key");
  await key(document.body, "i", { isComposing: true });
  equal(n, 1, "during composition");
});

test("useIndexHotkey: the listener is removed on unmount", async () => {
  let n = 0;
  const { rerender } = await render(h(Hotkey, { onKey: () => n++ }));
  await key(document.body, "i");
  equal(n, 1, "while mounted");
  await rerender(h("div"));
  await key(document.body, "i");
  equal(n, 1, "after unmount");
});

const railItems = [
  { id: "s1", label: "Intro" },
  { id: "s2", label: "Method" },
];
const has = (decls, d) => assert(decls.includes(d), `missing "${d}" in: ${decls.trim()}`);
const rail = (p = {}) => h(Rail, { items: railItems, activeId: "s2", progress: 0.4, ...p });

test("Rail: marks the active item and sets --p", async () => {
  const { container } = await render(rail());
  const cur = container.querySelectorAll("[aria-current=location]");
  equal(cur.length, 1, "current count");
  equal(cur[0].getAttribute("href"), "#s2", "current href");
  equal(container.querySelector("nav").style.getPropertyValue("--p"), "0.4", "--p");
  equal(container.querySelector("nav").getAttribute("aria-label"), "On this page", "label");
});

test("Rail: --p is clamped to 0..1", async () => {
  const { container } = await render(rail({ progress: 3 }));
  equal(container.querySelector("nav").style.getPropertyValue("--p"), "1", "--p");
});

test("Rail: the strip button toggles aria-expanded", async () => {
  const { container } = await render(rail());
  const b = container.querySelector(".ds-rail__toggle");
  equal(b.getAttribute("aria-expanded"), "false", "initial");
  equal(b.querySelector(".ds-rail__num").textContent, "02", "strip numeral");
  await act(() => b.click());
  equal(b.getAttribute("aria-expanded"), "true", "after click");
  assert(container.querySelector(".ds-rail.is-open"), "is-open");
  await act(() => b.click());
  equal(b.getAttribute("aria-expanded"), "false", "after second click");
});

test("Rail: a click on an item in the open list closes it and calls onNavigate", async () => {
  const seen = [];
  const onNavigate = (id) => seen.push(id);
  const { container } = await render(rail({ onNavigate }));
  const b = container.querySelector(".ds-rail__toggle");
  await act(() => b.click());
  assert(container.querySelector(".ds-rail.is-open"), "opened");
  await act(() => container.querySelectorAll(".ds-rail__link")[0].click());
  equal(seen.join(","), "s1", "onNavigate id");
  equal(b.getAttribute("aria-expanded"), "false", "closed");
  assert(!container.querySelector(".ds-rail.is-open"), "is-open removed");
});

test("Rail CSS: without hover the labels show at rest and the grid reserves the rail", () => {
  const text = css("components/components.css");
  const [block] = blocks(text, "@media (hover: none) and (min-width: 53.75em)");
  has(rule(block, ".ds-rail__label"), "opacity: 1");
  has(rule(block, ".ds-rail,\n.ds-rail:dir(rtl)"), "clip-path: none");
  has(rule(block, ".ds-reading--rail,\n.ds-reading:has(.ds-rail)"), "[full-start] var(--layout-rail)");
});

const { Pagination } = await component("Pagination");

test("Pagination: pages and gaps are direct children of the nav and keep their node on rerender", async () => {
  const { container, rerender } = await render(h(Pagination, { page: 4, pageCount: 12 }));
  const nav = container.querySelector(".ds-pager");
  assert(nav.querySelector(".ds-pager > .ds-pager__gap") && !nav.querySelector(".ds-pager__group"), "wrapped");
  const link = nav.querySelector("a[aria-label='page 5']");
  assert(link, "page 5 link");
  await rerender(h(Pagination, { page: 4, pageCount: 12, className: "x" }));
  assert(container.querySelector("a[aria-label='page 5']") === link, "link node was replaced");
});
