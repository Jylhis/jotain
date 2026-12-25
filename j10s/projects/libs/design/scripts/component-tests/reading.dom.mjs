import { assert, component, css, equal, h, render, rule, test } from "./harness.mjs";

const { Figure, Sidenote, SidenoteRef } = await component("Figure");
const { SectionHead } = await component("SectionHead");
const { Rows, Row } = await component("Rows");
const { Reading, ReadingMargin } = await component("Reading");

test("Sidenote: the number renders as a numeral, with role note and data-n", async () => {
  const { container } = await render(h(Sidenote, { number: 3 }, "Text"));
  const aside = container.querySelector("span.ds-sidenote");
  equal(aside.getAttribute("role"), "note", "role");
  equal(aside.getAttribute("data-n"), "3", "data-n");
  equal(aside.querySelector(".ds-sidenote__n").textContent, "3", "numeral");
  const bare = await render(h(Sidenote, null, "Text"));
  assert(!bare.container.querySelector(".ds-sidenote__n"), "numeral without number");
});

test("Sidenote: inside a paragraph it stays inside it, and `as` changes the element", async () => {
  const note = h(Sidenote, { number: 1 }, "Note");
  const { container } = await render(h("p", null, "Text", note, " more"));
  equal(container.querySelectorAll("p").length, 1, "one paragraph");
  assert(container.querySelector("p > .ds-sidenote"), "note inside the paragraph");
  assert(!container.querySelector("aside"), "no aside by default");
  const as = await render(h(Sidenote, { as: "aside" }, "x"));
  assert(as.container.querySelector("aside.ds-sidenote"), "as=aside");
  const components = css("components/components.css");
  assert(rule(components, ".ds-sidenote").includes("display: block"), "sidenote is a block");
});

test("SidenoteRef: a superscript, linked when href is set", async () => {
  const { container } = await render(h(SidenoteRef, { number: 2, href: "#n2" }));
  equal(container.querySelector("sup.ds-sidenote__ref a").getAttribute("href"), "#n2", "href");
});

test("Figure: width sets the modifier and number renders .ds-figure__n", async () => {
  for (const w of ["margin", "wide", "full"]) {
    const { container } = await render(h(Figure, { width: w, number: 1, caption: "c" }, "x"));
    assert(container.querySelector("figure").classList.contains("ds-figure--" + w), w);
    equal(container.querySelector(".ds-figure__n").textContent, "Fig. 1.", "number " + w);
  }
  const plain = await render(h(Figure, { width: "bogus", caption: "c" }, "x"));
  equal(plain.container.querySelector("figure").className, "ds-figure", "unknown width");
});

test("SectionHead: numeral and heading level", async () => {
  const { container } = await render(h(SectionHead, { number: "01", as: "h3" }, "Method"));
  const head = container.querySelector("h3.ds-section-head");
  equal(head.querySelector(".ds-section-head__n").textContent, "01", "numeral");
  equal(head.querySelector(".ds-section-head__title").textContent, "Method", "title");
  const dflt = await render(h(SectionHead, null, "T"));
  assert(dflt.container.querySelector("h2.ds-section-head"), "default h2");
});

test("Rows: links, blurb, meta and the ledger date", async () => {
  const rows = h(Rows, { variant: "ledger" },
    h(Row, { title: "A", blurb: "b", meta: "m", date: "2026-01-02", href: "#a" }),
    h(Row, { title: "B" }));
  const { container } = await render(rows);
  assert(container.querySelector("ul.ds-rows.ds-ledger"), "ledger list");
  const link = container.querySelector("a.ds-row__link");
  equal(link.getAttribute("href"), "#a", "href");
  equal(link.querySelector(".ds-row__meta").textContent, "m", "meta");
  equal(link.querySelector(".ds-row__date").textContent, "2026-01-02", "date");
  assert(!container.querySelectorAll(".ds-row")[1].querySelector("a"), "plain row has no link");
});

test("Rows: a ledger row without a date keeps explicit columns", async () => {
  const { container } = await render(h(Rows, { variant: "ledger" }, h(Row, { title: "B" })));
  assert(!container.querySelector(".ds-row__date"), "no date element");
  equal(container.querySelector(".ds-row__main").textContent, "B", "title in main");
  const components = css("components/components.css");
  const cols = { ".ds-ledger .ds-row__date": 1, ".ds-ledger .ds-row__main": 2,
    ".ds-ledger .ds-row__meta": 3 };
  for (const [sel, n] of Object.entries(cols)) {
    assert(rule(components, sel).includes(`grid-column: ${n}`), `${sel} column ${n}`);
  }
});

test("Rows: a plain list does not render a date", async () => {
  const { container } = await render(h(Rows, null, h(Row, { title: "A", date: "2026-01-02" })));
  assert(container.querySelector("ul.ds-rows:not(.ds-ledger)"), "plain list");
  assert(!container.querySelector(".ds-row__date"), "date rendered outside a ledger");
  const ledger = await render(h(Rows, { variant: "ledger" }, h(Row, { title: "A", date: "d" })));
  equal(ledger.container.querySelectorAll("time.ds-row__date").length, 1, "ledger date");
});

test("SectionHead: the face does not depend on .ds-prose", () => {
  const head = rule(css("components/components.css"), ".ds-section-head");
  for (const d of ["font-family: var(--font-heading)", "font-style: normal"]) {
    assert(head.includes(d), `missing ${d}`);
  }
});

test("Reading: renders the grid element, and ReadingMargin its margin class", async () => {
  const tree = h(Reading, { as: "article", className: "x" },
    h("p", null, "x"), h(ReadingMargin, { as: "aside" }, "m"));
  const { container } = await render(tree);
  const grid = container.querySelector("article");
  assert(grid.classList.contains("ds-reading") && grid.classList.contains("x"), "grid classes");
  const margin = grid.querySelector("aside");
  equal(margin.className, "ds-reading__margin", "margin class");
  equal(margin.parentElement, grid, "margin is a grid child");
});
