import { join } from "node:path";
import { assert, component, equal, h, render, root, test } from "./harness.mjs";

const { Link } = await component("Link");
const { Quote } = await component("Quote");
const { Footer } = await component("Footer");
const { SkipLink, SrOnly } = await component("SkipLink");
const { Figure, Sidenote } = await component("Figure");
const { Field } = await component("Field");
const { StatusBadge } = await component("StatusBadge");
const { ProjectCard } = await component("ProjectCard");
const { Callout } = await component("Callout");

test("Link: external opens safely and ends with the arrow icon", async () => {
  const { container } = await render(h(Link, { href: "https://x.test", external: true }, "Src"));
  const a = container.querySelector("a.ds-link");
  equal(a.getAttribute("rel"), "noopener noreferrer", "rel");
  equal(a.getAttribute("target"), "_blank", "target");
  assert(a.querySelector(".ds-link__icon"), "icon");
});

test("Quote, Footer, SkipLink, Figure render their landmarks", async () => {
  const { container } = await render(
    h("div", null,
      h(SkipLink, null),
      h(SrOnly, null, "hidden"),
      h(Quote, { cite: "Rams" }, h("p", null, "Less")),
      h(Figure, { label: "Fig. 1", caption: "Bars" }, h("svg")),
      h(Sidenote, null, "Aside"),
      h(Footer, { name: "Me" }, "links"),
    ),
  );
  equal(container.querySelector("a.ds-skip").getAttribute("href"), "#main", "skip href");
  equal(container.querySelector("blockquote.ds-quote > footer").textContent, "Rams", "cite");
  equal(container.querySelector("figure > figcaption b").textContent, "Fig. 1", "label");
  assert(container.querySelector(".ds-sidenote[role=note]"), "sidenote");
  assert(container.querySelector("footer.ds-footer .ds-mark"), "mark");
});

test("StatusBadge: renders nothing without a status", async () => {
  const { container } = await render(
    h("div", null, h(StatusBadge, null), h(ProjectCard, { title: "T" })),
  );
  assert(!container.querySelector(".ds-status"), "badge without a status");
  const marked = await render(h(StatusBadge, { status: "archived" }));
  equal(marked.container.querySelector(".ds-status--archived").textContent, "archived", "word");
});

test("Callout: no heading without a label", async () => {
  const bare = await render(h(Callout, null, "body"));
  assert(!bare.container.querySelector(".ds-callout__label"), "heading without a label");
  const named = await render(h(Callout, { label: "colophon" }, "body"));
  equal(named.container.querySelector("h3.ds-callout__label").textContent, "colophon", "label");
});

test("Field: label pairing, help wiring and the textarea branch", async () => {
  const { container } = await render(
    h("div", null,
      h(Field, { type: "textarea", label: "Msg", error: "Required" }),
      h(Field, { type: "file", label: "File" })),
  );
  const ta = container.querySelector("textarea");
  assert(ta.className.includes("ds-input--textarea"), "textarea class");
  equal(ta.getAttribute("aria-invalid"), "true", "invalid");
  assert(container.querySelector(`#${CSS.escape(ta.getAttribute("aria-describedby"))}`), "help id");
  equal(container.querySelector("input").type, "file", "file type");
});

// Fresh module per test: the helper reads the page attributes at import.
let n = 0;
async function runtime() {
  return import(join(root, "runtime", "mode.js") + `?t=${++n}`);
}
function reset() {
  const el = document.documentElement;
  for (const a of ["data-mode", "data-contrast", "data-density"]) el.removeAttribute(a);
  el.style.colorScheme = "";
  localStorage.clear();
}

test("mode: set, toggle and system write data-mode, never an inline colorScheme", async () => {
  reset();
  const { mode } = await runtime();
  mode.set("dark");
  equal(document.documentElement.getAttribute("data-mode"), "dark", "attr");
  equal(document.documentElement.style.colorScheme, "", "no inline colorScheme");
  mode.toggle();
  equal(mode.get(), "light", "toggled");
  equal(localStorage.getItem("jylhis-mode"), "light", "stored");
  mode.set("system");
  equal(localStorage.getItem("jylhis-mode"), null, "forgotten");
  reset();
});

test("mode: a page-set attribute is kept until set()", async () => {
  reset();
  document.documentElement.setAttribute("data-mode", "dark");
  localStorage.setItem("jylhis-mode", "light");
  const { mode } = await runtime();
  equal(document.documentElement.getAttribute("data-mode"), "dark", "kept");
  equal(mode.get(), "dark", "get");
  mode.set("light");
  equal(document.documentElement.getAttribute("data-mode"), "light", "overridden by set");
  reset();
});

test("contrast and density write and remove their attributes", async () => {
  reset();
  const { contrast, density } = await runtime();
  contrast.set("more");
  equal(document.documentElement.getAttribute("data-contrast"), "more", "more");
  contrast.set("system");
  assert(!document.documentElement.hasAttribute("data-contrast"), "removed");
  density.set("compact");
  equal(document.documentElement.getAttribute("data-density"), "compact", "compact");
  density.set("default");
  assert(!document.documentElement.hasAttribute("data-density"), "default removes");
  reset();
});
