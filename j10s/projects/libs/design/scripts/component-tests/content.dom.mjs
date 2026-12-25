import {
  act,
  assert,
  component,
  equal,
  h,
  key,
  pointer,
  render,
  settle,
  test,
} from "./harness.mjs";

const { Table } = await component("Table");
const { Select } = await component("Select");
const { Checkbox } = await component("Checkbox");
const { RadioGroup } = await component("RadioGroup");
const { Accordion } = await component("Accordion");
const { Navbar } = await component("Navbar");

const columns = [
  { key: "name", label: "Name" },
  { key: "size", label: ["Size ", h("abbr", { key: "u", title: "kilobytes" }, "KB")] },
  { key: "unit", label: [h("span", { key: "a" }, "Unit"), h("abbr", { key: "b" }, "s")] },
  { key: "icon", label: h("span", null, "  ") },
];
const rows = [{ name: "a", size: 1, unit: "x", icon: "" }];

test("Table: data-label text is trimmed, joined at elements, absent when blank", async () => {
  const { container } = await render(h(Table, { columns, rows }));
  const cells = [...container.querySelectorAll("tbody tr > *")];
  equal(cells[1].getAttribute("data-label"), "Size KB", "string + element");
  equal(cells[2].getAttribute("data-label"), "Unit s", "element + element");
  assert(!cells[3].hasAttribute("data-label"), "blank label kept as data-label");
});

test("Table: the first cell is a plain cell unless rowHeader is set", async () => {
  const plain = await render(h(Table, { columns, rows }));
  const first = plain.container.querySelector("tbody tr > *");
  equal(first.tagName, "TD", "default first cell");
  equal(first.getAttribute("role"), "cell", "default role");
  const head = await render(h(Table, { columns, rows, rowHeader: true }));
  const th = head.container.querySelector("tbody tr > *");
  equal(th.tagName, "TH", "rowHeader first cell");
  equal(th.getAttribute("scope"), "row", "scope");
});

test("Table: the scroll region is named by its caption, also a node caption", async () => {
  const caption = h("span", null, "Builds ", h("em", null, "today"));
  const { container } = await render(h(Table, { columns, rows, caption, layout: "scroll" }));
  const region = container.querySelector("[role=region]");
  const cap = container.querySelector("caption");
  assert(cap.id, "caption has no id");
  equal(region.getAttribute("aria-labelledby"), cap.id, "aria-labelledby");
  const bare = await render(h(Table, { columns, rows, layout: "scroll" }));
  const region2 = bare.container.querySelector("[role=region]");
  equal(region2.getAttribute("aria-label"), "table", "fallback");
});

test("Select: a placeholder is selected when no value is given", async () => {
  const { container } = await render(
    h(Select, { label: "pick", placeholder: "choose", options: ["a", "b"] }),
  );
  equal(container.querySelector("select").value, "", "value");
  const set = await render(
    h(Select, { label: "pick", placeholder: "choose", options: ["a", "b"], defaultValue: "b" }),
  );
  equal(set.container.querySelector("select").value, "b", "defaultValue wins");
});

test("Checkbox: indeterminate stays after a click until the parent clears it", async () => {
  const { container, rerender } = await render(
    h(Checkbox, { label: "all", indeterminate: true, onChange: () => {} }),
  );
  const box = container.querySelector("input");
  equal(box.indeterminate, true, "initial");
  await act(() => box.click());
  equal(box.indeterminate, true, "after click");
  await rerender(h(Checkbox, { label: "all", indeterminate: false, onChange: () => {} }));
  equal(box.indeterminate, false, "after the parent clears it");
});

test("RadioGroup: an option's help describes its input", async () => {
  const options = [{ value: "a", label: "A", help: "about a" }, "b"];
  const { container } = await render(h(RadioGroup, { legend: "q", options }));
  const [a, b] = container.querySelectorAll("input");
  const help = container.querySelector(".ds-check__help");
  assert(help.id, "help has no id");
  equal(a.getAttribute("aria-describedby"), help.id, "aria-describedby");
  assert(!b.hasAttribute("aria-describedby"), "option without help is described");
});

test("Accordion: element titles get distinct keys", async () => {
  const items = [
    { title: h("b", null, "one"), content: "1" },
    { title: h("b", null, "two"), content: "2" },
  ];
  const { container } = await render(h(Accordion, { items }));
  equal(container.querySelectorAll("details").length, 2, "items");
});

const openMenu = async () => {
  const links = [{ href: "/a", label: "a" }];
  const { container } = await render(h(Navbar, { brand: "b", links }));
  const menu = container.querySelector("details");
  await act(() => {
    menu.open = true;
  });
  await settle();
  return menu;
};

test("Navbar: Escape closes the open menu and focus returns to its toggle", async () => {
  const menu = await openMenu();
  menu.querySelector("a").focus();
  await key(document.activeElement, "Escape");
  await settle();
  assert(!menu.open, "menu still open");
  equal(document.activeElement, menu.querySelector("summary"), "focus");
});

test("Navbar: a press outside closes the open menu, one inside does not", async () => {
  const menu = await openMenu();
  await pointer(menu.querySelector("a"), "pointerdown", 0, 0);
  assert(menu.open, "closed by a press inside");
  await pointer(document.body, "pointerdown", 0, 0);
  await settle();
  assert(!menu.open, "menu still open");
});
