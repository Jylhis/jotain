import { assert, component, equal, h, render, test } from "./harness.mjs";

const mods = {};
for (const n of [
  "Button", "Accordion", "Tabs", "Modal", "Drawer", "Progress", "Pagination", "SkipLink",
  "Table", "Select", "Navbar", "Stack", "Grid", "Slider", "Switch",
]) Object.assign(mods, await component(n));

const cases = [
  ["Button", { variant: "primary" }, "button.ds-btn--primary"],
  ["Button", { variant: "search" }, "button.ds-btn--search"],
  ["Accordion", { items: [] }, ".ds-accordion"],
  ["Tabs", { tabs: [{ id: "a", label: "A", panel: "p" }] }, ".ds-tabs"],
  ["Modal", { open: false, title: "t" }, "dialog.ds-modal"],
  ["Drawer", { open: false, title: "t" }, "dialog.ds-drawer"],
  ["Progress", { label: "l", value: 3 }, ".ds-progress"],
  ["Pagination", { page: 1, pageCount: 3 }, "nav.ds-pager"],
  ["SkipLink", {}, "a.ds-skip"],
  ["SrOnly", {}, ".ds-sr-only"],
  ["Table", { columns: [], rows: [] }, "table.ds-table"],
  ["Select", { label: "l", options: ["a"] }, "select.ds-select__input"],
  ["Navbar", { brand: "b" }, "header.ds-navbar"],
  ["Navbar", { brand: "b", variant: "columns" }, "header.ds-navbar--columns"],
  ["Stack", {}, ".ds-stack"],
  ["Grid", {}, ".ds-grid"],
  ["Slider", { label: "l" }, "input.ds-slider__input"],
];

for (const [name, props, sel] of cases) {
  test(`${name}: className is appended to its own classes (${sel})`, async () => {
    const { container } = await render(h(mods[name], { ...props, className: "mine" }));
    const el = container.querySelector(sel + ".mine");
    assert(el, `${sel} lost its own class or the consumer class`);
  });
}

test("Slider: style merges with the fill variable", async () => {
  const { container } = await render(h(mods.Slider, { label: "l", value: 50, style: { margin: "1px" } }));
  const input = container.querySelector("input");
  equal(input.style.margin, "1px", "consumer style");
  equal(input.style.getPropertyValue("--ds-fill"), "50%", "fill");
});

test("Select, Switch: aria-describedby joins the help id", async () => {
  const { container } = await render(
    h("div", null,
      h(mods.Select, { label: "s", options: ["a"], help: "hint", "aria-describedby": "x" }),
      h(mods.Switch, { label: "w", help: "hint", "aria-describedby": "y" }),
    ),
  );
  const sel = container.querySelector("select").getAttribute("aria-describedby").split(" ");
  equal(sel[0], "x", "select consumer id first");
  assert(sel.length === 2 && container.querySelector("#" + CSS.escape(sel[1])), "select help id");
  const sw = container.querySelector("input[role=switch]").getAttribute("aria-describedby").split(" ");
  equal(sw[0], "y", "switch consumer id first");
  assert(sw.length === 2 && container.querySelector("#" + CSS.escape(sw[1])), "switch help id");
});

test("Slider: readout, fill and aria-valuetext use the clamped, snapped value", async () => {
  const { container } = await render(
    h(mods.Slider, { label: "l", value: 150, min: 0, max: 100, step: 10, format: (v) => `${v}%` }),
  );
  const input = container.querySelector("input");
  equal(container.querySelector("output").textContent, "100%", "readout");
  equal(input.getAttribute("aria-valuetext"), "100%", "valuetext");
  equal(input.style.getPropertyValue("--ds-fill"), "100%", "fill");
});

test("Slider: an off-grid value snaps to the step", async () => {
  const { container } = await render(h(mods.Slider, { label: "l", value: 34, step: 10 }));
  equal(container.querySelector("output").textContent, "30", "readout");
});

const reading = async (props) => {
  const { container } = await render(h(mods.Slider, { label: "l", ...props }));
  return container.querySelector("output").textContent;
};

test("Slider: the step grid is counted in integers, floats do not drop the maximum", async () => {
  equal(await reading({ min: 0.1, max: 0.3, step: 0.1, value: 0.3 }), "0.3", "0.3 on a 0.1 grid");
  equal(await reading({ min: 0, max: 1, step: 1e-7, value: 3e-7 }), "3e-7", "1e-7 step");
  equal(await reading({ min: 0, max: 1, step: 0.1, value: 0.15 }), "0.2", "0.15 on a 0.1 grid");
});

test("Slider: a step that is not positive acts as 1, a max below min acts as min", async () => {
  equal(await reading({ min: 0, max: 10, step: 0, value: 3.4 }), "3", "step 0");
  equal(await reading({ min: 0, max: 10, step: -2, value: 3.6 }), "4", "negative step");
  equal(await reading({ min: 5, max: 1, step: 1, value: 9 }), "5", "max below min");
});

const extra = {};
for (const n of ["Checkbox", "IndexPanel", "Popover", "Field"]) Object.assign(extra, await component(n));

const appended = [
  ["Checkbox", { label: "l" }, "input.ds-check__input"],
  ["Switch", { label: "l" }, "input.ds-switch__input"],
  ["IndexButton", {}, "button.ds-index-btn"],
  ["IndexPanel", { open: false }, "dialog.ds-index"],
];
for (const [name, props, sel] of appended) {
  test(`${name}: className is appended to its own classes (${sel})`, async () => {
    const { container } = await render(h(extra[name] ?? mods[name], { ...props, className: "mine" }));
    assert(container.querySelector(sel + ".mine"), `${sel} lost its own class or the consumer class`);
  });
}

test("Popover: triggerProps and panelProps className are appended to their own classes", async () => {
  const { container } = await render(
    h(extra.Popover, {
      trigger: "t",
      label: "p",
      triggerProps: { className: "mine" },
      panelProps: { className: "theirs" },
    }, "body"),
  );
  assert(container.querySelector("button.ds-btn.ds-btn--ghost.mine"), "trigger classes");
  assert(container.querySelector("div.ds-popover.theirs"), "panel classes");
});

test("Field: aria-describedby joins the help or error id", async () => {
  const { container } = await render(
    h("div", null,
      h(extra.Field, { label: "a", help: "hint", "aria-describedby": "x" }),
      h(extra.Field, { label: "b", error: "bad", "aria-describedby": "y" }),
      h(extra.Field, { label: "c", "aria-describedby": "z" }),
    ),
  );
  const [a, b, c] = [...container.querySelectorAll("input")].map((i) =>
    i.getAttribute("aria-describedby").split(" "));
  for (const [ids, want, what] of [[a, "x", "help"], [b, "y", "error"]]) {
    equal(ids[0], want, `${what}: consumer id first`);
    assert(ids.length === 2 && container.querySelector("#" + CSS.escape(ids[1])), `${what}: own id kept`);
  }
  equal(c.join(" "), "z", "no message: consumer id alone");
});

test("Slider: snapping never leaves [min, max]", async () => {
  const { container } = await render(h(mods.Slider, { label: "l", min: 0, max: 4.9e-10, step: 5e-10, value: 4.9e-10 }));
  const v = Number(container.querySelector("output").textContent);
  assert(v >= 0 && v <= 4.9e-10, `snapped value ${v} outside [0, 4.9e-10]`);
});

test("Slider: an on-grid maximum that float addition overshoots is kept", async () => {
  equal(await reading({ min: 1.0000001, max: 1.0000002, step: 1e-7, value: 1.0000002 }), "1.0000002", "max");
});
