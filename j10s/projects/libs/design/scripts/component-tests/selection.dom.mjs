import { act, assert, component, equal, h, key, render, test } from "./harness.mjs";

const { Segmented } = await component("Segmented");
const { Tabs } = await component("Tabs");
const { Progress } = await component("Progress");

function segmented(value, seen) {
  return h(Segmented, { options: ["a", "b", "c"], value, onChange: (v) => seen.push(v), label: "x" });
}

test("Segmented: arrows wrap, Home and End jump, focus follows", async () => {
  const seen = [];
  const { container } = await render(segmented("c", seen));
  const group = container.querySelector("[role=radiogroup]");
  await key(group.querySelectorAll("button")[2], "ArrowRight");
  await key(group.querySelectorAll("button")[2], "Home");
  await key(group.querySelectorAll("button")[2], "End");
  await key(group.querySelectorAll("button")[2], "ArrowUp");
  equal(seen.join(","), "a,a,c,b", "values");
  assert(document.activeElement === group.querySelectorAll("button")[1], "focus on the last target");
});

test("Segmented: a value that matches nothing leaves the first option tabbable", async () => {
  const { container } = await render(segmented("zzz", []));
  const idx = [...container.querySelectorAll("button")].map((b) => b.tabIndex);
  equal(idx.join(","), "0,-1,-1", "tabindex");
});

test("Segmented: with a match only the selected option is tabbable", async () => {
  const { container } = await render(segmented("b", []));
  equal([...container.querySelectorAll("button")].map((b) => b.tabIndex).join(","), "-1,0,-1", "tabindex");
});

const tabs = [
  { id: "a", label: "A", panel: "pa" },
  { id: "b", label: "B", panel: "pb" },
];

test("Tabs: aria-controls only on the selected tab, and it names a real panel", async () => {
  const { container } = await render(h(Tabs, { tabs, defaultValue: "b" }));
  const [ta, tb] = container.querySelectorAll("[role=tab]");
  assert(!ta.hasAttribute("aria-controls"), "unselected tab has aria-controls");
  const panel = container.querySelector("[role=tabpanel]");
  equal(tb.getAttribute("aria-controls"), panel.id, "selected tab controls the panel");
});

test("Tabs: a value that matches no tab falls back to the first", async () => {
  const { container } = await render(h(Tabs, { tabs, value: "gone" }));
  const [ta, tb] = container.querySelectorAll("[role=tab]");
  equal(ta.getAttribute("aria-selected"), "true", "first selected");
  equal(ta.tabIndex, 0, "first tabbable");
  equal(tb.tabIndex, -1, "second not tabbable");
  equal(container.querySelector("[role=tabpanel]").textContent, "pa", "panel");
});

const bar = (c) => c.querySelector("[role=progressbar]");

test("Progress: value is clamped in aria-valuenow, the fill and the reading", async () => {
  const { container } = await render(h(Progress, { label: "l", value: 150 }));
  equal(bar(container).getAttribute("aria-valuenow"), "100", "valuenow");
  equal(container.querySelector(".ds-progress__fill").style.width, "100%", "fill");
  equal(container.querySelector(".ds-progress__value").textContent, "100%", "reading");
  const low = await render(h(Progress, { label: "l", value: -4 }));
  equal(bar(low.container).getAttribute("aria-valuenow"), "0", "negative valuenow");
});

test("Progress: a max that is not positive does not divide by zero", async () => {
  const { container } = await render(h(Progress, { label: "l", value: 5, max: 0 }));
  equal(bar(container).getAttribute("aria-valuemax"), "100", "valuemax");
  equal(container.querySelector(".ds-progress__fill").style.width, "5%", "fill");
});

test("Segmented: repeated arrows rove from the focused option while the value stays fixed", async () => {
  const seen = [];
  const { container } = await render(segmented("a", seen));
  const buttons = () => container.querySelectorAll("button");
  await act(() => buttons()[0].focus());
  await key(buttons()[0], "ArrowRight");
  await key(document.activeElement, "ArrowRight");
  equal(seen.join(","), "b,c", "values");
  assert(document.activeElement === buttons()[2], "focus on the third option");
});

test("Segmented: a handled key does not reach a parent key handler", async () => {
  let reached = 0;
  const { container } = await render(
    h("div", { onKeyDown: () => reached++ }, segmented("a", [])),
  );
  await key(container.querySelector("button"), "ArrowRight");
  equal(reached, 0, "parent calls");
  await key(container.querySelector("button"), "x");
  equal(reached, 1, "an unhandled key still bubbles");
});
