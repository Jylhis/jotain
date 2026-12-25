import { act, assert, component, equal, fire, h, render, test } from "./harness.mjs";

const { Rail } = await component("Rail");
const { Breadcrumb } = await component("Breadcrumb");
const { IndexPanel } = await component("IndexPanel");

const click = async (el, init = {}) => {
  const e = new MouseEvent("click", { bubbles: true, cancelable: true, button: 0, ...init });
  await fire(el, e);
  return e;
};

const crumbs = [{ label: "Home", href: "/" }, { label: "Here" }];
const railItems = [{ id: "s1", label: "Intro" }];

test("Breadcrumb: onNavigate gets (href, item, event) on a plain click", async () => {
  const calls = [];
  const { container } = await render(
    h(Breadcrumb, { items: crumbs, onNavigate: (...a) => calls.push(a) }),
  );
  const e = await click(container.querySelector("a"));
  equal(calls.length, 1, "calls");
  equal(calls[0][0], "/", "href");
  equal(calls[0][1], crumbs[0], "item");
  equal(calls[0][2].type, "click", "event");
  assert(e.defaultPrevented, "plain click is prevented");
});

for (const init of [{ metaKey: true }, { ctrlKey: true }, { shiftKey: true }, { button: 1 }]) {
  test(`Breadcrumb: a click with ${JSON.stringify(init)} is left to the browser`, async () => {
    const calls = [];
    const { container } = await render(
      h(Breadcrumb, { items: crumbs, onNavigate: (...a) => calls.push(a) }),
    );
    const e = await click(container.querySelector("a"), init);
    assert(!e.defaultPrevented, "default was prevented");
    equal(calls.length, 0, "onNavigate calls");
  });

  test(`Rail: a click with ${JSON.stringify(init)} is left to the browser`, async () => {
    const calls = [];
    const { container } = await render(
      h(Rail, { items: railItems, onNavigate: (...a) => calls.push(a) }),
    );
    const e = await click(container.querySelector(".ds-rail__link"), init);
    assert(!e.defaultPrevented, "default was prevented");
    equal(calls.length, 0, "onNavigate calls");
  });
}

test("Rail: onNavigate gets (id, item, event) on a plain click", async () => {
  const calls = [];
  const { container } = await render(
    h(Rail, { items: railItems, onNavigate: (...a) => calls.push(a) }),
  );
  const e = await click(container.querySelector(".ds-rail__link"));
  equal(calls.length, 1, "calls");
  equal(calls[0][0], "s1", "id");
  equal(calls[0][1], railItems[0], "item");
  equal(calls[0][2].type, "click", "event");
  assert(e.defaultPrevented, "plain click is prevented");
});

test("IndexPanel: onNavigate gets (href, item, event)", async () => {
  const items = [{ href: "#x", title: "X" }];
  const calls = [];
  const { container } = await render(
    h(IndexPanel, { open: true, items, onNavigate: (...a) => (a[2].preventDefault(), calls.push(a)) }),
  );
  await act(() => container.querySelector(".ds-index__row").click());
  equal(calls[0][0], "#x", "href");
  equal(calls[0][1], items[0], "item");
});
