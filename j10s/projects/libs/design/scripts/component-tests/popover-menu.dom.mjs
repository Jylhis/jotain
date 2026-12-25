import React from "react";
import { act, assert, calls, component, defer, equal, fire, h, isOpen, key, render, test } from "./harness.mjs";

const { Popover } = await component("Popover");
const { Menu } = await component("Menu");

const parts = (container) => ({
  trigger: container.querySelector("button[aria-controls]"),
  panel: container.querySelector("[popover]"),
});

test("Popover: the trigger is the native invoker, a click runs no script toggle", async () => {
  const { container } = await render(h(Popover, { trigger: "t", label: "p" }, "body"));
  const { trigger, panel } = parts(container);
  equal(trigger.popoverTargetElement, panel, "popoverTargetElement");
  calls.toggle = 0;
  await act(() => trigger.click());
  equal(calls.toggle, 0, "togglePopover calls on click");
});

test("Popover: a new inline onOpenChange keeps the listeners while open", async () => {
  const seen = [];
  const el = (tag) =>
    h(Popover, { trigger: "t", label: "p", onOpenChange: (o) => seen.push(tag + o) });
  const { container, rerender } = await render(el("a"));
  const { panel } = parts(container);
  const removed = [];
  const remove = window.removeEventListener;
  window.removeEventListener = (type, ...rest) => {
    removed.push(type);
    return remove.call(window, type, ...rest);
  };
  try {
    await act(() => panel.showPopover());
    await rerender(el("b"));
    equal(removed.length, 0, "listeners removed by a re-render");
    await act(() => panel.hidePopover());
  } finally {
    window.removeEventListener = remove;
  }
  equal(seen.join(","), "atrue,bfalse", "callbacks");
});

const menu = (items) => h(Menu, { trigger: "m", label: "menu", items });
const three = [{ label: "one" }, { label: "two" }, { label: "three" }];

test("Menu: all items disabled, arrow keys do not throw", async () => {
  const { container } = await render(menu([{ label: "a", disabled: true }, { separator: true }]));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  await key(panel, "ArrowDown");
  await key(panel, "ArrowUp");
  await key(panel, "End");
});

test("Menu: ArrowUp with no item focused goes to the last item", async () => {
  const { container } = await render(menu(three));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  panel.ownerDocument.activeElement.blur();
  await key(panel, "ArrowUp");
  equal(document.activeElement.textContent, "three", "focused");
});

test("Menu: ArrowDown and ArrowUp on the trigger open it on the first and last item", async () => {
  const { container } = await render(menu(three));
  const { trigger, panel } = parts(container);
  trigger.focus();
  await key(trigger, "ArrowDown");
  assert(isOpen(panel), "open after ArrowDown");
  equal(document.activeElement.textContent, "one", "focused");
  await act(() => panel.hidePopover());
  trigger.focus();
  await key(trigger, "ArrowUp");
  equal(document.activeElement.textContent, "three", "focused");
});

test("Menu: Tab closes it", async () => {
  const { container } = await render(menu(three));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  await key(document.activeElement, "Tab");
  assert(!isOpen(panel), "still open after Tab");
});

test("Menu: focus moving outside the panel closes it", async () => {
  const outside = document.createElement("button");
  document.body.append(outside);
  const { container } = await render(menu(three));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  await act(() => outside.focus());
  assert(!isOpen(panel), "still open after focus left");
});

test("Menu: typeahead jumps to the next item by its first letters", async () => {
  const { container } = await render(menu(three));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  await key(document.activeElement, "t");
  equal(document.activeElement.textContent, "two", "after t");
  await key(document.activeElement, "h");
  equal(document.activeElement.textContent, "three", "after th");
});

const box = (el, props) => {
  for (const [k, v] of Object.entries(props)) {
    Object.defineProperty(el, k, { configurable: true, value: v });
  }
};

test("Popover: the panel opens hidden and is placed and shown on toggle", async () => {
  const { container } = await render(h(Popover, { trigger: "t", label: "p" }, "body"));
  const { panel } = parts(container);
  box(panel, { offsetWidth: 100, offsetHeight: 50 });
  await fire(panel, Object.assign(new Event("beforetoggle"), { newState: "open" }));
  equal(panel.style.visibility, "hidden", "hidden before it is placed");
  await act(() => panel.showPopover());
  equal(panel.style.visibility, "", "visible once placed");
  assert(panel.style.getPropertyValue("--ds-pop-y") !== "", "placed");
});

test("Popover: with room on neither side it takes the larger side and scrolls", async () => {
  const { container } = await render(h(Popover, { trigger: "t", label: "p" }, "body"));
  const { trigger, panel } = parts(container);
  box(trigger, {
    getBoundingClientRect: () => ({ top: 400, bottom: 420, left: 10, right: 60 }),
  });
  box(panel, { offsetWidth: 100, offsetHeight: 500 });
  await act(() => panel.showPopover());
  equal(panel.style.getPropertyValue("--ds-pop-max-h"), "388px", "cap is the room above");
  equal(panel.style.maxHeight, "", "inline max-height");
  equal(panel.style.getPropertyValue("--ds-pop-y"), "8px", "panel ends above the trigger");
});

test("Popover: it flips above when it fits there and not below", async () => {
  const { container } = await render(h(Popover, { trigger: "t", label: "p" }, "body"));
  const { trigger, panel } = parts(container);
  box(trigger, {
    getBoundingClientRect: () => ({ top: 700, bottom: 720, left: 10, right: 60 }),
  });
  box(panel, { offsetWidth: 100, offsetHeight: 200 });
  await act(() => panel.showPopover());
  equal(panel.style.getPropertyValue("--ds-pop-max-h"), "", "no cap");
  equal(panel.style.getPropertyValue("--ds-pop-y"), "496px", "above the trigger");
});

test("Menu: a blur with no relatedTarget keeps it open, a blur to an outside element closes it", async () => {
  const { container } = await render(menu(three));
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  const item = panel.querySelector("[role=menuitem]");
  await fire(item, new FocusEvent("focusout", { bubbles: true, relatedTarget: null }));
  assert(isOpen(panel), "closed on a blur with no relatedTarget");
  const outside = document.createElement("button");
  document.body.append(outside);
  await fire(item, new FocusEvent("focusout", { bubbles: true, relatedTarget: outside }));
  assert(!isOpen(panel), "still open after focus moved outside");
});

test("Popover: a consumer style.maxHeight survives opening", async () => {
  const { container } = await render(
    h(Popover, { trigger: "t", label: "p", panelProps: { style: { maxHeight: "123px" } } }, "body"),
  );
  const { panel } = parts(container);
  await act(() => panel.showPopover());
  equal(panel.style.maxHeight, "123px", "consumer max-height");
});

test("Popover: a beforetoggle to closed or a toggle to closed clears the hidden state", async () => {
  const { container } = await render(h(Popover, { trigger: "t", label: "p" }, "body"));
  const { panel } = parts(container);
  const before = (state) => Object.assign(new Event("beforetoggle"), { newState: state });
  await fire(panel, before("open"));
  equal(panel.style.visibility, "hidden", "hidden while opening");
  await fire(panel, before("closed"));
  equal(panel.style.visibility, "", "cancelled opening left it hidden");
  await fire(panel, before("open"));
  await act(() => panel.showPopover());
  await act(() => panel.hidePopover());
  equal(panel.style.visibility, "", "visibility after close");
});

test("Popover: the [autofocus] element takes focus once the panel is revealed", async () => {
  const { container } = await render(
    h(Popover, { trigger: "t", label: "p" }, h("button", { id: "a" }, "a"), h("input", { id: "b" })),
  );
  const { panel } = parts(container);
  panel.querySelector("#b").setAttribute("autofocus", "");
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "b", "focused");
});

test("Popover: focus already inside the panel is left alone", async () => {
  const { container } = await render(
    h(Popover, { trigger: "t", label: "p" }, h("button", { id: "a" }, "a"), h("input", { id: "b" })),
  );
  const { panel } = parts(container);
  panel.querySelector("#b").setAttribute("autofocus", "");
  await act(() => panel.querySelector("#a").focus());
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "a", "focus moved");
});

test("Menu: a second trigger key before the toggle updates the request, focus follows the toggle", async () => {
  const { container } = await render(menu(three));
  const { trigger, panel } = parts(container);
  defer.on = true;
  try {
    trigger.focus();
    await key(trigger, "ArrowDown");
    await key(trigger, "ArrowUp");
    assert(document.activeElement === trigger, "an item took focus before the reveal");
    for (const run of defer.queue.splice(0)) await act(run);
  } finally {
    defer.on = false;
    defer.queue.length = 0;
  }
  equal(document.activeElement.textContent, "three", "last item requested by the second press");
  assert(isOpen(panel), "open");
});

const withTrigger = async (...kids) => {
  const view = await render(h(Popover, { trigger: "t", label: "p" }, ...kids));
  const { trigger, panel } = parts(view.container);
  await act(() => trigger.focus());
  equal(document.activeElement, trigger, "trigger focused first");
  return panel;
};

test("Popover: a data-autofocus element takes focus from the trigger on open", async () => {
  const panel = await withTrigger(
    h("button", { id: "a" }, "a"),
    h("input", { id: "b", "data-autofocus": "" }),
  );
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "b", "focused");
});

test("Popover: a disabled marked element is skipped for the next enabled one", async () => {
  const panel = await withTrigger(
    h("input", { id: "a", disabled: true, "data-autofocus": "" }),
    h("input", { id: "b", "data-autofocus": "" }),
  );
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "b", "focused");
});

test("Popover: a marked wrapper hands focus to its first focusable descendant", async () => {
  const panel = await withTrigger(
    h("div", { "data-autofocus": "" }, h("input", { id: "b" })),
  );
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "b", "focused");
});

test("Popover: children keep their shape, a custom child can call Children.only", async () => {
  const Only = ({ children }) => h("section", null, React.Children.only(children));
  const panel = await withTrigger(h(Only, null, h("input", { id: "b", autoFocus: true })));
  await act(() => panel.showPopover());
  equal(panel.querySelector("#b").hasAttribute("data-autofocus"), false, "child was rewritten");
});

test("Popover: a render-prop child is rendered as given", async () => {
  const panel = await withTrigger(() => h("input", { id: "c", "data-autofocus": "" }));
  await act(() => panel.showPopover());
  equal(document.activeElement.id, "c", "focused");
});
