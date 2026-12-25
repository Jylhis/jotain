import React from "react";
import { assert, equal, h, key, pointer, render, test, component, act, fire } from "./harness.mjs";

const { Modal } = await component("Modal");
const { Drawer } = await component("Drawer");
const { Tooltip } = await component("Tooltip");

// happy-dom lays nothing out: every box is 0x0 at the origin, so (5, 5) is
// on the backdrop and the dialog's own children are "inside" by target.
// A parent that closes when asked, as the contract expects.
function Host({ C, props, onClose }) {
  const [open, setOpen] = React.useState(true);
  return h(C, { ...props, open, onClose: () => (onClose(), setOpen(false)) }, "x");
}
const cases = [
  ["Modal", (onClose) => h(Host, { C: Modal, props: { title: "t", closeOnBackdrop: true }, onClose })],
  ["Drawer", (onClose) => h(Host, { C: Drawer, props: { title: "t" }, onClose })],
];

for (const [name, make] of cases) {
  test(`${name}: press and click on the backdrop close it`, async () => {
    let closed = 0;
    const { container } = await render(make(() => closed++));
    const dlg = container.querySelector("dialog");
    await pointer(dlg, "pointerdown", 5, 5);
    await pointer(dlg, "click", 5, 5);
    assert(!dlg.open, "dialog still open");
    equal(closed, 1, "onClose calls");
  });

  test(`${name}: a text selection dragged onto the backdrop keeps it open`, async () => {
    const { container } = await render(make(() => {}));
    const dlg = container.querySelector("dialog");
    const body = dlg.querySelector("[class$='__body']");
    await pointer(body, "pointerdown", 5, 5);
    await pointer(dlg, "click", 5, 5);
    assert(dlg.open, "dialog closed by a drag");
  });

  test(`${name}: with native closedBy the script fallback stays out`, async () => {
    const proto = HTMLDialogElement.prototype;
    Object.defineProperty(proto, "closedBy", { configurable: true, value: "auto", writable: true });
    try {
      const { container } = await render(make(() => {}));
      const dlg = container.querySelector("dialog");
      await pointer(dlg, "pointerdown", 5, 5);
      await pointer(dlg, "click", 5, 5);
      assert(dlg.open, "script closed it although the browser has closedby");
      equal(dlg.getAttribute("closedby"), "any", "closedby attribute");
    } finally {
      delete proto.closedBy;
    }
  });
}

test("Tooltip: Escape hides a hovered bubble with focus elsewhere and stops there", async () => {
  let reached = 0;
  const outer = (e) => e.key === "Escape" && reached++;
  document.addEventListener("keydown", outer);
  try {
    const { container } = await render(h(Tooltip, { content: "hint" }, h("button", null, "b")));
    const tip = container.querySelector(".ds-tip");
    const over = (type) => new MouseEvent(type, { bubbles: true, relatedTarget: document.body });
    await fire(tip.firstChild, over("mouseover"));
    await key(document.body, "Escape");
    assert(tip.classList.contains("is-hidden"), "bubble not hidden");
    equal(reached, 0, "Escape reached the outer listener");
    await fire(tip.firstChild, over("mouseout"));
    await key(document.body, "Escape");
    equal(reached, 1, "Escape with no bubble shown");
  } finally {
    document.removeEventListener("keydown", outer);
  }
});

test("Tooltip: Escape while focused hides it until focus leaves", async () => {
  const { container } = await render(h(Tooltip, { content: "hint" }, h("button", null, "b")));
  const tip = container.querySelector(".ds-tip");
  await act(() => tip.firstChild.focus());
  await key(tip.firstChild, "Escape");
  assert(tip.classList.contains("is-hidden"), "bubble not hidden");
  await act(() => tip.firstChild.blur());
  assert(!tip.classList.contains("is-hidden"), "hidden stuck after blur");
});

for (const [name, C] of [["Modal", Modal], ["Drawer", Drawer]]) {
  test(`${name}: a parent that keeps open true gets the dialog back after onClose`, async () => {
    let closed = 0;
    const { container } = await render(h(C, { open: true, title: "t", onClose: () => closed++ }, "x"));
    const dlg = container.querySelector("dialog");
    await act(() => dlg.close());
    equal(closed, 1, "onClose calls");
    assert(dlg.open, "dialog stays closed while the parent says open");
  });

  test(`${name}: a parent that sets open false keeps it closed`, async () => {
    const { container } = await render(h(Host, { C, props: { title: "t" }, onClose() {} }));
    const dlg = container.querySelector("dialog");
    await act(() => dlg.close());
    assert(!dlg.open, "dialog reopened");
  });
}

test("Modal: destructive blocks Enter in a body field, a plain Modal does not", async () => {
  const enter = async (props) => {
    const { container } = await render(
      h(Modal, { open: true, title: "t", ...props }, h("input", { type: "text" })),
    );
    const input = container.querySelector("input");
    const e = new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true });
    await fire(input, e);
    return e.defaultPrevented;
  };
  assert(await enter({ destructive: true }), "Enter reaches the destructive form");
  assert(!(await enter({})), "Enter blocked in a plain Modal");
});

test("Modal: destructive still lets Enter press a button", async () => {
  const { container } = await render(
    h(Modal, { open: true, title: "t", destructive: true }, h("button", { type: "button" }, "b")),
  );
  const e = new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true });
  await fire(container.querySelector(".ds-modal__body button"), e);
  assert(!e.defaultPrevented, "Enter on a button was blocked");
});

for (const [name, C] of [["Modal", Modal], ["Drawer", Drawer]]) {
  test(`${name}: the close event of a programmatic close does not call onClose after a reopen`, async () => {
    let closed = 0;
    const el = (open) => h(C, { open, title: "t", onClose: () => closed++ }, "x");
    const { container, rerender } = await render(el(true));
    const dlg = container.querySelector("dialog");
    const real = dlg.dispatchEvent.bind(dlg);
    const held = [];
    dlg.dispatchEvent = (e) => (e.type === "close" ? (held.push(e), true) : real(e));
    await rerender(el(false));
    await rerender(el(true));
    assert(dlg.open, "dialog not reopened");
    dlg.dispatchEvent = real;
    for (const e of held) await fire(dlg, e);
    equal(closed, 0, "onClose after a programmatic close");
    assert(dlg.open, "queued event closed the reopened dialog");
  });
}

test("Modal: destructive blocks Enter in an upper-case type and past a stopped child handler", async () => {
  const { container } = await render(
    h(
      Modal,
      { open: true, title: "t", destructive: true },
      h("input", { type: "TEXT", onKeyDown: (e) => e.stopPropagation() }),
      h("input", { type: "SUBMIT", defaultValue: "go" }),
    ),
  );
  const press = async (el) => {
    const e = new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true });
    await fire(el, e);
    return e.defaultPrevented;
  };
  assert(await press(container.querySelector("input")), "stopPropagation bypassed the guard");
  assert(!(await press(container.querySelector("input[type=submit]"))), "type=SUBMIT blocked");
});

for (const [name, C] of [["Modal", Modal], ["Drawer", Drawer]]) {
  test(`${name}: unmounting an open dialog returns focus to the opener`, async () => {
    function Page({ shown }) {
      return h("div", null, h("button", { id: "opener" }, "open"), shown ? h(C, { open: true, title: "t" }, "x") : null);
    }
    const { container, rerender } = await render(h(Page, { shown: false }));
    const opener = container.querySelector("#opener");
    opener.focus();
    await rerender(h(Page, { shown: true }));
    const dlg = container.querySelector("dialog");
    assert(dlg.open, "dialog did not open");
    opener.blur();
    await rerender(h(Page, { shown: false }));
    await act(() => Promise.resolve());
    assert(!container.querySelector("dialog"), "dialog still mounted");
    assert(document.activeElement === opener, "focus was not restored");
  });
}

for (const [name, C] of [["Modal", Modal], ["Drawer", Drawer]]) {
  const Page = ({ shown, view, openOnMount = true }) =>
    h(
      "div",
      null,
      h("button", { id: "opener" }, "open"),
      shown ? h(C, { open: openOnMount, title: "t" }, h("button", { id: "inner" }, "in")) : null,
      view,
    );
  const focusOwn = () =>
    h(function Own() {
      const ref = React.useRef(null);
      React.useLayoutEffect(() => ref.current.focus(), []);
      return h("button", { id: "own", ref }, "own");
    });

  test(`${name}: a replacement view that focuses its own button keeps focus`, async () => {
    const { container, rerender } = await render(h(Page, { shown: false }));
    const opener = container.querySelector("#opener");
    opener.focus();
    await rerender(h(Page, { shown: true }));
    assert(container.querySelector("dialog").open, "dialog did not open");
    container.querySelector("#inner").focus();
    await rerender(h(Page, { shown: false, view: focusOwn() }));
    await act(() => Promise.resolve());
    assert(!container.querySelector("dialog"), "dialog still mounted");
    assert(document.activeElement === container.querySelector("#own"), "focus was stolen");
  });

  test(`${name}: unmounting a closed dialog moves no focus`, async () => {
    const { container, rerender } = await render(h(Page, { shown: true, openOnMount: false }));
    const opener = container.querySelector("#opener");
    opener.focus();
    assert(!container.querySelector("dialog").open, "dialog is open");
    await rerender(h(Page, { shown: false }));
    await act(() => Promise.resolve());
    assert(document.activeElement === opener, "focus moved");
  });

  test(`${name}: a removed opener gets no focus and the dialog still closes`, async () => {
    const Host = ({ step }) =>
      h(
        "div",
        null,
        step === 0 ? h("button", { id: "gone" }, "x") : null,
        step < 2 ? h(C, { open: true, title: "t" }, "x") : null,
      );
    const { container, rerender } = await render(h(Host, { step: -1 }));
    const gone = document.createElement("button");
    container.append(gone);
    gone.focus();
    await rerender(h(Host, { step: 1 }));
    const dlg = container.querySelector("dialog");
    assert(dlg.open, "dialog did not open");
    gone.remove();
    await rerender(h(Host, { step: 2 }));
    await act(() => Promise.resolve());
    assert(!container.querySelector("dialog"), "dialog still mounted");
    assert(!dlg.open, "dialog still open after unmount");
    assert(document.activeElement !== gone, "removed opener took focus");
  });
}
