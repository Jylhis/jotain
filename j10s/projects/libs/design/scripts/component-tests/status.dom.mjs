import { act, assert, component, equal, h, render, test } from "./harness.mjs";

const { Alert } = await component("Alert");
const { Result } = await component("Result");
const { Toast, ToastStack } = await component("Toast");
const { CodeBlock } = await component("CodeBlock");
const { CvEntry } = await component("CvEntry");

test("Alert, Result: the body is a div, so block children stay valid", async () => {
  const { container } = await render(
    h("div", null,
      h(Alert, { kind: "info" }, h("ul", null, h("li", null, "one"))),
      h(Result, { title: "t" }, h("ul", null, h("li", null, "two"))),
    ),
  );
  assert(container.querySelector("div.ds-alert__body > ul"), "alert body");
  assert(container.querySelector("div.ds-result__body > ul"), "result body");
  equal(container.querySelectorAll("p > ul").length, 0, "list inside a paragraph");
});

test("ToastStack is the live region; its toasts add none", async () => {
  const { container } = await render(
    h(ToastStack, null, h(Toast, { kind: "ok" }, "saved"), h(Toast, { kind: "err" }, "bad")),
  );
  const stack = container.querySelector(".ds-toast-stack");
  equal(stack.getAttribute("role"), "log", "stack role");
  assert(!stack.hasAttribute("aria-relevant"), "stack sets aria-relevant");
  equal(stack.getAttribute("aria-live"), "polite", "stack live");
  const [ok, err] = container.querySelectorAll(".ds-toast");
  assert(!ok.hasAttribute("role") && !ok.hasAttribute("aria-live"), "ok toast has its own region");
  assert(!err.hasAttribute("role") && !err.hasAttribute("aria-live"), "err toast adds a role");
});

test("Toast alone: err is an alert, the other kinds are polite status", async () => {
  const { container } = await render(h(Toast, { kind: "err" }, "bad"));
  const el = container.querySelector(".ds-toast");
  equal(el.getAttribute("role"), "alert", "err role");
});

test("Toast alone keeps its own status region", async () => {
  const { container } = await render(h(Toast, { kind: "ok" }, "saved"));
  equal(container.querySelector(".ds-toast").getAttribute("role"), "status", "role");
});

test("ToastStack: an empty stack is already in the DOM as a live region", async () => {
  const { container, rerender } = await render(h(ToastStack, null));
  const stack = container.querySelector(".ds-toast-stack");
  equal(stack.getAttribute("role"), "log", "empty stack role");
  equal(stack.getAttribute("aria-live"), "polite", "empty stack live");
  await rerender(h(ToastStack, null, h(Toast, null, "late")));
  assert(container.querySelector(".ds-toast-stack") === stack, "stack was replaced");
});

test("CodeBlock: the scrolling pre is focusable and named", async () => {
  const { container } = await render(h(CodeBlock, { filename: "a.nix" }, "x"));
  const pre = container.querySelector("pre");
  equal(pre.tabIndex, 0, "tabindex");
  equal(pre.getAttribute("aria-label"), "a.nix", "name from filename");
  equal(pre.getAttribute("role"), "region", "role");
  const plain = await render(h(CodeBlock, { label: "Shell" }, "x"));
  equal(plain.container.querySelector("pre").getAttribute("aria-label"), "Shell", "label prop");
  const bare = await render(h(CodeBlock, null, "x"));
  equal(bare.container.querySelector("pre").getAttribute("aria-label"), "code", "default");
});

test("CvEntry: dated range uses time elements, now sets the duration, keys are indexes", async () => {
  const hl = [h("b", null, "x"), h("b", null, "y")];
  const { container } = await render(
    h(CvEntry, { role: "r", start: "2024-01", end: "present", now: new Date(2025, 2, 10), highlights: hl }),
  );
  const times = [...container.querySelectorAll("time")].map((t) => t.getAttribute("datetime"));
  equal(times.join(","), "2024-01", "datetime");
  equal(container.querySelector(".ds-cv__duration").textContent, "1y 3m", "duration");
  equal(container.querySelectorAll(".ds-cv__hl").length, 2, "element highlights");
});

test("CvEntry: a closed range has two time elements; a preformatted date has none", async () => {
  const a = await render(h(CvEntry, { role: "r", start: "2020-05", end: "2021-06" }));
  equal([...a.container.querySelectorAll("time")].map((t) => t.dateTime).join(","), "2020-05,2021-06", "range");
  const b = await render(h(CvEntry, { role: "r", date: "May 2020 - now" }));
  equal(b.container.querySelectorAll("time").length, 0, "time elements");
  equal(b.container.querySelector(".ds-cv__range").textContent, "May 2020 - now", "date text");
});

const duration = async (props) => {
  const { container } = await render(h(CvEntry, { role: "r", ...props }));
  const el = container.querySelector(".ds-cv__duration");
  return el ? el.textContent : null;
};

test("CvEntry: now of 0 is the epoch, an unreadable now or date omits the duration", async () => {
  const d = await duration({ start: "1969-12", end: "present", now: 0 });
  assert(d === "1m" || d === "2m", `epoch duration ${d}`);
  equal(await duration({ start: "2024-01", end: "present", now: "soon" }), null, "invalid now");
  equal(await duration({ start: "2024-01", end: "garbage" }), null, "invalid end");
});

test("CvEntry: a date-only now is a local date", async () => {
  const was = process.env.TZ;
  process.env.TZ = "America/Los_Angeles";
  try {
    equal(await duration({ start: "2025-01", end: "present", now: "2025-03-01" }), "3m", "YYYY-MM-DD");
    equal(await duration({ start: "2025-01", end: "present", now: "2025-03" }), "3m", "YYYY-MM");
    equal(await duration({ start: "2024-01", end: "present", now: "2025" }), "1y 1m", "YYYY");
    const ts = await duration({ start: "1969-12", end: "present", now: 2025 });
    assert(ts === "1m" || ts === "2m", `a number is a timestamp, not a year: ${ts}`);
  } finally {
    if (was === undefined) delete process.env.TZ;
    else process.env.TZ = was;
  }
});

test("CvEntry: a highlight element keeps its own key, others use the index", async () => {
  const hl = [h("b", { key: "k1" }, "a"), h("i", null, "b")];
  const { container, rerender } = await render(h(CvEntry, { role: "r", highlights: hl }));
  const first = container.querySelector(".ds-cv__hl");
  await rerender(h(CvEntry, { role: "r", highlights: [hl[1], hl[0]] }));
  const moved = [...container.querySelectorAll(".ds-cv__hl")][1];
  assert(moved === first, "the keyed highlight was remounted instead of moved");
});

test("ToastStack: a manual popover that moves back on top when a toast arrives", async () => {
  const calls = [];
  const proto = globalThis.HTMLElement.prototype;
  const saved = [proto.showPopover, proto.hidePopover, proto.matches];
  let open = false;
  proto.showPopover = function () { open = true; calls.push("show"); };
  proto.hidePopover = function () { open = false; calls.push("hide"); };
  const matches = saved[2];
  proto.matches = function (sel) { return sel === ":popover-open" ? open : matches.call(this, sel); };
  try {
    const { container, rerender } = await render(h(ToastStack, null, h(Toast, null, "one")));
    equal(container.querySelector(".ds-toast-stack").getAttribute("popover"), "manual", "popover");
    equal(calls.join(","), "show", "shown on mount");
    await rerender(h(ToastStack, null, h(Toast, null, "one"), h(Toast, null, "two")));
    equal(calls.join(","), "show,hide,show", "re-opened above a dialog opened since");
    await rerender(h(ToastStack, null, h(Toast, null, "two")));
    equal(calls.join(","), "show,hide,show", "a dismissed toast does not re-open it");
  } finally {
    [proto.showPopover, proto.hidePopover, proto.matches] = saved;
  }
});

test("ToastStack: a replaced key and a toast inside a fragment raise it again", async () => {
  const calls = [];
  const proto = globalThis.HTMLElement.prototype;
  const saved = [proto.showPopover, proto.hidePopover, proto.matches];
  let open = false;
  proto.showPopover = function () { open = true; calls.push("show"); };
  proto.hidePopover = function () { open = false; calls.push("hide"); };
  const matches = saved[2];
  proto.matches = function (sel) { return sel === ":popover-open" ? open : matches.call(this, sel); };
  const flush = () => act(() => new Promise((r) => setTimeout(r, 0)));
  try {
    const one = (k) => h(Toast, { key: k }, "t" + k);
    const { rerender } = await render(h(ToastStack, null, one("a")));
    await flush();
    equal(calls.join(","), "show", "shown on mount");
    await rerender(h(ToastStack, null, one("b")));
    await flush();
    equal(calls.join(","), "show,hide,show", "a replaced key raises the stack");
    await rerender(h(ToastStack, null, h(globalThis.React.Fragment, null, one("b"), one("c"))));
    await flush();
    equal(calls.join(","), "show,hide,show,hide,show", "a toast in a fragment raises the stack");
  } finally {
    [proto.showPopover, proto.hidePopover, proto.matches] = saved;
  }
});

test("ToastStack: unmounting while open closes the popover and stops watching", async () => {
  const calls = [];
  const proto = globalThis.HTMLElement.prototype;
  const saved = [proto.showPopover, proto.hidePopover, proto.matches];
  let open = false;
  proto.showPopover = function () { open = true; calls.push("show"); };
  proto.hidePopover = function () { open = false; calls.push("hide"); };
  const matches = saved[2];
  proto.matches = function (sel) { return sel === ":popover-open" ? open : matches.call(this, sel); };
  try {
    const { container, rerender } = await render(h("div", null, h(ToastStack, null, h(Toast, null, "x"))));
    const stack = container.querySelector(".ds-toast-stack");
    await rerender(h("div", null));
    equal(calls.join(","), "show,hide", "closed on unmount");
    const late = document.createElement("div");
    late.className = "ds-toast";
    stack.append(late);
    await act(() => new Promise((r) => setTimeout(r, 0)));
    equal(calls.join(","), "show,hide", "a detached stack was raised again");
  } finally {
    [proto.showPopover, proto.hidePopover, proto.matches] = saved;
  }
});
