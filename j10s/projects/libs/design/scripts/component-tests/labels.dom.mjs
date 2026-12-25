import { assert, component, equal, h, render, test } from "./harness.mjs";

const { Navbar } = await component("Navbar");
const { Link } = await component("Link");
const { Steps } = await component("Steps");
const { Progress } = await component("Progress");
const { Field } = await component("Field");
const { Select } = await component("Select");
const { Checkbox } = await component("Checkbox");
const { RadioGroup } = await component("RadioGroup");
const { Slider } = await component("Slider");

test("label props replace the built-in English words", async () => {
  const { container } = await render(
    h("div", null,
      h(Navbar, { brand: "b", links: [{ href: "#a", label: "A" }], menuLabel: "Menü" }),
      h(Link, { href: "https://x.test", external: true, externalLabel: "öffnet neu" }, "x"),
      h(Steps, { steps: ["a", "b", "c"], current: 1, stateLabels: { done: "fertig", todo: "offen" } }),
      h(Progress, { label: "p", workingLabel: "läuft" }),
      h(Field, { label: "f", error: "falsch", errorLabel: "Fehler" }),
      h(Select, { label: "s", options: ["a"], error: "falsch", errorLabel: "Fehler" }),
    ),
  );
  assert(container.querySelector(".ds-navbar__toggle").textContent.includes("Menü"), "menu");
  equal(container.querySelector(".ds-link .ds-sr-only").textContent.trim(), "öffnet neu", "link");
  const words = [...container.querySelectorAll(".ds-steps .ds-sr-only")].map((n) => n.textContent);
  equal(words.join(","), "fertig,current,offen", "steps");
  equal(container.querySelector(".ds-progress__value").textContent, "läuft", "progress");
  const helps = [...container.querySelectorAll(".ds-field__help--error")].map((n) => n.textContent);
  equal(helps.join("|"), "✗ Fehler: falsch|✗ Fehler: falsch", "field and select");
});

test("defaults keep the English words", async () => {
  const { container } = await render(
    h("div", null,
      h(Steps, { steps: ["a", "b"], current: 0 }),
      h(Progress, { label: "p" }),
      h(Field, { label: "f", error: "bad" }),
    ),
  );
  equal(container.querySelector(".ds-steps .ds-sr-only").textContent, "current", "steps");
  equal(container.querySelector(".ds-progress__value").textContent, "working…", "progress");
  equal(container.querySelector(".ds-field__help--error").textContent, "✗ error: bad", "field");
});

const described = (input, container) =>
  (input.getAttribute("aria-describedby") || "")
    .split(" ")
    .map((id) => container.querySelector("#" + CSS.escape(id))?.textContent)
    .join("|");

test("Checkbox: error replaces help, sets aria-invalid and is the description", async () => {
  const { container } = await render(h(Checkbox, { label: "l", help: "hint", error: "required" }));
  const input = container.querySelector("input");
  equal(input.getAttribute("aria-invalid"), "true", "aria-invalid");
  equal(described(input, container), "✗ error: required", "description");
  const line = container.querySelector(".ds-check__help--error");
  assert(line, "error class on the line");
});

test("Checkbox: with help only it is unchanged, with neither there is no line", async () => {
  const a = await render(h(Checkbox, { label: "l", help: "hint" }));
  equal(described(a.container.querySelector("input"), a.container), "hint", "help");
  assert(!a.container.querySelector("input").hasAttribute("aria-invalid"), "aria-invalid");
  const b = await render(h(Checkbox, { label: "l" }));
  assert(!b.container.querySelector(".ds-check__help"), "help line");
});

test("RadioGroup: error describes the fieldset and marks each radio invalid", async () => {
  const { container } = await render(
    h(RadioGroup, { legend: "q", options: ["a", "b"], error: "pick one" }),
  );
  const fs = container.querySelector("fieldset");
  equal(described(fs, container), "✗ error: pick one", "description");
  for (const r of container.querySelectorAll("input")) {
    equal(r.getAttribute("aria-invalid"), "true", "radio aria-invalid");
  }
  assert(container.querySelector(".ds-field__help--error"), "error class");
});

test("Slider: error is shown, sets aria-invalid and joins aria-describedby", async () => {
  const { container } = await render(
    h(Slider, { label: "l", error: "too low", "aria-describedby": "mine" }),
  );
  const input = container.querySelector("input");
  equal(input.getAttribute("aria-invalid"), "true", "aria-invalid");
  const ids = input.getAttribute("aria-describedby").split(" ");
  equal(ids[0], "mine", "consumer id first");
  equal(container.querySelector("#" + CSS.escape(ids[1])).textContent, "✗ error: too low", "text");
});

for (const [name, C] of [["Checkbox", Checkbox], ["Slider", Slider]]) {
  test(`${name}: a consumer aria-invalid cannot clear the error state`, async () => {
    const { container } = await render(
      h(C, { label: "l", error: "bad", "aria-invalid": "false" }),
    );
    equal(container.querySelector("input").getAttribute("aria-invalid"), "true", "aria-invalid");
  });
}

test("Steps: an explicit undefined in stateLabels falls back to the default word", async () => {
  const { container } = await render(
    h(Steps, { steps: ["a", "b", "c"], current: 1, stateLabels: { done: undefined, todo: "offen" } }),
  );
  const words = [...container.querySelectorAll(".ds-steps .ds-sr-only")].map((n) => n.textContent);
  equal(words.join(","), "done,current,offen", "steps");
});
