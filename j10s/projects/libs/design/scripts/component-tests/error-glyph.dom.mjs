import { assert, component, equal, h, render, test } from "./harness.mjs";

const { Field } = await component("Field");
const { Select } = await component("Select");

const cases = [
  ["Field", Field, { label: "email", error: "bad address" }],
  ["Select", Select, { label: "region", error: "pick one", options: [{ value: "a", label: "A" }] }],
];

// Text a screen reader reads: aria-hidden subtrees are skipped.
function accessibleText(node) {
  if (node.nodeType === 3) return node.textContent;
  if (node.getAttribute?.("aria-hidden") === "true") return "";
  return [...node.childNodes].map(accessibleText).join("");
}

for (const [name, Component, props] of cases) {
  test(`${name}: the error glyph is aria-hidden, the word error and message stay`, async () => {
    const { container } = await render(h(Component, props));
    const line = container.querySelector(".ds-field__help--error");
    assert(line, "no error line");
    const hidden = [...line.querySelectorAll("[aria-hidden=true]")];
    assert(
      hidden.some((el) => el.textContent.includes("\u2717")),
      "glyph is not inside an aria-hidden element",
    );
    equal(accessibleText(line).trim(), `error: ${props.error}`, "accessible text");
  });
}
