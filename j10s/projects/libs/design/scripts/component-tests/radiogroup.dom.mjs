import { assert, component, equal, h, render, test } from "./harness.mjs";

const { RadioGroup } = await component("RadioGroup");

test("RadioGroup: fewer than two options warn once per mount, not per render", async () => {
  const warnings = [];
  const orig = console.warn;
  console.warn = (...a) => warnings.push(a.map(String).join(" "));
  try {
    const { rerender } = await render(h(RadioGroup, { legend: "q", options: ["a"] }));
    await rerender(h(RadioGroup, { legend: "q", options: ["a"] }));
    equal(warnings.length, 1, "warnings after a re-render");
    assert(warnings[0].includes("at least two options"), `unexpected warning: ${warnings[0]}`);
  } finally {
    console.warn = orig;
  }
});

test("RadioGroup: dropping below two options after mount warns", async () => {
  const warnings = [];
  const orig = console.warn;
  console.warn = (...a) => warnings.push(a.map(String).join(" "));
  try {
    const { rerender } = await render(h(RadioGroup, { legend: "q", options: ["a", "b"] }));
    equal(warnings.length, 0, "warnings with two options");
    await rerender(h(RadioGroup, { legend: "q", options: ["a"] }));
    equal(warnings.length, 1, "warnings after dropping to one option");
  } finally {
    console.warn = orig;
  }
});
