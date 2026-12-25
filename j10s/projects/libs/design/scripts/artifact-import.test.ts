import { expect, test } from "bun:test";
import { parseColor, parseDim } from "./lib/artifact-import.mjs";

test("dimensions follow a strict number grammar", () => {
  expect(parseDim("1.5rem")).toEqual({ value: 1.5, unit: "rem" });
  expect(parseDim("-0.02em")).toEqual({ value: -0.02, unit: "em" });
  expect(parseDim(".5px")).toEqual({ value: 0.5, unit: "px" });
  expect(parseDim("0")).toEqual({ value: 0, unit: "px" });
  for (const bad of ["1.2.3px", "--1px", ".", "-.px", "1e3px", "Infinityrem", "1..5px", "12", ""])
    expect(parseDim(bad)).toBeNull();
  expect(parseDim("9".repeat(400) + "px")).toBeNull();
});

test("rgb() channels stay in 0..255 and alpha in 0..1", () => {
  expect(parseColor("rgba(10, 20, 30, 0.5)", true)).toEqual({ hex: "#0a141e", alpha: 0.5 });
  expect(parseColor("rgb(255, 255, 255)", true)).toEqual({ hex: "#ffffff" });
  const bad = ["rgb(300, 0, 0)", "rgb(0, 256, 0)", "rgba(0, 0, 0, 1.5)", "rgba(0, 0, 0, 1.2.3)"];
  for (const text of bad)
    expect(parseColor(text, true)).toBeNull();
  expect(parseColor("rgba(0, 0, 0, .5)", true)).toEqual({ hex: "#000000", alpha: 0.5 });
});
