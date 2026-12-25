// Icons sized by CSS keep at least a 1.5px stroke and the 1.75/24 ratio above 21px: the shapes
// draw a non-scaling stroke of max(1.5px, size * 1.75em / 24), because vector-effect is not
// inherited. Every stroke selector must match a rule of the stylesheet that sizes that icon.
import { assert, css, test } from "./harness.mjs";

const components = css("components/components.css").replace(/\/\*[\s\S]*?\*\//g, "");
const blocks = [...components.matchAll(/(?:^|\n)([^{}\n][^{}]*)\{([^}]*)\}/g)].map((m) => ({
  sel: m[1].trim(),
  body: m[2],
}));
const em = (body) => {
  const m = /inline-size:\s*([\d.]+)em/.exec(body);
  return m ? +m[1] : null;
};
const sizing = new Map(
  blocks
    .filter((b) => em(b.body) !== null && /ds-(icon|link__icon)\b/.test(b.sel))
    .flatMap((b) => b.sel.split(",").map((x) => [x.trim(), em(b.body)])),
);
const strokeRules = blocks.filter((b) => b.body.includes("vector-effect: non-scaling-stroke"));

test("CSS: icons sized by CSS draw max(1.5px, size ratio) non-scaling strokes", () => {
  assert(strokeRules.length, "no non-scaling-stroke rule for CSS-sized icons");
  const covered = new Set();
  for (const r of strokeRules) {
    const w = /stroke-width:\s*max\(1\.5px,\s*([\d.]+)em\)/.exec(r.body);
    assert(w, `${r.sel}: stroke-width is not max(1.5px, N em)`);
    for (const sel of r.sel.split(",").map((x) => x.trim())) {
      assert(sel.endsWith(":not([style]) > *"), `${sel} must target the shapes of an unsized icon`);
      const root = sel.replace(/:not\(\[style\]\) > \*$/, "");
      assert(sizing.has(root), `${root} has no rule in the stylesheet that sizes the icon`);
      const want = (sizing.get(root) * 1.75) / 24;
      assert(Math.abs(+w[1] - want) < 0.0005, `${root}: want ${want.toFixed(4)}em, got ${w[1]}em`);
      covered.add(root);
    }
  }
  for (const [root, size] of sizing)
    if (size <= 1.125 && root !== ".ds-icon")
      assert(covered.has(root), `${root} sizes an icon below 21px but has no stroke rule`);
});
