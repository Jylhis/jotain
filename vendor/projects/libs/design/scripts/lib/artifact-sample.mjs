// artifact-sample.mjs — a tokens.json as the Design System page may hand it back, built from the
// tokens of the tree, so a palette change never needs a new fixture. Names have no "color-"
// prefix, code-bg is an alias, and `glow` is a name the repo does not know.
const { readFileSync } = globalThis.process.getBuiltinModule("node:fs");
import { buildTokens } from "./artifact.mjs";
import { at, load } from "./source.mjs";
import { MODES } from "./tokens.mjs";

// `ids` are the theme ids in palette order: two or four of them.
export const artifactSample = (ids) => {
  const { core, theme } = load();
  const base = JSON.parse(readFileSync(at("tokens/base.tokens.json"), "utf8"));
  const art = buildTokens({ core, theme, fonts: [], sha: "sample", date: "1970-01-01", base });
  const rename = (value) =>
    typeof value === "object" ? Object.fromEntries(ids.map((id, i) => [id, value[MODES[i]]])) : value;
  art.color.themes = ids.map((id) => ({ id }));
  for (const t of [...art.color.tokens, ...art.shadow.tokens]) {
    t.name = t.name.replace(/^color-/, "");
    t.value = rename(t.value);
  }
  art.color.tokens.find((t) => t.name === "code-bg").value = "{bg-subtle}";
  art.color.tokens.push({ name: "glow", value: "#6a4a18" });
  return art;
};
