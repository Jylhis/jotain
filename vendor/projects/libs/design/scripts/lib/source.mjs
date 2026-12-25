// source.mjs — load the token sources from disk (tokens/ + package.json).
const { readFileSync } = globalThis.process.getBuiltinModule("node:fs");
const { dirname, join, resolve } = globalThis.process.getBuiltinModule("node:path");
const { fileURLToPath } = globalThis.process.getBuiltinModule("node:url");
import { loadTokens } from "./tokens.mjs";

export const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
// A path under the project root, whatever the working directory is.
export const at = (...parts) => join(root, ...parts);
const readJson = (p) => JSON.parse(readFileSync(join(root, p), "utf8"));

// package.json is the one place the version lives.
export const version = () => readJson("package.json").version;
export const load = () => loadTokens((p) => readJson(join("tokens", p)), version());
