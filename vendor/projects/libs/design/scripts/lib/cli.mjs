// cli.mjs — the one argument parser of scripts/ (design-terminal(7) Terminal tools). An option
// the script does not declare is an error with exit code 2 before any work starts, so a
// misspelt --dry-run cannot write.
import { version } from "./source.mjs";

const COMMON = "[-h | --help] [--version]";

// `options` maps each option to "flag", "value" or "list" (a value that may repeat);
// `operands` is [least, most]. Returns { flag, value or list per option, operands }.
export const cli = ({ script, summary, usage = "", details = "", options = {}, operands = [0, 0] }) => {
  const line = `Usage: bun scripts/${script} ${usage ? `${usage} ` : ""}${COMMON}`;
  const args = globalThis.process.argv.slice(2);
  const fail = (message) => {
    console.error(`${script}: ${message}\n${line}`);
    process.exit(2);
  };
  const own = args.includes("--") ? args.slice(0, args.indexOf("--")) : args;
  if (own.includes("--help") || own.includes("-h")) {
    console.log(`${script} — ${summary}\n${line}${details ? `\n${details}` : ""}`);
    process.exit(0);
  }
  if (own.includes("--version")) {
    console.log(version());
    process.exit(0);
  }
  const found = Object.fromEntries(
    Object.entries(options).map(([name, kind]) => [
      name.replace(/^--/, ""),
      { flag: false, value: undefined, list: [] }[kind],
    ]),
  );
  const rest = [];
  for (let i = 0; i < args.length; i++) {
    const arg = args[i];
    if (arg === "--") {
      rest.push(...args.slice(i + 1));
      break;
    }
    if (!arg.startsWith("-") || arg === "-") {
      rest.push(arg);
      continue;
    }
    const [, name, inline] = /^([^=]+)(?:=([\s\S]*))?$/.exec(arg) ?? [];
    const kind = Object.hasOwn(options, name ?? "") ? options[name] : undefined;
    if (!kind) fail(`unknown option ${arg}`);
    const key = name.replace(/^--/, "");
    if (kind === "flag") {
      if (inline !== undefined) fail(`${name} takes no value`);
      found[key] = true;
      continue;
    }
    const value = inline ?? args[++i];
    if (!value || (inline === undefined && value.startsWith("-"))) fail(`${name} needs a value`);
    if (kind === "list") found[key].push(value);
    else if (found[key] !== undefined) fail(`${name} is given twice`);
    else found[key] = value;
  }
  if (rest.length < operands[0]) fail(`missing ${usage.replace(/\[[^\]]*\]/g, "").trim()}`);
  if (rest.length > operands[1]) fail(`unexpected argument ${rest[operands[1]]}`);
  return { ...found, operands: rest };
};
