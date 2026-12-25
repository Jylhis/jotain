// resolve.mjs — DTCG alias resolution for the token sources.
// A token whose $value is the string "{group.name}" takes the value of the
// token at that path. Lookup goes through the documents in order (the mode
// file first, then base), and chains resolve to the first literal value.
// A missing target or a cycle is an error, never a silent undefined.

export const aliasPath = (value) =>
  typeof value === "string" ? /^\{([^{}]+)\}$/.exec(value)?.[1] : undefined;

const at = (doc, path) => path.split(".").reduce((node, key) => node?.[key], doc);
const isToken = (node) => node !== null && typeof node === "object" && "$value" in node;

// The alias paths followed from `value` and the literal the chain ends at. A literal has no
// hops. A cycle and a missing target are errors.
export const aliasChain = (value, docs) => {
  const hops = [];
  let current = value;
  for (let path = aliasPath(current); path; path = aliasPath(current)) {
    if (hops.includes(path)) {
      const chain = [...hops, path].map((p) => `{${p}}`).join(" → ");
      throw new Error(`alias cycle: ${chain}`);
    }
    const target = docs.map((d) => at(d, path)).find(isToken);
    if (!target) throw new Error(`alias {${path}} has no target token`);
    hops.push(path);
    current = target.$value;
  }
  return { hops, value: current };
};

// The literal value an alias chain ends at.
export const resolveValue = (value, docs) => aliasChain(value, docs).value;

// A deep copy of `doc` with every aliased $value replaced by its literal
// value. `aliases` maps each aliased token path to the path it names.
export const resolveDoc = (doc, fallbacks = []) => {
  const docs = [doc, ...fallbacks];
  const aliases = {};
  const walk = (node, path) => {
    if (node === null || typeof node !== "object" || Array.isArray(node)) return node;
    const out = {};
    for (const [key, child] of Object.entries(node)) {
      const here = path ? `${path}.${key}` : key;
      if (key === "$value" && aliasPath(child)) {
        aliases[path] = aliasPath(child);
        out[key] = resolveValue(child, docs);
      } else out[key] = key.startsWith("$") ? child : walk(child, here);
    }
    return out;
  };
  return { doc: walk(doc, ""), aliases };
};

const EXT = "com.jylhis";
const plain = (v) => v && typeof v === "object" && !Array.isArray(v);

const mergeClaims = (inherited, own) => {
  const out = [];
  const placed = new Set();
  const put = (on) => {
    if (placed.has(on)) return;
    placed.add(on);
    for (const c of own) if (c.on === on) out.push(structuredClone(c));
  };
  for (const c of inherited) {
    if (own.some((o) => o.on === c.on)) put(c.on);
    else out.push(structuredClone(c));
  }
  for (const c of own) put(c.on);
  return out;
};

// A layer's token over the base token: the layer's value (and description) win, the base keeps
// its other metadata, and contrast claims merge by ground: a layer's claim on a ground replaces
// the inherited claim on that ground and claims on other grounds stay.
const mergeToken = (base, layer) => {
  const out = { ...structuredClone(base), ...structuredClone(layer) };
  if (!("$description" in layer)) delete out.$description;
  const [be, le] = [base.$extensions, layer.$extensions];
  if (be || le) {
    const merged = { ...structuredClone(be ?? {}), ...structuredClone(le ?? {}) };
    const [bx, lx] = [be?.[EXT], le?.[EXT]];
    if (plain(bx) || plain(lx)) {
      merged[EXT] = { ...structuredClone(bx ?? {}), ...structuredClone(lx ?? {}) };
      const claims = mergeClaims(bx?.contrast ?? [], lx?.contrast ?? []);
      if (claims.length) merged[EXT].contrast = claims;
    }
    out.$extensions = merged;
  }
  return out;
};

// Later layers replace token values while retaining role metadata.
export const mergeDocs = (base, layer) => {
  const out = structuredClone(base);
  for (const [key, value] of Object.entries(layer)) {
    const here = out[key];
    if (isToken(value) && isToken(here)) out[key] = mergeToken(here, value);
    else if (plain(value) && !("$value" in value))
      out[key] = mergeDocs(plain(here) ? here : {}, value);
    else out[key] = structuredClone(value);
  }
  return out;
};
