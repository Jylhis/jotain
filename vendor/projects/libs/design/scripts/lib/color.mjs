// color.mjs — OKLCH utilities for the workbench. Pure, no IO, browser-safe
// (same contract as emit.mjs). Math: Björn Ottosson's OKLab (public domain).
// Not a CLI: lives in scripts/lib/, outside validate-cli-conventions scope.
//
// contrast is injected (dependency parameter) so this module stays standalone
// and import-order independent of emit.mjs.

export const hexToRgb255 = (h) => {
  const s = h.replace("#", "");
  return [0, 2, 4].map((i) => parseInt(s.slice(i, i + 2), 16));
};

const s2l = (c) => {
  c /= 255;
  return c <= 0.04045 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4);
};
const l2s = (c) => {
  const v = c <= 0.0031308 ? 12.92 * c : 1.055 * Math.pow(c, 1 / 2.4) - 0.055;
  return Math.round(Math.min(1, Math.max(0, v)) * 255);
};

const oklabFromLinear = (r, g, b) => {
  const l = 0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b;
  const m = 0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b;
  const s = 0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b;
  const l_ = Math.cbrt(l),
    m_ = Math.cbrt(m),
    s_ = Math.cbrt(s);
  return {
    L: 0.2104542553 * l_ + 0.793617785 * m_ - 0.0040720468 * s_,
    a: 1.9779984951 * l_ - 2.428592205 * m_ + 0.4505937099 * s_,
    b: 0.0259040371 * l_ + 0.7827717662 * m_ - 0.808675766 * s_,
  };
};

export const oklabFromHex = (h) => oklabFromLinear(...hexToRgb255(h).map(s2l));

// Colour-vision deficiency, Machado, Oliveira and Fernandes 2009, severity 1.0, applied to
// linear sRGB.
const CVD = {
  deuteranopia: [
    [0.367322, 0.860646, -0.227968],
    [0.280085, 0.672501, 0.047413],
    [-0.01182, 0.04294, 0.968881],
  ],
  protanopia: [
    [0.152286, 1.052583, -0.204868],
    [0.114503, 0.786281, 0.099216],
    [-0.003882, -0.048116, 1.051998],
  ],
};
export const CVD_KINDS = Object.keys(CVD);

// The OKLab of a colour as someone with `kind` sees it (linear result clamped to [0, 1]).
export const simulate = (hex, kind) => {
  const matrix = CVD[kind];
  if (!matrix) throw new Error(`unknown colour-vision kind: ${kind}`);
  const v = hexToRgb255(hex).map(s2l);
  const [r, g, b] = matrix.map((row) =>
    Math.min(1, Math.max(0, row[0] * v[0] + row[1] * v[1] + row[2] * v[2])),
  );
  return oklabFromLinear(r, g, b);
};

function linFromOklab(L, a, b) {
  const l_ = L + 0.3963377774 * a + 0.2158037573 * b;
  const m_ = L - 0.1055613458 * a - 0.0638541728 * b;
  const s_ = L - 0.0894841775 * a - 1.291485548 * b;
  const l = l_ ** 3,
    m = m_ ** 3,
    s = s_ ** 3;
  return {
    r: 4.0767416621 * l - 3.3077115913 * m + 0.2309699292 * s,
    g: -1.2684380046 * l + 2.6097574011 * m - 0.3413193965 * s,
    b: -0.0041960863 * l - 0.7034186147 * m + 1.707614701 * s,
  };
}

export const hexToOklch = (h) => {
  const { L, a, b } = oklabFromHex(h);
  const C = Math.sqrt(a * a + b * b);
  let H = (Math.atan2(b, a) * 180) / Math.PI;
  if (H < 0) H += 360;
  return { L, C, H };
};

// The name of a primitive ink: <family>-<OKLCH L x 100, rounded half up>. The family comes from
// chroma and hue; the name says what the ink is and never names a role.
const HUE_FAMILIES = [
  [10, "crimson"],
  [25, "red"],
  [33, "vermilion"],
  [45, "ochre"],
  [80, "yellow"],
  [105, "olive"],
  [135, "green"],
  [165, "teal"],
  [195, "cyan"],
  [240, "blue"],
  [275, "violet"],
  [320, "magenta"],
  [345, "rose"],
];
export const primitiveName = (hex) => {
  const { L, C, H } = hexToOklch(hex);
  const n = Math.floor(L * 100 + 0.5);
  if (C < 0.005) return `gray-${n}`;
  if (C < 0.04) return `warm-${n}`;
  let family = "rose";
  for (const [from, name] of HUE_FAMILIES) if (H >= from) family = name;
  if (family === "ochre" && L >= 0.6) family = C >= 0.09 ? "amber" : "tan";
  if (family === "blue" && C >= 0.2) family = "cobalt";
  return `${family}-${n}`;
};

// In-gamut test on linear rgb.
const inGamut = ({ r, g, b }) =>
  r >= -1e-4 && r <= 1 + 1e-4 && g >= -1e-4 && g <= 1 + 1e-4 && b >= -1e-4 && b <= 1 + 1e-4;

// oklch → hex. If out of sRGB gamut, reduce chroma by bisection until in
// gamut (approximate gamut mapping — fine for a tweak tool; never clips a
// channel independently, which would shift hue).
export function oklchToHex(L, C, H) {
  const rad = (H * Math.PI) / 180;
  const build = (c) => linFromOklab(L, c * Math.cos(rad), c * Math.sin(rad));
  let lo = 0,
    hi = C;
  if (!inGamut(build(C))) {
    for (let i = 0; i < 24; i++) {
      const mid = (lo + hi) / 2;
      if (inGamut(build(mid))) lo = mid;
      else hi = mid;
    }
    C = lo;
  }
  const { r, g, b } = build(C);
  return (
    "#" +
    [r, g, b]
      .map(l2s)
      .map((v) => v.toString(16).padStart(2, "0"))
      .join("")
  );
}

// Solve lightness L in OKLCH so contrast(hex, bgHex) ≈ target, holding the
// given H/C. direction: 'lighter' | 'darker' (fg lighter or darker than bg).
// Returns { hex, L, ratio } or null when unreachable even at the hue's
// extremes — caller decides (reduce chroma, or report).
export function solveLightness(bgHex, H, C, target, direction, contrast) {
  const bgL = hexToOklch(bgHex).L;
  // contrast is monotonic in L on each side of the bg's own lightness.
  let lo = 0.0,
    hi = 1.0;
  if (direction === "darker") hi = bgL;
  else lo = bgL;
  let pass = null; // best (closest-to-target) passing candidate
  for (let i = 0; i < 40; i++) {
    const mid = (lo + hi) / 2;
    const hex = oklchToHex(mid, C, H);
    const ratio = contrast(hex, bgHex);
    if (ratio >= target) {
      // passing: remember it, then hunt closer to bg for a tighter fit
      if (!pass || Math.abs(ratio - target) < Math.abs(pass.ratio - target))
        pass = { hex, L: mid, ratio };
      if (direction === "darker") lo = mid;
      else hi = mid;
    } else {
      // not enough: move away from bg
      if (direction === "darker") hi = mid;
      else lo = mid;
    }
  }
  return pass;
}

// Re-solve a 7-step ramp: keep the current ramp's per-step contrast-vs-bg
// profile, replace hue/chroma with the anchor's. Returns new hex array or
// per-step null entries where unreachable (caller renders those as "out of
// gamut — lower chroma" hints).
export function solveRamp(rampHexes, bgHex, anchorHex, contrast) {
  const bgL = hexToOklch(bgHex).L;
  const anchor = hexToOklch(anchorHex);
  return rampHexes.map((hex) => {
    const target = contrast(hex, bgHex);
    const dir = hexToOklch(hex).L <= bgL ? "darker" : "lighter";
    const r = solveLightness(bgHex, anchor.H, anchor.C, target, dir, contrast);
    return r ? r.hex : null;
  });
}
