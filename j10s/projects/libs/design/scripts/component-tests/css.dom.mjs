// Stylesheet checks: happy-dom computes no layout, so these read the rules.
import { existsSync, readFileSync, readdirSync } from "node:fs";
import { assert, blocks, css, equal, root, rule, test } from "./harness.mjs";

const elements = css("elements.css");
const components = css("components/components.css");
const has = (decls, d) => assert(decls.includes(d), `missing "${d}" in: ${decls.trim()}`);

test("CSS: bare dialog and legend rules skip classed components", () => {
  assert(!/:where\(dialog\)/.test(elements), "a :where(dialog) rule reaches .ds-drawer");
  assert(!/:where\(legend\)/.test(elements), "a :where(legend) rule reaches .ds-radios__legend");
  has(rule(elements, ":where(dialog:not([class]))"), "box-shadow: var(--shadow-float)");
  has(rule(elements, ":where(legend:not([class]))"), "font: var(--type-label)");
});

test("CSS: Drawer drops the dialog frame and scrolls only its body", () => {
  const drawer = rule(components, ".ds-drawer");
  for (const d of ["border-radius: 0", "box-shadow: none", "overflow: visible"]) has(drawer, d);
  has(rule(components, ".ds-drawer--bottom .ds-drawer__panel"), "max-height: inherit");
  has(rule(components, ".ds-drawer__body"), "min-height: 0");
  assert(!/\.ds-drawer\s*\{[^}]*display:/.test(components), "display on a closed dialog");
});

test("CSS: the terminal output pre has no code-block frame", () => {
  const out = rule(components, ".ds-term__out");
  for (const d of ["background: none", "border: 0", "border-radius: 0"]) has(out, d);
});

test("CSS: component list items lose the bare list margin", () => {
  const m = components.match(/:where\(([^)]*(?:\([^)]*\))?[^)]*)\)\s*>\s*li\s*\{\s*margin: 0;/);
  assert(m, "no component li reset");
  const lists = [
    ".ds-entrygrid",
    ".ds-tag-list",
    ".ds-steps",
    ".ds-cv__highlights",
    ".ds-navbar__links",
  ];
  for (const c of lists)
    assert(m[1].includes(c), `${c} not in the li reset`);
});

test("CSS: the tooltip bubble is hoverable and keeps strong text visible", () => {
  assert(!/pointer-events: none/.test(rule(components, ".ds-tip__bubble")), "bubble not hoverable");
  has(rule(components, ".ds-tip__bubble::before"), "height: var(--space-xs)");
  const inks = ".ds-tip__bubble :where(strong, b, var, dfn, cite, samp, a)";
  has(rule(components, inks), "color: inherit");
});

test("CSS: an open Modal or Drawer locks the page scroll", () => {
  const lock = rule(components, "html:has(:is(.ds-modal, .ds-drawer):modal)");
  has(lock, "overflow: hidden");
  has(lock, "scrollbar-gutter: stable");
});

test("CSS: stacked table labels have empty alt text", () => {
  assert(components.includes('content: attr(data-label) / "";'), "no alt text on the label");
});

const colors = css("colors_and_type.css");
const motion = css("motion.css");

test("CSS: borders, rules and focus offsets read the tokens, not literal pixels", () => {
  const literal = /(?:^|\n)(?!\s*(?:\/\*|\*))[^\n]*(?:outline-offset: -?\d+px|\d+px (?:solid|dashed)|underline \d+px)/;
  for (const [name, text] of [["components.css", components], ["elements.css", elements]]) {
    const forced = text.indexOf("@media (forced-colors: active)");
    const scan = forced < 0 ? text : text.slice(0, forced);
    const hit = scan.match(literal);
    assert(!hit, `${name} has a literal width: ${hit && hit[0].trim()}`);
  }
});

test("CSS: no component restates the contrast widths that tokens.css already sets", () => {
  assert(!/data-contrast="more"\]\s+\.ds-/.test(components), "a [data-contrast] component rule");
  assert(!components.includes("@media (prefers-contrast: more)"), "a prefers-contrast copy");
});

test("CSS: headings read their type tokens", () => {
  const h4 = rule(colors, "h4,\n.ds-h4");
  has(h4, "font-size: var(--type-h4-size)");
  has(h4, "line-height: var(--type-h4-line-height)");
  for (const n of [1, 2, 3]) {
    const r = rule(colors, `.ds-prose :where(h${n})`);
    has(r, `font-size: var(--type-prose-h${n}-size)`);
    has(r, `font-weight: var(--type-prose-h${n}-weight)`);
  }
  has(rule(colors, ".ds-amount"), "font-weight: var(--type-h1-weight)");
});

test("CSS: motion reads the transition tokens", () => {
  const readout = rule(motion, ".ds-readout.is-read");
  has(readout, "var(--transition-long)");
  has(readout, "animation-timing-function: steps(12)");
  assert(!/\d{3}ms/.test(readout), "a literal duration");
  assert(motion.includes("(slow, 360ms)"), "the slow comment is stale");
  has(rule(components, ".ds-index"), "--ds-surface-from: translateY(calc(-1 * var(--space-md)))");
});

test("CSS: Drawer and IndexPanel enter and exit by transition on the surface tokens", () => {
  const [motion] = blocks(components, "@media (prefers-reduced-motion: no-preference)").filter(
    (b) => b.includes(".ds-drawer__panel"),
  );
  assert(motion, "no reduced-motion guard around the drawer motion");
  assert(!/@keyframes ds-(drawer|index)-in/.test(components), "a keyframe restarts when interrupted");
  has(motion, "display var(--transition-surface-exit) allow-discrete");
  has(motion, "overlay var(--transition-surface-exit) allow-discrete");
  has(motion, "transition: transform var(--transition-surface-exit)");
  has(motion, "transition: transform var(--transition-surface-enter)");
  assert(/@starting-style\s*\{[^{]*\{\s*transform: var\(--ds-surface-from\)/.test(motion), "no entry start");
});

test("CSS: the Rail opens by clip, never by animating its width", () => {
  const rail = rule(components, ".ds-rail");
  has(rail, "transition: clip-path var(--transition-base)");
  assert(!/transition:[^;]*width/.test(rail), "the rail animates width");
});

test("CSS: a disabled Slider drops its fill colour", () => {
  has(rule(components, ".ds-slider__input:disabled"), "--ds-fill-color: var(--color-border-strong)");
});

test("CSS: the selected Segmented key and the current page are sunk, not marked by a bottom line", () => {
  for (const sel of [".ds-segmented__option.is-selected", '.ds-pager [aria-current="page"]']) {
    const r = rule(components, sel);
    has(r, "border-color: var(--ds-bevel-pressed)");
    assert(!r.includes("border-bottom-color"), `${sel} keeps a bottom colour`);
  }
});

test("CSS: the Switch knob is visible when off", () => {
  const off = rule(components, ".ds-switch__input:not(:checked) + .ds-switch__track::before");
  has(off, "background: var(--color-surface-raised)");
  has(off, "border-color: var(--color-border-strong)");
});

test("CSS: Toast kinds share one word column and the close button meets the touch floor", () => {
  const word = rule(components, ".ds-toast__word");
  has(word, "min-inline-size: 7ch");
  assert(!/(?:^|\s)inline-size:/.test(word), "a fixed word column overflows a long kindLabel");
  has(rule(components, ".ds-toast__dismiss"), "min-inline-size: var(--touch-min)");
  has(rule(components, ".ds-alert__dismiss"), "min-inline-size: var(--touch-min)");
  has(rule(components, ".ds-toast"), "align-items: baseline");
  has(rule(components, ".ds-toast"), "box-sizing: border-box");
  has(rule(components, ".ds-toast__dismiss"), "min-block-size: var(--touch-min)");
  has(rule(components, ".ds-alert__dismiss"), "min-block-size: var(--touch-min)");
});

test("CSS: scrolling boxes carry a scroll cue", () => {
  const cue = rule(components, ".ds-table-scroll,\n.ds-codeblock pre");
  has(cue, "background-attachment: local, local, scroll, scroll");
  const at = cue.indexOf("background-image");
  const image = cue.slice(at, cue.indexOf(";", at));
  equal((image.match(/linear-gradient/g) ?? []).length, 4, "cue layers");
  const cover = image.match(/var\(--ds-scroll-bg, var\(--color-bg\)\)/g) ?? [];
  equal(cover.length, 2, "cover layers reading --ds-scroll-bg");
  assert(!cue.includes("--ds-scroll-bg:"), "the cue rule sets --ds-scroll-bg and blocks the surface's");
  const setters = [...components.replace(/\/\*[\s\S]*?\*\//g, "").matchAll(/(?:^|\n)([^{}@\n][^{}]*)\{([^}]*--ds-scroll-bg:[^}]*)\}/g)];
  for (const panel of [".ds-card--box", ".ds-alert", ".ds-modal", ".ds-drawer__panel"])
    assert(setters.some((m) => m[1].split(",").some((x) => x.trim() === panel)), `${panel} sets no --ds-scroll-bg`);
  has(rule(components, ".ds-codeblock pre"), "--ds-scroll-bg: var(--color-code-bg)");
});

test("CSS: error lines of Checkbox, RadioGroup and Slider have a style", () => {
  has(rule(components, '.ds-check__input[aria-invalid="true"]'), "border-color: var(--color-status-err)");
  has(rule(components, ".ds-radios > .ds-field__help"), "display: block");
});

test("CSS: Slider track rules are one engine each, since an unknown pseudo drops a list", () => {
  const lists = [...components.matchAll(/(?:^|\n)([^{}\n][^{}]*?)\s*\{/g)].map((m) => m[1]);
  for (const sel of lists.filter((l) => l.includes(".ds-slider__input"))) {
    for (const part of sel.split(",")) {
      const engine = /::-(webkit|moz)-/.exec(part)?.[1];
      assert(
        !engine || sel.split(",").every((p) => !p.includes(engine === "webkit" ? "::-moz-" : "::-webkit-")),
        `one selector list mixes engines: ${sel.replace(/\s+/g, " ")}`,
      );
    }
  }
  for (const [state, want] of [
    ['[aria-invalid="true"]', "border-color: var(--color-status-err)"],
    [":disabled", "border-color: var(--color-border)"],
  ])
    for (const pseudo of ["::-webkit-slider-runnable-track", "::-moz-range-track"])
      has(rule(components, `.ds-slider__input${state}${pseudo}`), want);
});

test("CSS: phone layouts keep the Changelog date, stack CvEntry and Rows", () => {
  const phone = blocks(components, "@media (max-width: 40em)").join("\n");
  assert(phone.includes(".ds-log__date"), "the Changelog date rule is outside the phone query");
  assert(!/\.ds-log__date\s*\{\s*display: none/.test(phone), "the date is hidden");
  assert(/\.ds-cv__head\s*\{\s*flex-direction: column/.test(phone), "CvEntry head not stacked");
  assert(/\.ds-ledger \.ds-row__main\s*\{\s*grid-column: 1 \/ -1/.test(phone), "Rows not stacked");
  assert(!/(?:^|\n)\.ds-cv__head\s*\{[^}]*flex-direction: column/.test(components), "stacked at every width");
});

test("CSS: forced colours keep token widths, so more contrast keeps its 3px outline", () => {
  const forced = blocks(components, "@media (forced-colors: active)").join("\n");
  const px = forced.match(/[^\n]*\b\d+px\b[^\n]*/);
  assert(!px, `a literal width after the forced-colours query: ${px}`);
  has(forced, "outline: var(--focus-ring-width) solid Highlight");
});

const gap = "calc(var(--layout-rail) - var(--layout-rail-collapsed))";

test("CSS: Rail clips the correct edge in both directions and opens on hover", () => {
  has(rule(components, ".ds-rail"), `clip-path: inset(0 ${gap} 0 0)`);
  has(rule(components, ".ds-rail:dir(rtl)"), `clip-path: inset(0 0 0 ${gap})`);
  has(rule(components, ".ds-rail:hover,\n.ds-rail:focus-within"), "clip-path: inset(0)");
  const [tablet] = blocks(components, "@media (hover: none) and (min-width: 53.75em)");
  has(rule(tablet, ".ds-rail,\n.ds-rail:dir(rtl)"), "clip-path: none");
  const [phone] = blocks(components, "@media (width < 53.75em)");
  has(rule(phone, ".ds-rail,\n.ds-rail:dir(rtl),\n.ds-rail:hover,\n.ds-rail:focus-within"), "clip-path: none");
});

test("CSS: the Reading grid reserves the rail column only beside a Rail", () => {
  const [tablet] = blocks(components, "@media (hover: none) and (min-width: 53.75em)");
  assert(!/(?:^|\n)\s*\.ds-reading\s*\{/.test(tablet), "every Reading reserves the rail");
  const r = rule(tablet, ".ds-reading--rail,\n.ds-reading:has(.ds-rail)");
  has(r, "[full-start] var(--layout-rail)");
});

test("CSS: the side column and the bottom strip never both apply at 53.75em", () => {
  const strip = blocks(components, "@media (width < 53.75em)").join("\n");
  assert(strip.includes(".ds-rail__strip"), "the strip rules are outside the strict query");
  assert(components.includes("@media (min-width: 53.75em)"), "no side-column query");
  const loose = blocks(components, "@media (max-width: 53.75em)").join("\n");
  assert(!loose.includes(".ds-rail"), "a rail rule applies at exactly 53.75em beside the side column");
});

test("CSS: Breadcrumb and Tag links reach the touch floor in both axes on coarse pointers", () => {
  const [coarse] = blocks(components, "@media (pointer: coarse)");
  has(rule(coarse, ".ds-breadcrumb a"), "min-width: var(--touch-min)");
  has(rule(coarse, ".ds-btn--link,\n.ds-breadcrumb a,\n.ds-toast__action"), "min-height: var(--touch-min)");
  const tag = rule(coarse, "a.ds-tag,\n.ds-tabs__tab,\n.ds-pager a");
  has(tag, "min-height: var(--touch-min)");
  has(tag, "min-width: var(--touch-min)");
});

test("CSS: Slider tracks fill with --ds-fill-color", () => {
  const track = rule(components, ".ds-slider__input::-webkit-slider-runnable-track");
  has(track, "linear-gradient(var(--ds-fill-color), var(--ds-fill-color))");
  has(rule(components, ".ds-slider__input::-moz-range-progress"), "background: var(--ds-fill-color)");
});

test("CSS: the coarse Pagination gap comes after the base gap", () => {
  const code = components.replace(/\/\*[^]*?\*\//g, (c) => " ".repeat(c.length));
  const base = code.indexOf("\n.ds-pager {");
  const coarse = code.indexOf("@media (pointer: coarse) {\n  .ds-pager {");
  assert(base >= 0 && coarse >= 0, "a Pagination gap rule is missing");
  assert(coarse > base, "the coarse gap precedes the base gap and loses");
  const [first] = blocks(components, "@media (pointer: coarse)");
  assert(!/(?:^|\n)\s*\.ds-pager\s*\{/.test(first), "a dead .ds-pager rule is left in the early block");
});

test("CSS: a long Toast word column is capped and the error edge keeps the message at the same x", () => {
  const word = rule(components, ".ds-toast__word");
  has(word, "max-inline-size: 12ch");
  has(word, "overflow-wrap: anywhere");
  has(rule(components, ".ds-toast__body"), "min-width: 8ch");
  const err = rule(components, ".ds-toast--err");
  has(err, "var(--border-hairline) - var(--border-rule)");
  has(err, "padding-inline:");
});

test("CSS: only the padding of every IndexPanel row sets its inline inset, never the current row alone", () => {
  has(rule(components, ".ds-index__row"), "padding: var(--space-md);");
  const cur = rule(components, '.ds-index__row[aria-current="page"]');
  assert(!/padding/.test(cur), "the current row pads differently and moves its columns");
});

test("CSS: an invalid Slider fills in the error colour, before the disabled override", () => {
  has(rule(components, '.ds-slider__input[aria-invalid="true"]'), "--ds-fill-color: var(--color-status-err)");
  assert(
    components.indexOf('.ds-slider__input[aria-invalid="true"] {') <
      components.indexOf(".ds-slider__input:disabled {"),
    "disabled must win over invalid",
  );
});

test("CSS: the #open previews wait for the effect that makes the trigger work", () => {
  for (const c of ["Menu", "Popover"])
    has(css(`components/${c}/preview.html`), "el.popoverTargetElement");
  const tip = css("components/Tooltip/preview.html");
  has(tip, 'el.hasAttribute("aria-describedby")');
  has(tip, "requestAnimationFrame(() => fn(el))");
});

test("CSS: the #open previews stop polling after a bounded number of frames", () => {
  for (const c of ["Menu", "Popover", "Tooltip"]) {
    const src = css(`components/${c}/preview.html`);
    has(src, "frames = 300");
    has(src, "whenReady(sel, ready, fn, frames - 1)");
    has(src, "console.warn(");
  }
});

test("CSS: specimen copy follows design-components(7): danger Button for Delete, Tooltip repeats its trigger", () => {
  const modal = css("components/Modal/preview.html");
  assert(/ds-btn--danger".*"Delete draft"/.test(modal), "Delete draft is not a danger Button");
  const tip = css("components/Tooltip/preview.html");
  assert(!tip.includes("ctrl + k"), "a Tooltip adds text its trigger does not carry");
  has(tip, '{ content: "ipsum", side: "bottom" }');
  has(tip, 'h(Tooltip, { content: "Copy" },');
  has(tip, '"aria-label": "Copy" }');
  assert(!tip.includes("h(\"strong\""), "a Tooltip holds plain text only");
});

test("CSS: layout: Rail toggle centred, stacked figures spaced, Steps glyph on the title line", () => {
  const [strip] = blocks(components, "@media (width < 53.75em)");
  has(rule(strip, ".ds-rail__toggle"), "align-items: center");
  has(rule(components, ".ds-figure"), "margin: 0 0 var(--space-md)");
  has(rule(components, ".ds-figure:last-child"), "margin-block-end: 0");
  has(rule(components, ".ds-steps__step"), "align-items: start");
  has(rule(components, ".ds-steps__glyph"), "block-size: var(--ds-step-line)");
  has(rule(components, ".ds-steps__index"), "block-size: var(--ds-step-line)");
  const rail = css("components/Rail/preview.html");
  has(rail, "ds-reading ds-reading--rail");
  const icons = css("components/Icon/preview.html");
  has(icons, "text-overflow: ellipsis");
});

test("CSS: the radio is a single-colour ring and only a checkbox shows the indeterminate minus", () => {
  has(rule(components, '.ds-check__input[type="radio"]'), "border-color: var(--color-border)");
  assert(!components.includes(".ds-check__input:indeterminate"), "a radio can match :indeterminate");
  has(
    rule(components, '.ds-check__input[type="checkbox"]:indeterminate::before'),
    "height: var(--border-rule)",
  );
  assert(!components.includes("The radio is square too"), "the stale radio comment is back");
});

test("CSS: the selected Tab marker stays thicker than the baseline in every context", () => {
  const m = rule(components, '.ds-tabs__tab[aria-selected="true"]::after');
  has(m, "height: calc(var(--border-hairline) + var(--border-marker))");
  has(m, "bottom: calc(var(--border-hairline) * -1)");
});

test("CSS: native radio is drawn with a ring, text fields use the column, disabled inputs are flat", () => {
  const radio = rule(elements, ':where([type="radio"]:not([class]))');
  has(radio, "appearance: none");
  has(radio, "border-width: var(--border-bevel)");
  has(radio, "border-style: solid");
  has(radio, "border-color: var(--color-border)");
  has(radio, "border-radius: 50%");
  const field = rule(
    elements,
    ':where(\n    input:not([class]):not([type="checkbox"], [type="radio"], [type="range"], [type="color"],\n        [type="file"], [type="button"], [type="submit"], [type="reset"], [type="image"],\n        [type="hidden"]),\n    textarea:not([class]),\n    select:not([class])\n  )',
  );
  has(field, "inline-size: min(100%, 28rem)");
  const checked = rule(elements, ':where([type="radio"]:not([class]):checked)');
  has(checked, "box-shadow: inset 0 0 0");
  assert(!/gradient/.test(elements.replace(/\/\*[^]*?\*\//g, "")), "a gradient in elements.css");
  has(rule(elements, ':where([type="radio"]:not([class])[aria-invalid="true"], [type="radio"]:not([class]):user-invalid)'), "border-color: var(--color-status-err)");
  const forced = blocks(elements, "@media (forced-colors: active)").join("");
  has(forced, "appearance: auto");
  const box = rule(elements, ':where([type="checkbox"]:not([class]), [type="radio"]:not([class]))');
  assert(!box.includes("margin"), "a margin on a checkbox or radio");
  const off = rule(
    elements,
    ":where(input:not([class]):disabled, textarea:not([class]):disabled, select:not([class]):disabled, button:not([class]):disabled)",
  );
  has(off, "border-width: var(--border-hairline)");
  has(rule(elements, ':where([type="color"]:not([class]))'), "padding: 0");
  has(rule(elements, ':where([type="color"]:not([class]))::-webkit-color-swatch'), "border: 0");
  has(rule(elements, ':where([type="color"]:not([class]))::-moz-color-swatch'), "border: 0");
});

test("CSS: small fixes: EntryGrid icon box, SkillMatrix row padding, Link underline, preview borders", () => {
  const icon = rule(components, ".ds-entrygrid__icon");
  has(icon, "inline-size: 1.5em");
  has(icon, "block-size: 1.5em");
  has(rule(components, ".ds-skills__row"), "padding: var(--space-xs) 0");
  has(rule(components, ".ds-link"), "text-decoration-skip-ink: none");
  for (const c of ["Grid", "Stack"])
    has(css(`components/${c}/preview.html`), "border: var(--border-hairline) solid var(--color-border)");
  has(css("components/SectionHead/preview.html"), "marginBlockStart");
  has(css("components/Stack/preview.html"), "row · wrap · gap sm");
});

test("render-previews.sh: the 150px window floor is cropped back to the measured content height", () => {
  const script = css("scripts/render-previews.sh");
  has(script, 'content=$measured\n      [ "$measured" -lt 150 ] && measured=150');
  has(script, 'magick "$out/$n-$mode.png" -crop "x${content}+0+0"');
});

test("harness: blocks() and rule() skip braces in comments and strings and reject open input", () => {
  const css1 = '@media (x) {\n  /* } */\n  .a { content: "}"; color: red; }\n  .b { top: 0; }\n}\n.c { left: 0; }';
  const [body] = blocks(css1, "@media (x)");
  has(body, ".b { top: 0; }");
  has(rule(body, ".a"), 'content: "}"');
  has(rule(css1, ".c"), "left: 0");
  let err = "";
  try {
    blocks("@media (x) { .a { top: 0; }", "@media (x)");
  } catch (e) {
    err = String(e);
  }
  assert(/no closing brace/.test(err), "an unclosed block did not throw: " + err);
  const mention = "/* @media (x) and later */ @media (x) and (y) { .a { top: 0; } }\n@media (x) { .z { top: 1px; } }";
  const found = blocks(mention, "@media (x)");
  equal(found.length, 1, "only the block with its own brace counts");
  has(found[0], ".z");
});

test("CSS: every literal class in a component is a ds- class of the component sheet", () => {
  const dir = `${root}/components`;
  const names = readdirSync(dir).filter((n) => existsSync(`${dir}/${n}/${n}.jsx`));
  for (const n of names) {
    const src = readFileSync(`${dir}/${n}/${n}.jsx`, "utf8");
    for (const [, list] of src.matchAll(/className="([^"]*)"/g))
      for (const c of list.split(/\s+/).filter(Boolean))
        assert(c.startsWith("ds-"), `${n}.jsx uses "${c}", which components.css does not define`);
  }
});
