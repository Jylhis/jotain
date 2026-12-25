# Changelog

All notable changes to the Jylhis design system are documented here.
The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/)
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

Token sources: [`tokens/`](./tokens) (DTCG 2025.10). Contract and consumer
guide: [`design.7`](./design.7).

## [Unreleased]

## [6.0.0] - 2026-10-30

Follows the Jylhis v3 Design System artifact as it now stands. Amber splits
the way the Bloomberg terminal does: an amber frame, paper-white content and
blue links. Every mode gets a contrast variant, and the fonts move to one
variable Jost with the latin subset only.

### Breaking changes

- Amber content is paper-white (`text` #f2ede4), not amber. Amber stays on the
  frame: `rule`, `bevel-edge`, `primary` and the new `label`.
- Links are blue in both modes (#1e4f8a, #8ab8ff), always underlined 2px.
  `accent` follows, since it is an alias of `link`.
- `border` reaches 3:1 on every ground (#847c6e, #786e60) and `border-strong`
  is one step darker. In Paper they alias `text-faint` and `text-muted`.
- `status-info` is teal (#00695e, #4fd1bd): blue means link, never state.
- ANSI slots follow the artifact's 16-slot table; blue is the link blue.
- Fonts: `jost-latin-wght-normal.woff2` replaces the static Jost files, and
  every `*-latin-ext-*` file is gone. Other scripts fall back.
- The Avatar component is removed.

### Added

- `label`: the mono field name beside a value, table heads and keys; ochre by
  day, amber by night (`--color-label`).
- Contrast variants on a separate axis: `data-contrast="more"` on `<html>`, or
  `prefers-contrast: more` when the attribute is absent. Every text role at
  7:1 where the artifact reaches it, borders at 4.5:1, plus structural CSS
  (2px borders, thicker underlines and focus ring, no halftone).
- `Jylhis.mode` (`get`, `set("light"|"dark"|"system")`, `toggle`),
  `Jylhis.contrast.set("more"|"system")` and
  `Jylhis.density.set("compact"|"default"|"comfortable")` in the bundle.
- Components: Link, Quote, Footer, SkipLink, Figure (with Sidenote) and
  Inputs (textarea, search, date, file).

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- Buttons and controls follow the artifact's bevel: body type, `control-h`
  minimum height, a 1px sink when pressed; fields are recessed.
- Variable Jost (wght 100 to 900) comes from `@fontsource-variable/jost`
  5.3.0; Fira Sans and IBM Plex Mono are still subset from nixpkgs.

## [5.0.0] — 2026-10-30

The "Jylhis v3" look: warm Paper with one red signal by day, Amber on black by
night. The modes keep the ids `light` and `dark`; only the display names change.
Type is Jost, Fira Sans and IBM Plex Mono, self-hosted from nixpkgs. There is one
2px corner, a hybrid bevel on pressables only and at most one halftone per page.

### Breaking changes

- `accent` is no longer a colour of its own. It is a deprecated alias of `link`
  (ink by day, amber by night), so interaction is ink and not orange.
- The 7-step ramps and the `--shadow-raised` and `--shadow-keycap` values are
  removed. The two shadow variables stay as `none` until 6.0.
- The radius scale collapses to one 2px corner and `--type-scale-N` becomes an
  alias of the named type styles.
- The fonts change, and the font files are renamed (see below).
- base16 and the ANSI palette are mapped by role; ANSI slot 11 is no longer the
  accent.
- Labels are lowercase and the focus ring changes colour.

### Added

- `primary`, the one red signal, with `on-primary` (`--color-primary-foreground`),
  `primary-hi`, `primary-lo` and `primary-edge`.
- Roles `link`, `link-underline-hover`, `focus-ring`, `rule` and the bevel set
  `bevel-face`, `bevel-hi`, `bevel-lo` and `bevel-edge`.
- A `chart` group, `chart-1` to `chart-5` and `chart-ink` (the Du Bois colours),
  and the `halftone-dot` overlay with `--halftone-pitch` and `--halftone-dot-radius`.
- DTCG aliases. One hex has one owner per mode, and 14 of the 16 ANSI slots are
  role aliases. The resolver is in `scripts/lib/resolve.mjs` and `nix/palette.nix`.
- Named type styles `display`, `h1`, `h2`, `h3`, `lead`, `body`, `ui`, `ui-strong`,
  `small`, `data`, `label` and `code`, emitted as `--type-<name>-size`,
  `-line-height`, `-weight` and a shorthand.
- Border widths `--border-rule`, `--border-bevel` and `--border-bevel-edge`; layout
  tokens `--layout-max`, `--layout-measure` and `--layout-rail`; `--transition-press`.
- `Icon` and the stroked icon set in `icons/` (18 SVG files); `Halftone` and `BarChart`.
- `nix/webfonts.nix`, `just fonts`, `checks.fonts` and `fonts/manifest.json`;
  `fonts.css` is generated from the manifest. `nix/fonts.nix` and `lib.fonts`
  give the family names and packages to consumers.
- Role templates (`{{token:role}}`, filters `|bare` and `|gpl`) for every file in
  `platforms/_reference/`, and `platforms/gtk/jylhis.css.in` for GTK.
- Opt-in `--signal` and `--signal-foreground` in the shadcn sheet and a `signal`
  colour in `tailwind.preset.cjs`.
- `tokens-import` accepts `paper,amber` and bare or `color-*` names, is alias-aware,
  and imports type, border, layout, z-index and float shadow.
- Man pages `design-philosophy(7)` and `design-desktop(7)`.

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- Paper is `#f4efe4` with ink `#22201c`. Amber is `#0b0b0b` with amber ink
  `#ffa028`. The display names are Paper and Amber.
- Headings are Jost 500, text is Fira Sans, data is IBM Plex Mono. `--font-numeric`
  is an alias of `--font-mono`.
- Links are ink with a 2px underline. Buttons, inputs, tables, `hr`, `code` and `kbd`
  take the bevel, the recessed field and the rule treatments.
- Amber `selection-bg` is solved to `#402400` so text on it holds 7:1.
  `solve-palette.mjs` is a claim solver.
- Syntax claims take the measured floors on the code ground (6.5, 5.5 and 5.3).
- `--shadow-float` takes new values; the z-index values are 0, 10, 40, 50, 60 and 100
  (the order is unchanged).
- The coarse-pointer touch floor is 44px.
- ANSI slot 11 is `primary` in Amber and a dark yellow in Paper. The validator
  checks this per mode.
- The shadcn `--primary` stays on ink; `--ring` is `focus-ring`. The Charm palette
  gains Primary, Link, Rule and FocusRing.
- The theme-color metas are `#f4efe4` and `#0b0b0b`.
- Platform references and the GTK sheet are filled from templates, not by hex swaps.
- `design.7` is rewritten for 5.0.

### Removed

- The Geist and Instrument Serif font files and licences.
- The 6x7 colour ramps, `--shadow-raised` and `--shadow-keycap` values, and the
  `--radius-*` steps other than the one corner (the names remain as aliases).

### Upgrading from 4.x

- Font files (there are no shims):
  - `instrument-serif-latin-400-normal.woff2` becomes `jost-latin-500-normal.woff2`;
  - `geist-latin-wght-normal.woff2` becomes `fira-sans-latin-400-normal.woff2`;
  - `geist-mono-latin-wght-normal.woff2` becomes `ibm-plex-mono-latin-400-normal.woff2`;
  - read `fonts/manifest.json` for the full list.
- Accent: `accent` now resolves to ink. Use `link` for interaction, `text` for ink
  and `primary` for the red signal. Red is never text. In shadcn, use `--signal`
  and the `signal` Tailwind colour for the red.
- Ramps and shadows: replace `--color-<role>-1` to `-7` with a semantic role, and
  remove `--shadow-raised` and `--shadow-keycap`.
- Radius: every `--radius-*` is 2px, except `--radius-xs`, which is 0.
  `--radius-pill` is also 2px.
- Type: `--type-scale-N` maps to the named styles. 0 is display, 1 is h1, 2 is h2,
  3 is lead, 4 is h3, 5 is body, 6 is ui, 7 is small, 8 is data and 9 is label.
  Body grows from 1.0625rem to 1.125rem and ui text from 0.95rem to 1rem.
- z-index: use `--z-*`; the values changed to 0, 10, 40, 50, 60 and 100.
- base16: base02 is `selection-bg`, base09 is `syntax-number`, base0D is
  `syntax-function` and base0F is `syntax-docstring`. Remap Stylix and other
  consumers.
- ANSI 11: it is amber in Amber only. In Paper it is a dark yellow.
- Focus ring: it is `focus-ring` (ink in Paper, light amber in Amber), not the accent.
- Labels: `.ds-label` is lowercase, with no tracking. Write label text in lowercase.
- Display names: Paper and Amber (ids unchanged). The artifact import accepts both
  `light,dark` and `paper,amber`.
- Theme colour: set the `theme-color` meta to `#f4efe4` and `#0b0b0b`.

## [4.0.0] — 2026-10-28

### Added

- Standard components, native HTML first and no new dependencies:
  `Checkbox`, `RadioGroup`, `Switch`, `Select`, `Slider` (forms); `Card`,
  `Avatar`, `Accordion` (content); `Tooltip`, `Progress`, `Popover`,
  `Drawer` (feedback); `Menu` (actions); `Navbar` (navigation); `Stack`,
  `Grid` (layout). Popover and Menu use the popover API and dock as a bottom
  sheet below 40em; Drawer and Modal share `<dialog>`; the Navbar folds its
  links into a `<details>` menu on phones.
- `elements.css`: every standard HTML element styled with no class names
  (h5/h6, lists, `dl`, quotes, `hr`, figures, `pre`/`kbd`/`samp`, the inline
  phrase elements, tables, every form control, `fieldset`, `details`,
  `dialog`, popovers, `progress`/`meter`). All rules sit in `:where()`, so any
  class wins. `styles.css` and the artifact bundle include it; jylhis-com,
  jotain-site and close-the-window import it. The artifact has an Elements
  page.
- `--shadow-raised`: a faint resting shadow for buttons, cards, plates,
  alerts, callouts, code and terminal blocks; pressing a button drops it.
  `Empty` is recessed instead.
- `Alert` takes `actions` (a row of buttons) and `onDismiss` (a ✕ in the
  head).
- `.ds-tok-*` classes colour highlighted code by syntax role.
- `Button variant="icon"`: a square keycap for one glyph. `Modal` takes
  `closeOnBackdrop` (native `closedby="any"` with a click fallback).
- `--shadow-keycap` (buttons only): a lit top edge, a shaded bottom band and
  a drop. Buttons have 4px corners and sink 1px when pressed.
- `just test-components` (part of `just test`): component behaviour tests in
  happy-dom, run by `scripts/test-components.mjs`. React and happy-dom come
  from Bun's auto-install, pinned in the script.

### Fixed

- Buttons look like buttons: ghost and search buttons take a `border-strong`
  outline (3:1, the WCAG minimum for a control) and every button a 2px
  keycap bottom edge that flattens when pressed or disabled.
- `Modal` fits a phone: border-box, at most the viewport less a gutter, and
  its actions wrap, then stack full width below 40em.
- `Table` scales: `layout="stack"` (default) turns rows into label/value
  blocks below 40em, `layout="scroll"` keeps the grid in a focusable
  scrolling frame. Cell padding is even (`--space-sm`).
- Mobile: on coarse pointers, tabs, page links, breadcrumb links, the toast
  dismiss and link buttons now have a 40px touch box. `Legend` `columns` is a
  maximum, so narrow screens drop columns instead of crushing the readings.
- Changelog title links get a 40px tap area on touch (inline padding, so
  the lines do not move). Terminal lines and output wrap long tokens instead
  of clipping them at the frame.
- `platforms/shadcn/tokens.css` carries `--touch-min`, `--control-h` and the
  two type floors, so Tailwind consumers need no second sheet.
- Warn ink on paper is darker (`#8a5b00` to `#7c5200`, ANSI yellow with it):
  the warning Alert head read 4.01:1 on its 10% tint over `surface`, now
  4.64:1. Every status colour claims 4.5:1 on `bg`, `bg-subtle`, `surface`,
  `surface-raised` and its 10% tint over `surface` and over `surface-raised`,
  in both modes; a claim can name a `tint`, and `validate-tokens.mjs`
  measures it. Dark err is lighter (`#ff5f70` to `#ff6775`, ANSI red with
  it): on its tint over `surface-raised` it read 4.48:1, now 4.64:1. Dark ok
  holds 4.52:1 there.
- `ProjectCard` keeps its own look: the `Card` rules later in
  `components.css` overrode its `subtle` fill and border and gave it a 4px
  radius, a flex column gap and a body-face title. `Card` renders
  `ds-card ds-card--box` and its block is scoped to `.ds-card--box`.
- A `data-mode` scope sets its own `--focus-ring`, `caret-color`, ink and
  ground (`:where([data-mode])`), so a light panel in a dark page no longer
  takes the dark accent ring (2.32:1) or the page's text colour. The scope
  rule sits in the cascade layer `ds.base`, which `tokens.css` declares
  first: unlayered rules and utility classes in later layers (Tailwind) both
  override it. Import the design sheets before such a framework.
- `border-strong` holds 3:1 on all four grounds, claimed in the tokens:
  dark `#5d5d5c` to `#6f6f6e` (2.30:1 on `surface-raised`, now 3.01:1),
  light `#8c8c8b` to `#828180` (2.60:1 on `surface`, now 3.01:1). Field
  edges and button sides meet the WCAG 3:1 control minimum on every panel.
- `Field` input: resting border is `border-strong` (3:1), and on coarse
  pointers the text is at least 1rem. The `Modal` close button has the
  touch box. `Steps` numbers use `text-muted`, not `text-faint`.
- `Table` columns take `labelText`; a node `label` falls back to its text,
  so the stacked layout labels every value.
- `elements.css` leaves `hidden="until-found"` to the browser, and its bare
  label rule no longer reaches classed labels.
- The Tailwind preset's `dark:` variant follows the OS like the sheet does,
  and never applies in print.
- `platforms/mako/config` and `platforms/waybar/style.css` are generated
  from the tokens (they carried the v3 palette) and validated.
- The mako, waybar, rofi and Ghostty files, the qt5ct fragment and the
  `tuiFallback` stack name Geist Mono, the 4.0 mono face, not IBM Plex Mono.
  The `geist-font` package carries it.
- `just artifact` no longer deletes `project/design-system.json`, the
  artifact's own index, when it exports into an existing folder;
  `validate-artifact-export.mjs` checks it.
- base16 `base07` is `text-heading`, the strongest ink, not `surface-raised`.
  Consumers paint `base07` as ANSI 15 (bright white), and the ground there
  read 1.31:1 on `bg` in Black and 1.04:1 in Paper; it is now the token
  ANSI 15 (18.23:1 and 16.85:1). `validate-tokens.mjs` holds ANSI 15 and
  `base07` at 7:1 on `bg` and keeps them equal. marchyo's `jylhis-palette.nix`
  follows, and its `tokenSlots` moves `surface-raised` to `base01`.
- GTK: `destructive_color` and `destructive_bg_color` are `destructive`
  (`#78001d` / `#ffb2b4`), not `status-err`, with its foreground pair as
  the label. `error_*` keeps the status colour.
- Plymouth: `scripts/generate.mjs` writes both themes from the tokens
  (`bg`, `text-heading` wordmark, `accent` spinner); they carried the v3
  colours (`#0c0f14`, spinner `#f5a351`). They stay tracked and
  `validate.mjs` checks them. The unused `_reference/plymouth` copies are gone.
- Kvantum: the theme is `Jylhis<Mode>/Jylhis<Mode>.kvconfig` with a
  `[GeneralColors]` section, the format Kvantum reads, not an XML
  `<palette>` file Kvantum ignores. The qt5ct fragment selects the `kvantum`
  style and leaves the palette to it instead of pointing at a missing qt5ct
  colour scheme.
- `Popover` (and `Menu`): the trigger is the native invoker
  (`popoverTargetElement`), not a script toggle on click. A click on the
  trigger of an open panel closed it on pointerdown and then opened it again.
  An inline `onOpenChange` no longer drops the scroll and resize listeners
  while the panel is open. New prop: `triggerProps`.
- `Menu`: a list with no enabled item no longer throws on an arrow key.
  ArrowUp with no item focused goes to the last item. ArrowDown and ArrowUp
  on the trigger open the menu on the first and last item. Tab and focus
  that leaves the panel close it. Letters jump to the next item by label.
- `Modal` and `Drawer`: the light dismiss fallback closes only when the
  press and the click both land on the backdrop, so a text selection
  dragged out of the panel no longer closes it. Where the browser has
  `closedby`, the fallback stays out. `Drawer` sets `closedby="any"` and
  tests the dialog box like `Modal`.
- An open `Modal` or `Drawer` locks the page scroll and keeps the scrollbar
  gutter.
- `Drawer` no longer takes the bare `dialog` radius, shadow and scroll box.
  The bottom sheet caps its panel at 85dvh, so only the body scrolls and the
  head with its close button stays.
- `elements.css` rules no longer leak into components: the `dialog` and
  `legend` rules take only class-less elements (the `RadioGroup` legend is
  no longer uppercase); component lists (`EntryGrid`, `Navbar`, `Tag`,
  `Steps`, `CvEntry`, list `Grid` and `Stack`) reset the bare `li` margin;
  the `Terminal` output drops the bare `pre` frame.
- `Tooltip`: Escape hides a shown bubble wherever focus is, and stops there,
  so it does not also close a surrounding `Modal`. The bubble can be
  hovered (WCAG 1.4.13), and strong text in it is visible: it took the
  heading ink, which is the bubble's ground.
- `Table`: a label's text is trimmed and an element sibling is a separate
  word (`Size KB`); a blank label sets no `data-label`. The scroll frame is
  named by its caption (`aria-labelledby`), also when the caption is a node.
  Screen readers no longer read a stacked label twice (`content` alt text).
- `Select` with a `placeholder` and no value starts on the placeholder; the
  browser picked the first option. `Checkbox` keeps `indeterminate` after a
  click until the parent clears it. A `RadioGroup` option's help describes
  its input (`aria-describedby`). `Accordion` keys no longer collapse to
  `[object Object]` for node titles. The `Navbar` menu closes on Escape and
  on a press outside.
- The component bundle keeps React keys: its JSX shim dropped the key
  argument of the automatic runtime.

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- Syntax colours follow Emacs Modus for hue and Leuven for emphasis: the
  magenta family for keywords, functions and builtins, cyan for types and
  variables, green strings, blue numbers. Keywords and function names are
  bold, comments and docstrings italic. On the Paper code fill the magenta
  family holds 7:1 and the rest at least 5.5:1; on the Black code fill every
  role holds 7:1 except the docstring (6.63:1). The comment is quieter on
  purpose: 5.66:1 in Paper and 6.31:1 in Black. The syntax claims measure the
  code fill (`bg-subtle`), so `validate-tokens.mjs` checks these figures.
- Buttons are fuller keycaps: the ghost and search buttons get a raised fill
  and a text-colour bottom edge.
- The CellGroup / Cell arrow is twice the size.
- `elements.css` styles only class-less `details` and `summary`, so the
  Navbar menu and Accordion keep their own look; the Navbar no longer jumps
  when its menu opens.
- Component previews use lorem ipsum instead of project examples. The
  Elements dialog closes with a button, not `form method="dialog"`, which the
  artifact frame blocks.
- design(7) is about 40% shorter.
- design(7) drops HISTORY and BUGS; the platform references no longer carry
  hexes outside the tokens, so the validator has no exception list.
- A page with no `data-mode` now follows the OS (`prefers-color-scheme`)
  in `tokens.css` and `platforms/shadcn/tokens.css`; an explicit
  `data-mode` (or the shadcn `.light`/`.dark` class) still wins, and on any
  element it scopes that subtree to one mode. Both modes set
  `color-scheme`, and both sheets print in Paper.
- **Breaking:** `Table` no longer gives each row's first cell
  `role="rowheader"`. Pass `rowHeader` to render it as `<th scope="row">`
  when the first column names the row.
- **Breaking:** `Table` defaults to `layout="stack"`, so below 40em every
  `Table` renders its rows as label/value blocks, not a grid. Pass
  `layout="scroll"` to keep the grid in a scrolling frame. Hand-written
  `.ds-table` markup does not change; it stacks only with `.ds-table--stack`.
  No consumer in `usr.sbin/` or `lib/` renders `Table` today.
- **Breaking:** a new look. Paper (`#f2f2f0`) and black (`#0a0a0a`) grounds
  with near-neutral inks, and one accent: international orange
  (`#b33a00` / `#ff7a33`). The accent holds AA on paper; links keep their
  underline. Warn is amber and err crimson, kept apart from the accent.
  The light `scrim` ink is Black (`#0a0a0a`), not the heading ink, so a hex
  names one role per mode for the runtime theme swap.
- **Breaking:** type is Instrument Serif (display), Geist (text) and Geist
  Mono (labels, data, code, figures). Zilla Slab, Hanken Grotesk, IBM Plex
  Mono and IBM Plex Sans Condensed are removed from `fonts/`;
  `--font-numeric` remains as a mono alias.
- **Breaking:** the `brand`, `contour` and `decorator` roles and their
  ramps are removed from the CSS tokens (`nix/palette.nix` and the shadcn
  sheet keep aliases). The `survey` motion token is now `long`;
  `.ds-contour-draw` is removed.
- Radii are 0 / 2 / 2 / 4 / 4px. Plate is a framed panel with a label
  strip; `.ds-frame`, `.ds-rule` and `.ds-label` are new.
- `platforms/shadcn/tokens.css` is generated from the tokens.
- `scripts/solve-palette.mjs` derives the palette from a few seeds.

#### Earlier changes of the 4.0 cycle

#### Changed

- **Breaking:** the token sources move from `tokens.core.json` +
  `themes/jylhis.json` to DTCG 2025.10 files under `tokens/` (a resolver, a
  base set and light/dark mode contexts). The npm export `./tokens/*` replaces
  `./tokens.core.json` and `./themes/*`. Nix readers use `nix/palette.nix`,
  which now also returns `theme`, the colour roles in both modes.
- Ghostty, console, base16 and fzf palettes and the Charm Go palette are
  generated from the tokens. Light-mode terminal colours change: the old
  references had drifted from the token ANSI palette (slot 11 was the brand,
  not the accent).
- **Breaking (Go):** `jylhis.Chalk` and `jylhis.Graphite` are removed with the
  retired monochrome theme.
- The component bundle global is `window.Jylhis`.
- The Markdown documents (README, DESIGN, docs/, KEYBOARD and the platform
  READMEs) become one manual page, `design.7`.

#### Removed

- The specimen showcase (`index.html`, `preview/`, `prototypes/`, `mocks/`,
  the palette, font and markdown pages) in favour of the Design System
  artifact; `components/*/card.html` becomes `preview.html`.
- The theme workbench; `scripts/tokens-import.mjs` applies edits made in the
  artifact instead.
- `themes/mono.json`.
- **Breaking:** the project's own `flake.nix` / `flake.lock`. The published
  repository now carries the generated flake, which exposes only the combined
  theme package (`packages.<system>.design` / `default`). The Home Manager,
  NixOS and darwin modules, the overlay, the per-target packages and
  `lib.{mkPalette,toBase16Scheme}` move to `nix/exports.nix`: pin the repo as
  a non-flake input and `import "${jylhis-design}/nix/exports.nix" { inherit lib; }`
  (see [`docs/INTEGRATION.md`](./docs/INTEGRATION.md)).

#### Added

- Theme workbench (`workbench.html` + `scripts/workbench.mjs`, `just
workbench`): a dev-only interactive editor with live token emission,
  per-claim contrast readouts, invariant badges, and a localStorage draft.
  Pure OKLCH utilities in `scripts/lib/color.mjs` (round trip, gamut
  reduction, contrast-solving lightness and ramp re-solve). OKLCH
  hue/chroma controls with claim-solved lightness, hue lockstep across
  modes, and ramp re-solving from the role anchor. The save loop writes
  `themes/jylhis.json` byte-exactly, retunes `platforms/_reference/**`
  (old hex → new hex), regenerates all targets, runs the four validators,
  and reports per-gate results plus a stale-hex drift report.

#### Removed

- Duplicated documentation; code and the token sources are the documentation.
  `tokens.md` (a third copy of the token values), `PRODUCT.md` (stale
  Sheet/Field world), `ENGINEERING_PRINCIPLES.md` + `WAY_OF_WORKING.md`
  (duplicated AGENTS.md), `docs/PRINCIPLES.md` + `docs/VOICE.md` +
  `docs/THEMING.md` (duplicated DESIGN.md / AGENTS.md), the historical audit
  records (`docs/REVIEW.md`, `docs/VALIDATION.md`,
  `docs/design-review-response.md`, `docs/v2/`), and the stale generated
  `docs/components/` snapshot. DESIGN.md's YAML frontmatter (a full hex copy
  of the theme) is gone; README's v1-remnant VISUAL FOUNDATIONS /
  ICONOGRAPHY / CONTENT FUNDAMENTALS sections are gone. Every pointer that
  named a deleted file now names the token sources or DESIGN.md.

#### Added

- 7-step contrast-solved ramps for every chromatic role (`accent`, `destructive`, `brand`, `contour`, `status-*`) in both themes, emitted as `--color-<role>-1..7`.
- `--color-destructive`: the irreversible-action role, always the higher-contrast of the destructive/accent pair. Registered as the `consequence` group.
- `--shadow-float`: the one elevation shadow, for objects that leave the flow (modal, sheet, popover, toast, dropdown), stated per mode.
- `density.css` + the `data-density` axis (comfortable 48 / default 40 / compact 32px; coarse-pointer floor 40px). Density box tokens (`--cell-h`, `--control-h`, `--touch-min`) emitted in `tokens.css` and remapped per scope.
- Fourth font role: `--font-numeric` (IBM Plex Sans Condensed 400/500/600) for amounts, readouts, tabular figure columns.
- Radii `lg 8px` and `xl 12px`; `md` retuned 4px → 6px.
- Ten components: Cell, CellGroup, Descriptions, Empty, EntryGrid, Result, Segmented, SkillMatrix, Steps, Toast. CvEntry and Field reworked.

#### Changed

- Survey and Mono palettes retuned to the 2026-09 seed-solved values (accent `#693900`/`#f5a351`, grounds `#f5f8fc`/`#0c0f14`, ink ladder and Modus syntax re-solved against the new grounds).
- `--color-accent-subtle` is now a solid ramp-step-1 tint instead of an alpha composite.
- Mono status colors grey into a severity ladder of lightness (glyph + word carry the meaning); ANSI slots stay chromatic for the TTY.
- Platform `_reference` survey files retuned so derived targets recolor with the palette.

#### Fixed

- `text-muted` in dark mode is `#8d9197` (was `#878b91`), so it clears 4.5:1
  on every ground, `surface-raised` included (4.22:1 → 4.56:1). New contrast
  claims hold `text-muted` on `surface-raised` at 4.5:1 in both modes; the
  `_reference` files are retuned.
- Readable labels no longer use `text-faint`: the specimen demo labels, the
  Plate corner and scale labels, and the Legend readings use `text-muted`.
- Documentation retargeted to the 3.0.0 single-theme outputs: platform
  READMEs (gtk, rofi, ghostty, hyprland, gimp, adobe, waybar, mako) name the
  `jylhis-light` / `jylhis-dark` files, `docs/INTEGRATION.md` shows the real
  `mkPalette { mode = ...; }` / `toBase16Scheme` signatures and the four font
  families (incl. `density.css` and `--font-numeric`), the emacs `_reference`
  headers cite `tokens.core.json` + `themes/jylhis.json`, and specimen copy no
  longer references the retired `tokens.json`.

## [3.0.0] — 2026-09-22

The theming framework collapses to a **single theme**: Survey and Monochrome
merge into one `jylhis` theme whose values are the Survey palette and whose
structure is the monochrome skeleton (ramps, density axis, syntax emphasis
weights). Design rationale lives in [`docs/THEMING.md`](./docs/THEMING.md).

### Changed — BREAKING

- **One theme, two modes.** `themes/survey.json` and `themes/mono.json` are
  replaced by `themes/jylhis.json` (Survey values; mode labels Print/Negative).
  `tokens.core.json#meta.themes` registers the single slug `jylhis`.
- **`data-theme` is retired.** CSS scopes are `:root` (light) and
  `[data-mode="dark"]` only. The showcase `#theme-select` control, the
  `jylhis-ds-theme` localStorage key, and the Tweaks panel Theme radio are
  removed; the mode key `jylhis-theme` stays. The mono-theme specimen card
  (`preview/colors-mono.html`) is deleted; the grayscale check lives on as the
  Tweaks grayscale toggle.
- **Generated outputs are renamed.** Every platform file moves from
  `jylhis-<theme>-<light|dark>` (×4 variants) to `jylhis-<light|dark>` (×2):
  `platforms/{ghostty,rofi,hyprland,gimp,base16,console,emacs,bat,shell}`,
  kvantum `JylhisLight.colors`/`JylhisDark.colors`, mako `config-<m>`, waybar
  `style-<m>.css`, gtk `jylhis-<m>.css` (light also copied to `gtk.css`),
  shadcn `jylhis-light.css`/`jylhis-dark.css`. `waybar/style.css` and
  `mako/config` remain dark copies for name-hardcoding consumers.
- **`tokens-data.js` is flat.** The top level IS the theme; the per-theme
  `themes` sub-object is gone.

### Removed

- The `[data-theme="mono"]` component overrides in `components/components.css`
  (chevron, StatusBadge) — the base rules carry the single theme.

### Upgrade notes

- Consumers pinning `jylhis-survey-*` / `jylhis-mono-*` file names must move
  to `jylhis-light` / `jylhis-dark`. Consumers of `tokens-data.js#themes` read
  the top level instead. Generated files are scheduled to stop being tracked
  in git; build them with `bun scripts/generate.mjs`.
- External consumers that hardcode the old slugs (marchyo's vicinae/bat
  modules) need a follow-up rename in their own repo.

## [2.0.0] — 2026-09-01

The system becomes a **theming framework**: a theme-independent core plus
swappable themes, each with a first-class light and dark mode. Design rationale
lives in [`docs/THEMING.md`](./docs/THEMING.md).

### Changed — BREAKING

- **Tokens split into a core + themes.** `tokens.json` is retired in favour of
  `tokens.core.json` (theme-independent: type stack, scale, spacing, layout,
  radii, breakpoints, z-index, border widths, focus, density, motion, sound, and
  the colour-role taxonomy) plus `themes/<slug>.json` (palette / syntax / status
  / ANSI + measured contrast claims). Consumers reading `tokens.json` must move to
  the new sources.
- **Selectors are orthogonal theme × mode.** `data-theme="<slug>"` ×
  `data-mode="light|dark"` on `<html>` (defaults: survey, light). The old
  `data-theme="dark|sheet|field"` selectors are retired. `tokens.css` now emits
  `:root` (survey light), `[data-mode="dark"]`, `[data-theme="mono"]`, and
  `[data-theme="mono"][data-mode="dark"]`.
- **Generated targets are uniform `jylhis-<theme>-<light|dark>`.** Every derived
  platform file is emitted in all four variants (survey/mono × light/dark) by
  role-mapped recolouring of the committed Survey reference files in
  `platforms/_reference/`. Filenames move from `jylhis-{sheet,field}.*` to
  `jylhis-{survey,mono}-{light,dark}.*` (Kvantum `Jylhis<Theme><Mode>.colors`,
  mako `config-<t>-<m>`, waybar `style-<t>-<m>.css`). `waybar/style.css` and
  `mako/config` stay as survey-dark copies for name-hardcoding consumers.
- **Nix options are orthogonal.** The single `variant` (sheet|field) option on the
  Home Manager and stylix modules is replaced by `name` (survey|mono) + `mode`
  (light|dark). `lib.variantToBase16Scheme` is replaced by
  `lib.toBase16Scheme pkgs { theme; mode; }`, and `lib.mkPalette { theme; mode; }`
  returns `{ hex; ansi; ansi16; base16; }` read from the token sources + committed
  base16 YAML. `nix/install-map.nix` enumerates the four variants per target from a
  cartesian product and adds `gimp`, `shadcn`, `adobe` targets.

### Added

- **Monochrome theme (`themes/mono.json`).** Neutral grayscale; interaction as
  inverted ink fills; the maker's mark as the one pure black/white; syntax in gray
  steps carrying meaning through weight/italic (`--syntax-<role>-weight/style`);
  chromatic status colours kept for safety.
- **`docs/THEMING.md`** — the framework spec and the add-a-theme recipe.

### Fixed

- **Generator `bare` mode.** base16 and console outputs quote hex without a
  leading `#`, which `recolor()`'s `#`-anchored regex missed — so Monochrome
  base16/console were Survey colours merely renamed. `recolor()` gained a `bare`
  mode threaded through `deriveTarget()`/`generate.mjs`, set on the base16 and
  console targets. Survey output stays byte-identical.
- **Monochrome comment contrast.** `syn-comment` lifts light `#707070`→`#666666`
  and dark `#8c8c8c`→`#929292`; the `syn-comment` contrast claim in both
  `mono.json` and `survey.json` now measures against the true worst ground
  (`surface` light, `surface-raised` dark) instead of `bg`.
- **Validator false positives.** `validate-a11y-html.mjs` now treats an `<input>`
  wrapped in a `<label>` with visible text as labelled; `validate-a11y-css.mjs`
  credits the one universal `prefers-reduced-motion` guard in
  `colors_and_type.css` as covering first-party component/preview/mock CSS, while
  still failing if that guard is removed.

## [1.1.0] — 2026-07-27

Three threads land together: the v2 spec's validation findings (accent to AAA,
Modus 4 re-sync, one canonical maker's mark, prototypes as thin consumers), a
generated **Tailwind / shadcn target** so those findings reach Tailwind
consumers without a hand conversion, and **font scaling** — the system was
already `rem`-based, but it had no stated commitment about text size, a floor
small enough to be uncomfortable, and three places where scaling was silently
defeated. Scaling spec:
[`docs/ACCESSIBILITY.md` § Text resizing & reflow](./docs/ACCESSIBILITY.md#text-resizing--reflow).

### Changed — BREAKING

- **Sheet accent retuned to AAA.** Light `accent` deepens `#8a4d00`→`#6f3e00`
  (≥7:1 on every Sheet ground; 8.35:1 on `bg`), and light `accent-hover`
  becomes the former accent `#8a4d00`. `cursor`, `accent-subtle`, ANSI 11, and
  every generated target follow. The declared floor in `tokens.json#contrast`
  rises 4.5→7 for the Sheet accent.
- **Syntax palette re-synced to current Modus 4.x, verbatim.** Light
  keyword/string/type were frozen at Modus-v3 values; light variable moves to
  Modus cyan, docstring to green-faint `#2a5045`; dark comment `#989898`,
  docstring follows Vivendi's own cyan-faint mapping `#9ac8e0`. Numbers now
  borrow the Modus `constant` slot (`#0000b0` / `#00bcff`) since upstream
  leaves numbers unstyled. `status-warn` light is Modus yellow-warmer
  `#884900`; ANSI 10 picks up green-warmer `#316500`. `syn-string` carries a
  declared AA floor (6.63:1 on the cool Sheet ground); the other headline
  syntax roles stay AAA.
- **The maker's mark is the prompt.** `jy ❯` — pure type in IBM Plex Mono,
  chevron in benchmark vermilion — is now the single canonical mark
  (README/DESIGN/PRODUCT agreed on three different marks before).
  `assets/favicon.svg` is regenerated as the type mark with scheme-aware ink;
  the v1 copper rune is retired. The benchmark (△ in ◯) remains the
  survey-plate datum symbol.
- **The bottom four steps of the type scale move up.** `--type-scale-6…9` go
  from `0.85 · 0.8 · 0.75 · 0.72` to `0.9 · 0.875 · 0.85 · 0.8125` (rem). Steps
  0–5 are unchanged, so headings, body copy, cards, callouts and CV bodies do not
  move — only chrome grows, and the floor rises from ~11.5px to 13px at a 16px
  root. Consumers of the small steps will render slightly larger.
- **Breakpoints are `em`.** `tokens.json#breakpoints` is now `sm: 40em` /
  `md: 53.75em` (640px / 860px at the 16px default). `em` media queries resolve
  against the browser's default font size, so the layout reflows for a reader who
  raises their default text size — a px query holds the wide layout and cramps
  the text instead. Hand-authored `@media` rules updated to match.
- **`density` padding and gaps are `rem`** (`rowPadY`, `gapInline`, `gapBlock`)
  so row rhythm tracks text size. `hitTargetMin` stays `44px` — WCAG target size
  is a physical minimum.

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- **StatusBadge renders glyph + word** (`✓ ▪ △ ⑂`, glyph `aria-hidden`),
  closing the gap with DESIGN.md's status rule; the `experimental` variant
  moves off the syntax-keyword token onto contour blue.
- **Readout motion joins the token scale**: `.ds-readout` types on at the
  480ms `survey` duration (was a stray 420ms — the retired v1 `spring`).
- CvEntry skill-line child classes renamed to `ds-`-prefixed names
  (`.k/.b/.v/.c` → `.ds-cv__skill-*`).
- `validate-preview-hex.mjs` now scans the root showcase pages
  (`index.html`, `palette.html`, `md.html`, `font_options.html`,
  `platforms/index.html`), `prototypes/**`, and `mocks/**` — hex provenance
  is enforced everywhere, with no prototype exemption.
- Platform prototypes are thin consumers of the system plus new
  self-contained mock-template packages under `mocks/` (stage scaler, TUI
  shell, macOS chrome, tablet frame) — chrome extracted from the prototypes,
  tokens only, no raw hex.
- Documentation trued up against the shipped system: validator count is seven
  everywhere; deployment story is Cloudflare (no GitHub Pages); README's
  visual-foundations/iconography sections describe v2; INTEGRATION's greeter
  and font guidance match the self-hosted reality; KEYBOARD.md drops its
  box-shadow kbd spec and pure-black backdrops for the `scrim` token;
  ACCESSIBILITY.md states the measured ratios and the cool-ground caveat.

### Added

- `platforms/shadcn/tokens.css` — a Tailwind / shadcn target. The palette under
  the shadcn semantic names as bare HSL triplets, so `bg-primary/10` and the
  rest of Tailwind's opacity modifiers resolve. Self-contained (it restates the
  font families and radii) and emits Field under both `.dark` and
  `[data-theme="dark"]`. Also carries the Jylhis roles, `--chart-1..5`, and
  pre-flattened `--status-*-bg` tints for alert/chip surfaces — the alphas are
  the ones `validate-tokens.mjs` already sweeps, and it now fails loudly if
  those levels are removed from `TINT_LEVELS`.

  Tailwind consumers previously hand-converted the palette to HSL, which is how
  `career-pipeline` ended up still shipping the pre-a11y copper two releases
  after 0.5.0 fixed it. Generated, that cannot recur.

- **`typography.scaling` in `tokens.json`** — the declarative commitment:
  `readableFloor` (`0.9rem`, for anything a user must read), `absoluteFloor`
  (`0.8125rem`, glanceable chrome only), `minRelativeEm`, the fluid-type recipe,
  and the 1.4.4 / 1.4.10 / 1.4.12 targets. Emitted as `--type-readable-min` and
  `--type-floor` in `tokens.css`, and rendered into `tokens.md` §4.
- **`scripts/validate-a11y-type.mjs`** — seventh validator, wired into CI and
  the Nix `validate` check. Errors on px `font-size`, sub-floor `rem`,
  viewport-only `clamp()` middles, and any `html`/`:root` font-size that isn't
  `100%`; warns on unfloored small `em`, off-scale `rem`, px `@media` bounds, and
  px-capped boxes around text.
- **`preview/type-scaling.html`** — specimen listing all ten steps with their
  rendered size at a 16px and a 24px browser default, and both floors marked.
- **`.ds-table-scroll`** — opt-in wrapper that lets a wide table scroll inside
  its own box instead of pushing the page sideways once text grows.
- **`html { font-size: 100% }` in `colors_and_type.css`** — restates the
  user-agent default so the "never override the reader's root size" rule is
  explicit and lint-checkable.

### Fixed

- **Relative sizes no longer compound.** `.ds-code-inline` / `:not(pre) > code`
  and `.ds-kbd` are now `max(<em>, var(--type-floor))`; nested in small chrome
  they previously resolved to ~9.8px.
- **Readable text lifted to the readable floor** — `.ds-field__label`,
  `.ds-field__help`, `.ds-table` cells, `.ds-codeblock pre`, `.ds-btn--search`,
  and the interactive labels `.ds-btn--link`, `.ds-breadcrumb`, `.ds-tabs__tab`,
  `.ds-pager`.
- **Fluid type keeps a `rem` term.** The showcase hero was
  `clamp(var(--type-scale-1), 5.5vw, var(--type-scale-0))` — viewport-only
  between the bounds, so it ignored the reader's font size entirely.
- **~190 hard-coded `px` and off-scale `rem` sizes** across `preview/*.html`,
  `components/*/card.html`, `index.html`, `palette.html` and `md.html` snapped
  onto the ten-step scale. `prototypes/` and `mocks/` (native-OS reskins and
  their chrome packages) and `font_options.html` (typeface sandbox) are
  deliberately exempt.
- **Reflow at 320px / 24px default text size.** The showcase and every specimen
  now fit without horizontal scrolling: card titles and file paths break
  (`overflow-wrap: anywhere`), the card grid is `auto-fit`, and wide tables and
  syntax blocks scroll in their own box. Verified headless at 320px and 1200px
  against a 16px and a 24px root.

### Removed

- `scripts/validate-consumer-freshness.mjs` and `source_styles/` — the live
  site ships a hashed CSS bundle, so URL-diffing was permanently broken and
  the snapshot had drifted a full palette generation; git history keeps both.
- `prototypes/brutal-neu.html` and `prototypes/hybrid.css` — v1
  warm-paper/neumorphism explorations, incompatible with the now-universal
  hex-provenance gate.

## [1.0.0] — 2026-07-25

v2, **"The Survey"** — a full retheme. This is a breaking major: theme
identifiers, colour values, type stack, and motion token names all change.
Downstream pins must be updated deliberately. Design rationale lives in
[`DESIGN.md`](./DESIGN.md); the migration sequence is
[`docs/v2/BUILD-PLAN.md`](./docs/v2/BUILD-PLAN.md).

### Changed — BREAKING

- **Theme identifiers renamed `paper`→`sheet`, `roast`→`field`** across every
  generated target, Nix option, Go `Mode` constant, and Emacs theme symbol.
  Files move from `jylhis-{paper,roast}.*` to `jylhis-{sheet,field}.*`
  (`JylhisPaper.colors`→`JylhisSheet.colors`, `style-paper.css`→
  `style-sheet.css`, `config-paper`→`config-sheet`, `fzf-paper.sh`→
  `fzf-sheet.sh`). Emacs users load `jylhis-sheet` / `jylhis-field`; Nix users
  set `jylhis.theme.variant = "sheet" | "field"`. **Sheet** and **Field** are
  the display names.
- **Palette retoned to the Survey world.** Warm cream/roast grounds become cool
  near-white/near-black; the copper accent becomes bronze; a new `brand`
  benchmark vermilion carries the maker's mark; a new `contour` Modus blue
  carries structural linework, and `decorator` becomes the graticule.
- **Type stack replaced.** Literata + JetBrains Mono give way to three roles:
  Zilla Slab (display/titles), Hanken Grotesk (UI/body), IBM Plex Mono
  (data/labels/code). `--font-display` joins `--font-body` / `--font-mono`.
- **Motion token `spring` renamed `survey`** (`--transition-spring` →
  `--transition-survey`), retimed 420ms → 480ms and re-eased from an overshoot
  curve to expo-out. The system now bans bounce outright.
- **Motion idioms renamed** to the "survey renders in" grammar: `.ds-rule-draw`
  → `.ds-line-extend`, `.ds-typed` → `.ds-readout` (state class `.is-typed` →
  `.is-read`, custom property `--ds-type-ch` → `--ds-readout-ch`). `.ds-caret`
  is unchanged.
- **Token groups renamed** — Paperstock → Grounds, Copper → Bronze,
  Linen → Line.

### Added

- `.ds-contour-draw` — the third motion idiom: a stroked path that draws along
  its own length via `stroke-dashoffset`, on the `survey` token.
- `contour` and `scrim` are first-class palette roles; `scrim` is now registered
  under the Grounds group.
- `preview/survey-renders-in.html` (renamed from `preview/ink-draws-on.html`),
  now linked from the showcase index.
- `validate-tokens.mjs`: every colour role must belong to exactly one thematic
  group, no group may claim an undefined role, and no role may be claimed twice
  — ungrouped roles silently fell out of the showcase and the `.gpl` exports.

### Fixed

- `nix/home-manager-module.nix` shipped a **hand-copied v1 palette** for
  `FZF_DEFAULT_OPTS`. It now reads the generated `fzf-{sheet,field}.sh` back out
  of the themes package, so fzf colours can never drift from `tokens.json`.
- `platforms/hyprland/jylhis.conf` and `preview/motion.html` still carried the
  retired 420ms overshoot bezier. Both now use the `survey` curve, and
  `preview/motion.html` consumes `var(--transition-*)` instead of restating
  durations.
- Prototypes (`tablet`, `macos`, `desktop`) carried hard-coded v1 hexes and
  defaulted their font pickers to Literata / JetBrains Mono; all now resolve
  through token vars and the v2 stack.
- The showcase hero `h1` was set in mono, contradicting the page's own type
  claim; it now uses `--font-display`.
- `nix/themes.nix` pinned `version = "0.3.0"` while `tokens.json` said `0.5.0`.
  The package version is now read from `tokens.json`.
- `tokens.md` is now **generated** from `tokens.json` (with measured contrast
  ratios) instead of being a hand-maintained copy of every hex.
- Documentation, skills, and the `.impeccable/design.json` sidecar were still
  describing v1 (warm cream paper, copper, Literata/JetBrains Mono, Paper/Roast)
  after the token layer had moved to v2; all are now in sync.

## [0.5.0] — 2026-07-14

### Added

- Hyprlock lock-screen target (`platforms/hyprlock/jylhis-{paper,roast}.conf`),
  generated from `tokens.json`. Colors, JetBrains Mono, and field layout;
  auth/behavior stays the consumer's. Brings the last piece of Marchyo's
  desktop chrome upstream.
- `lib.mkPalette` flake helper (`nix/palette.nix`): reads `tokens.json` and
  returns `{ base16, ansi16, tty16, hex, ansi, variantKey }` for a variant, so
  downstream Nix configs stop hand-writing a tokens reader. Accepts
  `paper`/`roast` or `light`/`dark`.
- New token categories in `tokens.json`, emitted into `tokens.css`:
  `breakpoints` (`--breakpoint-*` + literal-value convention for media
  queries), semantic `zIndex` layers (`--z-*`), `borderWidth`
  (`--border-hairline/focus/marker`), and a `2xs` (2px) spacing micro-step.
- Generated type scale: `typography.scale` now emits `--type-scale-0…7`;
  headings consume the vars so sizes cannot drift from `tokens.json`.
- `scripts/validate-preview-hex.mjs` — CI fails when `preview/` or
  `components/*/card.html` contain a hex literal not present in
  `tokens.json` (wired into `validate.yml` and the `just validate`
  aggregate).
- `validate-tokens.mjs`: schema checks for the new categories, a
  `borderWidth.focus == focus.width` drift guard, and a tint sweep proving
  status/accent text stays legible on the 8/10/12% `color-mix` tints in
  both themes.

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- Alerts, callouts, and blockquotes retire the 3px left-border side-stripe
  in favor of a full hairline border + status/accent tint (owner decision
  per the Impeccable review; see `docs/REVIEW.md`). The 3px stripe remains
  only as the selected-item marker (`--border-marker`,
  `platforms/KEYBOARD.md`).
- `components/components.css` spacing snapped to the `--space-*` scale
  (was raw px; worst visual shift ±2px) and 1px borders now use
  `--border-hairline`.
- `Field` links help/error text to the input via `aria-describedby`
  (screen readers previously heard only "invalid").

### Fixed

- Stale pre-a11y accent `#9a5a2a` replaced with `#8a4f24` across previews,
  `tokens.md`, `README.md`, the brand-guidelines skill, the Emacs README,
  and `platforms/index.html` (which also carried the old selection-bg
  `#f0dcc4`); `preview/tables.html` now shows the real 6.09:1 ratio.
- `meta.version` drift: tokens.json said 0.3.0 while CHANGELOG had released
  0.4.0; the showcase badge now renders v0.5.0.

## [0.4.0] — 2026-06-01

### Fixed

- CSS transition tokens now preserve the cubic-bezier easing values from
  `tokens.json`.
- The showcase version badge is rendered from token metadata instead of
  hardcoded page text.
- Website UI kit note/project rows are keyboard-accessible native links.

## [0.3.0] — 2026-04-30

### Added

- Integration guide at `docs/INTEGRATION.md`.
- Semver changelog and policy (this file).
- Read-only notice for `source_styles/`.
- Token validator (`scripts/validate-tokens.mjs`): hex drift, CSS custom
  property naming, `var(--…)` resolution, WCAG contrast claims.
- Pages landing `index.html` with live swatches and theme toggle.
- GitHub Actions: token validation on every push; Pages deploy on `main`.

### Changed

- `tailwind.preset.cjs` moved to `platforms/shadcn/tailwind-preset.js` (ES module); the
  `@jylhis/design/tailwind-preset` export keeps its name.

- README web quick-start snippet; `devenv.nix` `validate-tokens` script.
- `tokens.md` changelog section defers to this file.

## [0.1.0] — 2026-04-17

### Added

- Initial spec in `tokens.md` (core palette, syntax/status family, ANSI
  16, typography, density, motion, sound, iconography, keyboard
  primitives).
- `colors_and_type.css` — CSS variable implementation plus semantic type
  helpers (`.ds-body`, `.ds-h1`–`.ds-h4`, `.ds-meta`, `.ds-code-inline`,
  `.ds-man-label`, `.ds-divider-label`).
- Platform targets under `platforms/`: Ghostty (Paper + Roast),
  bash/zsh/dircolors/starship, Hyprland, Waybar, Mako, Rofi (Paper +
  Roast), GTK 3/4, Kvantum, Emacs (Paper + Roast + toggle), Charm TUI Go
  package (`platforms/charm/jylhis` + runnable demo).
- `preview/` — 23 self-contained HTML cards exercising every token in
  both themes.
- `ui_kits/website/` — React recreation of the Astro site.
- `platforms/KEYBOARD.md` — focus ring, kbd, leader key, command palette,
  selected item, dismiss hints, audit checklist.
- `platforms/index.html` — visual overview across all targets.
- Literata + JetBrains Mono type pairing; Modus Operandi / Vivendi
  syntax palette so highlights are uniform across Emacs, web, terminal,
  and TUI.
- Charm TUI target (`platforms/charm/`) with Bubble Tea light/dark
  detection and pre-built lipgloss styles.

### Removed

- Fish support (kept bash and zsh only).

[Unreleased]: https://github.com/jylhis/design/compare/v5.0.0...main
[2.0.0]: https://github.com/jylhis/design/compare/v1.0.0...v2.0.0
[1.0.0]: https://github.com/jylhis/design/compare/v0.5.0...v1.0.0
[0.5.0]: https://github.com/jylhis/design/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/jylhis/design/compare/v0.3.0...v0.4.0
[0.3.0]: https://github.com/jylhis/design/releases/tag/v0.3.0

<!-- Restore [0.1.0] link once the v0.1.0 tag is cut. -->
