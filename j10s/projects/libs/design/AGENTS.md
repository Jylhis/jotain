# design

The Jylhis design system: tokens-driven themes for terminals, editors, desktops and the web.
The contract is the manual page `design.7`: values, constraints, roles and the public
interface; read it before you change anything. `design-components.7` holds Keyboard, Elements
and Components, `design-terminal.7` the terminal rules and tools, and `design-voice.7` the voice.
This file holds only the working mechanics.

## Layout

- `tokens/*.tokens.json`: the DTCG sources (base, light, dark, contrast variants) and
  `jylhis.resolver.json`. The only place to edit values.
- `scripts/`: the generator, validators and exporters. Every script supports `--help` and
  `--version`.
- `components/<Name>/`: React components with `.jsx`, `.d.ts` and `preview.html`, styled by
  `components/components.css`.
- `icons/`: SVG icons, inlined by `components/Icon`.
- `platforms/`: generated targets, plus `_reference/` templates for targets the generator
  does not build directly.
- `fonts/`: built web fonts. `nix/`: Nix packaging.

## Commands

- `just generate`: tokens to `tokens.css`, `density.css`, `tokens-data.js` and `platforms/*`.
- `just validate`: determinism gate, tracked-target check and all validators.
- `just test`: generate-check, check-bundle, validate, guard and component tests, palette parity.
- `just tokens-import FILE`: apply edits from the Design System artifact's `tokens.json`.
- `just artifact` (needs mandoc) builds the artifact folder; `just fonts` rebuilds `fonts/`.

## Conventions

- Edit values in `tokens/*.tokens.json` only. Generated files are never edited by hand.
  Some generated files are tracked, because consumers fetch them from git: the
  `TRACKED_GENERATED` list in `scripts/validate.mjs` and the marked blocks in the manual pages.
  `just validate` fails when one is stale.
- Each mode file starts with its `palette` primitives; a role holds no hex. Keep both modes in
  every change.
- One hex has one primitive per context; roles alias primitives. A role that needs another
  role's colour is a DTCG alias (`{color.text}`), not a copy. `validate-tokens.mjs` fails on a
  duplicate primitive, a role that does not end at a primitive or a broken alias. `scrim` is
  the one role that holds a literal; the checks skip it.
- Role descriptions live in the Paper file only. Each mode file states the contrast claims of
  its own roles: a claim added in one mode needs its twin in the other.
- A component change touches `components/<Name>/<Name>.jsx`, its `.d.ts`,
  `components/components.css` and its `preview.html` together.
- A new icon is an SVG in `icons/`, added by name in `components/Icon` and `Icon.d.ts`.

## Gotchas

- `primary` is the signal, red in Paper and amber in Amber. The signal red is never text; error
  and destructive roles may be. `accent` is an alias of `link` for the
  desktop targets and the shadcn sheet (its `--primary`, `--primary-hover` and `--accent`).
  `tokens.css` has no `--color-accent*` variables.
- `platforms/_reference/*` and `platforms/gtk/jylhis.css.in` use `{{token:<role>}}`
  placeholders (filters `|bare`, `|gpl`), never literal hexes. The validator fails on a
  literal hex or an unknown role. The `_reference` templates, one per target for all four
  contexts, also take `{{base:<role>}}`, `{{dim:<group>.<key>}}`, `{{slug}}`, `{{name}}` and
  `{{label}}`. Marchyo fills the GTK template itself, so that one takes `{{token:}}` and
  `{{shade}}` only.
- Contrast layers follow the mode in `tokens/jylhis.resolver.json`. Modes stay
  `data-mode="light|dark"`. `data-contrast="more"` selects contrast; without it,
  `prefers-contrast: more` applies. Print keeps Paper polarity. Every
  syntax colour claims 7:1 there. `text-faint` claims it in Paper contrast only.
- `tokens-import` accepts `paper,amber,paper-contrast,amber-contrast` or
  `light,dark,light-contrast,dark-contrast` theme lists, with bare or `color-*` names. It
  never creates a role, and it reports an aliased value without writing it.
- `fonts/` is built, not edited; `checks.fonts` diffs it against `nix/webfonts.nix`.
- `file:` consumers run `just generate` before `bun install` (or generate with
  `--out <consumer>/node_modules/@jylhis/design`). Nix consumers use `nix/npm-package.nix`;
  Nix colour readers use `nix/palette.nix`.
- The README is rendered from `design.7`: edit the page.

## Code Review Rules

- Flag changes to public token roles or component interfaces that break existing
  consumers without a compatibility path.
- Flag changes that invert source and generated output ownership, or omit a projected
  consumer when changing the shared contract.

## Open work

The open work of this folder is in `TODO.agents.jsonl` (agent tasks) and `TODO.md` (owner
steps); the rules are in the root `AGENTS.md`.

<!-- Assisted-by: Claude Code:claude-sonnet-5-5 -->
<!-- Assisted-by: Claude Code:claude-opus-5-5 -->
