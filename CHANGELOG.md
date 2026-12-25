# Changelog

All notable changes to emacs are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).
This project has no versioned releases, so entries are grouped by month.
Entries up to 2026-11 were reconstructed from git history (first commit 2024-05-28).

## [Unreleased]

## 2026-10

### Added

- **Repo review:** `C-x p R` opens a whole-repository review queue with per-project Org queues and org-remark notes beside them. Entries whose `REVIEW_PATH` is absolute or escapes the review root are refused.
- `devenv-shell` applies a project's dev environment to the current buffer, or to all project buffers with a prefix, without recording auto-activation trust.
- Minibuffer completion for `M-x`, buffer switching and symbol help floats in a vertico-posframe child frame, toggled with `M-P`; terminals keep the plain minibuffer.
- Astro support: `.astro` files open in `astro-ts-mode` with `astro-ls` wired into Eglot.
- Opt-in `cpuTune` option and `just build-perf` build Emacs with `-O3` and CPU-specific flags.

### Changed

- The configuration is renamed to emacs-config: the Elisp prefix, environment variables and Nix module options change, and the old OpenRouter and eca option aliases are removed.
- Emacs 31.1 is now the minimum version; Emacs 30 guards are dropped, many settings that merely restated defaults are deleted, and the Emacs 31 newcomers presets are enabled last so local overrides still win.
- Fonts: Geist is the body font, GeistMono Nerd Font leads the default list, Fira Sans is preferred for variable-pitch text, and NixOS-only installs get BlexMono Nerd Font instead of falling back to DejaVu Sans Mono.
- The Emacs themes and docs-site styles build from the in-tree design system instead of a separately pinned revision.
- Website hosting moves from GitHub Pages to a Cloudflare Workers site.
- Init-prog options live in a `jotain-prog` customize group, Eglot workspace settings are merged through one helper, and the idle garbage collection timer collects only after a quarter of the threshold has been consed.
- Dependency updates (1 commit).

### Removed

- macOS support: the NS build, Homebrew patches, launchd agent and Darwin LSP entries are removed, leaving the pgtk and no-GUI Linux builds.

### Fixed

- Devenv auto-activation no longer blocks `find-file`; unknown trust is resolved by a background probe.
- The Emacs wrapper no longer appends a trailing colon to `INFOPATH`, which the hardened binary wrapper rejected.
- Markdown buffers stop shaking list items and keep markers and code fixed-pitch under mixed-pitch, and a void-variable error that left them without font lock is fixed.
- `vc-dir-auto-hide-up-to-date` no longer triggers a type warning at startup on Emacs 31.1.

## 2026-09

### Added

- Eglot wraps local language servers in emacs-lsp-booster, and rust-analyzer gets clippy-on-save settings.
- Robot Framework support through `robot-mode`, with Eglot and formatting on save.
- A `project-nix-store` backend treats each store directory as a project root, so `project-find-file` works inside the Nix store.
- Each bundled Emacs package is individually buildable (for example `nix build .#emacs-packages.magit`), with an eval-only check that every declared package resolves.
- `just update-pins` bumps the hand-pinned upstreams outside the lock file.
- The site gains a `/packages/` page with live search over the generated API reference.

### Changed

- Emacs themes move to the design v2 survey themes and then to the single `jylhis-light` and `jylhis-dark` themes from design system 3.0.0.
- TAB now indents and completes, with a second TAB accepting the selected candidate; `jotain-completion-free-tab` restores strict indent-only behaviour, and `C-M-i` inserts the preselected candidate.
- Emacs 31's newcomers presets are ported into the config, and ffap, shr, bookmark, re-builder and apropos load lazily.
- C-ish and markup modes move to tree-sitter: OCaml uses neocaml, Haskell uses haskell-ts-mode, Just uses just-ts-mode and HTML uses mhtml-ts-mode.
- The documentation site moves from Cloudflare Workers to GitHub Pages, and pull request previews become downloadable workflow artifacts.
- Dependency updates (1 commit).

### Fixed

- Stale ELPA copies of xref, project, eglot and flymake no longer shadow Emacs 31's built-ins, fixing a startup error.
- Eglot settings for rust-analyzer, gopls and yaml-language-server actually reach the servers, and eglot-booster no longer wraps remote TRAMP servers.
- The doom-modeline version control segment no longer errors on every redisplay in a git worktree.
- Org buffers no longer jump while typing list items, `go.work` is no longer a project root marker, and sops mode only starts when the binary exists.

### Security

- TLS connections verify server certificates and reject weak Diffie-Hellman primes, and the Network Security Manager runs at its strictest level.

## 2026-08

### Added

- **Org notebook:** Org Babel is set up with 18 languages, a trust-based evaluation prompt, inline image refresh and a `C-c b` prefix.
- **Language support:** QML (`qml-ts-mode`, qmlls, qmlformat), CUDA (`cuda-ts-mode`), Structurizr DSL, and LikeC4 modes, plus a per-language registry, probes and a generated Language Support page.
- Markdown-mode commands get a `C-c m` prefix for hiding markup, links, code blocks, preview and heading promotion.
- An Org-based verb HTTP client under `C-c C-r`, and casual transient menus for dired, calc, isearch, ibuffer and Info.
- A browsable per-package and per-symbol Emacs Lisp API reference generated from docstrings and served on the site.
- `just showcase` headlessly captures UI scenes under both themes; per-file compile checks and a staged build are added.
- Home Manager options `eca.settings`, `eca.environmentFile`, `services.jotain.authSources` and opt-in toggles for the 1Password, sops and Claude Code CLIs on the wrapper PATH.

### Changed

- The default Emacs moves from the 31.0.91 pretest to the 31.1 release candidate.
- Corfu no longer commits a candidate while typing and gains documentation popup and inline preview toggles; scrolling keeps point visible.
- Dired confirms deletes with y or n, uses natural version sort and omits `.DS_Store`; C and C++ open in the tree-sitter modes.
- Startup defers the login-shell PATH lookup and other eager work, and the menu bar stays visible.
- Distribution builds fail and list any unresolved Emacs package, and the Emacs build matrix narrows to four variants.

### Removed

- The wakatime and activity-watch integrations are removed, and Read Mail, Read Net News, Games and Getting New Versions disappear from the menu bar.

### Fixed

- TAB and backtab in dired use dirvish's own subtree commands, ending listing corruption, and the diff-hl dired autoload no longer empties listings.
- Terminal frames where auto-dark cannot detect the appearance now load the configured theme, and opening a file no longer echoes a zoxide message.

## 2026-07

### Added

- **Devenv integration:** a `C-c v` transient for tasks, builds and processes, native environment loading in place of direnv and envrc, `devenv-allow` and `devenv-revoke` trust management, and a mode-line indicator.
- A Go module with `go-ts-mode`, gopls workspace settings, gotest, dape debugging and goimports formatting, and OCaml support with tuareg, dune and ocamllsp.
- Eglot starts automatically for any project file whose language server is on the PATH, and a Messages notice appears when a classic mode has an available tree-sitter counterpart.
- `jotain-screenshot`, exposed as an MCP tool, and a `just screenshot` recipe that renders the frame under Xvfb.
- Static landing page and documentation site at jotain.j10s.io, assembled from the docs, Info manual, man pages and generated references.
- Bootstrap scripts bring the config up in fresh containers and on Debian or Ubuntu without Nix.
- `emacs-nox` and `run-built-debug` recipes, and a `run-built-debug-log` recipe mirroring messages and backtraces into `var/debug`.

### Changed

- **Completion redesign:** auto-popup only in code, RET always inserts a newline, TAB completes via `tab-always-indent`, Elisp comments and docstrings complete symbols, and spell-checking runs globally through jinx.
- The default Emacs becomes emacs-overlay's unstable variant (the Emacs 31 pretest), and the Linux GUI build defaults to pgtk.
- vterm is replaced by ghostel, and terminal support moves into an `init-terminal` module.
- treesit-auto is removed and classic modes remap to tree-sitter variants through `major-mode-remap-alist`, falling back when a grammar is missing.
- Keybinding moves avoid shadowing: git status jump to `C-x G`, jj to `C-x J`, gptel to `C-c s`/`C-c S`, eca to `C-c e`, claude-code-ide to `C-c q`, and `helpful-at-point` to `C-h .`.
- Startup and GC tuning: lazier loading of consult, corfu and cape, byte-compiled `.elc` copies in the Home Manager deployment, and native compilation jobs scaled to half the cores.
- Author-specific paths become `jotain-notes-directory` and `jotain-repositories-roots` options.
- Design v2 themes and fonts (Zilla Slab, Hanken Grotesk, IBM Plex Mono) are adopted.
- Dependency updates (4 commits).

### Removed

- The diminish package and the melpa-stable archive are removed.

### Fixed

- Spell-checking works out of the box with bundled English, Finnish, German and French dictionaries.
- Devenv buffers layer PATH instead of replacing it, so rust-analyzer and cargo work.
- Nix buffers no longer error on first Eglot load, TAB on a blank line in `nix-ts-mode` indents to the enclosing block, and the x86_64-darwin build is pinned to a supported nixpkgs.
- Whitespace cleanup is skipped during super-save, and doom-modeline icons are shown only on graphical frames.

## 2026-06

### Added

- **Language support:** Zig (`zig-ts-mode`, zls, zig fmt, compile entries), Bazel and Starlark with buildifier, and Meson file support.
- tempel snippets with `M-+`/`M-*`, curated templates for six languages and eglot-tempel merged into one completion popup.
- Jujutsu support through `vc-jj` and majutsu (`C-c j`), with a jj-aware modeline counter.
- A `jotctl` command starts, stops, restarts and shows logs for the daemon on systemd or launchd.
- A nix-on-droid module provides a terminal-only Emacs for Android.
- Opt-in lighter builds: `emacs-lite` bundles only the grammars in use.
- Guarded Emacs 31 quality-of-life settings (`kill-region-dwim`, readable ibuffer sizes, minibuffer-regexp-mode, window-tree transposes under `C-x W`).

### Changed

- OpenRouter becomes the default gptel backend, with direct Anthropic, Gemini and Ollama backends selectable and a curated model list.
- Base Emacs builds realign with upstream nixpkgs, and the overlay composes emacs-overlay.
- Native compilation is capped at three background jobs, scrolling is fast-but-imprecise, and savehist persists kill and search rings again.
- Prose buffers use mixed-pitch-mode so Org tables stay aligned.
- Dependency updates (4 commits).

### Removed

- The full jylhis Emacs package set is no longer a flake output while the fork still crashes.

### Fixed

- Emacs 30 ispell completion is disabled in text buffers, ending "No plain word-list found" errors.
- The Docker dispatcher moves to `C-c w` so it no longer shadows dirvish.
- The UI falls back to Modus themes when the Jylhis themes package is missing.

## 2026-05

### Added

- **Git workflow:** `C-x C-g` jumps to files `git status` reports, the modeline shows uncommitted-change and commits-today counters, and a `docker` transient on `C-c d` drives podman by default.
- **Project management:** `C-x p P` opens projects from `~/Projects`, `~/code` or `~/src` with tab-bar workspaces per project, and projects are labelled by their full parent path.
- Multiple language servers run at once for TypeScript, TSX and Python through the rass multiplexer.
- Dired copy, rename and link operations run asynchronously, and `C-c C-r` hands marked files to rsync.
- Ergonomics: window-resize repeat map, regexp-replace-as-diff on `M-s R`, transpose-sentences and paragraphs, DWIM `C-g`, and a color emoji fallback with the `C-x 8 e` picker.
- The eca editor code assistant and tagref integration, and a Keybindings reference with which-key labels.
- A jylhis Emacs backend built from the Meson fork, selectable in the Home Manager, NixOS and nix-darwin modules.
- A generated package reference documents every `use-package` block from `;;; @doc` markers.

### Changed

- Themes switch to `jylhis-paper` and `jylhis-roast` with Literata as variable-pitch font.
- The default Emacs build moves from 30 to 31, sourced from emacs-overlay.
- Org Babel asks before evaluating source blocks, and `M-j` and `C-c ;` get multi-line comment behaviour.
- Built-in defaults are adopted: short answers, bookmark autosave, isearch match counts, and a keyboard-quit remap.
- YAML buffers run `prog-mode-hook` but no longer inherit variable-pitch, wrapping or spell-checking from text-mode.
- Emacs leaves the devenv shell, and CI runs light checks on pull requests and the full suite plus docs deploy on main.
- Dependency updates (2 commits).

### Security

- Editor wrappers pass `--` before user arguments, and git-stats subprocesses disable fsmonitor and external diff drivers.
- ESLint and Tailwind language servers are opt-in through `jotain-prog-enable-risky-js-lsp`.

### Fixed

- Git stats work under non-English locales and during rebases or merges, and the status jump handles renames, deletions and unusual file names.
- Blocked `.envrc` buffers no longer pop up on `find-file`.
- The daemon no longer aborts on first run when a save fires before vc-git loads.
- Single `C-g` aborts a minibuffer opened by `M-x TAB`.

## 2026-04

### Added

- **Vanilla rebuild:** a modular `init-*.el` configuration for completion, magit, eglot, gptel, org and Nix-provided packages, with package lists derived from `use-package` forms and a `just` workflow for run, debug, tty and check.
- Emacs is built from source with Nix and bundles all tree-sitter grammars, with variants for GUI, nox, pgtk and macport.
- A Home Manager `services.jotain` module runs the Emacs daemon under systemd or launchd, with an emacsclient desktop entry; `EDITOR` and `VISUAL` default to emacsclient.
- `just bench` prints startup time, GC metrics and per-module require timing.
- An Info manual with an HTML Nix option reference, and a Mintlify documentation site covering compilation, version control and configuration.
- Dired gains wdired, diredfl, dired-narrow and dired-subtree.
- Ghostty terminal support (xterm-ghostty, Kitty keyboard protocol, OSC 52), a ranked Nerd Font default list, and a consult configuration.
- `M-x jotain-sonarlint` starts SonarLint as a secondary Eglot connection.
- A telemetry mode batches usage events (sessions, time per mode, top commands, errors) to PostHog; it is switched off by default a few days later.
- Time tracking through ActivityWatch, wakatime, keyfreq and org-clock-csv.

### Changed

- Startup drops from about ten seconds to about three, and removing global-treesit-auto-mode cuts average `find-file` time from 2.4 s to 0.29 s.
- The Nix layout settles on an overlay, `default.nix` and a thin flake, with the Emacs wrapper putting ripgrep, fd, git, direnv and coreutils on PATH.
- no-littering is replaced by a `jotain-var-file` helper.
- nix-ts-mode is pinned to the Nix-provided build so tree-sitter queries match.
- Dependency updates (2 commits).

### Fixed

- macOS fixes: dired falls back to BSD ls, auto-dark detects appearance in terminal frames, and the macport variant builds.
- Startup errors from missing modus-themes and GitHub-only packages are resolved.
- Dired icons use the first installed Nerd Font; blocked `.envrc` errors stay quiet.
- The Home Manager module installs the Emacs package and wraps it with an explicit init directory so the daemon never falls back to `~/.emacs.d`.

## 2026-03

### Added

- **Rewrite:** all modules are removed and the configuration is rebuilt on a `lisp/` (built-in features) and `modules/` (third-party packages) split, with new `jotain-defaults` and `jotain-platform` modules and an architecture guide.
- gptel multi-provider chat, apheleia, eglot-booster, combobulate, envrc, doom-modeline, indent-bars, pulsar, forge and git-timemachine.
- Vue support through `vue-mode` and vue-language-server, and TS, TSX, JSX and JS files open in the built-in tree-sitter modes.
- PDFs open in pdf-tools, and visiting a file in a missing directory creates it.
- macOS builds via nix-darwin-emacs, and a Mintlify documentation site.

### Changed

- Fill column is 100 with a column indicator in prog buffers, region expansion uses expreg, and user options are set with `setopt`.
- Buffers with the same name are disambiguated by directory (`src/index.ts`), and flymake diagnostics at point show via eldoc.
- The development shell moves to devenv, and the Emacs base falls back to the unstable PGTK build first.
- magit-todos loads on demand, and Elisp helpers move to the `jotain-utils-` prefix.
- Dependency updates (2 commits).

### Removed

- The Home Manager NMT checks, the VM check and the CI workflow are removed during the rewrite, leaving formatting and ERT checks.

### Security

- The trust check for local Emacs Lisp files uses `file-in-directory-p` instead of a string prefix match, closing a directory traversal bypass.

### Fixed

- Nerd-icons glyphs render again after moving to the split nerd-fonts set.
- Theme switching unloads every previous theme cleanly, and child frames inherit the default font.
- Sops key bindings apply only in sops-mode buffers, and pixel scrolling works in daemon and client sessions.
- The Home Manager module no longer recurses infinitely with conditional fontconfig, and the darwin build avoids pulling stock Emacs.

## 2026-02

### Added

- `jinja2-mode` for `.j2` and `.jinja2` files, and the claude-code-ide package on `C-c C-'`.

### Changed

- The theme follows the system appearance through auto-dark, with light and dark theme options, and the dark theme becomes doom-nord.
- `load-theme` disables currently enabled themes first, so faces no longer blend.
- The dashboard gains a Files section and yields to files opened at launch.
- The Home Manager module no longer writes an inline `init.el`.

### Fixed

- Theme toggling moves to `C-c t` after modus-themes v4 removed its toggle command.
- `platform-show-info` no longer freezes enumerating fonts.
- tree-sitter-quint is excluded from the bundled grammars because it broke hash checks.

## 2026-01

### Added

- An Enlight startup dashboard with the day's agenda, Downloads and project switching.
- Eglot gains docker-langserver and sonarlint-ls, `csv-mode` with aligned columns, and a worktrees section in the Magit status buffer.

### Changed

- The package requires Emacs 30.2 or newer, and every tree-sitter grammar from nixpkgs is installed without a hand-kept list.
- Completion candidates sort by minibuffer history, and a shorter contributor guide plus an end-user Home Manager guide are written.

### Removed

- bash-language-server and the broken sonarlint-ls package are no longer installed as runtime dependencies.

### Fixed

- The Emacs wrapper extracts grammar names from both old and new nixpkgs naming.
- The CSV separator list no longer splits fields on spaces.

## 2025-12

### Added

- The gited package offers a dired-like interface for branches and tags, loaded after Magit.

### Changed

- The flake targets only Linux systems, and a `nix run` quick start lets the configuration be tried without installing.
- Redundant `:ensure t` is dropped for Nix-provided packages, with a test checking `ensure` usage.

## 2025-11

### Added

- **Jotain rewrite:** a Nix-packaged distribution with `jotain-core`, `jotain-editor`, `jotain-prog` and `jotain-tools` modules requiring Emacs 30.1, plus a `jot` CLI with doctor, eval and run.
- An `M-SPC` leader keymap with Doom-style prefixes, and startup tuning of GC and file handlers.
- Language modules for Python, JavaScript, Ruby, Perl, assembly, shell, Nix and build systems with LSP, tests and REPL support.
- A worktree manager (later work-manager) creates, loads, removes and syncs git worktrees with JIRA-based branch names under `C-c w`.
- `my/toggle-window-split` on `C-x j` flips two windows between side-by-side and stacked.
- Runtime dependencies (tree-sitter grammars, LSP servers, CLI tools, fonts) are managed by Nix, with use-package forms scanned automatically to build the package list.
- ERT suites for the programming and completion modules.

### Changed

- The earlier monolithic configuration is replaced and `package.el` reads no archives, so packages come only from Nix.
- Built-in packages are marked `:ensure nil` and packages load lazily.
- Contributor and user documentation is rewritten for the new layout.

### Removed

- The `config/` modules (including the 1Password, Android and per-project settings) and the platform detection and app-launcher files are removed.

### Fixed

- treesit-auto installs missing grammars, and embark-eldoc no longer raises a void-function error.
- The dark titlebar works again on macOS, fonts install as individual Nix packages, and vterm loads only on Linux.

## 2025-10

### Added

- Terminal Emacs receives richer key events through the kkp package, Corfu popups show kind icons, and electric-pair-mode is enabled.
- Home Manager module tests, speed-tiered `check-instant`, `check-fast` and `check-full` recipes, and deadnix and statix in the dev shell.
- A `config` flake package copies the configuration without tooling files.

### Changed

- The project is renamed Jotain, changing the flake overlays, module default and shell alias.
- Cape file completion triggers on tilde and path prefixes, dabbrev needs three characters, and file and buffer completion use orderless.
- Org agenda files are collected from several Notes directories with duplicates removed.
- Helper functions are renamed (`my/display-ansi-colors`, `app-launchers-counsel-launcher`) and given autoloads.
- The Obsidian integration is disabled and later removed.

### Fixed

- Flyspell no longer takes over `C-M-i`, so completion-at-point works.
- The justfile detects the current Nix system so tests run on macOS and ARM Linux, and the dev shell uses an isolated home.

## 2025-09

### Added

- An app-launcher module starts installed applications through completion.
- 1Password auth-source integration with a configurable vault and one-hour credential cache.
- Obsidian vault integration with completion-at-point.
- A Nix flake with a Home Manager module that installs the configuration, and direnv support.

### Changed

- Themes load without a confirmation prompt, magit-todos is added, and symlinks are no longer resolved when visiting files.
- Middle-mouse paste inserts at the cursor, and minibuffer depth is indicated.

## 2025-08

### Added

- Platform detection with Android-specific settings, per-project settings and ERT platform tests.
- Programming and variable-pitch font fallback chains applied across daemon and client sessions.

### Changed

- The configuration is split into per-topic `config/*.el` modules for core, completion, UI, programming, writing and git.

## 2024-05

### Added

- Initial configuration: an `init.el` with per-topic `personal/setup-*.el` files for defaults, key bindings, completion, LSP, Git and languages such as Go, Python, Rust and Nix.
