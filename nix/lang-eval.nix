# nix/lang-eval.nix — Per-language IDE-feature evaluation.
#
# Reads etc/lang-eval/my-lang-registry.el (the declarative per-language
# feature standard) and produces three artifacts plus one gate:
#
#   • lang-eval-doc      the *declared* matrix as a Mintlify `.mdx`
#                        (docs/reference/language-support.mdx). Needs no
#                        config or toolchain, so it is checked in and gated.
#   • lang-eval-matrix   Tier-1 *live* matrix: the full config is loaded and
#                        introspected per language (mode routing, tree-sitter
#                        readiness, resolved eglot server, formatter, on-PATH
#                        markers). Fails on a routing or explicit eglot
#                        override regression (EMACS_CONFIG_LANG_EVAL_STRICT).
#   • lang-eval-live     Tier-2 probe: a real eglot session per fixture
#                        project for a curated subset whose servers it
#                        bundles, recording the negotiated capabilities.
#   • lang-eval-doc-in-sync  flake check: the checked-in `.mdx` must match a
#                        fresh render of the registry.
#
# matrix and live are heavy, so they are `legacyPackages` (not part of
# `nix flake check`). The gates in `nix flake check` are
# lang-eval-doc-in-sync and the ERT drift guard (test/lang-eval-test.el,
# via elisp-test).
{
  pkgs,
  testEqualFiles,
}:
let
  inherit (pkgs) lib;
  fs = lib.fileset;
  root = ../.;

  elIn = dir: fs.fileFilter (f: lib.hasSuffix ".el" f.name) (root + dir);

  # Registry + renderers + probes, narrowed against unrelated edits.
  engineSrc = fs.toSource {
    root = root + "/etc/lang-eval";
    fileset = fs.unions [
      (root + "/etc/lang-eval/my-lang-registry.el")
      (root + "/etc/lang-eval/my-lang-doc.el")
      (root + "/etc/lang-eval/my-lang-eval.el")
      (root + "/etc/lang-eval/my-lang-live.el")
    ];
  };

  # Fixture projects for the Tier-2 live probe.
  fixturesSrc = fs.toSource {
    root = root + "/etc/lang-eval";
    fileset = root + "/etc/lang-eval/fixtures";
  };

  # The interpreted config, loaded explicitly because `emacs --batch`
  # loads no init file (see config-startup in nix/checks.nix).
  configSrc = fs.toSource {
    inherit root;
    fileset = fs.unions [
      (root + "/early-init.el")
      (root + "/init.el")
      (elIn "/lisp")
      (root + "/templates")
    ];
  };

  emacsFull = pkgs.emacsConfigPackages; # wrapper: full closure + tree-sitter grammars
  emacsBare = pkgs.emacsConfig; # enough to render the registry doc

  # Servers for the live probe. nixd/qmlls/likec4 already ride the
  # distribution wrapper (nix/runtime-deps.nix).
  liveServers = with pkgs; [
    basedpyright
    ruff
    gopls
    go
    bash-language-server
    dockerfile-language-server
    yaml-language-server
    typescript-language-server
    typescript
    nodejs
  ];

  # 1. Declared matrix -> .mdx (registry only).
  lang-eval-doc =
    pkgs.runCommand "emacs-config-lang-eval-doc"
      {
        nativeBuildInputs = [ emacsBare ];
        meta.description = "Language-support reference (.mdx) generated from the registry";
      }
      ''
        set -euo pipefail
        export HOME="$(mktemp -d)"
        mkdir -p "$out"
        EMACS_CONFIG_LANG_DOC_OUT="$out/language-support.mdx" \
          emacs -Q --batch -L ${engineSrc} -l my-lang-doc
      '';

  # 2. Tier-1 live matrix (full config load), strict routing gate.
  lang-eval-matrix =
    pkgs.runCommand "emacs-config-lang-eval-matrix"
      {
        # The servers eglot must resolve for the explicit overrides of
        # JavaScript and HTML; the other servers resolve without a binary.
        nativeBuildInputs = [
          emacsFull
          pkgs.pandoc
          pkgs.typescript-language-server
          pkgs.vscode-langservers-extracted
        ];
        meta.description = "Live per-language capability matrix (config introspection)";
      }
      ''
        set -euo pipefail
        export HOME="$(mktemp -d)"
        cp -r --no-preserve=mode ${configSrc}/. "$HOME/config"
        chmod -R u+w "$HOME/config"
        mkdir -p "$out"
        if ! EMACS_CONFIG_LANG_EVAL_OUT="$out" EMACS_CONFIG_LANG_EVAL_STRICT=1 \
             emacs --batch \
               --eval "(setq user-emacs-directory \"$HOME/config/\")" \
               -l "$HOME/config/early-init.el" \
               --eval '(package-activate-all)' \
               --eval '(setq use-package-always-ensure nil)' \
               -l "$HOME/config/init.el" \
               -L ${engineSrc} -l my-lang-eval > "$out/generate.log" 2>&1; then
          echo "lang-eval: strict gate failed — see the log:" >&2
          cat "$out/generate.log" >&2
          exit 1
        fi
        pandoc "$out/matrix.md" -f gfm -o "$out/index.html" --standalone \
          --metadata title="Emacs configuration — Language support matrix" --wrap=none || true
      '';

  # 3. Tier-2 end-to-end live LSP probe (bundles the curated servers).
  lang-eval-live =
    pkgs.runCommand "emacs-config-lang-eval-live"
      {
        nativeBuildInputs = [
          emacsFull
          pkgs.git
        ]
        ++ liveServers;
        meta.description = "End-to-end live LSP probe for the curated language subset";
      }
      ''
        set -euo pipefail
        export HOME="$(mktemp -d)"
        cp -r --no-preserve=mode ${configSrc}/. "$HOME/config"
        chmod -R u+w "$HOME/config"
        mkdir -p "$out"
        EMACS_CONFIG_LANG_EVAL_OUT="$out" EMACS_CONFIG_LANG_LIVE=1 \
        EMACS_CONFIG_LANG_FIXTURES="${fixturesSrc}/fixtures" \
          emacs --batch \
            --eval "(setq user-emacs-directory \"$HOME/config/\")" \
            -l "$HOME/config/early-init.el" \
            --eval '(package-activate-all)' \
            --eval '(setq use-package-always-ensure nil)' \
            -l "$HOME/config/init.el" \
            -L ${engineSrc} -l my-lang-live > "$out/generate.log" 2>&1 || true
        if [ ! -e "$out/live.md" ]; then
          echo "lang-eval-live: probe produced no output — see the log:" >&2
          cat "$out/generate.log" >&2
          exit 1
        fi
      '';

  # 4. In-sync gate: the checked-in .mdx must match a fresh render.
  lang-eval-doc-in-sync = testEqualFiles {
    assertion = "lang-eval-doc-in-sync";
    actual = root + "/docs/reference/language-support.mdx";
    expected = "${lang-eval-doc}/language-support.mdx";
    postFailureMessage = ''
      docs/reference/language-support.mdx is out of sync with etc/lang-eval/my-lang-registry.el.
      Refresh it with: just docs-refresh-lang-matrix
    '';
  };
in
{
  inherit
    lang-eval-doc
    lang-eval-matrix
    lang-eval-live
    lang-eval-doc-in-sync
    ;
}
