# Emacs packages Nix builds itself (absent from every archive), plus
# overrides of archive packages: built-in shims and version
# pins, plus the in-tree packages of nix/local-packages.nix. Overlaid onto
# the package scope by nix/mk-overlay.nix and nix/emacs-package-set.nix.
{
  pkgs,
  design,
  j10sDocs ? (import ./world.nix { }).j10sDocs,
  libs,
}:

efinal: eprev:
let
  # Emacs 31 ships newer xref/project/eglot/flymake in-tree, but
  # transitive `Package-Requires' (consult-eglot, eglot-tempel,
  # projection, breadcrumb, ELPA flymake) pull emacs-overlay's standalone
  # GNU ELPA copies into site-lisp, which is prepended to `load-path' and
  # SHADOWS the in-tree versions. (The stale ELPA xref lacks
  # `global-xref-mouse-mode', which broke init-prog.el at startup.)
  #
  # Replace each with an empty package: a valid derivation, so the
  # `packageRequires' still resolve, holding one inert shim NOT named
  # after the feature (`trivialBuild' needs one .el). A `(provide 'xref)'
  # stub would re-shadow. Consumers still byte-compile against the
  # in-tree copies, which are supersets. The shim lives in a source
  # directory: trivialBuild's unpackPhase mis-handles a store path ending
  # in `.el'.
  shimSrc =
    name:
    pkgs.runCommand "${name}-builtin-shim-src" { } ''
      mkdir -p "$out"
      cat > "$out/${name}-nixpkgs-builtin-shim.el" <<'SHIM'
      ;;; ${name}-nixpkgs-builtin-shim.el --- use Emacs's in-tree ${name} -*- lexical-binding: t; -*-
      ;;; Commentary:
      ;; Intentionally ships no `${name}.el'.  See nix/extra-packages.nix:
      ;; this replaces the stale GNU ELPA ${name} so Emacs 31's in-tree
      ;; ${name} is not shadowed on load-path.
      ;;; Code:
      (provide '${name}-nixpkgs-builtin-shim)
      ;;; ${name}-nixpkgs-builtin-shim.el ends here
      SHIM
    '';

  # The pins below are bumped by `just update-pkgs <name>` (local.updateTargets, via
  # passthru.pins of emacsConfigPackages in nix/mk-overlay.nix): nix-update moves
  # the rev to the head of the default branch.
  followBranch = pkgs.nix-update-script { extraArgs = [ "--version=branch" ]; };

  kotlinPin = {
    version = "0.3.8-unstable-2026-10-31";
    src = pkgs.fetchFromGitHub {
      owner = "fwcd";
      repo = "tree-sitter-kotlin";
      rev = "d6af96d2e23ef0a8ff5ab512864378cf08fba311";
      hash = "sha256-2tTfYl++2YheRTF5LP8vNKM2WSoW++q1GS+zBjX4tIw=";
    };
    passthru.updateScript = followBranch;
  };
  kotlinGrammar = pkgs.tree-sitter-grammars.tree-sitter-kotlin.overrideAttrs (old: {
    inherit (kotlinPin) version src;
    passthru = (old.passthru or { }) // kotlinPin.passthru;
    # meta.position follows the description: restating it makes the position name this
    # file, which update-pkgs edits.
    meta = old.meta // {
      description = "Tree-sitter grammar for Kotlin (pinned to main)";
    };
  });

  emptyElpaPackage =
    name:
    efinal.trivialBuild {
      pname = "${name}-nixpkgs-builtin-shim";
      version = "1";
      src = shimSrc name;
    };
in
pkgs.lib.mapAttrs (
  _: dir: efinal.callPackage (libs + "/${dir}/package.nix") { emacsPackages = efinal; }
) (import ./local-packages.nix)
// {
  # See `emptyElpaPackage' above.
  xref = emptyElpaPackage "xref";
  project = emptyElpaPackage "project";
  eglot = emptyElpaPackage "eglot";
  flymake = emptyElpaPackage "flymake";

  # MELPA bazel 20261206 crashes Emacs 31's native compiler
  # (`wrong-type-argument sequencep boolean' in comp--native-compile).
  # The byte-compiled .elc still loads; drop this once a snapshot
  # native-compiles again.
  bazel = eprev.bazel.overrideAttrs { ignoreCompilationError = true; };

  # The Jylhis themes from the design system, the same tokens every other
  # target is generated from.
  jylhis-emacs-themes = pkgs.callPackage (design + "/nix/emacs.nix") {
    inherit (efinal) trivialBuild;
  };

  claude-code-ide = efinal.trivialBuild {
    pname = "claude-code-ide";
    # Upstream cuts no tags; the Version header reads 0.3.0 in-dev.
    version = "0-unstable-2026-11-20";
    src = pkgs.fetchFromGitHub {
      owner = "manzaltu";
      repo = "claude-code-ide.el";
      rev = "3e742ae7da47ef61091cc45d0f9e11172c376431";
      hash = "sha256-Rp5AeVdI+oV5FFDAaGk9a3WUX1PU4TlfGRtBv7kHaTw=";
    };
    packageRequires = with efinal; [
      vterm
      websocket
      web-server
    ];
    passthru.updateScript = followBranch;
  };

  # Wraps eglot's stdio servers in emacs-lsp-booster
  # (nix/runtime-deps.nix); wired in lisp/init-prog.el. Built-ins only.
  eglot-booster = efinal.trivialBuild {
    pname = "eglot-booster";
    version = "0-unstable-2026-06-30";
    src = pkgs.fetchFromGitHub {
      owner = "jdtsmith";
      repo = "eglot-booster";
      rev = "510f579409627c333ef0e9157db713b1004da842";
      hash = "sha256-HhWR40j/WFcorp8QttXtOz5yxL1B4JUXL+9IuNpoND0=";
    };
    passthru.updateScript = followBranch;
  };

  # kotlin-ts-mode follows tree-sitter-kotlin's main branch, and its
  # `constant' and `string' font-lock rules name nodes (`null_literal',
  # `interpolation_*_start') that the last release, 0.3.8, lacks: Emacs
  # then warns `treesit-font-lock-rules-mismatch' and disables both.
  # Upstream tags nothing after 0.3.8, so pin main. Drop this once
  # nixpkgs ships a grammar with `interpolation_identifier_start'.
  treesit-grammars = eprev.treesit-grammars // {
    pins.tree-sitter-kotlin = kotlinGrammar;
    with-all-grammars = eprev.treesit-grammars.with-grammars (
      grammars:
      pkgs.lib.filter (p: !(p.meta.broken or false)) (
        pkgs.lib.attrValues (grammars // { tree-sitter-kotlin = kotlinGrammar; })
      )
    );
  };

  combobulate = efinal.trivialBuild rec {
    pname = "combobulate";
    version = "1.0.0";
    src = pkgs.fetchFromGitHub {
      owner = "mickeynp";
      repo = "combobulate";
      rev = "v${version}";
      hash = "sha256-RbEd52oz0TqbqZDYjlClQFsXFRDqGnTdYoXSgdrk2Do=";
    };
    passthru.updateScript = pkgs.nix-update-script { };
  };

  # Tree-sitter QML mode (lisp/init-lang-qml.el), using the bundled
  # `qmljs' grammar. Not on MELPA; built-ins only.
  qml-ts-mode = efinal.trivialBuild {
    pname = "qml-ts-mode";
    version = "0-unstable-2025-06-01";
    src = pkgs.fetchFromGitHub {
      owner = "xhcoding";
      repo = "qml-ts-mode";
      rev = "b80c6663521b4d0083e416e6712ebc02d37b7aec";
      hash = "sha256-WXK/CdFF9E2kG+uIios4HtKcEMhILS9MddJfVDeRLh0=";
    };
    passthru.updateScript = followBranch;
  };

  # Emacs integration for the tagref CLI. Not on MELPA; built-ins only.
  tagref = efinal.trivialBuild {
    pname = "tagref";
    version = "0-unstable-2026-01-13";
    src = pkgs.fetchFromGitHub {
      owner = "vedang";
      repo = "tagref.el";
      rev = "8356b83afee687b1d4011e6dc79716055aa20e7f";
      hash = "sha256-nCN4UT482jYt1Czv9u5Tb+CS2TdM5aSRwUpvwk4TcX4=";
    };
    passthru.updateScript = followBranch;
  };
}
// pkgs.lib.optionalAttrs (j10sDocs != null) {
  # The in-tree client for the j10s documentation (lisp/init-docs.el), built by
  # projects/libs/j10s-docs/package.nix without the project's tests.
  j10s-docs = efinal.callPackage (j10sDocs + "/package.nix") {
    emacsPackages = efinal;
    j10s = null;
  };
}
