# Jylhis design system — Emacs theme package.
#
# Builds the Jylhis Emacs themes (light, dark and their contrast variants) as an Emacs package using
# trivialBuild. Add to your Emacs packages and load-theme.
#
# Usage:
#   nix-build -E 'with import <nixpkgs> {}; callPackage ./nix/emacs.nix {
#     inherit (emacsPackages) trivialBuild;
#   }'
#
# Or in home-manager with Emacs overlay:
#   programs.emacs.extraPackages = epkgs: [
#     (pkgs.callPackage /path/to/design/nix/emacs.nix {
#       inherit (epkgs) trivialBuild;
#     })
#   ];

{
  lib,
  callPackage,
  runCommand,
  trivialBuild,
}:

let
  # The theme .el files are generated outputs (untracked): take them from the
  # `generated` derivation, never from the source tree. Two hand-authored files come
  # from the source tree, and only those two: `jylhis-themes.el` and the toggle
  # helper. trivialBuild does not process ###autoload cookies, so consumers need
  # `(require 'jylhis-themes)` to register custom-theme-load-path.
  generated = callPackage ./generated.nix { };
in
trivialBuild {
  pname = "jylhis-emacs-themes";
  inherit ((lib.importJSON ../package.json)) version;

  src = runCommand "jylhis-emacs-themes-src" { } ''
    mkdir -p "$out"
    install -m 0644 ${generated}/platforms/emacs/*.el "$out/"
    install -m 0644 ${../platforms/emacs/jylhis-themes.el} "$out/jylhis-themes.el"
    install -m 0644 ${../platforms/emacs/jylhis-theme-toggle.el} "$out/jylhis-theme-toggle.el"
  '';

  meta = {
    description = "Jylhis themes for Emacs — light, dark and more contrast";
    homepage = "https://github.com/jylhis/design";
    license = lib.licenses.mit;
  };
}
