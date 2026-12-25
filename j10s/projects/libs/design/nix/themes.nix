# Jylhis design system — all generated theme files as a single package.
#
# Usage:
#   nix-build -E 'with import <nixpkgs> {}; callPackage ./nix/themes.nix {}'
#
# Or in a NixOS/home-manager config:
#   jylhis-themes = pkgs.callPackage /path/to/design/nix/themes.nix {};
#
# The result contains:
#   share/jylhis/ghostty/         — Ghostty theme files
#   share/jylhis/emacs/           — Emacs theme .el files
#   share/jylhis/tokens.css       — CSS tokens
#   share/jylhis/tokens/          — DTCG sources (resolver + base/light/dark)
#
# Generated files (see nix/generated-files.nix) are copied from the
# `generated` derivation, hand-authored files from the source tree; see nix/install.nix.

{
  lib,
  pkgs,
  stdenvNoCC,
}:

let
  installMap = import ./install-map.nix;

  # Combined package = every target's files (and the shared tokens entries
  # are already only listed once under the `tokens` key).
  allFiles = lib.concatLists (builtins.attrValues installMap);

  install = import ./install.nix { inherit lib pkgs; } allFiles;
in
stdenvNoCC.mkDerivation {
  pname = "jylhis-themes";
  inherit ((lib.importJSON ../package.json)) version;

  inherit (install) src installPhase;
  passthru.variants = import ./variants.nix;

  dontBuild = true;

  meta = {
    description = "Jylhis design system — theme files for Ghostty, Emacs, Hyprland, and more";
    homepage = "https://github.com/jylhis/design";
    license = lib.licenses.mit;
  };
}
