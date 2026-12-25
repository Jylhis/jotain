# Jylhis design system — single-target derivation.
#
# Companion to nix/themes.nix (which installs every target). This
# derivation copies just one target's files plus the shared `tokens`
# pseudo-target (tokens.css, the tokens/ DTCG sources,
# colors_and_type.css), so a
# consumer that only wants e.g. waybar gets a small closure.
#
# Generated files (see nix/generated-files.nix) are copied from the
# `generated` derivation, hand-authored files from the source tree; see nix/install.nix.
#
# Usage:
#   pkgs.callPackage ./nix/themes-per-target.nix { target = "waybar"; }
#
# Targets correspond to the keys in nix/install-map.nix:
#   ghostty, emacs, hyprland, rofi, gtk, waybar, mako, kvantum, base16,
#   console, shell, bat, plymouth, gimp, shadcn, quickshell
#   (and `tokens` for just the root files).
#
# Used by nix/exports.nix to expose packagesFor pkgs.<target>.
{
  lib,
  pkgs,
  stdenvNoCC,
  target,
}:

let
  installMap = import ./install-map.nix;

  knownTargets = builtins.attrNames installMap;

  selected =
    if !(installMap ? ${target}) then
      throw "themes-per-target: unknown target \"${target}\". Known: ${lib.concatStringsSep ", " knownTargets}"
    else
      installMap.${target} ++ (lib.optionals (target != "tokens") installMap.tokens);

  install = import ./install.nix { inherit lib pkgs; } selected;
in
stdenvNoCC.mkDerivation {
  pname = "jylhis-themes-${target}";
  inherit ((lib.importJSON ../package.json)) version;

  inherit (install) src installPhase;
  passthru.variants = import ./variants.nix;

  dontBuild = true;

  meta = {
    description = "Jylhis design system — ${target} theme files only";
    homepage = "https://github.com/jylhis/design";
    license = lib.licenses.mit;
  };
}
