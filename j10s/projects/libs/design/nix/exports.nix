# The design system's Nix interface, without a flake. Consumers pin the repo
# as a plain source and import this file by path:
#
#   jylhis = import "${jylhis-design}/nix/exports.nix" { inherit lib; };
#   imports = [ jylhis.homeModules.default ];
#   nixpkgs.overlays = [ jylhis.overlays.default ];
#   stylix.base16Scheme = jylhis.lib.toBase16Scheme pkgs "dark";
{ lib }:
let
  # Per-target keys are the source of truth in nix/install-map.nix.
  targets = builtins.attrNames (import ./install-map.nix);

  targetPackages =
    pkgs: lib.genAttrs targets (target: pkgs.callPackage ./themes-per-target.nix { inherit target; });

  ghosttyPackage =
    pkgs:
    pkgs.callPackage ./ghostty.nix {
      inherit (pkgs) ghostty;
    };
in
{
  # default / jylhis-themes: all themes; <target>: one target (e.g. waybar);
  # ghostty-jylhis: Ghostty wrapper with themes baked in.
  packagesFor =
    pkgs:
    {
      default = pkgs.callPackage ./themes.nix { };
      jylhis-themes = pkgs.callPackage ./themes.nix { };
      ghostty-jylhis = ghosttyPackage pkgs;
    }
    // targetPackages pkgs;

  # Same module, exposed under both the legacy and modern names.
  homeManagerModules.default = import ./home-manager-module.nix;
  homeModules.default = import ./home-manager-module.nix;

  # System-wide Stylix wiring.
  nixosModules.default = import ./system-stylix-module.nix;

  # Adds `jylhis-themes` (combined) and `jylhis-themes-targets` (attrset of
  # per-target derivations) into the consuming pkgs set.
  overlays.default = final: _prev: {
    jylhis-themes = final.callPackage ./themes.nix { };
    jylhis-themes-targets = targetPackages final;
  };

  lib = {
    variants = import ./variants.nix;

    # GTK high-contrast maps to the more-contrast palette of the chosen polarity.
    gtkVariants = {
      light = {
        standard = "light";
        high-contrast = "light-contrast";
      };
      dark = {
        standard = "dark";
        high-contrast = "dark-contrast";
      };
    };
    # Absolute store path to the generated base16 YAML for a mode
    # ("light" | "dark"), suitable for `stylix.base16Scheme`. Requires the
    # overlay (or a pkgs set that already has `jylhis-themes`).
    toBase16Scheme = pkgs: mode: "${pkgs.jylhis-themes}/share/jylhis/base16/jylhis-${mode}.yaml";

    # Reads the token sources + generated base16 YAML and returns the palette
    # in the shapes downstream Nix configs need: { hex; ansi; ansi16; base16; }.
    # No pkgs needed.
    mkPalette =
      {
        mode,
        contrast ? "standard",
      }:
      import ./palette.nix {
        inherit lib;
        mode = mode + lib.optionalString (contrast == "more") "-contrast";
      };

    # The font families and their nixpkgs packages: { display; body; mono;
    # packages = pkgs: [ ... ]; }. See nix/fonts.nix.
    fonts = import ./fonts.nix;
  };
}
