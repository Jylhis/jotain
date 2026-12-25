# Jylhis design system: system-wide Stylix wiring.
#
# Imported by `nixosModules.default` in nix/exports.nix for the small wiring
# this module does (option declaration + a few config attrs under `stylix.*`).
#
# Usage (NixOS configuration.nix):
#   imports = [ inputs.jylhis-design.nixosModules.default ];
#   jylhis.theme = { enable = true; mode = "dark"; };
#
# Sets:
#   stylix.enable        (mkDefault true — won't fight an existing setting)
#   stylix.polarity      ("light" or "dark", derived from mode)
#   stylix.base16Scheme  (path to the generated YAML in the themes package)
#
# Per-target Stylix toggles (`stylix.targets.*.enable`) are not touched here.
# That is the consumer's call, for example when it also imports the Home Manager module.

{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.jylhis.theme;
  themes = pkgs.callPackage ./themes.nix { };
in
{
  options.jylhis.theme = {
    enable = lib.mkEnableOption "Jylhis design system (system-wide Stylix wiring)";

    name = lib.mkOption {
      type = lib.types.enum [ "jylhis" ];
      default = "jylhis";
      description = "Single theme; the option remains so existing configs keep evaluating.";
    };

    contrast = lib.mkOption {
      type = lib.types.enum [
        "standard"
        "more"
      ];
      default = "standard";
      description = "Use the more-contrast variant while keeping the selected polarity.";
    };

    mode = lib.mkOption {
      type = lib.types.enum [
        "light"
        "dark"
      ];
      default = "dark";
      description = "Mode: light or dark. Every theme ships both.";
    };
  };

  config = lib.mkIf cfg.enable {
    stylix.enable = lib.mkDefault true;
    stylix.polarity = cfg.mode;
    stylix.base16Scheme = "${themes}/share/jylhis/base16/jylhis-${cfg.mode}${
      lib.optionalString (cfg.contrast == "more") "-contrast"
    }.yaml";
  };
}
