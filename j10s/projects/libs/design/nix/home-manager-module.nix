# Jylhis design system — Home Manager module.
#
# Applies the Jylhis theme to supported applications, selected by the
# `mode` option (light | dark) and the `contrast` option. `name` is accepted
# and ignored, so existing configs that set it keep evaluating. Source of truth:
# nix/themes.nix package.
#
# Evaluating this module builds the themes derivation (its generated files
# — fzf colours, GTK CSS — are read from the package, not the source tree;
# generated outputs are untracked).
#
# Usage (in your home-manager config):
#   imports = [ /path/to/design/nix/home-manager-module.nix ];
#   jylhis.theme = { enable = true; mode = "dark"; };

{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.jylhis.theme;
  themes = pkgs.callPackage ./themes.nix { };
  variant = cfg.mode + lib.optionalString (cfg.contrast == "more") "-contrast";

  # fzf colours come from the generated shell/fzf-<mode>.sh instead of
  # being inlined here — the file is `--color=…` after FZF_DEFAULT_OPTS.
  # Read from the themes derivation: the generated outputs are untracked,
  # so the old source-tree readFile would break in a clean checkout.
  fzfColor =
    let
      m = builtins.match ''.*--color=([^"]*)".*'' (
        builtins.readFile "${themes}/share/jylhis/shell/fzf-${variant}.sh"
      );
    in
    if m == null then "" else builtins.head m;
in
{
  options.jylhis.theme = {
    enable = lib.mkEnableOption "Jylhis design system theme";

    name = lib.mkOption {
      type = lib.types.enum [ "jylhis" ];
      default = "jylhis";
      description = "Accepted so that existing configs keep evaluating. It has no effect.";
    };

    mode = lib.mkOption {
      type = lib.types.enum [
        "light"
        "dark"
      ];
      default = "dark";
      description = "Mode: light or dark. Both are first-class.";
    };

    contrast = lib.mkOption {
      type = lib.types.enum [
        "standard"
        "more"
      ];
      default = "standard";
      description = ''
        Contrast axis. More selects the more-contrast file in the chosen mode for Mako, Waybar,
        GTK and the fzf colours. Ghostty and bat install all four variants whatever this is set
        to, and you pick one with their own `theme` or `--theme` setting. Starship uses one
        shared file for both modes and both contrasts.
      '';
    };

    ghostty.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install the Ghostty theme files into the config directory. Set `theme` in your Ghostty config.";
    };

    mako.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install the Mako notification config for the chosen mode and contrast.";
    };

    waybar.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install the Waybar style.css for the chosen mode and contrast.";
    };

    gtk.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Turn on the Home Manager `gtk` module and add the Jylhis CSS for the chosen mode and contrast to the GTK 3 and GTK 4 user CSS.";
    };

    starship.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install the starship.toml of the design system as the starship config file.";
    };

    fzf.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Set FZF_DEFAULT_OPTS to the Jylhis colours, replacing any other value.";
    };

    bat.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Install the bat tmTheme files. Select one with `--theme`, and rebuild the bat cache.";
    };
  };

  config = lib.mkIf cfg.enable {
    # Ghostty themes (every variant is installed; the active one is set in the Ghostty config)
    xdg.configFile = lib.mkMerge [
      (lib.mkIf cfg.ghostty.enable {
        "ghostty/themes/jylhis-light".source = "${themes}/share/jylhis/ghostty/jylhis-light";
        "ghostty/themes/jylhis-dark".source = "${themes}/share/jylhis/ghostty/jylhis-dark";
        "ghostty/themes/jylhis-light-contrast".source =
          "${themes}/share/jylhis/ghostty/jylhis-light-contrast";
        "ghostty/themes/jylhis-dark-contrast".source =
          "${themes}/share/jylhis/ghostty/jylhis-dark-contrast";
      })

      # Mako
      (lib.mkIf cfg.mako.enable {
        "mako/config".source = "${themes}/share/jylhis/mako/config-${variant}";
      })

      # Waybar
      (lib.mkIf cfg.waybar.enable {
        "waybar/style.css".source = "${themes}/share/jylhis/waybar/style-${variant}.css";
      })

      # Starship
      (lib.mkIf cfg.starship.enable {
        "starship.toml".source = "${themes}/share/jylhis/shell/starship.toml";
      })

      # bat
      (lib.mkIf cfg.bat.enable {
        "bat/themes/jylhis-light.tmTheme".source = "${themes}/share/jylhis/bat/jylhis-light.tmTheme";
        "bat/themes/jylhis-dark.tmTheme".source = "${themes}/share/jylhis/bat/jylhis-dark.tmTheme";
        "bat/themes/jylhis-light-contrast.tmTheme".source =
          "${themes}/share/jylhis/bat/jylhis-light-contrast.tmTheme";
        "bat/themes/jylhis-dark-contrast.tmTheme".source =
          "${themes}/share/jylhis/bat/jylhis-dark-contrast.tmTheme";
      })
    ];

    # GTK overrides — per-mode polarity (jylhis-<mode>.css). GTK3 cannot
    # parse custom properties and GTK4 user CSS loads after the theme, so
    # polarity is chosen by installing the matching generated file, not by
    # a runtime .dark block. Read from the themes derivation (generated
    # outputs are untracked).
    # Home Manager writes the extra CSS only while its own gtk module is on.
    gtk = lib.mkIf cfg.gtk.enable {
      enable = lib.mkDefault true;
      gtk3.extraCss = builtins.readFile "${themes}/share/jylhis/gtk/jylhis-${variant}.css";
      gtk4.extraCss = builtins.readFile "${themes}/share/jylhis/gtk/jylhis-${variant}.css";
    };

    # fzf colours via session variables.
    # mkForce: importing this HM module is an explicit ask for jylhis colours —
    # win over Stylix's `programs.fzf` target, which writes the same var.
    home.sessionVariables = lib.mkIf cfg.fzf.enable {
      FZF_DEFAULT_OPTS = lib.mkForce "--color=${fzfColor}";
    };
  };
}
