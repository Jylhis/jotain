# Jylhis design system — install map.
#
# Single source of truth for "which files belong to which target,
# and where do they land under $out/share/jylhis/".
#
# Consumed by:
#   - nix/themes-per-target.nix (filters by target name)
#   - nix/themes.nix             (concatenates every target)
#
# Each target is a list of { src, dest, mode? } records.
#   src   — path relative to the design repo root
#   dest  — path relative to $out
#   mode  — octal string (default "0644"); use "0755" for executables
#
# Single theme, four modes: `modes` enumerates light, dark and their contrast
# variants, and generated file names carry the mode only (jylhis-light,
# jylhis-dark-contrast; no theme segment). Irregular naming (kvantum Pascal
# case, the gtk/mako/waybar light copies under each tool's default name, the
# single shadcn sheet) is listed explicitly. Imported with
# `import ./install-map.nix` (no args), so only builtins are used here.
let
  modes = import ./variants.nix;

  # Entries for the plain `platforms/<dir>/jylhis-<variant><suffix>` targets
  # that generate one file per mode (ghostty, rofi, gimp, base16, console,
  # bat).
  jylhisVariant =
    { dir, suffix }:
    map (v: {
      src = "platforms/${dir}/jylhis-${v}${suffix}";
      dest = "share/jylhis/${dir}/jylhis-${v}${suffix}";
    }) modes;
in
{
  # Shared root files. Always included regardless of target.
  tokens = [
    {
      src = "tokens.css";
      dest = "share/jylhis/tokens.css";
    }
    {
      src = "colors_and_type.css";
      dest = "share/jylhis/colors_and_type.css";
    }
    {
      src = "tokens/jylhis.resolver.json";
      dest = "share/jylhis/tokens/jylhis.resolver.json";
    }
    {
      src = "tokens/base.tokens.json";
      dest = "share/jylhis/tokens/base.tokens.json";
    }
    {
      src = "tokens/light.tokens.json";
      dest = "share/jylhis/tokens/light.tokens.json";
    }
    {
      src = "tokens/dark.tokens.json";
      dest = "share/jylhis/tokens/dark.tokens.json";
    }
  ]
  ++ (map
    (v: {
      src = "tokens/${v}-contrast.tokens.json";
      dest = "share/jylhis/tokens/${v}-contrast.tokens.json";
    })
    [
      "light"
      "dark"
    ]
  );

  ghostty = jylhisVariant {
    dir = "ghostty";
    suffix = "";
  };
  rofi = jylhisVariant {
    dir = "rofi";
    suffix = ".rasi";
  };
  gimp = jylhisVariant {
    dir = "gimp";
    suffix = ".gpl";
  };
  base16 = jylhisVariant {
    dir = "base16";
    suffix = ".yaml";
  };
  console = jylhisVariant {
    dir = "console";
    suffix = ".nix";
  };
  bat = jylhisVariant {
    dir = "bat";
    suffix = ".tmTheme";
  };

  hyprland =
    (jylhisVariant {
      dir = "hyprland";
      suffix = ".lua";
    })
    ++ [
      {
        src = "platforms/hyprland/jylhis.lua";
        dest = "share/jylhis/hyprland/jylhis.lua";
      }
      {
        src = "platforms/hyprland/jylhis-keys.lua";
        dest = "share/jylhis/hyprland/jylhis-keys.lua";
      }
    ];

  emacs =
    (map (v: {
      src = "platforms/emacs/jylhis-${v}-theme.el";
      dest = "share/jylhis/emacs/jylhis-${v}-theme.el";
    }) modes)
    ++ [
      {
        src = "platforms/emacs/jylhis-themes.el";
        dest = "share/jylhis/emacs/jylhis-themes.el";
      }
      {
        src = "platforms/emacs/jylhis-theme-toggle.el";
        dest = "share/jylhis/emacs/jylhis-theme-toggle.el";
      }
    ];

  # Kvantum reads a theme as <Name>/<Name>.kvconfig in PascalCase: two theme
  # directories, enumerated by hand. Copy a directory to ~/.config/Kvantum/.
  kvantum =
    (map
      (v: {
        src = "platforms/kvantum/Jylhis${v}Contrast/Jylhis${v}Contrast.kvconfig";
        dest = "share/jylhis/kvantum/Jylhis${v}Contrast/Jylhis${v}Contrast.kvconfig";
      })
      [
        "Light"
        "Dark"
      ]
    )
    ++ [
      {
        src = "platforms/kvantum/JylhisLight/JylhisLight.kvconfig";
        dest = "share/jylhis/kvantum/JylhisLight/JylhisLight.kvconfig";
      }
      {
        src = "platforms/kvantum/JylhisDark/JylhisDark.kvconfig";
        dest = "share/jylhis/kvantum/JylhisDark/JylhisDark.kvconfig";
      }
      {
        src = "platforms/kvantum/qt5ct.conf.fragment";
        dest = "share/jylhis/kvantum/qt5ct.conf.fragment";
      }
    ];

  # config-light/config-dark are generated and untracked; config is the same
  # light file under Mako's default name, generated and tracked (validate.mjs
  # compares it with fresh output).
  mako =
    (map (v: {
      src = "platforms/mako/config-${v}";
      dest = "share/jylhis/mako/config-${v}";
    }) modes)
    ++ [
      {
        src = "platforms/mako/config";
        dest = "share/jylhis/mako/config";
      }
    ];

  # style-light/style-dark.css are generated and untracked; style.css is the
  # same light file under Waybar's default name, generated and tracked
  # (validate.mjs compares it with fresh output).
  waybar =
    (map (v: {
      src = "platforms/waybar/style-${v}.css";
      dest = "share/jylhis/waybar/style-${v}.css";
    }) modes)
    ++ [
      {
        src = "platforms/waybar/style.css";
        dest = "share/jylhis/waybar/style.css";
      }
    ];

  # fzf-<mode>.sh are generated; starship.toml and dircolors are hand-authored
  # (ANSI-name based, theme-agnostic).
  shell =
    (map (v: {
      src = "platforms/shell/fzf-${v}.sh";
      dest = "share/jylhis/shell/fzf-${v}.sh";
    }) modes)
    ++ [
      {
        src = "platforms/shell/starship.toml";
        dest = "share/jylhis/shell/starship.toml";
      }
      {
        src = "platforms/shell/dircolors";
        dest = "share/jylhis/shell/dircolors";
      }
    ];

  quickshell = [
    {
      src = "platforms/quickshell/Tokens.qml";
      dest = "share/jylhis/quickshell/Tokens.qml";
    }
    {
      src = "platforms/quickshell/qmldir";
      dest = "share/jylhis/quickshell/qmldir";
    }
  ];

  # plymouth emits whole per-mode directories. scripts/generate.mjs writes
  # them from the tokens; they stay tracked and scripts/validate.mjs fails
  # when the committed copy differs from fresh output. The destination is the
  # directory Plymouth and `boot.plymouth.themePackages` read, and
  # nix/install.nix points the absolute paths in the file at the package.
  plymouth = builtins.concatMap (v: [
    {
      src = "platforms/plymouth/jylhis-${v}/jylhis-${v}.plymouth";
      dest = "share/plymouth/themes/jylhis-${v}/jylhis-${v}.plymouth";
    }
    {
      src = "platforms/plymouth/jylhis-${v}/jylhis-${v}.script";
      dest = "share/plymouth/themes/jylhis-${v}/jylhis-${v}.script";
    }
  ]) modes;

  # jylhis-light/jylhis-dark.css are generated; gtk.css stays as the
  # generated light-mode copy for name-hardcoding consumers.
  gtk =
    (jylhisVariant {
      dir = "gtk";
      suffix = ".css";
    })
    ++ [
      {
        src = "platforms/gtk/gtk.css";
        dest = "share/jylhis/gtk/gtk.css";
      }
    ];

  # shadcn/ui token sheet: generated and tracked, one file for both modes.
  shadcn =
    (map (v: {
      src = "platforms/shadcn/tokens-${v}.css";
      dest = "share/jylhis/shadcn/tokens-${v}.css";
    }) modes)
    ++ [
      {
        src = "platforms/shadcn/tokens.css";
        dest = "share/jylhis/shadcn/tokens.css";
      }
    ];
}
