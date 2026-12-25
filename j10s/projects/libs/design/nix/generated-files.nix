# Jylhis design system — generated output registry.
#
# Repo-relative paths that scripts/generate.mjs emits and that are NOT
# committed (untracked). Single source of truth for "is this file generated":
# nix/themes*.nix copy these from the `generated` derivation (nix/generated.nix)
# instead of the source tree, and nix/generated.nix excludes them from its src
# so a stale local copy can never leak into a build.
#
# Deliberately absent: the generated files that are committed and shipped
# from the source tree. scripts/generate.mjs rewrites them, and
# scripts/validate.mjs (TRACKED_GENERATED) fails when the committed copy
# differs from fresh output: platforms/gtk/jylhis-{light,dark}.css (the
# per-polarity pair consumers read at eval time without
# import-from-derivation), platforms/mako/config and
# platforms/waybar/style.css (the light files under the tools' default
# names), platforms/quickshell/{Tokens.qml,qmldir} (marchyo's shell reads them
# at eval time), platforms/charm/jylhis/palette.go, platforms/shadcn/tokens.css and
# platforms/plymouth/jylhis-<mode>/jylhis-<mode>.{plymouth,script} and
# fonts.css (from fonts/manifest.json).
# Also absent: _ds_bundle.js (emitted by scripts/make-bundle.mjs, consumed
# only via the whole ${generated} tree).
[
  "tokens.css"
  "tokens-data.js"
  "density.css"
  "platforms/base16/jylhis-light.yaml"
  "platforms/base16/jylhis-dark.yaml"
  "platforms/bat/jylhis-light.tmTheme"
  "platforms/bat/jylhis-dark.tmTheme"
  "platforms/console/jylhis-light.nix"
  "platforms/console/jylhis-dark.nix"
  "platforms/emacs/jylhis-light-theme.el"
  "platforms/emacs/jylhis-dark-theme.el"
  "platforms/ghostty/jylhis-light"
  "platforms/ghostty/jylhis-dark"
  "platforms/gimp/jylhis-light.gpl"
  "platforms/gimp/jylhis-dark.gpl"
  "platforms/hyprland/jylhis-light.lua"
  "platforms/hyprland/jylhis-dark.lua"
  "platforms/kvantum/JylhisLight/JylhisLight.kvconfig"
  "platforms/kvantum/JylhisDark/JylhisDark.kvconfig"
  "platforms/mako/config-light"
  "platforms/mako/config-dark"
  "platforms/rofi/jylhis-light.rasi"
  "platforms/rofi/jylhis-dark.rasi"
  "platforms/shell/fzf-light.sh"
  "platforms/shell/fzf-dark.sh"
  "platforms/waybar/style-light.css"
  "platforms/waybar/style-dark.css"
  # Generator-written legacy shared name for consumers that import gtk.css.
  "platforms/gtk/gtk.css"
  "platforms/base16/jylhis-light-contrast.yaml"
  "platforms/base16/jylhis-dark-contrast.yaml"
  "platforms/bat/jylhis-light-contrast.tmTheme"
  "platforms/bat/jylhis-dark-contrast.tmTheme"
  "platforms/console/jylhis-light-contrast.nix"
  "platforms/console/jylhis-dark-contrast.nix"
  "platforms/emacs/jylhis-light-contrast-theme.el"
  "platforms/emacs/jylhis-dark-contrast-theme.el"
  "platforms/ghostty/jylhis-light-contrast"
  "platforms/ghostty/jylhis-dark-contrast"
  "platforms/gimp/jylhis-light-contrast.gpl"
  "platforms/gimp/jylhis-dark-contrast.gpl"
  "platforms/hyprland/jylhis-light-contrast.lua"
  "platforms/hyprland/jylhis-dark-contrast.lua"
  "platforms/kvantum/JylhisLightContrast/JylhisLightContrast.kvconfig"
  "platforms/kvantum/JylhisDarkContrast/JylhisDarkContrast.kvconfig"
  "platforms/mako/config-light-contrast"
  "platforms/mako/config-dark-contrast"
  "platforms/rofi/jylhis-light-contrast.rasi"
  "platforms/rofi/jylhis-dark-contrast.rasi"
  "platforms/shell/fzf-light-contrast.sh"
  "platforms/shell/fzf-dark-contrast.sh"
  "platforms/waybar/style-light-contrast.css"
  "platforms/waybar/style-dark-contrast.css"
  "platforms/shadcn/tokens-light.css"
  "platforms/shadcn/tokens-dark.css"
  "platforms/shadcn/tokens-light-contrast.css"
  "platforms/shadcn/tokens-dark-contrast.css"
]
