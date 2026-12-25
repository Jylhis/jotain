-- Jylhis Hyprland config for Hyprland 0.57 and later (Lua).
-- ~/.config/hypr/jylhis.lua  (load it from hyprland.lua with require("jylhis"))
--
-- Flat windows: a 2px ink border carries the focus. No blur, shadow, dim or fade.
-- Values follow design-desktop(7) Window manager. Keyboard primitives live in design-components(7) Keyboard.
--
-- Colours: load one of these from hyprland.lua, after this file
--
--   require("jylhis-dark")
--   require("jylhis-light")
--
-- general.col.active_border and general.col.inactive_border are set in the per-mode file.

hl.config({
    general = {
        gaps_in     = 4,
        gaps_out    = 8,
        border_size = 2,

        resize_on_border     = true,
        hover_icon_on_border = true,
        allow_tearing        = false,
        layout               = "dwindle",
    },

    dwindle = {
        preserve_split = true,
        smart_split    = false,
        smart_resizing = true,
    },

    decoration = {
        rounding = 2,
        dim_inactive = false,

        shadow = {
            enabled = false,
        },

        blur = {
            enabled = false,
        },
    },

    animations = {
        enabled = true,
    },

    input = {
        kb_layout     = "us,fi",
        kb_options    = "grp:alt_shift_toggle,caps:escape", -- Caps as ESC, key to our keyboard model
        repeat_rate   = 40,
        repeat_delay  = 280,
        follow_mouse  = 2, -- focus without raise
        accel_profile = "flat",
        sensitivity   = 0,
    },

    misc = {
        disable_hyprland_logo    = true,
        disable_splash_rendering = true,
        vrr                      = 1,
        focus_on_activate        = false,
    },
})

-- Windows and workspaces slide in 200ms with ease-out. No fade, zoom or bounce.
-- Layer surfaces are animated by their own shell, so the compositor layer animation is off.
hl.curve("jylhis-out", { type = "bezier", points = { { 0.2, 0.8 }, { 0.2, 1 } } })

hl.animation({ leaf = "windows",          enabled = true, speed = 2, bezier = "jylhis-out", style = "slide" })
hl.animation({ leaf = "workspaces",       enabled = true, speed = 2, bezier = "jylhis-out", style = "slide" })
hl.animation({ leaf = "specialWorkspace", enabled = true, speed = 2, bezier = "jylhis-out", style = "slidevert" })
hl.animation({ leaf = "fade",             enabled = false })
hl.animation({ leaf = "layers",           enabled = false })
hl.animation({ leaf = "border",           enabled = false })
hl.animation({ leaf = "borderangle",      enabled = false })

-- Keybinds live in jylhis-keys.lua, so they load apart from this file:
-- require("jylhis-keys")
