-- {{label}} colors for Hyprland
-- GENERATED from tokens/*.tokens.json. Do not edit by hand.
-- Load it from hyprland.lua with require("{{slug}}"), after jylhis.
--
-- The inactive border keeps its base-mode ink in the contrast variants. The stronger
-- contrast border sits closer to the active one, and the border carries the focus.

hl.config({
    general = {
        col = {
            active_border   = "rgba({{token:rule|bare}}ff)",
            inactive_border = "rgba({{base:border|bare}}ff)",
        },
    },

    misc = {
        background_color = "rgba({{token:bg|bare}}ff)",
    },
})
