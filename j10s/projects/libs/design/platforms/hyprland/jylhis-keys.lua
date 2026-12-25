-- Jylhis keybinds and window rules for Hyprland 0.57 and later (Lua).
-- ~/.config/hypr/jylhis-keys.lua  (load it from hyprland.lua with require("jylhis-keys"))
--
-- Separated from jylhis.lua so consumers can take visuals without
-- importing personal keybinds. See design-components(7) Keyboard for the
-- design system's canonical keyboard model.

local mod = "SUPER"

-- The primitives
hl.bind(mod .. " + D",         hl.dsp.exec_cmd("rofi -show combi")) -- command palette
hl.bind(mod .. " + Return",    hl.dsp.exec_cmd("ghostty"))
hl.bind(mod .. " + B",         hl.dsp.exec_cmd("chromium"))
hl.bind(mod .. " + E",         hl.dsp.exec_cmd("emacsclient -c -a emacs"))
hl.bind(mod .. " + Q",         hl.dsp.window.close())
hl.bind(mod .. " + SHIFT + Q", hl.dsp.exit())

-- Window focus: Emacs-ish hjkl (also arrows)
local directions = { h = "left", j = "down", k = "up", l = "right" }
for key, direction in pairs(directions) do
    hl.bind(mod .. " + " .. key,             hl.dsp.focus({ direction = direction }))
    hl.bind(mod .. " + " .. direction,       hl.dsp.focus({ direction = direction }))
    hl.bind(mod .. " + SHIFT + " .. key,     hl.dsp.window.move({ direction = direction }))
end

-- Workspaces 1-9, and window to workspace 1-5
for i = 1, 9 do
    hl.bind(mod .. " + " .. i, hl.dsp.focus({ workspace = i }))
    if i <= 5 then
        hl.bind(mod .. " + SHIFT + " .. i, hl.dsp.window.move({ workspace = i }))
    end
end

-- Splits
hl.bind(mod .. " + V",         hl.dsp.layout("togglesplit"))
hl.bind(mod .. " + F",         hl.dsp.window.fullscreen({ mode = "maximized" }))
hl.bind(mod .. " + SHIFT + F", hl.dsp.window.fullscreen({ mode = "fullscreen" }))
hl.bind(mod .. " + space",     hl.dsp.window.float({ action = "toggle" }))

-- Which-key style leader cheatsheet (bound to $mod+?)
hl.bind(mod .. " + slash", hl.dsp.exec_cmd("~/.local/bin/jylhis-cheatsheet"))

-- Screenshot: accent tone on capture (sound token: sound-tap)
hl.bind("Print", hl.dsp.exec_cmd('grim -g "$(slurp)" - | wl-copy && canberra-gtk-play -i bell'))

-- Window rules
hl.window_rule({
    name    = "jylhis-rofi",
    match   = { class = "^(rofi)$" },
    float   = true,
    center  = true,
    no_anim = true, -- palette opens instant
})

hl.window_rule({
    name  = "jylhis-cheatsheet",
    match = { class = "^(jylhis-cheatsheet)$" },
    float = true,
    pin   = true,
})
