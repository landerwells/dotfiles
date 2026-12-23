-- Hyprland, with the frills off: no animations, blur, shadows or rounding.
-- Keeps what the Sway setup got right: scale 1.5, one palette, Alt for
-- windows, Super for workspaces, swayidle/mako, grim screenshots.
-- API reference: /run/current-system/sw/share/hypr/stubs/hl.meta.lua

local term = "ghostty"
local menu = "rofi -show drun -show-icons"
local lock = "physlock -d" -- TUI lock on its own VT (services.physlock)
local shot = "~/dotfiles/bin/screenshot"

---- monitor ----
-- 32" 4K at 1.5. XWayland apps render natively (force_zero_scaling below).
hl.monitor({ output = "DP-3", mode = "3840x2160@240", position = "0x0", scale = 1.5, vrr = 0 })
hl.monitor({ output = "", mode = "preferred", position = "auto", scale = "auto" })

---- environment ----
-- GTK/Wayland apps read the cursor from dconf; XWayland apps (Steam) need these.
hl.env("XCURSOR_THEME", "Adwaita")
hl.env("XCURSOR_SIZE", "24")
-- Steam is XWayland: with zero scaling it renders at native 4K, so scale its UI itself.
hl.env("STEAM_FORCE_DESKTOPUI_SCALING", "1.5")

---- autostart ----
-- NixOS's Hyprland module already exports WAYLAND_DISPLAY etc. to systemd/dbus.
hl.on("hyprland.start", function()
  hl.exec_cmd("swaybg -m fill -i /etc/wallpaper.png")
  hl.exec_cmd("waybar")
  hl.exec_cmd("mako")
  -- Locking before sleep is done by the physlock systemd unit.
  hl.exec_cmd("swayidle -w timeout 1800 'physlock -d' timeout 1860 'wlopm --off *' resume 'wlopm --on *'")
end)

---- look ----
hl.config({
  general = {
    gaps_in = 3,
    gaps_out = 6,
    border_size = 2,
    col = {
      active_border = "rgb(e8b04a)",
      inactive_border = "rgb(12223f)",
    },
    layout = "dwindle",
    allow_tearing = true, -- only windows with the "immediate" rule (CS2) tear
  },

  decoration = {
    rounding = 0,
    shadow = { enabled = false },
    blur = { enabled = false },
  },

  animations = { enabled = false },

  dwindle = { preserve_split = true },

  misc = {
    focus_on_activate = true,
    force_default_wallpaper = 0,
    disable_hyprland_logo = true,
    disable_splash_rendering = true,
  },

  -- Render XWayland apps at native 4K instead of upscaling a 2560x1440
  -- buffer; apps scale themselves (Steam via STEAM_FORCE_DESKTOPUI_SCALING).
  xwayland = { force_zero_scaling = true },

  ecosystem = {
    no_update_news = true,
    no_donation_nag = true,
  },

  input = {
    repeat_delay = 250,
    repeat_rate = 50,
    follow_mouse = 1,
    sensitivity = 0,
  },
})

---- rules ----
-- No border when a window is alone on its workspace (sway's smart_borders).
hl.window_rule({
  name = "smart-borders",
  match = { float = false, workspace = "w[tv1]" },
  border_size = 0,
})

hl.window_rule({
  name = "cs2-tearing",
  match = { class = "cs2" },
  immediate = true,
})

hl.window_rule({
  name = "float-mixers",
  match = { class = "^(org.pulseaudio.pavucontrol|pavucontrol|blueman-manager|.blueman-manager-wrapped)$" },
  float = true,
})

hl.window_rule({
  name = "suppress-maximize",
  match = { class = ".*" },
  suppress_event = "maximize",
})

---- binds ----
local mod = "ALT"   -- windows
local ws = "SUPER"  -- workspaces

-- apps
hl.bind(mod .. " + T", hl.dsp.exec_cmd(term))
hl.bind(mod .. " + B", hl.dsp.exec_cmd("firefox"))
hl.bind(mod .. " + Z", hl.dsp.exec_cmd("zathura"))
hl.bind(mod .. " + E", hl.dsp.exec_cmd(term .. " -e yazi"))
hl.bind(mod .. " + R", hl.dsp.exec_cmd(menu))
hl.bind(mod .. " + S", hl.dsp.exec_cmd(menu))
hl.bind(mod .. " + W", hl.dsp.window.close())
hl.bind(mod .. " + SHIFT + Escape", hl.dsp.exec_cmd(lock))
hl.bind(mod .. " + SHIFT + E", hl.dsp.exit())

-- windows
for key, dir in pairs({ h = "left", j = "down", k = "up", l = "right" }) do
  hl.bind(mod .. " + " .. key, hl.dsp.focus({ direction = dir }))
  hl.bind(mod .. " + SHIFT + " .. key, hl.dsp.window.move({ direction = dir }))
end
hl.bind(mod .. " + F", hl.dsp.window.fullscreen())
hl.bind(mod .. " + V", hl.dsp.window.float({ action = "toggle" }))
hl.bind(mod .. " + C", hl.dsp.window.center())
hl.bind(mod .. " + SHIFT + S", hl.dsp.layout("togglesplit"))
hl.bind(mod .. " + mouse:272", hl.dsp.window.drag(), { mouse = true })
hl.bind(mod .. " + mouse:273", hl.dsp.window.resize(), { mouse = true })

-- workspaces
for i = 1, 10 do
  local key = i % 10
  hl.bind(ws .. " + " .. key, hl.dsp.focus({ workspace = i }))
  hl.bind(mod .. " + " .. ws .. " + " .. key, hl.dsp.window.move({ workspace = i }))
end
hl.bind(mod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mod .. " + mouse_up", hl.dsp.focus({ workspace = "e-1" }))

-- screenshots (~/Pictures + clipboard, see ~/dotfiles/bin/screenshot)
hl.bind("PRINT", hl.dsp.exec_cmd(shot .. " screen"))
hl.bind(ws .. " + SHIFT + S", hl.dsp.exec_cmd(shot .. " region"))
hl.bind(mod .. " + PRINT", hl.dsp.exec_cmd(shot .. " window"))
hl.bind(mod .. " + SHIFT + P", hl.dsp.exec_cmd("hyprpicker -a"))

-- media
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+"), { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"), { locked = true, repeating = true })
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"), { locked = true })
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"), { locked = true })
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioNext", hl.dsp.exec_cmd("playerctl next"), { locked = true })
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd("playerctl previous"), { locked = true })
