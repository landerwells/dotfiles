-- Hyprland, with the frills off: no blur, shadows or rounding, and no
-- animations but the Quake console's slide. Gaps, borders and the console
-- follow Omarchy (default/hypr/looknfeel.lua, qconsole.lua).
-- Keeps what the Sway setup got right: scale 1.5, one palette, Alt for
-- windows, Super for workspaces. Bar, notifications, idle,
-- launcher and lock are Quickshell (~/.config/quickshell).
-- API reference: /run/current-system/sw/share/hypr/stubs/hl.meta.lua

local term = "ghostty"
local menu = "qs ipc call launcher toggle"
local lock = "qs ipc call lock lock"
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
  hl.exec_cmd("qs")
end)

---- look ----
hl.config({
  general = {
    gaps_in = 5,
    gaps_out = 10,
    border_size = 2,
    resize_on_border = true,
    col = {
      -- Theme.accent in quickshell/Theme.qml; Omarchy's inactive grey
      active_border = "rgb(83a598)",
      inactive_border = "rgba(595959aa)",
    },
    layout = "dwindle",
    allow_tearing = true, -- only windows with the "immediate" rule (CS2) tear
  },

  decoration = {
    rounding = 0,
    shadow = { enabled = false },
    blur = { enabled = false },
    dim_special = 0.6, -- the Quake console's backdrop
  },

  dwindle = { preserve_split = true },

  misc = {
    focus_on_activate = true,
    force_default_wallpaper = 0,
    disable_hyprland_logo = true,
    disable_splash_rendering = true,
    disable_scale_notification = true,
    -- A restarted Quickshell can take back the lock if the old one died.
    allow_session_lock_restore = true,
    -- Input wakes screens Quickshell blanked when idle (Lock.qml).
    key_press_enables_dpms = true,
    mouse_move_enables_dpms = true,
    -- A window asking for focus under a fullscreen one takes it.
    on_focus_under_fullscreen = 1,
    anr_missed_pings = 3, -- fewer false "not responding" dialogs
  },

  cursor = { hide_on_key_press = true },

  -- Switching workspace puts the Quake console away.
  binds = { hide_special_on_workspace_change = true },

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

-- Small utility windows float in the middle of the screen, as in Omarchy.
-- TUI.float is for terminal tools: ghostty --class=TUI.float -e wiremix
hl.window_rule({
  name = "float-utilities",
  match = { class = "^(TUI\\.float|org\\.pulseaudio\\.pavucontrol|nm-connection-editor|xdg-desktop-portal-gtk|com\\.gabm\\.satty)$" },
  float = true,
  center = true,
  size = "875 600",
})

hl.window_rule({
  name = "suppress-maximize",
  match = { class = ".*" },
  suppress_event = "maximize",
})

-- Browser picture-in-picture: a small pinned video in the top right corner.
hl.window_rule({
  name = "pip",
  match = { title = "^(Picture.?in.?[Pp]icture)$" },
  float = true,
  pin = true,
  size = "600 338",
  keep_aspect_ratio = true,
  border_size = 0,
  move = "(monitor_w-window_w-40) (monitor_h*0.04)",
})

-- XWayland drag-and-drop draws an untitled float that must not take focus (Steam).
hl.window_rule({
  name = "xwayland-drag",
  match = { class = "^$", title = "^$", xwayland = true, float = true, fullscreen = false, pin = false },
  no_focus = true,
})

-- Fullscreen games and video hold off the idle lock (Lock.qml).
hl.window_rule({
  name = "idle-inhibit-fullscreen",
  match = { class = ".*" },
  idle_inhibit = "fullscreen",
})

---- Quake console ----
-- Super+` drops a special workspace over the top half of the screen, boxed at
-- twice as wide as tall and seeded with Claude Code the first time it opens.
local console = "special:qconsole"

hl.on("workspace.created", function(w)
  if w and w.name == console and w.is_empty then
    hl.exec_cmd(term .. " -e claude", { workspace = console .. " silent" })
  end
end)

-- Gaps size the box; refit to the monitor it opens on (scale and bar known by then).
hl.on("workspace.special_active", function(w, mon)
  if not (w and w.name == console and mon and mon.scale and mon.scale > 0) then return end
  local r = mon.reserved
  local height = mon.height / mon.scale - r.top - r.bottom
  local width = mon.width / mon.scale - r.left - r.right
  local tall = math.floor(height / 2)
  local side = math.floor((width - math.min(width, tall * 2)) / 2)
  hl.workspace_rule({
    workspace = console,
    gaps_in = 0,
    gaps_out = { top = 0, right = side, bottom = math.floor(height - tall), left = side },
    no_border = true,
  })
  hl.exec_scheduled_prop_refresh_immediately()
end)

hl.curve("easeOutQuint", { type = "bezier", points = { { 0.23, 1 }, { 0.32, 1 } } })
hl.animation({ leaf = "global", enabled = false })
hl.animation({ leaf = "specialWorkspaceIn", enabled = true, speed = 3, bezier = "easeOutQuint", style = "slide top" })
hl.animation({ leaf = "specialWorkspaceOut", enabled = true, speed = 2, bezier = "easeOutQuint", style = "slide bottom" })

---- binds ----
local mod = "ALT"   -- windows
local ws = "SUPER"  -- workspaces

-- apps
hl.bind(mod .. " + T", hl.dsp.exec_cmd(term))
hl.bind(mod .. " + B", hl.dsp.exec_cmd("firefox"))
hl.bind(mod .. " + Z", hl.dsp.exec_cmd("zathura"))
hl.bind(mod .. " + E", hl.dsp.exec_cmd(term .. " -e yazi"))
hl.bind(ws .. " + SPACE", hl.dsp.exec_cmd(menu)) -- Spotlight's key, as on the Mac
hl.bind(mod .. " + W", hl.dsp.window.close())
hl.bind(mod .. " + SHIFT + Escape", hl.dsp.exec_cmd(lock))
hl.bind(mod .. " + SHIFT + E", hl.dsp.exit())

-- notifications (Omarchy's keys)
hl.bind(ws .. " + comma", hl.dsp.exec_cmd("qs ipc call notifications dismiss"))
hl.bind(ws .. " + SHIFT + comma", hl.dsp.exec_cmd("qs ipc call notifications dismissAll"))
hl.bind(ws .. " + CTRL + comma", hl.dsp.exec_cmd("qs ipc call notifications toggleDnd"))
hl.bind(ws .. " + ALT + comma", hl.dsp.exec_cmd("qs ipc call notifications activate"))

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

hl.bind(ws .. " + grave", hl.dsp.workspace.toggle_special("qconsole"))
hl.bind(ws .. " + SHIFT + grave", hl.dsp.window.move({ workspace = console, follow = false }))

-- workspaces
for i = 1, 10 do
  local key = i % 10
  hl.bind(ws .. " + " .. key, hl.dsp.focus({ workspace = i }))
  hl.bind(mod .. " + " .. ws .. " + " .. key, hl.dsp.window.move({ workspace = i }))
end
hl.bind(mod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mod .. " + mouse_up", hl.dsp.focus({ workspace = "e-1" }))

-- captures (Omarchy's keys; see ~/dotfiles/bin/screenshot and screenrecord)
hl.bind("PRINT", hl.dsp.exec_cmd(shot))
hl.bind(ws .. " + SHIFT + S", hl.dsp.exec_cmd(shot))
hl.bind("SHIFT + PRINT", hl.dsp.exec_cmd(shot .. " screen"))
hl.bind(ws .. " + CTRL + PRINT", hl.dsp.exec_cmd(shot .. " text"))
hl.bind(mod .. " + PRINT", hl.dsp.exec_cmd("~/dotfiles/bin/screenrecord"))
hl.bind(mod .. " + SHIFT + P", hl.dsp.exec_cmd("pkill -x hyprpicker || hyprpicker -a"))

-- media
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+"), { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"), { locked = true, repeating = true })
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"), { locked = true })
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"), { locked = true })
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioNext", hl.dsp.exec_cmd("playerctl next"), { locked = true })
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd("playerctl previous"), { locked = true })
