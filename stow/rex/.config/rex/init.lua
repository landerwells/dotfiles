-- ~/.config/rex/init.lua

require("sessionizer").setup{ work_dirs = { "~/Developer", "~" } }

rex.bind("ctrl+space>f", "project_switch")

-- Rex servers to connect to by label (rex -S epictetus). Declared here rather
-- than with `rex hosts add`, so every machine following this file sees them.
-- The full tailnet name, because tailscale serve's certificate is issued for it.
rex.host{ label = "epictetus", endpoints = { "https://epictetus.tailcf03d5.ts.net:7297" } }
rex.host{ label = "seneca", endpoints = { "https://seneca.tailcf03d5.ts.net:7297" } }

-- ctrl+h/j/k/l moves between Rex panes and Emacs/vim windows seamlessly
require("navigator").setup()

-- Only needed if you use ctrl+space as a tmux-style prefix and still
-- want to send a literal ctrl+space to programs:
-- rex.bind("ctrl+space>ctrl+space", "pane.send_key", { key = "ctrl+space" })
