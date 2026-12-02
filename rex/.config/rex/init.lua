-- ~/.config/rex/init.lua

require("sessionizer").setup{ work_dirs = { "~/Developer", "~" } }

rex.bind("ctrl+space>f", "project_switch")
rex.bind("ctrl+space>s", "session_hop")

-- Only needed if you use ctrl+space as a tmux-style prefix and still
-- want to send a literal ctrl+space to programs:
-- rex.bind("ctrl+space>ctrl+space", "pane.send_key", { key = "ctrl+space" })
