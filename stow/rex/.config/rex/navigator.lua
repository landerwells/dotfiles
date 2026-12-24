-- vim-tmux-navigator, Rex edition.
--
-- ctrl+h/j/k/l: if the focused pane runs an editor that knows about Rex
-- (Emacs, or (n)vim with vim-tmux-navigator-style config), hand it the key so
-- it can move between its own windows; the editor runs `rex focus DIR` when
-- it is already at its edge. Otherwise move Rex focus directly.

local M = {}

local terminal = "com.superlogical.terminal"

-- Lowercased process names (or argv0 basenames) that should receive the keys.
local default_editors = { "emacs", "vim", "nvim", "view", "vimdiff" }

local function basename(path)
  return (path or ""):match("[^/]+$") or ""
end

local function is_editor(proc, patterns)
  if not proc then return false end
  local names = { (proc.name or ""):lower(), basename(proc.argv0):lower() }
  for _, name in ipairs(names) do
    name = name:gsub("^%-", "")
    for _, p in ipairs(patterns) do
      -- "emacs" matches emacs, Emacs-arm64-11, emacs-30.1, emacsclient
      if name == p or name:find("^" .. p .. "[-.%d]") or name == p .. "client" then
        return true
      end
    end
  end
  return false
end

-- The focused pane's foreground process, or nil for a non-terminal block.
local function foreground()
  local ok, res = pcall(rex.block.call, terminal, "process", {})
  if ok and type(res) == "table" then return res.foreground end
  return nil
end

function M.setup(opts)
  opts = opts or {}
  local editors = opts.editors or default_editors
  local keys = opts.keys or { h = "left", j = "down", k = "up", l = "right" }

  for letter, direction in pairs(keys) do
    local key = "ctrl+" .. letter
    rex.bind(key, function(_ctx, _ev)
      if is_editor(foreground(), editors) then
        rex.block.call(terminal, "input", { parts = { { key = key } } })
      else
        rex.session.focus_direction{ direction = direction }
      end
      return true
    end)
  end
end

M._is_editor = is_editor -- for testing

return M
