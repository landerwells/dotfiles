-- Simple sessionizer, mirroring rex-session-dispensary.sh: pick a directory
-- directly under one of the roots, then switch to the session named after it
-- (creating one rooted there if needed).
local shell = "com.superlogical.terminal.shell"

local function basename(path)
  return path:match("[^/]+$") or path
end

-- Equivalent of: find "${DIRS[@]}" -maxdepth 1 -type d
local function scan(roots)
  local cmd = { "find" }
  for _, root in ipairs(roots) do cmd[#cmd + 1] = root end
  for _, a in ipairs{ "-maxdepth", "1", "-type", "d" } do cmd[#cmd + 1] = a end
  local r = rex.exec(cmd, { timeout = 5 })  -- non-zero if a root is missing; use what printed
  local is_root, seen, items = {}, {}, {}
  for _, root in ipairs(roots) do is_root[root] = true end
  for dir in ((r and r.stdout) or ""):gmatch("[^\n]+") do
    -- skip the roots themselves, and dirs reachable from several roots
    -- (e.g. ~/Developer is also a child of ~); pick ids must be unique
    if not is_root[dir] and not seen[dir] then
      seen[dir] = true
      items[#items + 1] = { id = dir, title = dir, icon = "folder" }
    end
  end
  return items
end

-- Case-insensitive label match, same as rex's own matching.
local function find_session(label)
  local want = label:lower()
  local res = rex.call("session.list")
  for _, s in ipairs((res and res.sessions) or {}) do
    if (s.label or ""):lower() == want then return s.session_id end
  end
end

local function create_session(label, path)
  local res = rex.call("session.create", {
    label = label,
    initial_windows = { { layout = rex.layout.block{
      flavor = shell, options = { cwd = path } } } },
  })
  return res and res.session_id
end

local M = {}

function M.setup(opts)
  local home = os.getenv("HOME") or ""
  local roots = {}
  for _, d in ipairs(opts.work_dirs or { "~/Developer", "~" }) do
    roots[#roots + 1] = (d:gsub("^~", home):gsub("/+$", ""))
  end

  rex.action{
    name = "project_switch", title = "Switch Project…", category = "Projects",
    args = { path = "string?" },
    run = function(ctx, args)
      local path = args and args.path
      if not path then
        local picked, why = rex.ui.pick{ title = "Switch project",
          placeholder = "Filter directories", items = scan(roots) }
        if picked == nil then
          if why ~= "cancelled" then rex.log("warn", "project_switch: " .. why) end
          return
        end
        path = picked
      end
      local label = basename(path)
      local id = find_session(label) or create_session(label, path)
      if id then rex.client.queue("session.select", { session_id = id }) end
    end,
  }
end

return M
