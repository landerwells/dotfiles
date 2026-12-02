-- init.lua of the module; Rex's only API is the global `rex`
local shell = "com.superlogical.terminal.shell"

-- Label for a project: path relative to its root, prefixed with the root's
-- basename when several roots are configured (keeps labels unambiguous).
local function label_for(roots, path)
  for _, root in ipairs(roots) do
    if path:sub(1, #root + 1) == root .. "/" then
      local rel = path:sub(#root + 2)
      return #roots > 1 and (root:match("[^/]+$") .. "/" .. rel) or rel
    end
  end
  return path:match("[^/]+$") or path  -- outside every root (explicit path arg)
end

local function scan(roots)
  local cmd = { "find" }
  for _, root in ipairs(roots) do cmd[#cmd + 1] = root end
  for _, a in ipairs{ "-mindepth", "2", "-maxdepth", "3", "-name", ".git", "-prune" } do
    cmd[#cmd + 1] = a
  end
  local r = rex.exec(cmd, { timeout = 5 })
  local items, seen = {}, {}
  -- find exits non-zero if any one root is missing; still use what it printed
  for line in ((r and r.stdout) or ""):gmatch("[^\n]+") do
    local dir = line:match("^(.*)/%.git$")
    if dir and not seen[dir] then
      seen[dir] = true
      items[#items + 1] = { id = dir, title = label_for(roots, dir), subtitle = dir, icon = "folder" }
    end
  end
  table.sort(items, function(a, b) return a.title < b.title end)
  return items
end

local function find_session(label)
  local res = rex.call("session.list")
  for _, s in ipairs((res and res.sessions) or {}) do  -- result shape: verify
    if s.label == label then return s.id end
  end
end

local function create_session(label, path)
  local res = rex.call("session.create", {
    label = label,
    initial_windows = { { layout = rex.layout.block{      -- element shape: verify
      flavor = shell, options = { cwd = path } } } },
  })
  return res and res.session_id
end

local M = {}
function M.setup(opts)
  local home = os.getenv("HOME") or ""
  local roots = {}
  for _, d in ipairs(opts.work_dirs or { opts.work_dir or "~/work" }) do
    roots[#roots + 1] = (d:gsub("^~", home):gsub("/+$", ""))
  end
  rex.action{
    name = "project_switch", title = "Switch Project…", category = "Projects",
    args = { path = "string?" },
    run = function(ctx, args)
      local path = args.path
      if not path then
        local picked, why = rex.ui.pick{ title = "Switch project",
          placeholder = "Filter projects", items = scan(roots) }
        if picked == nil then
          if why ~= "cancelled" then rex.log("warn", "project_switch: " .. why) end
          return
        end
        path = picked
      end
      local label = label_for(roots, path)
      local id = find_session(label) or create_session(label, path)
      if id then rex.client.queue("session.select", { session_id = id }) end -- args: verify
    end,
  }
end
return M
