-- init.lua of the module; Rex's only API is the global `rex`
local shell = "com.superlogical.terminal.shell"

local function scan(root)
  local r = rex.exec({ "find", root, "-mindepth", "2", "-maxdepth", "3",
                       "-name", ".git", "-prune" }, { timeout = 5 })
  local items = {}
  if not r or not r.ok then return items end
  for line in r.stdout:gmatch("[^\n]+") do
    local dir = line:match("^(.*)/%.git$")
    if dir then
      local label = dir:sub(#root + 2)
      items[#items + 1] = { id = dir, title = label, subtitle = dir, icon = "folder" }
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
  local root = (opts.work_dir or "~/work"):gsub("^~", os.getenv("HOME") or "")
  rex.action{
    name = "project_switch", title = "Switch Project…", category = "Projects",
    args = { path = "string?" },
    run = function(ctx, args)
      local path = args.path
      if not path then
        local picked, why = rex.ui.pick{ title = "Switch project",
          placeholder = "Filter projects", items = scan(root) }
        if picked == nil then
          if why ~= "cancelled" then rex.log("warn", "project_switch: " .. why) end
          return
        end
        path = picked
      end
      local label = path:sub(#root + 2)
      local id = find_session(label) or create_session(label, path)
      if id then rex.client.queue("session.select", { session_id = id }) end -- args: verify
    end,
  }
end
return M
