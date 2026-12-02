-- One picker for sessions on every Rex host (this Mac + saved remotes), plus
-- local projects that don't have a session yet. Labels are "host:name".
-- Sessions come from the Rex app's AppleScript dictionary, which already
-- aggregates all hosts; selecting goes through the same interface.

local LIST = [[
tell application "Rex"
  set out to ""
  repeat with s in sessions
    set out to out & (id of s) & tab & (name of s) & tab & (host name of s) & tab & (remote of s) & linefeed
  end repeat
  return out
end tell]]

local SHOW = [[
on run {sid}
  tell application "Rex" to show (first session whose id is sid)
end run]]

local CREATE = [[
on run {label, dir}
  tell application "Rex" to new session named label at dir
end run]]

local function osa(script, ...)
  local r = rex.exec({ "osascript", "-e", script, ... }, { timeout = 5 })
  return (r and r.stdout) or ""
end

local function local_hostname()
  local r = rex.exec({ "hostname", "-s" })
  return ((r and r.stdout) or "local"):gsub("%s+", "")
end

-- Every session on every host, as picker items. Also returns the names of
-- local sessions so projects that already have one can be skipped.
local function sessions(here)
  local items, open = {}, {}
  for line in osa(LIST):gmatch("[^\n]+") do
    local id, name, host, remote = line:match("^(.-)\t(.-)\t(.-)\t(.-)$")
    if id then
      local is_remote = remote == "true"
      items[#items + 1] = {
        id = "session\t" .. id,
        title = (is_remote and host:match("^[^.]+") or here) .. ":" .. name,
        icon = is_remote and "globe" or "terminal",
      }
      if not is_remote then open[name] = true end
    end
  end
  return items, open
end

-- Git repos 2-3 levels below each root, named relative to the root (prefixed
-- with the root's basename when several roots are configured).
local function projects(roots, here, open)
  local cmd = { "find" }
  for _, a in ipairs(roots) do cmd[#cmd + 1] = a end
  for _, a in ipairs{ "-mindepth", "2", "-maxdepth", "3", "-name", ".git", "-prune" } do
    cmd[#cmd + 1] = a
  end
  local r = rex.exec(cmd, { timeout = 5 })  -- non-zero if a root is missing; use what printed
  local items, seen = {}, {}
  for line in ((r and r.stdout) or ""):gmatch("[^\n]+") do
    local dir = line:match("^(.*)/%.git$")
    if dir and not seen[dir] then
      seen[dir] = true
      for _, root in ipairs(roots) do
        if dir:sub(1, #root + 1) == root .. "/" then
          local name = dir:sub(#root + 2)
          if #roots > 1 then name = root:match("[^/]+$") .. "/" .. name end
          if not open[name] then
            items[#items + 1] = { id = "project\t" .. name .. "\t" .. dir,
              title = here .. ":" .. name, icon = "folder" }
          end
          break
        end
      end
    end
  end
  table.sort(items, function(a, b) return a.title < b.title end)
  return items
end

local M = {}

function M.setup(opts)
  local home = os.getenv("HOME") or ""
  local roots = {}
  for _, d in ipairs(opts.work_dirs or { "~/work" }) do
    roots[#roots + 1] = (d:gsub("^~", home):gsub("/+$", ""))
  end

  rex.action{
    name = "session_switch", title = "Switch Session…", category = "Sessions",
    run = function()
      local here = local_hostname()
      local items, open = sessions(here)
      for _, p in ipairs(projects(roots, here, open)) do items[#items + 1] = p end

      local picked, why = rex.ui.pick{ title = "Switch session",
        placeholder = "host:session", items = items }
      if picked == nil then
        if why ~= "cancelled" then rex.log("warn", "session_switch: " .. why) end
        return
      end

      local kind, a, b = picked:match("^(%a+)\t([^\t]*)\t?(.*)$")
      if kind == "session" then osa(SHOW, a) else osa(CREATE, a, b) end
    end,
  }
end

return M
