-- Simple sessionizer, mirroring rex-session-dispensary.sh: pick a directory
-- directly under one of the roots, then switch to the session named after it
-- (creating one rooted there if needed).
local shell = "com.superlogical.terminal.shell"

local function basename(path)
  return path:match("[^/]+$") or path
end

-- Candidate `find` locations: bare name first (rex's PATH), then well-known
-- spots per OS (macOS/FHS, NixOS system + per-user profiles, Homebrew).
local function find_candidates()
  local home = os.getenv("HOME") or ""
  return {
    "find",
    "/usr/bin/find",
    "/bin/find",
    "/run/current-system/sw/bin/find",
    home .. "/.nix-profile/bin/find",
    "/etc/profiles/per-user/" .. (os.getenv("USER") or "") .. "/bin/find",
    "/nix/var/nix/profiles/default/bin/find",
    "/opt/homebrew/bin/find",
    "/usr/local/bin/find",
  }
end

local find_bin  -- resolved once

-- Equivalent of: find ROOT -maxdepth 1 -mindepth 1 -type d, run per root so a
-- missing root can't hide the others. Only uses flags common to GNU and BSD find.
local function list_dirs(root)
  local candidates = find_bin and { find_bin } or find_candidates()
  for _, bin in ipairs(candidates) do
    local ok, r = pcall(rex.exec,
      { bin, root, "-maxdepth", "1", "-mindepth", "1", "-type", "d" },
      { timeout = 5 })
    -- a launch failure (binary not found) yields no result; a non-zero exit
    -- from a real find (e.g. unreadable root) still means find itself works
    if ok and r and r.stdout then
      find_bin = bin
      return r.stdout
    end
  end
  return ""
end

local function scan(roots)
  local is_root, seen, items = {}, {}, {}
  for _, root in ipairs(roots) do is_root[root] = true end
  for _, root in ipairs(roots) do
    for dir in list_dirs(root):gmatch("[^\n]+") do
      -- skip the roots themselves, and dirs reachable from several roots
      -- (e.g. ~/Developer is also a child of ~); pick ids must be unique
      if not is_root[dir] and not seen[dir] then
        seen[dir] = true
        items[#items + 1] = { id = dir, title = dir, icon = "folder" }
      end
    end
  end
  table.sort(items, function(a, b) return a.id < b.id end)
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
