-- notes | a small, self-contained Markdown notes system.
--
-- Nothing here depends on Obsidian or any other app: every path and format
-- comes from `M.config`, which you override with `require("notes").setup({})`.
--
-- Features: daily notes (today / yesterday / tomorrow / prev / next / calendar),
-- find + grep inside the notes dir, new notes from a template, following
-- [[wiki]] and [markdown](links.md) links, inserting links and backlinks.

local M = {}

M.config = {
  -- Root of the notes collection.
  dir = "~/Notes",
  -- Daily notes live here (relative to `dir`).
  daily_dir = "daily",
  -- Daily note file name (without .md). Supported tokens: %Y %m %d.
  daily_format = "%Y-%m-%d",
  -- New notes created with `:Notes new` (or by following a missing [[wiki]]
  -- link) go here (relative to `dir`, "" = the root).
  inbox_dir = "",
  -- Style used when *inserting* links. Both styles are always understood
  -- when following links and searching for backlinks.
  --   "markdown" -> [Title](relative/path%20to.md)
  --   "wiki"     -> [[Title]]
  link_style = "markdown",
  -- Templates: a function returning a list of lines, or a path to a file in
  -- which {{title}}, {{date}} and {{time}} are substituted.
  daily_template = function(time)
    return { "# " .. os.date("%A, %B %d, %Y", time), "", "" }
  end,
  note_template = function(title)
    return { "# " .. title, "", "" }
  end,
  -- Calendar: first day of the week, 1 = Sunday, 2 = Monday.
  week_start = 1,
}

---@param opts? table
function M.setup(opts)
  M.config = vim.tbl_deep_extend("force", M.config, opts or {})
end

-- PATHS & DATES -------------------------------------------------------------

local function normalize(path)
  return vim.fs.normalize(vim.fs.abspath(vim.fs.normalize(path)))
end

function M.root()
  return normalize(M.config.dir)
end

local function subdir(name)
  return name == "" and M.root() or vim.fs.joinpath(M.root(), name)
end

---Noon on the given day: immune to DST shifts when adding/subtracting days.
---@return integer
local function day(year, month, d)
  return os.time({ year = year, month = month, day = d, hour = 12 })
end

---@param time? integer
---@param offset? integer days
function M.shift(time, offset)
  local t = os.date("*t", time or os.time())
  return day(t.year, t.month, t.day + (offset or 0))
end

function M.daily_path(time)
  return vim.fs.joinpath(subdir(M.config.daily_dir), os.date(M.config.daily_format, time) .. ".md")
end

---Turn `daily_format` into a Lua pattern so file names can be parsed back.
local parse_cache = {}
local function daily_parser()
  local fmt = M.config.daily_format
  if not parse_cache[fmt] then
    local order, pattern = {}, "^"
    local i = 1
    while i <= #fmt do
      local token = fmt:sub(i, i + 1)
      if token == "%Y" then
        pattern, order[#order + 1], i = pattern .. "(%d%d%d%d)", "year", i + 2
      elseif token == "%m" then
        pattern, order[#order + 1], i = pattern .. "(%d%d)", "month", i + 2
      elseif token == "%d" then
        pattern, order[#order + 1], i = pattern .. "(%d%d)", "day", i + 2
      else
        pattern, i = pattern .. vim.pesc(fmt:sub(i, i)), i + 1
      end
    end
    parse_cache[fmt] = { pattern = pattern .. "%.md$", order = order }
  end
  return parse_cache[fmt]
end

---@return integer? time of the daily note at `path`, nil if it isn't one
function M.daily_date(path)
  path = normalize(path)
  if vim.fs.dirname(path) ~= subdir(M.config.daily_dir) then
    return nil
  end
  local parser = daily_parser()
  local caps = { vim.fs.basename(path):match(parser.pattern) }
  if #caps ~= #parser.order then
    return nil
  end
  local parts = {}
  for i, key in ipairs(parser.order) do
    parts[key] = tonumber(caps[i])
  end
  if not (parts.year and parts.month and parts.day) then
    return nil
  end
  return day(parts.year, parts.month, parts.day)
end

---@return integer[] sorted times of every daily note on disk
function M.daily_dates()
  local dates = {}
  local dir = subdir(M.config.daily_dir)
  for name, kind in vim.fs.dir(dir) do
    if kind == "file" then
      local time = M.daily_date(vim.fs.joinpath(dir, name))
      if time then
        dates[#dates + 1] = time
      end
    end
  end
  table.sort(dates)
  return dates
end

-- OPENING NOTES -------------------------------------------------------------

local function render_template(template, vars)
  if type(template) == "function" then
    return template(vars.arg)
  elseif type(template) == "string" then
    local file = normalize(template)
    if vim.fn.filereadable(file) == 0 then
      vim.notify("notes: template not found: " .. file, vim.log.levels.WARN)
      return {}
    end
    return vim.tbl_map(function(line)
      return (line:gsub("{{(%w+)}}", function(key) return vars[key] end))
    end, vim.fn.readfile(file))
  end
  return {}
end

---Edit `path`. A file that doesn't exist yet is pre-filled with `lines` but
---only written when you save, so browsing never leaves empty notes behind.
local function edit(path, lines)
  vim.cmd("normal! m'") -- so <C-o> jumps back
  vim.cmd.edit(vim.fn.fnameescape(path))
  local buf = vim.api.nvim_get_current_buf()
  if vim.fn.filereadable(path) == 0 and vim.api.nvim_buf_line_count(buf) == 1
    and vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] == "" and lines and #lines > 0 then
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_win_set_cursor(0, { #lines, 0 })
  end
end

function M.open_daily(time)
  time = time or M.shift()
  local path = M.daily_path(time)
  edit(path, render_template(M.config.daily_template, {
    arg = time,
    title = os.date(M.config.daily_format, time),
    date = os.date("%Y-%m-%d", time),
    time = os.date("%H:%M"),
  }))
end

---@param offset integer days from today
function M.daily(offset)
  M.open_daily(M.shift(nil, offset))
end

---Jump to the previous (-1) / next (1) *existing* daily note, counting from
---the daily note in the current buffer, or from today.
function M.daily_step(direction)
  local current = M.daily_date(vim.api.nvim_buf_get_name(0)) or M.shift()
  local dates = M.daily_dates()
  local from, to, step = 1, #dates, 1
  if direction < 0 then
    from, to, step = #dates, 1, -1
  end
  for i = from, to, step do
    if (direction < 0 and dates[i] < current) or (direction > 0 and dates[i] > current) then
      return M.open_daily(dates[i])
    end
  end
  vim.notify(("notes: no %s daily note"):format(direction < 0 and "earlier" or "later"))
end

local function new_note_path(title)
  local name = title:gsub("[/\\:]", "-")
  return vim.fs.joinpath(subdir(M.config.inbox_dir), name .. ".md")
end

local function open_note(path)
  local title = vim.fn.fnamemodify(path, ":t:r")
  edit(path, render_template(M.config.note_template, {
    arg = title,
    title = title,
    date = os.date("%Y-%m-%d"),
    time = os.date("%H:%M"),
  }))
end

---@param title? string prompts when omitted
function M.new(title)
  if title and title ~= "" then
    return open_note(new_note_path(title))
  end
  vim.ui.input({ prompt = "New note title: " }, function(input)
    if input and vim.trim(input) ~= "" then
      open_note(new_note_path(vim.trim(input)))
    end
  end)
end

-- FINDING NOTES (builtin cmdline completion + quickfix) ---------------------

---Every note, relative to the root. Cached briefly so fuzzy completion,
---which re-runs on each keystroke, doesn't rescan the disk every time.
local list_cache = { time = 0, files = {} }
function M.list()
  local now = vim.uv.now()
  if now - list_cache.time > 2000 then
    local files = {}
    for name, kind in vim.fs.dir(M.root(), { depth = math.huge, skip = function(d) return d:sub(1, 1) ~= "." end }) do
      if kind == "file" and name:match("%.md$") then
        files[#files + 1] = name
      end
    end
    table.sort(files)
    list_cache = { time = now, files = files }
  end
  return list_cache.files
end

---Fuzzy `-complete=customlist` function over the notes (spaces escaped).
function M.complete(lead)
  local query = lead:gsub("\\ ", " ")
  local files = query == "" and M.list() or vim.fn.matchfuzzy(M.list(), query)
  return vim.tbl_map(function(f) return (f:gsub(" ", "\\ ")) end, files)
end

---Open the note `name` (path relative to the root, ".md" optional).
---Unknown names create a new note in `inbox_dir`.
function M.open(name)
  name = vim.trim(name:gsub("\\ ", " "))
  if name == "" then
    return
  end
  local path = vim.fs.joinpath(M.root(), name)
  if not vim.uv.fs_stat(path) and vim.uv.fs_stat(path .. ".md") then
    path = path .. ".md"
  end
  if vim.uv.fs_stat(path) then
    return open_note(path)
  end
  M.new(vim.fn.fnamemodify(name, ":t:r"))
end

---Start `:Note ` on the cmdline; the fuzzy popup (wildtrigger) lists notes.
function M.find()
  vim.api.nvim_feedkeys(":Note ", "n", false)
end

---Show `items` ({ filename, lnum, col, text }) in the quickfix list.
local function quickfix(title, items)
  vim.fn.setqflist({}, " ", { title = title, items = items })
  vim.cmd("botright copen")
end

---Search note contents with ripgrep into the quickfix list.
---@param pattern? string prompts when omitted
function M.grep(pattern)
  if not pattern or pattern == "" then
    return vim.ui.input({ prompt = "Grep notes: " }, function(input)
      if input and input ~= "" then
        M.grep(input)
      end
    end)
  end
  local result = vim.system({ "rg", "--vimgrep", "--smart-case", "--glob", "*.md", "--", pattern, M.root() },
    { text = true }):wait()
  local lines = vim.split(result.stdout or "", "\n", { trimempty = true })
  if #lines == 0 then
    return vim.notify("notes: no matches for " .. pattern)
  end
  vim.fn.setqflist({}, " ", { title = "Grep notes: " .. pattern, lines = lines, efm = "%f:%l:%c:%m" })
  vim.cmd("botright copen")
end

-- LINKS ---------------------------------------------------------------------

local function url_decode(s)
  return (s:gsub("%%(%x%x)", function(hex) return string.char(tonumber(hex, 16)) end))
end

local function url_encode(s)
  return (s:gsub("[ %%()<>]", function(c) return ("%%%02X"):format(c:byte()) end))
end

---Every link on `line`: { kind, target, anchor, first, last } (1-based columns).
function M.parse_links(line)
  local links = {}
  for first, inner, last in line:gmatch("()%[%[([^%]]-)%]%]()") do
    local target = inner:match("^[^|]*")
    local name, anchor = target:match("^([^#]*)#?(.*)$")
    links[#links + 1] = { kind = "wiki", target = vim.trim(name), anchor = anchor, first = first, last = last - 1 }
  end
  for first, inner, last in line:gmatch("()%[[^%]]*%]%(([^)]*)%)()") do
    local target = vim.trim(inner)
    target = target:match("^<(.-)>") or target:match("^(%S+)") or target -- drop "title"
    local name, anchor = target:match("^([^#]*)#?(.*)$")
    links[#links + 1] = { kind = "markdown", target = name, anchor = anchor, first = first, last = last - 1 }
  end
  return links
end

---Lazily built map: lowercase file name without extension -> paths.
local function note_index()
  local index = {}
  for _, name in ipairs(M.list()) do
    local key = vim.fs.basename(name):gsub("%.md$", ""):lower()
    index[key] = index[key] or {}
    table.insert(index[key], vim.fs.joinpath(M.root(), name))
  end
  return index
end

---Resolve a parsed link relative to the file it appears in.
---@return string? path, boolean? is_url
function M.resolve(link, from_file, index)
  local target = link.target
  if target:match("^%a[%w+.-]*:") then
    return target, true -- https://, mailto:, file:, ...
  end
  if target == "" then
    return normalize(from_file) -- "#heading" points into the same file
  end

  local function with_ext(p)
    return p:match("%.%w+$") and p or (p .. ".md")
  end

  if link.kind == "markdown" then
    target = url_decode(target)
    local base = target:sub(1, 1) == "/" and "" or vim.fs.dirname(normalize(from_file))
    local path = normalize(vim.fs.joinpath(base, target))
    if vim.uv.fs_stat(path) then
      return path
    end
    if vim.uv.fs_stat(with_ext(path)) then
      return with_ext(path)
    end
  else
    -- [[path/from/root]] or [[Name]] anywhere in the notes dir
    if target:find("/") then
      local path = normalize(vim.fs.joinpath(M.root(), with_ext(target)))
      if vim.uv.fs_stat(path) then
        return path
      end
    end
  end

  -- Fall back to a vault-wide lookup by name.
  index = index or note_index()
  local key = vim.fs.basename(target):gsub("%.md$", ""):lower()
  local hits = index[key]
  if hits then
    return hits[1]
  end

  -- Doesn't exist yet: where it *would* be created.
  if link.kind == "markdown" then
    return with_ext(normalize(vim.fs.joinpath(vim.fs.dirname(normalize(from_file)), target)))
  end
  return new_note_path(vim.fs.basename(target))
end

---@return table? the link under the cursor
function M.link_under_cursor()
  local col = vim.api.nvim_win_get_cursor(0)[2] + 1
  for _, link in ipairs(M.parse_links(vim.api.nvim_get_current_line())) do
    if col >= link.first and col <= link.last then
      return link
    end
  end
end

local function jump_to_heading(anchor)
  if not anchor or anchor == "" then
    return
  end
  anchor = url_decode(anchor):gsub("-", " "):lower()
  for lnum, line in ipairs(vim.api.nvim_buf_get_lines(0, 0, -1, false)) do
    local heading = line:match("^#+%s+(.-)%s*$")
    if heading and (heading:lower() == anchor or heading:lower():gsub("-", " ") == anchor) then
      return vim.api.nvim_win_set_cursor(0, { lnum, 0 })
    end
  end
end

---Follow the link under the cursor. Missing notes are created from the
---template (on save). @return boolean false when not on a link
function M.follow()
  local link = M.link_under_cursor()
  if not link then
    return false
  end
  local path, is_url = M.resolve(link, vim.api.nvim_buf_get_name(0))
  if is_url then
    vim.ui.open(path)
  elseif path then
    if path ~= normalize(vim.api.nvim_buf_get_name(0)) then
      open_note(path)
    end
    jump_to_heading(link.anchor)
  end
  return true
end

---Relative path from directory `from` to file `to`.
local function relative(from, to)
  local a, b = vim.split(from, "/", { trimempty = true }), vim.split(to, "/", { trimempty = true })
  local i = 1
  while a[i] and b[i] and a[i] == b[i] do
    i = i + 1
  end
  local parts = {}
  for _ = i, #a do
    parts[#parts + 1] = ".."
  end
  vim.list_extend(parts, b, i)
  return table.concat(parts, "/")
end

---Text of a link from the current buffer to `path`.
function M.link_to(path)
  local title = vim.fn.fnamemodify(path, ":t:r")
  if M.config.link_style == "wiki" then
    return ("[[%s]]"):format(title)
  end
  local here = vim.fs.dirname(normalize(vim.api.nvim_buf_get_name(0)))
  return ("[%s](%s)"):format(title, url_encode(relative(here, path)))
end

---Insert a link to the note `name` (relative to the root) after the cursor.
function M.put_link(name)
  name = vim.trim(name:gsub("\\ ", " "))
  local path = vim.fs.joinpath(M.root(), name)
  if not name:match("%.md$") then
    path = path .. ".md"
  end
  vim.api.nvim_put({ M.link_to(path) }, "c", true, true)
end

---Start `:NoteLink ` on the cmdline; pick a note to link to.
function M.insert_link()
  vim.api.nvim_feedkeys(":NoteLink ", "n", false)
end

-- BACKLINKS -----------------------------------------------------------------

---@return table[] quickfix items { filename, lnum, col, text }
function M.backlinks(path)
  path = normalize(path or vim.api.nvim_buf_get_name(0))
  local name = vim.fn.fnamemodify(path, ":t:r")
  local result = vim.system({
    "rg", "--vimgrep", "--fixed-strings", "--ignore-case", "--glob", "*.md",
    "-e", name, "-e", url_encode(name), M.root(),
  }, { text = true }):wait()

  local items, seen, index = {}, {}, nil
  for line in vim.gsplit(result.stdout or "", "\n", { trimempty = true }) do
    local file, lnum, _, text = line:match("^(.-):(%d+):(%d+):(.*)$")
    if file and not seen[file .. ":" .. lnum] then
      for _, link in ipairs(M.parse_links(text)) do
        index = index or note_index()
        local target = M.resolve(link, file, index)
        if target == path and normalize(file) ~= path then
          seen[file .. ":" .. lnum] = true
          items[#items + 1] = { filename = file, lnum = tonumber(lnum), col = link.first, text = vim.trim(text) }
          break
        end
      end
    end
  end
  return items
end

function M.show_backlinks()
  local items = M.backlinks()
  if #items == 0 then
    return vim.notify("notes: no backlinks to " .. vim.fn.expand("%:t:r"))
  end
  quickfix(("Backlinks: %s (%d)"):format(vim.fn.expand("%:t:r"), #items), items)
end

-- COMMAND -------------------------------------------------------------------

M.commands = {
  today = function() M.daily(0) end,
  yesterday = function() M.daily(-1) end,
  tomorrow = function() M.daily(1) end,
  prev = function() M.daily_step(-1) end,
  next = function() M.daily_step(1) end,
  calendar = function() require("notes.calendar").open() end,
  find = M.find,
  grep = function(args) M.grep(table.concat(args, " ")) end,
  new = function(args) M.new(table.concat(args, " ")) end,
  backlinks = M.show_backlinks,
  link = M.insert_link,
}

vim.api.nvim_create_user_command("Notes", function(cmd)
  local sub = table.remove(cmd.fargs, 1) or "today"
  local fn = M.commands[sub]
  if not fn then
    return vim.notify("notes: unknown subcommand " .. sub, vim.log.levels.ERROR)
  end
  fn(cmd.fargs)
end, {
  nargs = "*",
  desc = "Notes: today|yesterday|tomorrow|prev|next|calendar|find|grep|new|backlinks|link",
  complete = function(lead, line)
    if #vim.split(line, "%s+") > 2 then
      return {}
    end
    local subs = vim.tbl_keys(M.commands)
    table.sort(subs)
    return vim.tbl_filter(function(c) return vim.startswith(c, lead) end, subs)
  end,
})

vim.api.nvim_create_user_command("Note", function(cmd) M.open(cmd.args) end, {
  nargs = 1,
  complete = M.complete,
  desc = "Open (or create) a note by name",
})

vim.api.nvim_create_user_command("NoteLink", function(cmd) M.put_link(cmd.args) end, {
  nargs = 1,
  complete = M.complete,
  desc = "Insert a link to a note",
})

return M
