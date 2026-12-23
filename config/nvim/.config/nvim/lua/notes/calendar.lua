-- notes.calendar | a floating month view for daily notes.
--
--   h/l  ±1 day      j/k  ±1 week      H/L  ±1 month      t  today
--   <CR> open that day's note          q / <Esc>  close
--
-- Days that already have a note are highlighted; today is underlined.

local notes = require("notes")

local M = {}

local ns = vim.api.nvim_create_namespace("notes.calendar")
local names = { "Su", "Mo", "Tu", "We", "Th", "Fr", "Sa" }
local WIDTH = 22 -- 7 columns * 3 chars + 1 padding

vim.api.nvim_set_hl(0, "NotesCalendarNote", { link = "Function", default = true })
vim.api.nvim_set_hl(0, "NotesCalendarToday", { underline = true, bold = true, default = true })
vim.api.nvim_set_hl(0, "NotesCalendarSelected", { link = "Visual", default = true })
vim.api.nvim_set_hl(0, "NotesCalendarWeekday", { link = "Comment", default = true })

local function days_in_month(year, month)
  return os.date("*t", os.time({ year = year, month = month + 1, day = 0, hour = 12 })).day
end

---@param state { buf: integer, win: integer, selected: integer, has_note: table<string, boolean> }
local function render(state)
  local sel = os.date("*t", state.selected)
  local today = os.date("*t")
  local start = notes.config.week_start
  local first_wday = os.date("*t", os.time({ year = sel.year, month = sel.month, day = 1, hour = 12 })).wday
  local offset = (first_wday - start) % 7

  local header = { " " }
  for i = 0, 6 do
    header[#header + 1] = names[(start - 1 + i) % 7 + 1] .. " "
  end
  local lines, marks = { table.concat(header) }, {}
  local row, line = 1, " " .. string.rep("   ", offset)
  local col = offset
  for d = 1, days_in_month(sel.year, sel.month) do
    local key = os.date("%Y-%m-%d", os.time({ year = sel.year, month = sel.month, day = d, hour = 12 }))
    local first = #line
    line = line .. ("%2d "):format(d)
    local groups = {}
    if state.has_note[key] then
      groups[#groups + 1] = "NotesCalendarNote"
    end
    if d == today.day and sel.month == today.month and sel.year == today.year then
      groups[#groups + 1] = "NotesCalendarToday"
    end
    if d == sel.day then
      groups[#groups + 1] = "NotesCalendarSelected"
    end
    for _, group in ipairs(groups) do
      marks[#marks + 1] = { row, first, first + 2, group }
    end
    col = col + 1
    if col == 7 and d < days_in_month(sel.year, sel.month) then
      lines[#lines + 1], line, col, row = line, " ", 0, row + 1
    end
  end
  lines[#lines + 1] = line
  while #lines < 7 do
    lines[#lines + 1] = "" -- constant height across months
  end

  vim.bo[state.buf].modifiable = true
  vim.api.nvim_buf_set_lines(state.buf, 0, -1, false, lines)
  vim.bo[state.buf].modifiable = false
  vim.api.nvim_buf_clear_namespace(state.buf, ns, 0, -1)
  vim.api.nvim_buf_set_extmark(state.buf, ns, 0, 0, { end_col = #lines[1], hl_group = "NotesCalendarWeekday" })
  for _, m in ipairs(marks) do
    vim.api.nvim_buf_set_extmark(state.buf, ns, m[1], m[2], { end_col = m[3], hl_group = m[4] })
  end
  vim.api.nvim_win_set_config(state.win, {
    title = " " .. os.date("%B %Y", state.selected) .. " ",
    title_pos = "center",
  })
  for _, m in ipairs(marks) do
    if m[4] == "NotesCalendarSelected" then
      vim.api.nvim_win_set_cursor(state.win, { m[1] + 1, m[2] + 1 })
    end
  end
end

---@param date? integer initial selection (defaults to the current daily note, or today)
function M.open(date)
  local origin_name = vim.api.nvim_buf_get_name(0)
  local has_note = {}
  for _, time in ipairs(notes.daily_dates()) do
    has_note[os.date("%Y-%m-%d", time)] = true
  end

  local buf = vim.api.nvim_create_buf(false, true)
  vim.bo[buf].bufhidden = "wipe"
  vim.bo[buf].filetype = "notes-calendar"
  local win = vim.api.nvim_open_win(buf, true, {
    relative = "editor",
    width = WIDTH,
    height = 7,
    row = math.floor((vim.o.lines - 9) / 2),
    col = math.floor((vim.o.columns - WIDTH) / 2),
    style = "minimal",
    footer = " ⏎ open · t today · q ",
    footer_pos = "center",
  })
  vim.wo[win].cursorline = false

  local state = {
    buf = buf,
    win = win,
    has_note = has_note,
    selected = date or notes.daily_date(origin_name) or notes.shift(),
  }

  local function move_days(n)
    state.selected = notes.shift(state.selected, n)
    render(state)
  end
  local function move_months(n)
    local t = os.date("*t", state.selected)
    local target = os.time({ year = t.year, month = t.month + n, day = 1, hour = 12 })
    local tt = os.date("*t", target)
    tt.day = math.min(t.day, days_in_month(tt.year, tt.month))
    state.selected = os.time(tt)
    render(state)
  end
  local function close()
    if vim.api.nvim_win_is_valid(win) then
      vim.api.nvim_win_close(win, true)
    end
  end

  local function map(lhs, fn, desc)
    vim.keymap.set("n", lhs, fn, { buffer = buf, nowait = true, desc = desc })
  end
  map("h", function() move_days(-1) end, "Previous day")
  map("l", function() move_days(1) end, "Next day")
  map("k", function() move_days(-7) end, "Previous week")
  map("j", function() move_days(7) end, "Next week")
  map("<Left>", function() move_days(-1) end, "Previous day")
  map("<Right>", function() move_days(1) end, "Next day")
  map("<Up>", function() move_days(-7) end, "Previous week")
  map("<Down>", function() move_days(7) end, "Next week")
  map("H", function() move_months(-1) end, "Previous month")
  map("L", function() move_months(1) end, "Next month")
  map("t", function() state.selected = notes.shift(); render(state) end, "Today")
  map("q", close, "Close")
  map("<Esc>", close, "Close")
  map("<CR>", function()
    local selected = state.selected
    close()
    notes.open_daily(selected)
  end, "Open daily note")

  vim.api.nvim_create_autocmd("WinLeave", { buffer = buf, once = true, callback = close })
  render(state)
  return state
end

return M
