-- notes.markdown | editing helpers for Markdown buffers, builtin APIs only.
--
--   * Doom/org-style heading indentation (inline virtual text, no plugin)
--   * Org-style fold cycling on <Tab> / <S-Tab> (treesitter folds)
--   * List continuation on <CR> / o, and checkbox toggling

local M = {}

-- HEADING INDENTATION -------------------------------------------------------
-- Headings of level N are shifted (N-1)*per_level columns, and their body
-- N*per_level, like Doom's org-indent-mode. Nothing is written to the file.

M.indent = { enabled = true, per_level = 2 }

local ns = vim.api.nvim_create_namespace("notes.indent")

function M.refresh_indent(buf)
  buf = buf or vim.api.nvim_get_current_buf()
  if not vim.api.nvim_buf_is_valid(buf) then
    return
  end
  vim.api.nvim_buf_clear_namespace(buf, ns, 0, -1)
  if not (M.indent.enabled and vim.b[buf].notes_indent ~= false) then
    return
  end

  local lines = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
  local level, fence, i = 0, nil, 1
  if lines[1] == "---" then -- skip YAML front matter
    for j = 2, #lines do
      if lines[j] == "---" or lines[j] == "..." then
        i = j + 1
        break
      end
    end
  end
  for lnum = i, #lines do
    local line = lines[lnum]
    local width
    local marker = line:match("^%s*(```+)") or line:match("^%s*(~~~+)")
    if fence then
      width = level
      if marker and marker:sub(1, 1) == fence:sub(1, 1) and #marker >= #fence then
        fence = nil
      end
    elseif marker then
      fence, width = marker, level
    else
      local hashes = line:match("^(#+)%s") or line:match("^(#+)$")
      if hashes and #hashes <= 6 then
        level = #hashes
        width = level - 1
      else
        width = level
      end
    end
    if width > 0 and line ~= "" then
      vim.api.nvim_buf_set_extmark(buf, ns, lnum - 1, 0, {
        virt_text = { { string.rep(" ", width * M.indent.per_level) } },
        virt_text_pos = "inline",
        right_gravity = false,
      })
    end
  end
end

function M.toggle_indent()
  vim.b.notes_indent = vim.b.notes_indent == false
  M.refresh_indent()
end

-- FOLDING -------------------------------------------------------------------

local function starts_fold(lnum)
  return tostring(vim.treesitter.foldexpr(lnum)):sub(1, 1) == ">"
end

---Org-style subtree cycling: FOLDED -> CHILDREN -> SUBTREE -> FOLDED.
---@return boolean false when the cursor isn't on a fold start
function M.cycle_fold()
  local lnum = vim.fn.line(".")
  local closed = vim.fn.foldclosed(lnum)
  if closed == -1 and not starts_fold(lnum) then
    return false
  end
  if closed ~= -1 then
    lnum = closed
  end
  local state = vim.b.notes_fold_cycle or {}

  if closed ~= -1 then
    -- FOLDED -> CHILDREN: open this fold, then close each direct child.
    local last = vim.fn.foldclosedend(lnum)
    vim.cmd(lnum .. "foldopen")
    local children, l = 0, lnum + 1
    while l <= last do
      if starts_fold(l) and vim.fn.foldclosed(l) == -1 then
        vim.cmd(l .. "foldclose")
        children = children + 1
      end
      local child_end = vim.fn.foldclosedend(l)
      l = (child_end ~= -1 and child_end or l) + 1
    end
    vim.b.notes_fold_cycle = { lnum = lnum, state = children > 0 and "children" or "subtree" }
  elseif state.lnum == lnum and state.state == "children" then
    vim.cmd(lnum .. "foldopen!") -- CHILDREN -> SUBTREE
    vim.b.notes_fold_cycle = { lnum = lnum, state = "subtree" }
  else
    vim.cmd(lnum .. "foldclose") -- SUBTREE -> FOLDED
    vim.b.notes_fold_cycle = { lnum = lnum, state = "folded" }
  end
  return true
end

---Global cycling: OVERVIEW (level 0) -> one more level per press -> SHOW ALL.
function M.cycle_all_folds()
  local max = 0
  for l = 1, vim.fn.line("$") do
    max = math.max(max, vim.fn.foldlevel(l))
  end
  local level = vim.wo.foldlevel >= max and 0 or vim.wo.foldlevel + 1
  vim.wo.foldlevel = level
  vim.api.nvim_echo({ { level >= max and "Folds: show all" or ("Folds: level " .. level) } }, false, {})
end

-- LISTS ---------------------------------------------------------------------

---@return string? indent, string? marker (incl. checkbox), string? content
local function list_item(line)
  local indent, bullet, rest = line:match("^(%s*)([-*+])%s(.*)$")
  if not indent then
    local num, delim
    indent, num, delim, rest = line:match("^(%s*)(%d+)([.)])%s(.*)$")
    if not indent then
      return nil
    end
    bullet = num .. delim
  end
  local box, content = rest:match("^(%[.%]%s)(.*)$")
  return indent, bullet .. " " .. (box and "[ ] " or ""), content or rest, bullet
end

---Marker for the item after `bullet` (numbers increment).
local function next_marker(marker)
  return (marker:gsub("^(%d+)", function(n) return tostring(tonumber(n) + 1) end))
end

---<CR> in insert mode: continue the list; on an empty item, end the list.
function M.list_cr()
  local line = vim.api.nvim_get_current_line()
  local col = vim.api.nvim_win_get_cursor(0)[2]
  local indent, marker, content = list_item(line)
  if not indent or col < #indent + #marker then
    return "<CR>"
  end
  if vim.trim(content) == "" then
    -- Remove the empty bullet and leave a blank line, like most editors.
    return "<C-u>" .. (#indent > 0 and "<C-u>" or "")
  end
  return "<CR>" .. next_marker(marker)
end

---`o` in normal mode: open a new item below a list item.
function M.list_o()
  local indent, marker = list_item(vim.api.nvim_get_current_line())
  if not indent then
    return "o"
  end
  return "A<CR>" .. next_marker(marker)
end

---Toggle `[ ]` <-> `[x]` on a line; turns a plain list item into a task.
function M.toggle_checkbox(lnum)
  lnum = lnum or vim.fn.line(".")
  local line = vim.fn.getline(lnum)
  local new
  if line:match("^%s*[-*+]%s%[ %]") or line:match("^%s*%d+[.)]%s%[ %]") then
    new = line:gsub("%[ %]", "[x]", 1)
  elseif line:match("^%s*[-*+]%s%[[xX]%]") or line:match("^%s*%d+[.)]%s%[[xX]%]") then
    new = line:gsub("%[[xX]%]", "[ ]", 1)
  elseif line:match("^%s*[-*+]%s") or line:match("^%s*%d+[.)]%s") then
    new = line:gsub("^(%s*%S+%s)", "%1[ ] ", 1)
  else
    new = line:gsub("^(%s*)", "%1- [ ] ", 1)
  end
  vim.fn.setline(lnum, new)
end

return M
