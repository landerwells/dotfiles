-- Markdown buffers: prose settings, Doom/org-style folding + indentation,
-- note links and lists. Builtin features only (see lua/notes/).

local notes = require("notes")
local md = require("notes.markdown")
local buf = vim.api.nvim_get_current_buf()

local opt = vim.opt_local
-- Hard-wrap at 80 while typing (ruler at 81, so text never touches it).
-- `gq` reflows existing paragraphs; `gqip` the current one.
opt.textwidth = 80
opt.colorcolumn = "81"
opt.formatoptions:append("t") -- auto-wrap text using 'textwidth'
opt.formatoptions:append("n") -- hanging indent for list items (formatlistpat)
opt.formatoptions:append("j") -- drop comment/quote leaders when joining
opt.formatoptions:remove("a") -- don't reflow whole paragraphs on every edit
-- Older notes with long lines still display soft-wrapped.
opt.wrap = true
opt.linebreak = true -- wrap at word boundaries
opt.breakindent = true -- wrapped lines keep the list/quote indent
opt.conceallevel = 2 -- treesitter hides link URLs, emphasis markers, ...
opt.concealcursor = "" -- ...but shows them again on the cursor line

-- Folding: treesitter folds sections, nested lists and code blocks.
opt.foldmethod = "expr"
opt.foldexpr = "v:lua.vim.treesitter.foldexpr()"
opt.foldtext = "" -- show the folded heading itself, highlighted
opt.foldlevel = 99 -- start fully open
opt.fillchars:append({ fold = " " })

-- Heading indentation (virtual only, the file is untouched).
local group = vim.api.nvim_create_augroup("notes.indent." .. buf, { clear = true })
vim.api.nvim_create_autocmd({ "BufEnter", "TextChanged", "TextChangedI", "InsertLeave" }, {
  group = group,
  buffer = buf,
  callback = function() md.refresh_indent(buf) end,
})
md.refresh_indent(buf)

local function map(mode, lhs, rhs, desc, opts)
  vim.keymap.set(mode, lhs, rhs, vim.tbl_extend("force", { buffer = buf, desc = desc }, opts or {}))
end

-- Folds: <Tab> cycles the heading under the cursor, <S-Tab> the whole file.
map("n", "<Tab>", function()
  if not md.cycle_fold() then
    vim.api.nvim_feedkeys(vim.keycode("<Tab>"), "n", false) -- jumplist <Tab>/<C-i>
  end
end, "Cycle fold")
map("n", "<S-Tab>", md.cycle_all_folds, "Cycle all folds")

-- Links: <CR> / gf follow [[wiki]] and [markdown](links), creating missing notes.
map("n", "<CR>", function()
  if not notes.follow() then
    vim.api.nvim_feedkeys(vim.keycode("<CR>"), "n", false)
  end
end, "Follow link")
map("n", "gf", function()
  if not notes.follow() then
    vim.cmd("normal! gf")
  end
end, "Follow link / file")

-- Lists: continue bullets, numbers and checkboxes.
map("i", "<CR>", md.list_cr, "Continue list", { expr = true })
map("n", "o", md.list_o, "Open line (continue list)", { expr = true })

-- Local leader, like Doom's SPC m.
map("n", "<leader>mb", notes.show_backlinks, "Backlinks")
map("n", "<leader>ml", notes.insert_link, "Insert link to note")
map("n", "<leader>mo", "gO", "Outline (headings)", { remap = true })
map("n", "<leader>mi", md.toggle_indent, "Toggle heading indent")
map("n", "<leader>mx", function() md.toggle_checkbox() end, "Toggle checkbox")
map("x", "<leader>mx", function()
  local a, b = vim.fn.line("v"), vim.fn.line(".")
  for l = math.min(a, b), math.max(a, b) do
    md.toggle_checkbox(l)
  end
end, "Toggle checkboxes")
map("n", "<leader>mc", function() vim.wo.conceallevel = vim.wo.conceallevel == 0 and 2 or 0 end, "Toggle conceal")

vim.b.undo_ftplugin = (vim.b.undo_ftplugin or "") .. "\n lua pcall(vim.api.nvim_del_augroup_by_name, 'notes.indent." .. buf .. "')"
