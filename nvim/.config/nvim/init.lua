-- init.lua | Neovim 0.12+
-- Builtin-first: LSP, completion and snippets use only what ships with Neovim.

vim.g.mapleader = " "

-- OPTIONS -------------------------------------------------------------------

local o = vim.o

-- Indentation (ftplugins override per language, e.g. Rust gets 4 spaces)
o.expandtab = true
o.shiftround = true
o.shiftwidth = 2
o.softtabstop = -1 -- follow 'shiftwidth'
o.tabstop = 2

-- UI
o.number = true
o.relativenumber = true
o.wrap = false
o.colorcolumn = "81"
o.signcolumn = "yes"
o.cursorline = true
o.scrolloff = 8
o.sidescrolloff = 8
o.showmode = false
o.conceallevel = 1
o.winborder = "rounded"
o.pumblend = 10
o.pumheight = 12

-- Search
o.ignorecase = true
o.smartcase = true

-- Files (undodir already defaults to stdpath("state") .. "/undo//")
o.swapfile = false
o.undofile = true

-- Misc
o.spell = true
o.updatetime = 50
o.completeopt = "menu,menuone,noselect,fuzzy,popup" -- <C-y> accepts, <C-n>/<C-p> select

vim.opt.isfname:append("@-@") -- allow "@" in `gf` paths (e.g. node_modules/@scope)

-- Builtin fuzzy finder: the cmdline completion popup opens as you type
-- (`:find`, `:b`, `:h`, `:Note`, ...) and matches fuzzily. See :h wildtrigger.
o.wildmode = "noselect:lastused,full"
o.wildoptions = "pum,fuzzy"
o.wildignore = ".git/*,node_modules/*,target/*,build/*"
o.grepprg = "rg --vimgrep --smart-case" -- the default adds -uu (searches .git)

---`:find` lists the project with ripgrep (respects .gitignore), fuzzy-filtered.
local find_cache = {}
function _G.Findfunc(arg, cmdcomplete)
  local cwd = vim.uv.cwd()
  if not cmdcomplete or not find_cache[cwd] then
    find_cache = { [cwd] = vim.fn.systemlist({ "rg", "--files", "--hidden", "--glob", "!.git" }) }
  end
  return arg == "" and find_cache[cwd] or vim.fn.matchfuzzy(find_cache[cwd], arg)
end
o.findfunc = "v:lua.Findfunc"

vim.api.nvim_create_autocmd("CmdlineChanged", {
  group = vim.api.nvim_create_augroup("user.wildtrigger", {}),
  pattern = ":",
  callback = function() vim.fn.wildtrigger() end,
})

-- PLUGINS -------------------------------------------------------------------

vim.pack.add({
  { src = "https://github.com/morhetz/gruvbox.git" },
  { src = "https://github.com/stevearc/oil.nvim" },
  { src = "https://github.com/tpope/vim-surround.git" },
  { src = "https://github.com/windwp/nvim-autopairs.git" },
  -- The one thing Neovim can't do builtin: a popup of pending keymaps.
  { src = "https://github.com/folke/which-key.nvim.git" },
})

vim.cmd.colorscheme("gruvbox")

require("nvim-autopairs").setup({ map_cr = true })

require("oil").setup({
  view_options = { show_hidden = true },
  keymaps = { -- free these up for window navigation
    ["<C-h>"] = false,
    ["<C-l>"] = false,
    ["<C-p>"] = false,
  },
})

-- Space-menu like Helix / Doom: press <leader> and wait to see every
-- binding with its description. Groups only need a name here; the keymaps
-- themselves are declared below with plain vim.keymap.set + `desc`.
local wk = require("which-key")
wk.setup({
  preset = "helix",
  delay = function(ctx) return ctx.plugin and 0 or 150 end,
  icons = { mappings = false },
})
wk.add({
  { "<leader>c", group = "code" },
  { "<leader>m", group = "markdown" },
  { "<leader>n", group = "notes" },
  { "<leader>p", group = "plugins" },
  { "<leader>s", group = "search" },
  { "<leader>?", function() wk.show({ global = false }) end, desc = "Buffer keymaps" },
})

-- NOTES ---------------------------------------------------------------------
-- Plain Markdown files in a directory; no app required. Every option and its
-- default is documented at the top of lua/notes/init.lua.

local notes = require("notes")
notes.setup({
  dir = "~/Notes",
  daily_dir = "daily",
  daily_format = "%Y-%m-%d",
  inbox_dir = "",
  link_style = "markdown", -- or "wiki"
})

-- KEYMAPS -------------------------------------------------------------------

local map = vim.keymap.set

-- vim-vinegar style: "-" opens Oil on the current file's directory
map("n", "-", "<cmd>Oil<cr>", { desc = "Open parent directory" })

-- Keep the cursor centered while scrolling and searching
for _, key in ipairs({ "<C-u>", "<C-d>", "n", "N" }) do
  map("n", key, key .. "zz")
end

map("x", "<leader>p", '"_dP', { desc = "Paste without yanking the selection" })
map("i", "<C-BS>", "<C-w>")

map("n", "<leader>cd", "<cmd>cd %:p:h<cr>", { desc = "cd to file's directory" })
map("n", "<leader>ps", function() vim.pack.update() end, { desc = "Update plugins" })
map("n", "<leader>e", vim.diagnostic.open_float, { desc = "Line diagnostics" })

-- Jump between a source file and its header/companion (foo.c <-> foo.h, ...)
local source_exts = {
  "cpp", "c", "frag", "server.ts", "js", "ts", "jsx", "tsx", "py", "java", "rs", "go", "css", "scss", "less",
}
local header_exts = {
  "h", "hpp", "hh", "vert", "svelte", "html", "vue", "component.ts", "component.js", "types.ts",
  "interface.ts", "d.ts", "test.py", "spec.ts", "spec.js", "test.js", "test.ts",
}

local function jump_pair()
  local ext = vim.fn.expand("%:e")
  local targets
  if vim.list_contains(header_exts, ext) then
    targets = source_exts
  elseif vim.list_contains(source_exts, ext) then
    targets = header_exts
  else
    return vim.notify("Not a recognized file pair.", vim.log.levels.WARN)
  end

  local base = vim.fn.expand("%:r")
  for _, target in ipairs(targets) do
    local file = base .. "." .. target
    if vim.fn.filereadable(file) == 1 then
      return vim.cmd.edit({ args = { file } })
    end
  end
  vim.notify("Corresponding file not found.", vim.log.levels.WARN)
end

map("n", "<leader>o", jump_pair, { desc = "Jump to paired file" })

-- Finding things (builtin cmdline completion + quickfix)
local function cmdline(text)
  return function() vim.api.nvim_feedkeys(":" .. text, "n", false) end
end
local function grep_prompt()
  vim.ui.input({ prompt = "Grep: " }, function(input)
    if input and input ~= "" then
      vim.cmd("silent grep! " .. vim.fn.escape(vim.fn.shellescape(input), "%#|"))
      vim.cmd("botright cwindow")
    end
  end)
end
map("n", "<leader><leader>", cmdline("find "), { desc = "Find file" })
map("n", "<leader>,", cmdline("buffer "), { desc = "Switch buffer" })
map("n", "<leader>/", grep_prompt, { desc = "Grep project" })
map("n", "<leader>sf", cmdline("find "), { desc = "Files" })
map("n", "<leader>sb", cmdline("buffer "), { desc = "Buffers" })
map("n", "<leader>sg", grep_prompt, { desc = "Grep project" })
map("n", "<leader>sh", cmdline("help "), { desc = "Help tags" })
map("n", "<leader>so", cmdline("browse oldfiles"), { desc = "Recent files" })
map("n", "<leader>sk", function() wk.show({ global = true }) end, { desc = "All keymaps" })
map("n", "<leader>sq", "<cmd>botright copen<cr>", { desc = "Quickfix list" })

-- Notes
map("n", "<leader>nd", function() notes.daily(0) end, { desc = "Today's note" })
map("n", "<leader>ny", function() notes.daily(-1) end, { desc = "Yesterday's note" })
map("n", "<leader>nt", function() notes.daily(1) end, { desc = "Tomorrow's note" })
map("n", "<leader>nh", function() notes.daily_step(-1) end, { desc = "Previous daily note" })
map("n", "<leader>nl", function() notes.daily_step(1) end, { desc = "Next daily note" })
map("n", "<leader>nc", function() require("notes.calendar").open() end, { desc = "Calendar" })
map("n", "<leader>nf", notes.find, { desc = "Find note" })
map("n", "<leader>ns", notes.grep, { desc = "Search notes" })
map("n", "<leader>nn", notes.new, { desc = "New note" })
map("n", "<leader>nb", notes.show_backlinks, { desc = "Backlinks" })
map("n", "<leader>no", function() vim.cmd.edit(notes.root()) end, { desc = "Open notes directory" })

-- AUTOCOMMANDS --------------------------------------------------------------

-- Only keep search highlighting on while you are actually searching.
-- (z and v stay in the list so the `zz` from the maps above doesn't clear it.)
local search_keys = { "<CR>", "n", "N", "*", "#", "?", "/", "z", "v" }
vim.on_key(function(key)
  if vim.fn.mode() == "n" then
    o.hlsearch = vim.list_contains(search_keys, vim.fn.keytrans(key))
  end
end, vim.api.nvim_create_namespace("auto_hlsearch"))

-- SNIPPETS ------------------------------------------------------------------
-- Neovim expands snippets natively (vim.snippet) when a completion item has
-- insertTextFormat = Snippet, and <Tab>/<S-Tab> jump between tabstops by
-- default. All we need is a completion *source*. So the snippets below are
-- served by a tiny in-process LSP server that lives in this file.

-- Syntax: $1 $2 .. tabstops, $0 final cursor, ${1:default} placeholders.
local function snip(desc, ...)
  return { desc = desc, body = table.concat({ ... }, "\n") }
end

local rust_snippets = {
  main = snip("fn main", "fn main() {", "\t$0", "}"),
  mainr = snip(
    "fn main -> Result",
    "fn main() -> Result<(), Box<dyn std::error::Error>> {",
    "\t$0",
    "\tOk(())",
    "}"
  ),
  tokiomain = snip("#[tokio::main]", "#[tokio::main]", "async fn main() {", "\t$0", "}"),
  tokiotest = snip("#[tokio::test]", "#[tokio::test]", "async fn ${1:name}() {", "\t$0", "}"),

  derive = snip("#[derive(..)]", "#[derive(${1:Debug, Clone})]"),
  allow = snip("#[allow(..)]", "#[allow(${1:dead_code})]"),
  cfg = snip("#[cfg(..)]", "#[cfg(${1:test})]"),

  structd = snip(
    "struct with derives",
    "#[derive(Debug, Clone)]",
    "struct ${1:Name} {",
    "\t${2:field}: ${3:Type},$0",
    "}"
  ),
  enumd = snip(
    "enum with derives",
    "#[derive(Debug, Clone, PartialEq, Eq)]",
    "enum ${1:Name} {",
    "\t${2:Variant},$0",
    "}"
  ),
  resalias = snip(
    "type Result<T>",
    "type Result<T> = std::result::Result<T, ${1:Error}>;"
  ),

  implfor = snip("impl Trait for Type", "impl ${1:Trait} for ${2:Type} {", "\t$0", "}"),
  implnew = snip(
    "impl Type { fn new }",
    "impl ${1:Type} {",
    "\tpub fn new(${2}) -> Self {",
    "\t\tSelf { $0 }",
    "\t}",
    "}"
  ),
  impldefault = snip(
    "impl Default",
    "impl Default for ${1:Type} {",
    "\tfn default() -> Self {",
    "\t\t$0",
    "\t}",
    "}"
  ),
  implfrom = snip(
    "impl From",
    "impl From<${1:Source}> for ${2:Target} {",
    "\tfn from(${3:value}: $1) -> Self {",
    "\t\t$0",
    "\t}",
    "}"
  ),
  impldisplay = snip(
    "impl Display",
    "impl std::fmt::Display for ${1:Type} {",
    "\tfn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {",
    "\t\twrite!(f, \"{}\", ${2:self.0})",
    "\t}",
    "}"
  ),
  implerror = snip("impl Error", "impl std::error::Error for ${1:Type} {}"),

  iflet = snip("if let", "if let ${1:Some(value)} = ${2:expr} {", "\t$0", "}"),
  whilelet = snip("while let", "while let ${1:Some(value)} = ${2:expr} {", "\t$0", "}"),
  letelse = snip("let .. else", "let ${1:Some(value)} = ${2:expr} else {", "\t${3:return;}", "};"),
}

-- Letters (plus "_") as completion trigger characters -> complete as you type.
-- Neovim only auto-triggers on a server's `triggerCharacters`, see :h lsp-autocompletion.
local letters = vim.iter(("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_"):gmatch(".")):totable()

---Complete as you type for this client (use as `on_init`).
local function complete_as_you_type(client)
  local provider = client.server_capabilities.completionProvider
  if provider then
    provider.triggerCharacters = vim.list_extend(provider.triggerCharacters or {}, letters)
  end
end

---Build a minimal in-process LSP server that only answers textDocument/completion.
---@param snippets table<string, {desc: string, body: string}>
local function snippet_server(snippets)
  local kind = vim.lsp.protocol.CompletionItemKind.Snippet
  local format = vim.lsp.protocol.InsertTextFormat.Snippet

  local items = {}
  for trigger, snippet in vim.spairs(snippets) do
    items[#items + 1] = {
      label = trigger,
      kind = kind,
      detail = snippet.desc,
      documentation = { kind = "markdown", value = "```\n" .. snippet.body .. "\n```" },
      insertText = snippet.body,
      insertTextFormat = format,
    }
  end

  local responses = {
    initialize = { capabilities = { completionProvider = { triggerCharacters = letters } } },
    ["textDocument/completion"] = { isIncomplete = false, items = items },
  }

  return function(dispatchers)
    local closing, request_id = false, 0
    return {
      request = function(method, _, callback)
        request_id = request_id + 1
        callback(nil, responses[method]) -- nil for shutdown and anything else
        return true, request_id
      end,
      notify = function(method)
        if method == "exit" then
          dispatchers.on_exit(0, 0)
        end
        return true
      end,
      is_closing = function() return closing end,
      terminate = function() closing = true end,
    }
  end
end

-- LSP -----------------------------------------------------------------------

local servers = {
  rust_analyzer = {
    cmd = { "rust-analyzer" },
    filetypes = { "rust" },
    -- Cargo.lock lives at the workspace root; fall back to the nearest Cargo.toml.
    root_markers = { "rust-project.json", "Cargo.lock", "Cargo.toml", ".git" },
    on_init = complete_as_you_type,
    settings = {
      ["rust-analyzer"] = {
        check = { command = "clippy" },
        completion = {
          callable = { snippets = "fill_arguments" }, -- fn( ${1:arg}, ${2:arg} )
          fullFunctionSignatures = { enable = true },
          postfix = { enable = true }, -- expr.if, expr.match, expr.dbg, ...
        },
      },
    },
  },

  rust_snippets = {
    cmd = snippet_server(rust_snippets),
    filetypes = { "rust" },
  },

  clangd = {
    cmd = {
      "clangd",
      "--background-index",
      "--clang-tidy",
      "--completion-style=detailed",
      "--function-arg-placeholders",
      "--header-insertion=iwyu",
    },
    filetypes = { "c", "cpp", "objc", "objcpp", "cuda" },
    root_markers = { ".clangd", "compile_commands.json", "compile_flags.txt", ".git" },
    on_init = complete_as_you_type,
  },

  -- Markdown notes: completion of links/headings, references, rename,
  -- broken-link diagnostics. Anything under the notes dir shares one root.
  markdown_oxide = {
    cmd = { "markdown-oxide" },
    filetypes = { "markdown" },
    root_dir = function(bufnr, on_dir)
      local file = vim.api.nvim_buf_get_name(bufnr)
      if vim.fs.relpath(notes.root(), file) then
        return on_dir(notes.root())
      end
      on_dir(vim.fs.root(bufnr, { ".moxide.toml", ".git" }) or vim.fs.dirname(file))
    end,
    capabilities = {
      -- lets the server notice files created/renamed outside the buffer
      workspace = { didChangeWatchedFiles = { dynamicRegistration = true } },
    },
  },
}

for name, config in pairs(servers) do
  vim.lsp.config(name, config)
end
vim.lsp.enable(vim.tbl_keys(servers))

vim.diagnostic.config({
  virtual_text = true,
  severity_sort = true,
})

-- Neovim already provides: grn grr gra gri grt gO K <C-s> (insert), <C-]> via tagfunc,
-- gq via formatexpr, and [d ]d <C-w>d for diagnostics.
local lsp_maps = {
  { "gd", "textDocument/definition", vim.lsp.buf.definition, "Go to definition" },
  { "gD", "textDocument/declaration", vim.lsp.buf.declaration, "Go to declaration" },
  { "<leader>f", "textDocument/formatting", function() vim.lsp.buf.format({ async = true }) end, "Format" },
}

vim.api.nvim_create_autocmd("LspAttach", {
  group = vim.api.nvim_create_augroup("user.lsp", {}),
  callback = function(ev)
    local client = assert(vim.lsp.get_client_by_id(ev.data.client_id))

    if client:supports_method("textDocument/completion") then
      vim.lsp.completion.enable(true, client.id, ev.buf, { autotrigger = true })
    end

    for _, m in ipairs(lsp_maps) do
      if client:supports_method(m[2]) then
        map("n", m[1], m[3], { buffer = ev.buf, desc = m[4] })
      end
    end
  end,
})
