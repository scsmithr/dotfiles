vim.opt.number = true
vim.opt.signcolumn = "yes"
vim.opt.scrolloff = 2
vim.opt.wrap = false
vim.opt.splitright = true
vim.opt.splitbelow = true
vim.opt.ignorecase = true
vim.opt.smartcase = true
vim.opt.grepprg = "rg --vimgrep --smart-case"
vim.opt.clipboard = "unnamedplus"

vim.opt.textwidth = 80
vim.opt.expandtab = true
vim.opt.tabstop = 4
vim.opt.shiftwidth = 4
vim.opt.smarttab = false

vim.keymap.set("n", "-", "<cmd>Explore<cr>")

vim.api.nvim_create_autocmd("ColorScheme", {
  group = vim.api.nvim_create_augroup("WildcharmOverrides", { clear = true }),
  pattern = "wildcharm",
  callback = function()
    -- Rust block docs inherit the line doc highlight. Use regular comment colors for both.
    vim.cmd("highlight! link rustCommentLineDoc Comment")
    -- Clear the background so the thin vertical split character is visible.
    vim.cmd("highlight VertSplit guibg=NONE ctermbg=NONE")
  end,
})
vim.cmd.colorscheme("wildcharm")

-- Set some tab widths for file types.
vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("IndentDefaults", { clear = true }),
  callback = function(event)
    local opts = vim.bo[event.buf]
    -- Leave special buffers such as help pages and terminals alone.
    if opts.buftype ~= "" then
      return
    end

    -- event.match is the file type. Use 8-column tabs for Go and Make,
    -- 2 spaces for the file types listed below, and 4 spaces otherwise.
    local use_tabs = vim.tbl_contains({ "go", "gomod", "gowork", "make" }, event.match)
    local width = 4
    if use_tabs then
      width = 8
    elseif vim.tbl_contains({
      "javascript", "javascriptreact", "typescript", "typescriptreact",
      "json", "jsonc", "yaml", "html", "css", "scss", "sass",
      "vue", "svelte", "lua", "nix",
    }, event.match) then
      width = 2
    end

    opts.expandtab = not use_tabs
    opts.tabstop = width
    opts.shiftwidth = width
    -- Filetype scripts may enable soft tabs. Keep single-space Backspace.
    opts.softtabstop = 0
  end,
})

vim.lsp.semantic_tokens.enable(false)

vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("LeanHighlight", { clear = true }),
  pattern = "lean",
  callback = function(event)
    vim.treesitter.start(event.buf)
  end,
})

-- A package can have its own tsconfig and share TypeScript at the repo root.
local function typescript_command(root)
  if root then
    local repo = vim.fs.root(root, ".git") or root
    local manifest = vim.fn.findfile("node_modules/typescript/package.json", root .. ";" .. repo)
    if manifest ~= "" then
      -- TypeScript 7 ships a native language server in tsc.
      local tsc = vim.fn.fnamemodify(manifest, ":p:h") .. "/bin/tsc"
      local pkg = vim.fn.json_decode(vim.fn.readfile(manifest))
      if vim.version.ge(pkg.version, "7.0.0") and vim.fn.executable(tsc) == 1 then
        return { tsc, "--lsp", "--stdio" }
      end
    end
  end
  return { "typescript-language-server", "--stdio" }
end

local language_servers = {
  rust_analyzer = {
    cmd = { "rust-analyzer" },
    filetypes = { "rust" },
    root_markers = { "Cargo.toml", "rust-project.json", ".git" },
  },
  gopls = {
    cmd = { "gopls" },
    filetypes = { "go", "gomod", "gowork", "gotmpl" },
    root_markers = { "go.work", "go.mod", ".git" },
  },
  leanls = {
    cmd = { "lake", "serve" },
    filetypes = { "lean" },
    root_markers = { { "lakefile.toml", "lakefile.lean" }, "lean-toolchain" },
  },
  ts_ls = {
    cmd = function(dispatchers, config)
      local cmd = typescript_command(config.root_dir)
      return vim.lsp.rpc.start(cmd, dispatchers, { cwd = config.root_dir })
    end,
    filetypes = { "javascript", "javascriptreact", "typescript", "typescriptreact" },
    root_markers = { "tsconfig.json", "jsconfig.json", "package.json", ".git" },
  },
  clangd = {
    cmd = { "clangd" },
    filetypes = { "c", "cpp", "objc", "objcpp" },
    root_markers = { ".clangd", "compile_commands.json", "compile_flags.txt", ".git" },
  },
  sourcekit = {
    cmd = { "sourcekit-lsp" },
    filetypes = { "swift" },
    root_dir = function(bufnr, on_dir)
      on_dir(vim.fs.root(bufnr, {
        { "buildServer.json", ".bsp" },
        function(name)
          return vim.endswith(name, ".xcodeproj") or vim.endswith(name, ".xcworkspace")
        end,
        { "compile_commands.json", "Package.swift" },
        ".git",
      }))
    end,
    capabilities = {
      workspace = {
        didChangeWatchedFiles = { dynamicRegistration = true },
      },
      textDocument = {
        diagnostic = { dynamicRegistration = true, relatedDocumentSupport = true },
      },
    },
  },
}

for name, config in pairs(language_servers) do
  vim.lsp.config(name, config)
  vim.lsp.enable(name)
end
