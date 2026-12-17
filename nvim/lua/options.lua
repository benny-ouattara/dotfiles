-- "+" is the system clipboard on both macOS and Linux ("unnamed" is the
-- mouse selection on Linux).
vim.opt.clipboard = "unnamedplus"
vim.opt.cul = false
vim.opt.relativenumber = true
vim.opt.smartindent = true
vim.opt.fillchars = { eob = " " }
vim.opt.number = true
vim.opt.numberwidth = 2
vim.opt.signcolumn = "yes"
vim.opt.timeoutlen = 400
vim.opt.undofile = true
-- The statusline is blank, so this is the only mode indicator.
vim.opt.showmode = true
vim.opt.ignorecase = true
vim.opt.smartcase = true
-- CursorHold delay: git signs and diagnostics refresh (default is 4s).
vim.opt.updatetime = 250

vim.opt.laststatus = 3
vim.opt.statusline = ' '
vim.opt.cmdheight = 1

vim.opt.tabstop = 2
vim.opt.shiftwidth = 2
vim.opt.expandtab = true
vim.opt.softtabstop = 2

vim.opt.foldcolumn = "0"
vim.opt.foldenable = true
vim.opt.foldlevel = 99
vim.opt.foldmethod = "indent"
vim.opt.foldnestmax = 1
vim.opt.termguicolors = true
vim.opt.colorcolumn = "80"
