-- nvim-treesitter `main` installs parsers and ships queries; enabling features
-- is Neovim's job, so highlighting has to be turned on per buffer.
local languages = {
  "bash", "c", "clojure", "cpp", "diff", "gitcommit", "json", "lua",
  "markdown", "markdown_inline", "nix", "python", "scala", "toml", "vim",
  "vimdoc", "yaml",
}

require("nvim-treesitter").install(languages)

-- Any filetype: start() fails harmlessly when there is no parser for it, so
-- this covers everything installed without keeping a second list in sync
-- (filetype and parser names differ, e.g. sh -> bash).
vim.api.nvim_create_autocmd("FileType", {
  callback = function()
    pcall(vim.treesitter.start)
  end,
})
