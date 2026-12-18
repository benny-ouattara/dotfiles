-- Nvim 0.11+ owns LSP configuration: nvim-lspconfig now only ships `lsp/<name>.lua`
-- definitions, and mason-lspconfig calls vim.lsp.enable() for what's installed.
-- Server-specific overrides go through vim.lsp.config().

vim.lsp.config("*", {
  capabilities = require("cmp_nvim_lsp").default_capabilities(),
})

-- Servers that come from the system (Nix) rather than Mason. Enable only
-- those that are on PATH, so a machine without one stays quiet.
-- clojure_lsp is left out on purpose: it needs ~1.7 GB and 20-50 s per start
-- on jazacash, too much for an 8 GB machine.
for server, binary in pairs({ metals = "metals", nil_ls = "nil" }) do
  if vim.fn.executable(binary) == 1 then
    vim.lsp.enable(server)
  end
end

vim.lsp.config("lua_ls", {
  settings = {
    Lua = {
      diagnostics = {
        globals = { "vim" },
      },
    },
  },
})
