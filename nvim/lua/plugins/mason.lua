local options = {
  ui = {
    icons = {
      package_installed = " ",
      package_pending = " ",
      package_uninstalled = " ",
    },
  },
}

require("mason").setup(options)

-- Debug adapters used by plugins.dap and nvim-dap-python. mason-lspconfig
-- only handles language servers, so install these directly.
local registry = require("mason-registry")
registry.refresh(function()
  for _, name in ipairs({ "debugpy", "codelldb" }) do
    local ok, pkg = pcall(registry.get_package, name)
    if ok and not pkg:is_installed() then
      pkg:install()
    end
  end
end)
