local dap = require('dap')

-- codelldb is installed by Mason (see plugins.mason); it works on Intel and
-- Apple Silicon without a Homebrew LLVM.
dap.adapters.codelldb = {
  type = 'server',
  port = '${port}',
  executable = {
    command = vim.fn.stdpath("data") .. "/mason/bin/codelldb",
    args = { '--port', '${port}' },
  },
}

dap.configurations.c = {
  {
    name = "Launch",
    type = "codelldb",
    request = "launch",
    program = function()
      local cwd = vim.fn.getcwd()
      return cwd .. '/bin/debug'
    end,
    cwd = '${workspaceFolder}',
    stopOnEntry = false,
    args = {},
  },
}

dap.configurations.cpp = dap.configurations.c
dap.configurations.objc = dap.configurations.c
dap.configurations.rust = dap.configurations.cpp
