local options = {
  flavour = "macchiato", -- latte, frappe, macchiato, mocha
  background = { -- :h background
      light = "latte",
      dark = "macchiato",
  },
  transparent_background = true,
  compile_path = vim.fn.stdpath "cache" .. "/catppuccin",
  integrations = {
    dap = true,
    dap_ui = true,
    cmp = true,
    leap = true,
  },
  -- A function, so the colors are those of the active flavour. A palette
  -- fetched before setup() is always Mocha.
  custom_highlights = function(colors) return {
    Comment = { fg = colors.surface2, style = { "italic" } }, -- just comments
    Constant = { fg = colors.peach }, -- (preferred) any constant
    String = { fg = colors.yellow, style = { "italic", "bold" } }, -- a string constant: "this is a string"
    Character = { fg = colors.teal }, --  a character constant: 'c', '\n'
    Number = { fg = colors.maroon }, --   a number constant: 234, 0xff
    Float = { fg = colors.maroon }, --    a floating point constant: 2.3e10
    Boolean = { fg = colors.maroon }, --  a boolean constant: TRUE, false
    Identifier = { fg = colors.text }, -- (preferred) any variable name
    Function = { fg = colors.green }, -- function name (also: methods for classes)
    Statement = { fg = colors.mauve }, -- (preferred) any statement
    Conditional = { fg = colors.red }, --  if, then, else, endif, switch, etcp.
    Repeat = { fg = colors.red }, --   for, do, while, etcp.
    Label = { fg = colors.peach }, --    case, default, etcp.
    Operator = { fg = colors.text }, -- "sizeof", "+", "*", etcp.
    Keyword = { fg = colors.pink }, --  any other keyword
    PreProc = { fg = colors.peach }, -- (preferred) generic Preprocessor
    Include = { fg = colors.green }, --  preprocessor #include
    StorageClass = { fg = colors.yellow }, -- static, register, volatile, etcp.
    Structure = { fg = colors.yellow }, --  struct, union, enum, etcp.
    Typedef = { fg = colors.yellow }, --  A typedef
    Special = { fg = colors.peach }, -- (preferred) any special symbol
    Type = { fg = colors.teal }, -- (preferred) int, long, char, etcp.
    ["@keyword.import"] = { fg = colors.peach, style = { "italic" } },
    ["@variable.member"] = { fg = colors.blue }, -- For fields.
    ["@property"] = { fg = colors.blue }, -- Same as @variable.member.
    ["@constant.builtin"] = { fg = colors.maroon }, -- For constants
    ["@variable.parameter"] = { fg = colors.text, style = { "italic" } }, -- For parameters of a function.
    ["@operator"] = { fg = colors.text },
    ["@keyword.function"] = { fg = colors.peach }, -- For keywords used to define a fuction.
    ["@keyword"] = { fg = colors.peach }, -- For keywords that don't fall in previous categories.
    ["@keyword.return"] = { fg = colors.peach },
    ["@type"] = { fg = colors.teal }, -- For types.
    ["@type.builtin"] = { fg = colors.teal, style = { "italic" } }, -- For builtin types.
    ["@variable.builtin"] = { fg = colors.red }, -- Variable names that are defined by the languages, like this or self.
    ["@function.builtin"] = { fg = colors.green }, -- For function (calls and definitions).
    ["@function"] = { fg = colors.green }, -- For method calls and definitions.
    ["@string"] = { fg = colors.yellow, style = { "italic" } }, -- For strings.
    BufferLineSeparator = { fg = colors.peach, bg = "NONE" },
    BufferLineBufferVisible = { fg = colors.surface1, bg = "NONE" },
    BufferLineBufferSelected = { fg = colors.text, bg = "NONE", style = { "bold", "italic" } }, -- current
    BufferLineIndicatorSelected = { fg = colors.peach, bg = "NONE" },
  } end,
}

require("catppuccin").setup(options)

vim.cmd [[colorscheme catppuccin]]
