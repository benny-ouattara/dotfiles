vim.g.mapleader = " "
vim.g.maplocalleader = " "

local opts = { silent = true, noremap = true }

-- Delete/change up to next )
vim.keymap.set("n", "d)", "d])")
vim.keymap.set("n", "c)", "c])")

-- Save and quit
vim.keymap.set("n", "s", ":w<CR>", opts)
vim.keymap.set("n", "Q", ":qa<CR>", opts)
vim.keymap.set("n", "<leader>x", ':bd<CR>', opts)

-- Window Movement
vim.keymap.set("n", "<C-Left>", "<C-w>h", opts)
vim.keymap.set("n", "<C-Down>", "<C-w>j", opts)
vim.keymap.set("n", "<C-Up>", "<C-w>k", opts)
vim.keymap.set("n", "<C-Right>", "<C-w>l", opts)

-- Telescope
vim.keymap.set("n", "<leader>/", "<cmd>Telescope live_grep<CR>", opts)
vim.keymap.set("n", "<leader><leader>", "<cmd>Telescope find_files<CR>", opts)
vim.keymap.set("n", "<leader>,", "<cmd>Telescope buffers<CR>", opts)

-- Bufferline. Tab and Ctrl+i are the same key to a plain terminal; mapping
-- <C-i> to itself keeps jump-forward where the terminal can tell them apart.
vim.keymap.set("n", "<C-i>", "<C-i>", opts)
vim.keymap.set("n", "<TAB>", ":BufferLineCycleNext<CR>", opts)
vim.keymap.set("n", "<S-TAB>", ":BufferLineCyclePrev<CR>", opts)

-- Leap (<Plug> keys need remap to expand)
local plug = { remap = true, silent = true }
vim.keymap.set({ "n", "x", "o" }, "f", "<Plug>(leap-forward)", plug)
vim.keymap.set({ "n", "x", "o" }, "F", "<Plug>(leap-backward)", plug)
vim.keymap.set({ "n", "x", "o" }, "gs", "<Plug>(leap-from-window)", plug)

-- nvim-spider (w,e,b replacement)
vim.keymap.set({"n", "o", "x"}, "w", "<cmd>lua require('spider').motion('w')<CR>", opts)
vim.keymap.set({"n", "o", "x"}, "e", "<cmd>lua require('spider').motion('e')<CR>", opts)
vim.keymap.set({"n", "o", "x"}, "b", "<cmd>lua require('spider').motion('b')<CR>", opts)
vim.keymap.set({"n", "o", "x"}, "ge", "<cmd>lua require('spider').motion('ge')<CR>", opts)

-- Comment (built-in gc/gcc operators)
vim.keymap.set("n", "<leader>c", "gcc", { remap = true, silent = true })
vim.keymap.set("x", "<leader>c", "gc", { remap = true, silent = true })

-- EasyAlign
vim.keymap.set("v", "<leader>a", ":EasyAlign<CR>", opts)

-- LSP
vim.keymap.set("n", "gD", function() vim.lsp.buf.declaration() end, opts)
vim.keymap.set("n", "gd", function() vim.lsp.buf.definition() end, opts)
vim.keymap.set("n", "ga", function() vim.lsp.buf.code_action() end, opts)
vim.keymap.set("n", "<leader>f", function() vim.lsp.buf.format { async = false } end, opts)
vim.keymap.set("n", "<leader>k", function() vim.diagnostic.open_float({scope="line"}) end, opts)

-- Dap, all under <leader>d. Ctrl+o / Ctrl+c / Ctrl+s are left alone: Ctrl+o
-- is jump-back.
vim.keymap.set("n", "<leader>dc", function() require"dap".continue() end, opts)
vim.keymap.set("n", "<leader>di", function() require"dap".step_into() end, opts)
vim.keymap.set("n", "<leader>do", function() require"dap".step_over() end, opts)
vim.keymap.set("n", "<leader>dO", function() require"dap".step_out() end, opts)
vim.keymap.set("n", "<leader>db", function() require"dap".toggle_breakpoint() end, opts)
vim.keymap.set("n", "<leader>du", function() require"dapui".toggle({ reset = true }) end, opts)
vim.keymap.set("n", "<leader>de", function() require("dapui").eval() end, opts)
vim.keymap.set("n", "<leader>dt", function() require"dap".terminate() end, opts)
vim.keymap.set("n", "<leader>dq", function() require"dap".close() end, opts)

-- Trailblazer: m drops a mark, the rest is under <leader>m. (These used to
-- be <Esc>-prefixed, which fired on Esc followed by an ordinary motion.)
vim.keymap.set("n", "m", function() require("plugins.trailblazer").new_mark() end, opts)
vim.keymap.set("n", "<C-l>", function() require("trailblazer").peek_move_previous_up() end, opts)
vim.keymap.set("n", "<C-k>", function() require("trailblazer").peek_move_next_down() end, opts)
vim.keymap.set("n", "<leader>mc", function() require("trailblazer").move_to_trail_mark_cursor() end, opts)
vim.keymap.set("n", "<leader>mb", function() require("trailblazer").track_back() end, opts)
vim.keymap.set("n", "<leader>ml", function() require("plugins.trailblazer").load_session() end, opts)
vim.keymap.set("n", "<leader>ms", function() require("plugins.trailblazer").save_all_sessions() end, opts)
vim.keymap.set("n", "<leader>mD", function() require("plugins.trailblazer").delete_all_marks() end, opts)
vim.keymap.set("n", "<leader>md", function() require("trailblazer").delete_trail_mark_stack(nil, false) end, opts)
vim.keymap.set("n", "<leader>ma", function() require("plugins.trailblazer").add_stack() end, opts)
vim.keymap.set("n", "<leader>mp", function() require("trailblazer").switch_to_previous_trail_mark_stack(nil, false) end, opts)
vim.keymap.set("n", "<leader>mn", function() require("trailblazer").switch_to_next_trail_mark_stack(nil, false) end, opts)
