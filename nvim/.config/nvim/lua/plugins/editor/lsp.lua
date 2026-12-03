-- disable lsp right bottom message spam about lsp progress\status
-- but maybe useful in case debugging, then comment next handlers:
-- vim.lsp.handlers['language/status'] = function(_, result)
-- end
-- Off since 2026-12-03: the empty handler also stopped Neovim's own bookkeeping (LspProgress autocmd,
-- vim.lsp.status()) for every server and plugin. The message spam is switched off where it is shown instead:
-- `lsp.progress.enabled = false` in plugins/ui/noice.lua.
-- vim.lsp.handlers["$/progress"] = function(_, result, ctx) end
-- vim.lsp.handlers['textDocument/inlayHint'] = function() end
-- local originalHint = vim.lsp.handlers['textDocument/inlayHint'] = function() end

-- Neovim maps a buffer-local `K` to vim.lsp.buf.hover when a server attaches and no `K` mapping exists yet.
-- The global `K` (8 lines up, config/keymaps.lua) is only set on VeryLazy, so a server that attaches earlier
-- (session restore at UiEnter) would win that race and shadow it for the buffer. Remove the default again;
-- hover lives on <leader>k.
vim.api.nvim_create_autocmd("LspAttach", {
    group = vim.api.nvim_create_augroup("lsp_drop_default_hover_k", { clear = true }),
    callback = function(ev)
        -- scheduled: the default is set around the LspAttach event, order not guaranteed
        vim.schedule(function()
            if not vim.api.nvim_buf_is_valid(ev.buf) then
                return
            end
            vim.api.nvim_buf_call(ev.buf, function()
                local map = vim.fn.maparg("K", "n", false, true)
                -- the default is an anonymous wrapper, recognisable only by its description
                if map.buffer == 1 and map.desc == "vim.lsp.buf.hover()" then
                    pcall(vim.keymap.del, "n", "K", { buffer = ev.buf })
                end
            end)
        end)
    end,
})

vim.diagnostic.config({
    float = { border = "rounded" },
})

-- Per-language LSP handlers (e.g. jdtls diagnostic/hover post-processing) are
-- installed only for the active project language; languages that register none
require("utils.lang.lsp-lang-handlers-resolver").setup()

return {
    {
        "neovim/nvim-lspconfig",
        dependencies = {
            "aznhe21/actions-preview.nvim",
        },
        opts = {
            inlay_hints = {
                enabled = true,
                -- exclude = { "java" }, -- filetypes for which you don't want to enable inlay hints
            },
            diagnostics = { virtual_text = false }, -- disable to use tiny-inline-diagnostic.nvim instead
            servers = {
                ["*"] = {
                    -- stylua: ignore
                    keys = {
                        { "K", false },
                        { "<C-k>", false, mode = "i" }, -- disable if favor of blink.cmp
                        { "<leader>cc", false }, -- disable code lens in favor of main languages configs
                        { "gd", function() require("utils.lang.lsp-navigation").definition() end, desc = "Goto Definition", has = "definition" },
                        { "gD", function() require("utils.lang.lsp-navigation").declaration() end, desc = "Goto Declaration" },
                        { "gr", function() require("utils.lang.lsp-navigation").references() end, desc = "References (+@Mapping)", nowait = true },
                        -- { "<leader>k", function() return vim.lsp.buf.hover() end, desc = "Hover", },
                        { "<leader>k", function()
                            if vim.bo.filetype == "http" then
                                vim.lsp.buf.hover({ border = "rounded" })
                            else
                                require("pretty_hover").hover()
                            end
                        end, desc = "Pretty hover" },
                        -- override default preveiw mapping
                        -- { "<leader>ca", function() require("actions-preview").code_actions() end, desc = "Code Action (With Preview)", mode = { "n", "x" }, has = "codeAction", },
                        { "]]", function() Snacks.words.jump(vim.v.count1, true)
                            vim.cmd("normal! zz") end, has = "documentHighlight", desc = "Next Reference" },
                        { "[[", function() Snacks.words.jump(-vim.v.count1, true)
                            vim.cmd("normal! zz") end, has = "documentHighlight", desc = "Prev Reference" },
                        -- { "<a-n>", function() Snacks.words.jump(vim.v.count1, true) end, has = "documentHighlight", desc = "Next Reference" },
                        -- { "<a-p>", function() Snacks.words.jump(-vim.v.count1, true) end, has = "documentHighlight", desc = "Prev Reference" },
                    },
                },
            },
        },
    },
    {
        "rmagatti/goto-preview",
        event = "BufEnter",
        dependencies = { "folke/which-key.nvim", "rmagatti/logger.nvim" },
        config = function()
            require("goto-preview").setup({
                width = 120, -- Width of the floating window
                height = 25, -- Height of the floating window
                -- border = { "╭", "─", "╮", "│", "╯", "─", "╰", "│" },
                -- border = { "↖", "─", "┐", "│", "┘", "─", "└", "│" },
                border = { "┏", "━", "┓", "┃", "┛", "━", "┗", "┃" },
                default_mappings = false,
                preview_window_title = { enable = false },
                references = { -- Configure the telescope UI for slowing the references cycling window.
                    provider = "snacks", -- telescope|fzf_lua|snacks|mini_pick|default
                    -- telescope = require("telescope.themes").get_dropdown({ hide_preview = false }),
                },
                post_open_hook = function(buffer, window)
                    --vim.api.nvim_buf_set_keymap(0, "n", "q", ":q<CR>", { noremap = true, silent = true })
                    vim.api.nvim_buf_set_keymap(0, "n", "q", ":bdelete<CR>", { noremap = true, silent = true })
                end,
                --[[post_close_hook = function(buffer, window)
                    --vim.api.nvim_buf_delete(buffer, {})
                    vim.notify('deleted' .. buffer)
                end]]
            })

            local preview = require("goto-preview")
            local wk = require("which-key")
            wk.add({
                {
                    mode = { "n" },
                    { "<leader>p", group = "LPS [P]review" },
                    { "<leader>pd", preview.goto_preview_definition, desc = "Preview [d]efinition" },
                    { "<leader>pt", preview.goto_preview_type_definition, desc = "Preview [t]ype definition" },
                    { "<leader>pi", preview.goto_preview_implementation, desc = "Preview [i]implementation" },
                    { "<leader>pD", preview.goto_preview_declaration, desc = "Preview [D]declaration" },
                    { "<leader>pr", preview.goto_preview_references, desc = "Preview [r]references" },
                    { "<leader>pP", preview.close_all_win, desc = "close all preview windows" },
                },
            })
        end,
    },
    -- A Neovim plugin for displaying inline diagnostic messages with customizable styles and icons.
    {
        "rachartier/tiny-inline-diagnostic.nvim",
        event = "VeryLazy",
        priority = 1000,
        -- stylua: ignore
        keys = {
            { "<leader>xdt", "<cmd>TinyInlineDiag toggle<cr>", { desc = "[D]iagnostics [T]oggle" } }
        },
        opts = {
            preset = "modern", -- Available: "modern", "classic", "minimal", "powerline", "ghost", "simple", "nonerdfont", "amongus"
            transparent_bg = false,
            -- hi = {
            --     error = "DiagnosticError", -- Highlight for error diagnostics
            --     warn = "DiagnosticWarn", -- Highlight for warning diagnostics
            --     info = "DiagnosticInfo", -- Highlight for info diagnostics
            --     hint = "DiagnosticHint", -- Highlight for hint diagnostics
            --     arrow = "NonText", -- Highlight for the arrow pointing to diagnostic
            --     background = "CursorLine", -- Background highlight for diagnostics
            --     mixing_color = "Normal", -- Color to blend background with (or "None")
            -- },
            options = {
                use_icons_from_diagnostic = false,
                multilines = {
                    enabled = true, -- Enable support for multiline diagnostic messages
                    always_show = true, -- Always show messages on all lines of multiline diagnostics
                    trim_whitespaces = false, -- Remove leading/trailing whitespace from each line
                },
                show_source = { -- Display the source of diagnostics (e.g., "lua_ls", "pyright")
                    enabled = true, -- Enable showing source names
                    if_many = true, -- Only show source if multiple sources exist for the same diagnostic
                },
                -- Only show diagnostics when the cursor is directly over them, no fallback to line diagnostics
                show_diags_only_under_cursor = false,
            },
        },
    },
    -- Nvim plugin for nvim-lspconfig: stop idle servers & restart upon focus; keep your RAM usage low
    -- {
    --     "hinell/lsp-timeout.nvim",
    --     dependencies = { "neovim/nvim-lspconfig" },
    -- },
    -- LSP diagnostics in virtual text at the top right of your screen
    -- {
    --     "dgagn/diagflow.nvim",
    --     -- event = 'LspAttach', This is what I use personnally and it works great
    --     opts = {
    --         show_borders = true,
    --     },
    --     config = function()
    --         require("diagflow").setup()
    --     end,
    -- },
    -- A small Neovim plugin for previewing definitions using floating windows.
    --{
    --    "ray-x/lsp_signature.nvim",
    --    event = "VeryLazy",
    --    opts = {},
    --    config = function(_, opts)
    --        require('lsp_signature').setup(opts)
    --    end
    --},
    --    -- teswt
    -- Show diagnostics and lsp info inside a custom window
    -- {
    --     "soulis-1256/eagle.nvim",
    --     config = function()
    --         require("eagle").setup({
    --             keyboard_mode = true,
    --         })
    --         vim.keymap.set("n", "<Tab>", ":EagleWin<CR>", { noremap = true, silent = true })
    --     end,
    -- },
    -- Fully customizable previewer for LSP code actions.
    -- {
    --     "aznhe21/actions-preview.nvim",
    --     config = function()
    --         require("actions-preview").setup({
    --             highlight_command = {
    --                 require("actions-preview.highlight").delta(),
    --                 -- require("actions-preview.highlight").diff_so_fancy(),
    --                 -- require("actions-preview.highlight").diff_highlight(),
    --             },
    --             backend = { "snacks" },
    --             snacks = {
    --                 layout = {
    --                     preset = function()
    --                         return vim.o.columns >= 120 and "custom_horizontal" or "custom_vertical"
    --                     end,
    --                 },
    --             },
    --         })
    --     end,
    -- },
}
