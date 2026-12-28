return {
    -- toggle words under the cursor to their counterpart (e.g., true → false, public → protected → private).
    {
        "leblocks/toggle.nvim",
        -- stylua: ignore
        keys = {
            { "<C-]>", mode = { "n", "x" }, function() require('toggle').toggle() end, desc = "Toggle word", },
        },
        opts = {
            -- Include built-in toggle pairs (default: true)
            defaults = true,

            -- Restore cursor position after toggling a word (default: true)
            keep_cursor_position = true,

            -- Additional toggle pairs (merged with defaults)
            mappings = {
                { "yes", "no" },
                { "foo", "bar", "baz" }, -- cycles: foo → bar → baz → foo
            },
        },
    },
    --{ "mg979/vim-visual-multi" },
    {
        -- "norcalli/nvim-colorizer.lua",
        "catgoose/nvim-colorizer.lua", -- fork with support of AARRGGBB and another color formats
        event = { "BufReadPre", "BufNewFile" }, -- the README's lazy.nvim spec loads it on BufReadPre
        opts = {
            options = {
                parsers = {
                    hex = {
                        rrggbbaa = true, -- #RRGGBBAA hex codes
                        aarrggbb = true, -- 0xAARRGGBB hex codes
                    },
                },
            },
        },
    },
    -- PlantUML viewer for Neovim
    {
        "charlesnicholson/plantuml.nvim",
        ft = "plantuml", -- its plugin/ file handles a buffer that is already open when it loads
        opts = {
            auto_start = false,
            plantuml_server_url = "http://127.0.0.1:8098", -- local `plantuml --http-server`, started by :PlantumlRun
        },
        config = function(_, opts)
            require("plantuml").setup(opts)
            -- Render via SVG instead of the plugin's hardcoded PNG endpoint, so
            -- diagrams stay crisp when zoomed in the browser.
            local encoder = require("plantuml.encoder")
            local png_encode = encoder.encode
            encoder.encode = function(text, server_url)
                return (png_encode(text, server_url):gsub("/png/", "/svg/", 1))
            end
            -- Replace the viewer's binary fit/100% zoom with continuous zoom
            -- that survives live updates.
            require("modules.plantuml.viewer-zoom").setup()
        end,
    },
    -- search/replace in multiple files
    {
        "MagicDuck/grug-far.nvim",
        opts = {
            headerMaxWidth = 80,
            engines = {
                ripgrep = {
                    extraArgs = "--hidden",
                },
            },
        },
    },
    {
        "fei6409/log-highlight.nvim",
        opts = {
            keyword = {
                -- error = "ERROR_MSG",
                -- warning = { "WARN_X", "WARN_Y" },
                -- info = { "INFORMATION" },
                -- debug = {},
                -- pass = {},
                info = { "UETR", "iban", "status", "class", "X-Request-ID", "X-Correlation-ID" },
                warning = { "errorCode", "errorMessage" },
                error = { "Exception in thread" },
            },
        },
    },
    -- translate
    {
        "acidsugarx/babel.nvim",
        dependencies = {
            "folke/snacks.nvim",
        },
        version = "*", -- recomended for the latest tag, not main
        opts = {
            target = "uk", -- target language
            provider = "google",
            display = "float", -- "float" or "picker"
            picker = "snacks", -- "auto", "telescope", "fzf", "snacks", "mini"
            keymaps = {
                translate = "<leader>tt",
                translate_word = "<leader>tw",
            },
        },
        keys = {
            { "<leader>tt", mode = "v", desc = "Translate selection" },
            { "<leader>tw", desc = "Translate word" },
        },
    },
    {
        "hedyhli/outline.nvim",
        opts = {
            preview_window = {
                auto_preview = true,
                width = 50, -- Percentage or integer of columns
                min_width = 50, -- Minimum number of columns
                height = 80, -- Percentage or integer of lines
                min_height = 10, -- Minimum number of lines
            },
            outline_window = {
                show_relative_numbers = true,
            },
        },
    },
    {
        "folke/flash.nvim",
        event = "VeryLazy",
        keys = {
            -- LazyVim defaults (`s` jump, `S` treesitter in n/x/o) except visual-mode `s`, which belongs to
            -- substitute.nvim (see plugins/editor/substitute.lua). Flash jump therefore cannot extend a visual selection;
            -- `S` treesitter selection still works in visual mode. Remove this block to get visual `s` back.
            { "s", mode = "x", false },
        },
        opts = {
            modes = {
                char = {
                    enabled = false, -- disable in favor of `quick-scope`
                    -- jump_labels = true, # f,F,t,T...
                    -- jump = {
                    --     autojump = true,
                    -- },
                },
            },
            search = {
                enabled = true,
            },
            -- jump = {
            --     -- automatically jump when there is only one match
            --     autojump = true,
            -- },
        },
    },
    -- Keep long URLs out of your way in (Neo)Vim (livesaver for javadoc with long jdt urls)
    { "qadzek/link.vim" },
    -- {
    --     "OXY2DEV/markview.nvim",
    --     lazy = false,
    --
    --     -- Completion for `blink.cmp`
    --     dependencies = { "saghen/blink.cmp" },
    -- },
    {
        "MeanderingProgrammer/render-markdown.nvim",
        -- enabled = false, -- This plugin uses extmarks to avoid reserved space issues
        ft = { "markdown" },
        dependencies = { "nvim-treesitter/nvim-treesitter", "nvim-mini/mini.nvim" },
        opts = {
            heading = {
                -- Highlight for the heading icon and extends through the entire line.
                -- Output is evaluated by `clamp(value, context.level)`.
                backgrounds = {
                    --"RenderMarkdownH1Bg",
                    "RenderMarkdownH2Bg",
                    "RenderMarkdownH3Bg",
                    "RenderMarkdownH4Bg",
                    "RenderMarkdownH5Bg",
                    "RenderMarkdownH6Bg",
                },
                -- Highlight for the heading and sign icons.
                -- Output is evaluated using the same logic as 'backgrounds'.
                foregrounds = {
                    --"RenderMarkdownH1",
                    "RenderMarkdownH2",
                    "RenderMarkdownH3",
                    "RenderMarkdownH4",
                    "RenderMarkdownH5",
                    "RenderMarkdownH6",
                },
            },
            -- anti_conceal = {
            --     enabled = true,
            -- },
            -- Keep the cursor line rendered while reading: anti-conceal (raw cursor line) is off in
            -- normal / command-line mode. `render_modes = true` renders in every mode, so insert mode
            -- shows only the cursor line raw (instead of the whole buffer) and visual mode the selected
            -- lines.
            --
            -- -- render mode always
            -- render_modes = true,
            -- -- No rendering at all in normal mode (raw markdown everywhere)
            -- render_modes = { "c", "t" }, -- plugin default is { "n", "c", "t" }
            -- anti_conceal = {
            --     disabled_modes = { "n", "c" },
            -- },
            -- Anti-conceal only covers the plugin's own marks; the treesitter conceals (`**`, link
            -- URLs, code fences) of the cursor line are revealed by 'concealcursor', empty by default.
            -- win_options = {
            --     concealcursor = { rendered = "nc" },
            -- },
            -- A table wider than the window is drawn with wrapped cells as virtual lines (pipe_table.wrap,
            -- on by default); a virtual line cannot hold the cursor, so the plugin always shows the
            -- cursor row of such a table raw. `wrap = false` keeps that row rendered, but every row then
            -- becomes one long line that the window wraps with broken borders (tried and reverted).
            -- pipe_table = {
            --     wrap = false,
            -- },
            -- Link rendering: show only link text, hide URL, no empty space
            link = {
                enabled = true, -- Enable to properly handle links without reserved space
                -- hyperlink = "Underlined",
            },
        },
    },
    {
        "phelipetls/jsonpath.nvim",
        ft = { "json", "jsonc" },
        keys = {
            {
                "<leader>cp",
                function()
                    ---@diagnostic disable-next-line: missing-parameter
                    local path = require("jsonpath").get()
                    vim.fn.setreg("+", path)
                    vim.notify("`" .. path .. "`\n copied to clipboard", vim.log.levels.INFO)
                end,
                { desc = "copy json path", buffer = true },
            },
        },
    },
    {
        "vinnymeller/swagger-preview.nvim",
        ft = { "yaml", "yml" },
        cmd = { "SwaggerPreview", "SwaggerPreviewStop", "SwaggerPreviewToggle" },
        keys = {
            { "<leader>ot", ":SwaggerPreviewToggle<CR>", desc = "Swagger Preview" },
        },
        build = "npm i",
        config = true,
    },
    -- A Neovim plugin hiding your colorcolumn when unneeded.
    -- { -- slow on big files
    --     "m4xshen/smartcolumn.nvim",
    --     opts = {
    --         colorcolumn = "150",
    --         disabled_filetypes = { "help", "text", "markdown" },
    --         -- custom_colorcolumn = {},
    --         -- special buffers (lazy UI, overseer output/list, terminals, pickers, ...) never get a colorcolumn:
    --         -- the plugin only knows disabled_filetypes, so they get a limit no line can exceed
    --         custom_colorcolumn = function()
    --             if vim.bo.buftype ~= "" then
    --                 return "100000"
    --             end
    --             return "150"
    --         end,
    --         scope = "file",
    --         editorconfig = true,
    --     },
    --     config = function(_, opts)
    --         require("smartcolumn").setup(opts)
    --         -- a split inherits colorcolumn from the window it was opened from, and the plugin skips the
    --         -- window when the buffer's state did not change (vim.b.prev_state), so clear it here
    --         vim.api.nvim_create_autocmd({ "BufWinEnter", "TermOpen" }, {
    --             group = vim.api.nvim_create_augroup("SmartColumnSpecialBuffers", {}),
    --             callback = function(args)
    --                 if vim.bo[args.buf].buftype ~= "" and vim.api.nvim_get_current_buf() == args.buf then
    --                     vim.wo.colorcolumn = ""
    --                 end
    --             end,
    --         })
    --     end,
    -- },
    -- { "skywind3000/asyncrun.vim" },
    -- { "b0o/schemastore.nvim" }
}
