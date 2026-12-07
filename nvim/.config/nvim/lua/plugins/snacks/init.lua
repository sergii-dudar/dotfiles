--[[
    { "<leader>si", function() Snacks.picker.icons() end, desc = "Icons" },
    { "<leader>:", function() Snacks.picker.command_history() end, desc = "Command History" },
    { '<leader>s"', function() Snacks.picker.registers() end, desc = "Registers" },
    { '<leader>s/', function() Snacks.picker.search_history() end, desc = "Search History" },
    { "<leader>su", function() Snacks.picker.undo() end, desc = "Undotree" },
    { "<leader>sR", function() Snacks.picker.resume() end, desc = "Resume" },

    { "<leader>fc", LazyVim.pick.config_files(), desc = "Find Config File" },
    { "<leader>sp", function() Snacks.picker.lazy() end, desc = "Search for Plugin Spec" },
    { "<leader>sb", function() Snacks.picker.lines() end, desc = "Buffer Lines" },
    { "<leader>sw", LazyVim.pick("grep_word"), desc = "Visual selection or word (Root Dir)", mode = { "n", "x" } },
    { "<leader>sW", LazyVim.pick("grep_word", { root = false }), desc = "Visual selection or word (cwd)", mode = { "n", "x" } },
    map("n", "<leader>gb", function() Snacks.picker.git_log_line() end, { desc = "Git Blame Line" })
]]

--[[ vim.api.nvim_create_user_command("Search", function(opts)
    if opts.args == "" then
        vim.notify("Usage: Search <path>", vim.log.levels.ERROR)
        return
    end
    local path = opts.args
    vim.notify("Searching in: " .. path)
    Snacks.picker.grep({ cwd = path, title = path })
end, { nargs = "?" }) ]]

local picker_util = require("utils.snacks-pickers-util")

return {
    {
        "folke/snacks.nvim",
        opts = function(_, opts)
            -- vim.schedule(function()
            --     vim.api.nvim_set_hl(0, "SnacksPickerPathHidden", { link = "SnacksPickerPathNormal" })
            -- end)
            -- reference-style markdown images + jdtls javadoc diagrams (queries/markdown_inline/images.scm helpers)
            require("plugins.snacks.configs.image-refs").setup()
            local pickers = require("plugins.snacks.configs.pickers")
            local dashboards = require("plugins.snacks.configs.dashboards")
            return vim.tbl_deep_extend("force", opts or {}, {
                zen = {
                    win = { style = "zen", width = 0.85 },
                },
                picker = pickers.picker,
                explorer = pickers.explorer,
                image = {
                    -- only in kitty and ghostty (also under tmux); off in wezterm/alacritty/foot, where images are
                    -- broken or there is no kitty graphics (empty image floats). See configs/image-terminal.lua.
                    -- enabled = require("plugins.snacks.configs.image-terminal").supports_images(),
                    enabled = true,
                    -- force = true,
                    debug = { request = false, convert = false, placement = false },
                    math = { enabled = true },
                    doc = {
                        enabled = true,
                        inline = true,
                        float = true,
                        max_width = 80,
                        max_height = 40,
                    },
                    -- doc = { enabled = true, inline = true, float = false },
                },
                scroll = { enabled = false },
                bigfile = { enabled = true },
                dashboard = dashboards.default,
                indent = { enabled = true },
                input = { enabled = true },
                styles = {
                    input = {
                        position = "float", -- "float"|"bottom"|"top"|"left"|"right"|"current"
                        width = 40,
                        -- position near to renamed item
                        relative = "cursor", -- 'cursor'|'editor'|'laststatus'|'mouse'|'tabline'|'win'
                        row = -3, -- Row of the window. Use <1 for relative row. (default: center)
                        col = 0, -- Column of the window. Use <1 for relative column. (default: center)
                    },
                    -- no transparency (snacks default: winblend = 5): in a window with winblend Neovim sets an
                    -- underline colour itself, and for a highlight group without guisp that colour is pure red
                    -- (seen on "[nvim-treesitter/...]: ..." messages, which Markdown shows as underlined links)
                    notification = {
                        wo = { winblend = 0 },
                    },
                },
                notifier = {
                    enabled = true,
                },
                quickfile = { enabled = true },
                statuscolumn = { enabled = true },
                words = { enabled = true },
                scratch = {
                    enabled = true,
                    win = {
                        width = 0.7,
                        height = 0.9,
                    },
                    -- unique key for the scratch file is based on:
                    -- * name
                    -- * ft
                    -- * vim.v.count1 (useful for keymaps)
                    -- * cwd (optional)
                    -- * branch (optional)
                    filekey = {
                        id = nil, ---@type string? unique id used instead of name for the filename hash
                        cwd = true, -- use current working directory
                        branch = false, -- use current branch name
                        count = false, -- use vim.v.count1
                    },
                },
                lazygit = {
                    enabled = true,
                    win = {
                        style = "lazygit",
                        width = 0, -- 0.6,
                        height = 0, -- 0.6,
                    },
                },
            })
        end,
        -- stylua: ignore
        keys = {
            -- { "<leader>S", desc = "Scratch ..." },
            -- { "<leader>SS", function() Snacks.scratch() end, desc = "Toggle Scratch Buffer" },
            { "<leader>S", function() Snacks.scratch() end, desc = "Toggle Scratch Buffer", },
            { "<leader>fs", function() Snacks.scratch.select() end, desc = "Select Scratch Buffer", },
            -- explorer
            { '<leader>"', function() Snacks.explorer({ cwd = LazyVim.root() }) end, desc = "Explorer Snacks (root dir)", },
            { "<leader>'", function() Snacks.explorer() end, desc = "Explorer Snacks (cwd)", },
            -- { "<leader>;", function() Snacks.picker.smart() end, desc = "Smart Picker (Snacks)", },
            -- pickets
            { "<leader>.", picker_util.open_buffers_or_recent_or_files, desc = "Buffers" },
            { "<leader>,", LazyVim.pick("files", { root = false }), desc = "Find Files (cwd)" },
            { "<leader>/", LazyVim.pick("live_grep", { root = false }), desc = "Grep (cwd)" },
            -- { "<leader>m", LazyVim.pick("oldfiles", { cwd = vim.uv.cwd() }), desc = "Recent (cwd)" },
            -- { "<leader><space>", LazyVim.pick("oldfiles", { cwd = vim.uv.cwd() }), desc = "Recent (cwd)" },
            --{ "<leader>fR", function() Snacks.picker.recent({ filter = { cwd = true }}) end, desc = "Recent (cwd)" },
            { "<leader>m", function() Snacks.picker.recent({ filter = { cwd = true }}) end, desc = "Recent (cwd)" },
            -- { "<leader><space>", function() require("snipe").open_buffer_menu() end, desc = "Open Snipe buffer menu" },
            { "<leader><space>", picker_util.open_buffers_or_recent_or_files, desc = "Buffers" },
            { "<leader>sy", function() Snacks.picker.cliphist() end, desc = "Search Yanks (cliphist)", },
            -- jumps, newest first, only the latest jump of every file
            { "<leader>sJ", function() Snacks.picker.jumps({ transform = "unique_file", title = "Jumps (one per file)" }) end, desc = "Jumps (one per file)", },
            -- { "<leader>dps", function() Snacks.profiler.scratch() end, desc = "Profiler Scratch Buffer", },
            -- replace `Snacks.picker.buffers()` to snipe - simpler for me, and need less actions to buffer navigation and managing
            -- { "<leader>ghb", function() Snacks.git.blame_line() end, desc = "Blame Line (Snacks)" },
            { "<leader>fz", function() Snacks.picker.zoxide() end, desc = "Zoxide find", },
            { "<leader>fd", function() require("plugins.snacks.configs.find-dir").pick() end, desc = "Find Directories" },
            -- working exploring helpers:
            { "<leader>g,", LazyVim.pick("files", { root = false, cwd = "~/serhii.home/work/git.work.payments.all" }), desc = "Find File (Working all)" },
            { "<leader>g/", LazyVim.pick("live_grep", { root = false, cwd = "~/serhii.home/work/git.work.payments.all" }), desc = "Grep (Working all)" },
            -- { "<leader>g.", function() Snacks.picker.files({ cwd = "~/serhii.home/work/git.work.payments.all" }) end, desc = "Find File (Working all)" },
            -- { "<leader>g/", function() Snacks.picker.grep({ cwd = "~/serhii.home/work/git.work.payments.all" }) end, desc = "Grep (Working all)" },

            { "<leader>fp", function() require("plugins.snacks.configs.file-path-picker").pick({ mode = "n", picker = 'explorer' }) end, desc = "[F]ind File [P]ath (copy or paste)" },
            { "<leader>fp", ":<C-u>lua require('plugins.snacks.configs.file-path-picker').pick({ mode = 'v', picker = 'explorer' })<CR>", desc = "[F]ind File [P]ath (copy or v paste)", mode = "x" },
        },
    },
}
