local constants = require("utils.constants")
local window_util = require("utils.nvim.window-util")
-- local overseer_group = vim.api.nvim_create_augroup("myOverseerGroup", { clear = true })

_G.task = {}
-- The test types (former task.test_type) and the last test state (former task.last_test) are in poly-test.nvim
-- (`require("poly-test").test_type`).
task.run_type = {
    --- @enum task.run_type
    RUN = 0,
    TEST = 1,
}
task.last_run = {
    path = nil,
    is_debug = false,
}

return {
    {
        "stevearc/overseer.nvim",
        dependencies = { "nvim-neotest/nvim-nio" },
        cmd = {
            "OverseerOpen",
            "OverseerClose",
            "OverseerToggle",
            "OverseerRun",
            "OverseerTaskAction",
        },
        opts = {
            output = {
                use_terminal = false,
            },
            task_list = {
                max_width = 2,
                min_width = 2,
                max_height = constants.output.height_rows, --0.45,
                min_height = constants.output.height_rows, --0.45,
                render = function(task)
                    local render = require("overseer.render")
                    return {
                        render.status_and_name(task),
                    }
                end,
            },
        },
        -- stylua: ignore
        keys = {
            -- code runners
            { "<leader>rr", function() require("plugins.overseer.overseer-util").run_current() end, desc = "Run Current", },
            { "<leader>rd", function() require("plugins.overseer.overseer-util").debug_current() end, desc = "Debug Current", },
            { "<leader>rl", function() require("plugins.overseer.overseer-util").restart_last() end, desc = "Re-Run Last" },
            { "<leader>rD", function() vim.notify("Not implemented", vim.log.levels.WARN) end, desc = "Toggle Debug of Last Run Cmd", },
            { "<leader>rr", function() Snacks.debug.run() end, desc = "Run Selected Lua", mode = "v", },
            { "<leader>ro", function() window_util.overseer_open() end, desc = "Task list" },
            { "<leader>rt", "<cmd>OverseerTaskAction<cr>", desc = "Task action" },
            { "<leader>rs", function() require("plugins.overseer.overseer-util").stop_all() end, desc = "Stop All" },
            -- test runners: poly-test.nvim (plugins/editor/own/poly-test.lua)
        },
        config = function(_, opts)
            local overseer = require("overseer")
            overseer.setup(opts)
            overseer.enable_dap()
            local compile_current = require("plugins.overseer.tasks.compile_current")
            local run_current = require("plugins.overseer.tasks.run_current")
            local debug_current = require("plugins.overseer.tasks.debug_current")
            overseer.register_template(compile_current.build_taks())
            overseer.register_template(run_current.build_taks())
            overseer.register_template(debug_current.build_taks())

            -- Map 'q' to close overseer task output windows
            vim.api.nvim_create_autocmd("FileType", {
                pattern = { "OverseerList", "OverseerOutput" },
                -- pattern = { "OverseerOutput" },
                callback = function(event)
                    -- vim.keymap.set("n", "q", "<cmd>OverseerClose<cr>", { buf = event.buf, silent = true })
                    vim.keymap.set("n", "q", function()
                        vim.cmd("OverseerClose")
                        require("reef.window").restore_position()
                        -- require("utils.buffer-util").focus_right_if_neotree()
                    end, { buf = event.buf, silent = true })

                    -- apply log-highlight.nvim to output buffer
                    -- vim.cmd("source " .. LazyVim.get_plugin_path("log-highlight.nvim") .. "/syntax/log.vim")
                    vim.cmd("runtime! syntax/log.vim")
                    -- vim.cmd("runtime! after/syntax/log.vim")
                end,
            })
        end,
    },
    {
        "folke/which-key.nvim",
        optional = true,
        opts = {
            spec = {
                { "<leader>r", group = "+code runner" },
                { "<leader>t", group = "+tests runner" },
            },
        },
    },
}
