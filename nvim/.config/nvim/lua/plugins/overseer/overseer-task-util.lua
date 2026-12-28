local overseer = require("overseer")
local task_list = require("overseer.task_list")
local window_util = require("utils.nvim.window-util")

local M = {}

---@param on_success function
function M.run_compile(on_success)
    M.run_task({
        task_name = "COMPILE_CURRENT",
        on_complete = function(task, status)
            ---@diagnostic disable-next-line: undefined-field
            if status == overseer.STATUS.SUCCESS then
                vim.notify("Compilation successful.")
                on_success()
            else
                vim.notify("Compilation failed.", vim.log.levels.INFO)
                vim.cmd("Trouble diagnostics open")
                -- vim.cmd("copen") -- Open quickfix to show errors
            end
        end,
    })
end

---@class task.Options
---@field task_name? string
---@field context? table
---@field is_open_output? boolean
---@field on_complete? function
---@field env? table<string, string>

---@param opts task.Options
function M.run_task(opts)
    M.stop_all_prev_tasks()
    local task_opts = { name = opts.task_name }
    -- task_opts.env nil|table<string, string> Additional environment variables for the task
    if opts.context then
        task_opts.params = {
            context = opts.context,
        }
    end
    if opts.env and not vim.tbl_isempty(opts.env) then
        task_opts.env = opts.env
        -- dd(task_opts.env)
    end
    overseer.run_task(task_opts, function(task)
        if task then
            task:start()
            if opts.is_open_output then
                window_util.overseer_open({ enter = false })
            end
            if opts.on_complete then
                task:subscribe("on_complete", function(t, status)
                    opts.on_complete(t, status)
                end)
                -- task:subscribe("on_exit", function(t, status)
                --     vim.notify("on_exit")
                -- end)
            end
        end
    end)
end

function M.stop_all_prev_tasks()
    local tasks = overseer.list_tasks({
        status = {
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.RUNNING,
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.SUCCESS,
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.FAILURE,
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.CANCELED,
        },
        sort = task_list.sort_finished_recently,
    })
    if vim.tbl_isempty(tasks) then
        return
    end

    -- If any task is still RUNNING and a DAP session is attached, terminate
    -- the session first to avoid orphan dap state when we force-kill the JVM.
    local has_running = false
    for _, t in ipairs(tasks) do
        ---@diagnostic disable-next-line: undefined-field
        if t.status == overseer.STATUS.RUNNING then
            has_running = true
            break
        end
    end
    if has_running then
        local ok, dap = pcall(require, "dap")
        if ok and dap.session() then
            pcall(function()
                dap.terminate()
            end)
        end
    end

    for _, t in ipairs(tasks) do
        t:dispose(true) -- true = force kill
    end
end

---@param opts? task.Options
function M.run_last_task(opts)
    opts = opts or {}
    local tasks = overseer.list_tasks({
        status = {
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.SUCCESS,
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.FAILURE,
            ---@diagnostic disable-next-line: undefined-field
            overseer.STATUS.CANCELED,
        },
        sort = task_list.sort_finished_recently,
    })
    if vim.tbl_isempty(tasks) then
        vim.notify("  No last tasks found", vim.log.levels.WARN)
        return
    end
    local last_task = tasks[1]
    overseer.run_action(last_task, "restart")
    if opts.is_open_output then
        window_util.overseer_open({ enter = false })
    end
end

return M
