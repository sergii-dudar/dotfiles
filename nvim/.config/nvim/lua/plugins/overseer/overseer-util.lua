local lang_runner_resolver = require("plugins.overseer.tasks.lang-runner-resolver")
local overseer_task_util = require("plugins.overseer.overseer-task-util")
local overseer = require("overseer")
-- local task_list = require("overseer.task_list")

local M = {}

-- Forward declarations so helpers are local (not implicit globals) and
-- can still reference each other in any order.
local debug_current_internal
local restart_last_task
local write_run_info
local dap_after_session_clear

local last_run_info = {}

---@param type_resolver task.lang.Runner
---@param which "run"|"test"
---@param context? table
---@return boolean ok true when the action may proceed
local function passes_run_guard(type_resolver, which, context)
    local guard = type_resolver.run_guard
    if not guard then
        return true
    end
    ---@diagnostic disable-next-line: undefined-field
    local fn = which == "run" and guard.can_run or guard.can_test
    if not fn then
        return true
    end
    local ok, msg = fn(context)
    if not ok then
        vim.notify(msg or ("Blocked: wrong " .. which .. " context"), vim.log.levels.WARN)
        return false
    end
    return true
end

function M.run_current()
    if vim.bo.filetype == "lua" then
        Snacks.debug.run()
        return
    end
    local type_resolver = lang_runner_resolver.resolve(vim.bo.filetype)
    if not type_resolver then
        vim.notify("Runner is not configured for: " .. vim.bo.filetype, vim.log.levels.WARN)
        return
    end
    if not passes_run_guard(type_resolver, "run") then
        return
    end
    require("utils.dap-util").reset()
    if type_resolver.run_direct then
        -- In-process run (e.g. the browser live preview server), no overseer task: like dap_launch for debug.
        overseer_task_util.stop_all_prev_tasks()
        write_run_info(task.run_type.RUN, false) -- before run_direct: it also ends the previous in-process run
        type_resolver.run_direct()
        last_run_info.stop_direct = type_resolver.stop_direct
        return
    end
    overseer_task_util.run_task({
        task_name = "RUN_CURRENT",
        is_open_output = true,
        env = type_resolver.get_envs and type_resolver.get_envs(),
    })
    write_run_info(task.run_type.RUN, false)
end

function M.debug_current()
    local type_resolver = lang_runner_resolver.resolve(vim.bo.filetype)
    if not type_resolver or (not type_resolver.build_debug_cmd and not type_resolver.dap_launch) then
        vim.notify("Debug is not configured for: " .. vim.bo.filetype, vim.log.levels.WARN)
        return
    end
    if not passes_run_guard(type_resolver, "run") then
        return
    end
    debug_current_internal(type_resolver)
end

---@param type_resolver task.lang.Runner
function debug_current_internal(type_resolver)
    overseer.close()

    if type_resolver.dap_launch then
        type_resolver.dap_launch()
    elseif type_resolver.build_debug_cmd then
        dap_after_session_clear()

        -- 3. Re-launch via Overseer (non-blocking)
        overseer_task_util.run_task({
            task_name = "DEBUG_CURRENT",
            on_complete = dap_after_session_clear,
            env = type_resolver.get_envs and type_resolver.get_envs(),
        })

        -- 4. After a short delay, re-attach DAP
        -- The delay gives the JVM a moment to start and open the port.
        -- jdtls_dap_util.attach_to_remote()
        -- type_resolver.dap_attach_to_remote() -- moved to dap_ctrl_component
    end

    write_run_info(task.run_type.RUN, true)
end

function M.restart_last()
    local type_resolver = lang_runner_resolver.resolve(vim.bo.filetype)

    if not type_resolver then
        vim.notify("Is not configured for: " .. vim.bo.filetype, vim.log.levels.WARN)
        return
    end

    restart_last_task(type_resolver)
end

---@param runtype task.run_type|integer
---@param is_debug boolean
function write_run_info(runtype, is_debug)
    last_run_info.filetype = vim.bo.filetype
    last_run_info.runtype = runtype
    last_run_info.is_debug = is_debug
    -- One run at a time (see stop_all_prev_tasks): a new run/test/debug also ends an in-process run (run_direct).
    if last_run_info.stop_direct then
        last_run_info.stop_direct()
        last_run_info.stop_direct = nil
    end
end

---@param type_resolver task.lang.Runner
function restart_last_task(type_resolver)
    if last_run_info.runtype == task.run_type.RUN then
        if last_run_info.is_debug then
            if
                not type_resolver.build_debug_cmd
                and not type_resolver.dap_launch
                and not type_resolver.dap_launch_rerun
            then
                vim.notify("Debug is not configured for: " .. vim.bo.filetype, vim.log.levels.WARN)
                return
            end

            if type_resolver.dap_launch_rerun then
                type_resolver.dap_launch_rerun()
                return
            end

            if type_resolver.dap_launch then
                type_resolver.dap_launch()
                return
            end

            if type_resolver.build_debug_cmd then
                require("dap").terminate()
                overseer_task_util.run_last_task()
                return
            end
        else
            if type_resolver.run_direct then
                -- In-process run (no overseer task to restart): start it again for the current buffer.
                M.run_current()
                return
            end
            overseer_task_util.run_last_task({ is_open_output = true })
        end
    elseif last_run_info.runtype == task.run_type.TEST then
        -- Tests run through poly-test.nvim: it restarts its last test task (Java/C# debug included, re-attached
        -- by its dap_attach component), or launches the last direct DAP debug run again (TOGGLE_LAST_DEBUG).
        require("poly-test").run_last()
    end
end

--- `<leader>tD` (spec of poly-test.nvim): run the last test again with the other debug flag, only when the last
--- run/test action was a test. After a `<leader>rr` run the toggle would start a test, and `on_test_prepare` would
--- stop the task of that run (e.g. a service).
function M.toggle_last_test_debug()
    if last_run_info.runtype ~= task.run_type.TEST then
        vim.notify("No previous test run to toggle debug for", vim.log.levels.WARN)
        return
    end
    require("poly-test").toggle_debug()
end

--- `User PolyTestPrepare` of poly-test.nvim: a test run starts (before its prompts). One run at a time: end the
--- previous tasks now, before anything can yield (the tree view sets the running marks of a rerun at the first
--- yield, and a later dispose would wipe them).
function M.on_test_prepare()
    overseer_task_util.stop_all_prev_tasks()
end

--- `User PolyTestStart` of poly-test.nvim: the prompts and the build step passed, the test run starts now.
---@param data { test_type: integer, is_debug: boolean, filetype: string }
function M.on_test_start(data)
    -- Again, as the old run_task did just before the start: a task that began during the prompts or the build step
    -- (another test run, a <leader>rr run) must not run next to the new test task.
    overseer_task_util.stop_all_prev_tasks()
    require("utils.dap-util").reset()
    if data.is_debug then
        dap_after_session_clear()
    end
    -- After dap_after_session_clear: it reads the debug flag of the previous run. Also ends a run_direct run.
    write_run_info(task.run_type.TEST, data.is_debug == true)
end

function dap_after_session_clear()
    if last_run_info.is_debug then
        pcall(function()
            require("dap").close()
            require("dapui").close({})
        end)
    end
end

function M.stop_all()
    -- Stop running overseer tasks
    ---@diagnostic disable-next-line: undefined-field
    local tasks = overseer.list_tasks({ status = { overseer.STATUS.RUNNING } })
    if not vim.tbl_isempty(tasks) then
        for _, t in ipairs(tasks) do
            t:stop()
        end
        return
    end

    -- Terminate DAP session if active
    local dap = require("dap")
    if dap.session() then
        dap.terminate()
        return
    end

    -- Stop an in-process run (run_direct), e.g. the browser live preview server
    if last_run_info.stop_direct and last_run_info.stop_direct() then
        return
    end

    vim.notify("  No running tasks or active dap session found", vim.log.levels.WARN)
end

return M
