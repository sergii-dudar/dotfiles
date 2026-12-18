-- Validates `utils.lang.registry` metadata: missing fields, duplicate
-- filetypes, runner modules that fail to load. (The test languages are checked
-- by `:checkhealth poly-test` of poly-test.nvim.)
--
-- - check - collect registry validation errors
-- - run - print/notify/raise the validation report
--
-- In-editor:
--   :LangRegistryCheck     -- prints + notifies; exit on error: no
--   :LangRegistryCheck!    -- raises (errors out); useful for `:source`-time checks
--
-- Headless (run from a separate terminal while editing in the main one;
-- the two nvim instances are independent processes):
--
--   nvim --headless "+lua require('utils.lang.registry-check').run({ raise = true })" +qa
--
-- With `raise = true`: errors go to stderr with a stacktrace and the process
-- exits non-zero (CI-friendly). Drop `raise = true` for a stdout-only report
-- with exit code 0.
--
-- Continuous re-check on file save (uses `entr`):
--
--   fd -e lua . lua/utils/lang lua/plugins/overseer/tasks \
--     | entr -c nvim --headless \
--       "+lua require('utils.lang.registry-check').run({ raise = true })" +qa

local registry = require("utils.lang.registry")

local M = {}

--- Append one validation failure to the collected error list.
---@param errors string[]
---@param msg string
local function add_error(errors, msg)
    table.insert(errors, msg)
end

--- Check whether a metadata list is a non-empty table.
---@param values string[]|nil
---@return boolean
local function has_values(values)
    return type(values) == "table" and #values > 0
end

-- Shape of the documented contract (`task.lang.Runner` in plugins/overseer/tasks/lang/types.lua). A field renamed
-- or dropped in one language would otherwise only fail when that key is pressed in that language.
local RUNNER_FUNCTIONS = {
    "get_envs",
    "build_run_cmd",
    "run_direct",
    "stop_direct",
    "build_debug_cmd",
    "dap_attach_to_remote",
    "dap_launch",
    "dap_launch_rerun",
    "build_compile_cmd",
    "make_compile",
}
local RUNNER_TABLES = { "dap_output_attacher", "run_guard" }
--- Check a loaded runner module against the `task.lang.Runner` contract.
--- Every field is optional for some runner (markup has no build_run_cmd, only run_direct), so the check is:
--- a contract field that is present has the documented type, and the runner can start something at all.
---@param errors string[]
---@param label string
---@param runner any
local function check_runner_contract(errors, label, runner)
    if type(runner) ~= "table" then
        add_error(errors, label .. ": runner module returned " .. type(runner) .. ", expected a table")
        return
    end
    for _, name in ipairs(RUNNER_FUNCTIONS) do
        if runner[name] ~= nil and type(runner[name]) ~= "function" then
            add_error(errors, label .. ": runner." .. name .. " is " .. type(runner[name]) .. ", expected a function")
        end
    end
    for _, name in ipairs(RUNNER_TABLES) do
        if runner[name] ~= nil and type(runner[name]) ~= "table" then
            add_error(errors, label .. ": runner." .. name .. " is " .. type(runner[name]) .. ", expected a table")
        end
    end
    if not (runner.build_run_cmd or runner.run_direct or runner.dap_launch) then
        add_error(errors, label .. ": runner has no build_run_cmd, run_direct or dap_launch")
    end
end

--- Validate every language registry entry.
--- Checks required metadata, duplicate filetypes and loadable runner modules
--- without raising; callers receive all failures.
---@return boolean ok
---@return string[] errors
function M.check()
    local errors = {}
    local names = {}
    local runner_filetypes = {}

    for idx, entry in ipairs(registry.all()) do
        local label = entry.name or ("entry #" .. idx)

        if not entry.name or entry.name == "" then
            add_error(errors, "registry entry #" .. idx .. " is missing name")
        elseif names[entry.name] then
            add_error(errors, "duplicate language name: " .. entry.name)
        else
            names[entry.name] = true
        end

        if entry.primary then
            if not entry.project then
                add_error(errors, label .. ": primary entry has no project metadata")
            else
                if not has_values(entry.project.markers) then
                    add_error(errors, label .. ": primary project has no markers")
                end
                if type(entry.project.exts) ~= "table" or vim.tbl_isempty(entry.project.exts) then
                    add_error(errors, label .. ": primary project has no source extensions")
                end
            end
        end

        local runner = entry.runner
        if runner then
            if not has_values(runner.filetypes) then
                add_error(errors, label .. ": runner has no filetypes")
            end
            local ok, err = pcall(require, runner.module)
            if not ok then
                add_error(
                    errors,
                    label .. ": runner module failed to load: " .. runner.module .. " (" .. tostring(err) .. ")"
                )
            else
                check_runner_contract(errors, label, err)
            end
            for _, ft in ipairs(runner.filetypes or {}) do
                if runner_filetypes[ft] then
                    add_error(errors, label .. ": runner filetype duplicates " .. runner_filetypes[ft] .. ": " .. ft)
                end
                runner_filetypes[ft] = label
            end
        end
    end

    return #errors == 0, errors
end

--- Run the language registry validation report.
--- Prints, notifies, or raises based on options so the same checker can be used
--- interactively and from headless/CI-style Neovim commands.
---@param opts? { raise?: boolean, notify?: boolean }
---@return boolean ok
function M.run(opts)
    opts = opts or {}
    local ok, errors = M.check()
    if ok then
        local msg = "Language registry OK"
        if opts.notify then
            vim.notify(msg, vim.log.levels.INFO)
        else
            print(msg)
        end
        return true
    end

    local msg = "Language registry errors:\n" .. table.concat(errors, "\n")
    if opts.raise then
        error(msg)
    end
    if opts.notify then
        vim.notify(msg, vim.log.levels.ERROR)
    else
        print(msg)
    end
    return false
end

return M
