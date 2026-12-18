-- Lua / busted overseer runner: wires the modules.lua.busted-test module into
-- the overseer test pipeline. Mirrors rust-runner.lua / go-runner.lua.
--
-- Owns TEST commands (<leader>tt, <leader>td, <leader>tf, <leader>ta, ...).
-- Also provides <leader>rd (debug current .lua file via
-- local-lua-debugger-vscode). Plain <leader>dl in-nvim debugging
-- continues to use osv as before.

local M = {}

--------------------------------------------------------------------------------
-- DAP launch for a plain .lua file (no busted). Used by <leader>rd.

--- Probe known Lua interpreters that are NOT 5.5 (so lldebugger works).
---@return string|nil bin, string|nil reason
local function find_dap_lua_bin()
    local candidates = { "lua5.4", "lua5.3", "lua5.1" }
    for _, name in ipairs(candidates) do
        if vim.fn.executable(name) == 1 then
            return name
        end
    end
    return nil, "no lua interpreter found in PATH that is <= 5.4 (lldebugger is incompatible with Lua 5.5)"
end

--- Launch the current buffer's .lua file under DAP using local-lua-debugger-vscode.
--- The adapter's `program.lua + program.file` mode auto-wraps the script with
--- `require("lldebugger").runFile(...)` — no --helper needed.
local function dap_launch_current_file()
    local ok_adapter, err = require("reef.dap.lua").ensure_adapter()
    if not ok_adapter then
        vim.notify("Lua debug: " .. err, vim.log.levels.ERROR)
        return
    end
    local lua_bin, why = find_dap_lua_bin()
    if not lua_bin then
        vim.notify("Lua debug: " .. why, vim.log.levels.ERROR)
        return
    end
    local file = vim.fn.expand("%:p")
    if file == "" or vim.bo.filetype ~= "lua" then
        vim.notify("Lua debug: not a .lua buffer", vim.log.levels.WARN)
        return
    end
    local cwd = vim.fn.fnamemodify(file, ":h")

    local dap = require("dap")
    dap.run({
        name = "Debug lua (" .. vim.fn.fnamemodify(file, ":t") .. ")",
        type = "local-lua",
        request = "launch",
        cwd = cwd,
        program = { lua = lua_bin, file = file },
        args = {},
    })
end

---@return table
function M.build_run_cmd()
    -- local file = vim.fn.expand("%:p")
    -- return { "nvim", "-l", file }
    local dir = vim.fn.expand("%:p:h")
    local fileName = vim.fn.expand("%:t")
    return { "lua", dir .. "/" .. fileName }
end

---@param context task.lang.Context
function M.dap_launch_test(context)
    return require("modules.lua.busted-test").dap_launch_test(context)
end

--- <leader>rd entry point — debug the current .lua file via
--- local-lua-debugger-vscode (Mason). Does not require busted.
function M.dap_launch()
    return dap_launch_current_file()
end

---@param context task.lang.Context
---@return boolean ok, string|nil err
function M.prepare_test_context(context)
    return require("modules.lua.busted-test").prepare_test_context(context)
end

---@param context task.lang.Context
---@return task.lang.test.TestCmd
function M.build_run_test_cmd(context)
    return require("modules.lua.busted-test").build_run_test_cmd(context)
end

---@return string|nil
function M.get_test_report_dir()
    return require("modules.lua.busted-test").get_test_report_dir()
end

return M