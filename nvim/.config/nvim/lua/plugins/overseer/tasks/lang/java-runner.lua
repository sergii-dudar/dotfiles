local M = {}

local build_java_cmd

---@return table<string, string>
function M.get_envs()
    local module_path = require("reef.java.common").get_buffer_project_path()
    if not module_path then
        return {}
    end
    local env_file = module_path .. "/src/main/resources/dev.application.properties.env"
    return require("utils.envs-util").load_env_file(env_file)
end

---@return table
function M.build_run_cmd()
    return build_java_cmd()
end

---@return table
function M.build_debug_cmd()
    return build_java_cmd(true)
end

--- Build the java command that runs or debugs the main class of the current buffer.
---@param is_debug boolean|nil
function build_java_cmd(is_debug)
    local classpath = require("reef.java.classpath").get_classpath_for_main_method()
    local class_name = require("reef.java.ts").get_class_name()
    if not class_name then
        vim.notify("❌ Could not determine current class name for debug", vim.log.levels.WARN)
        return {}
    end
    -- SDKMAN java (current); required here, so utils.java.java-common loads only at a Java run
    local java_bin = require("utils.java.java-common").java_bin

    if not is_debug then
        return {
            java_bin,
            "--enable-native-access=ALL-UNNAMED",
            "-cp",
            classpath,
            class_name,
        }
    end

    return {
        java_bin,
        "--enable-native-access=ALL-UNNAMED",
        "-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=5005",
        "-cp",
        classpath,
        class_name,
    }
end

--- Attach to existing jvm dap session.
---@param port integer|nil 5005 if not specified.
function M.dap_attach_to_remote(port)
    require("utils.java.jdtls-config-dap-util").attach_to_remote(port)
end

function M.dap_launch()
    require("utils.java.jdtls-config-dap-util").run_current_main_class()
end

function M.dap_launch_rerun()
    require("utils.java.jdtls-config-dap-util").rerun_last()
end

--- Whether the current Java file/class should be treated as a JUnit test target.
---@return boolean
local function is_test_file_context()
    local java_ts = require("reef.java.ts")
    -- src/test path is the strongest signal; treesitter annotations cover the
    -- (rare) test class kept outside a test source root.
    return require("reef.java.common").is_test_file() or java_ts.class_has_test_methods()
end

-- Guard against the common <leader>r… / <leader>t… mix-up. Test classes can also
-- contain ad-hoc `main` methods, so mixed files are resolved by cursor position:
-- JUnit methods go through the test runner, and `main` goes through run/debug.
-- The <leader>t… half (`can_test`) is in poly-test.nvim (`poly-test.lang.java`).
---@type task.lang.RunGuard
M.run_guard = {
    -- Gate <leader>r… (run/debug current as a main class).
    --- Decide whether the current Java file can be run as a main class.
    can_run = function()
        local java_ts = require("reef.java.ts")
        if not is_test_file_context() then
            return true
        end
        if java_ts.is_main_method_at_cursor() then
            return true
        end
        if java_ts.is_test_method_at_cursor() then
            return false, "✋ This is a test — use <leader>t… (test runner), not <leader>r…"
        end
        return false, "✋ Cursor is in a test class — move to main method or use <leader>t…"
    end,
}

return M
