local java_util = require("utils.java.java-common")
local reef_java_common = require("reef.java.common")
local java_ts = require("reef.java.ts")
local javap_util = require("utils.java.javap-util")
local jdtls_util = require("utils.java.jdtls-util")
local string_util = require("utils.string-util")
local nio_util = require("utils.nio-util")
-- local common_util = require("reef.util")
local jdtls_classpath = require("reef.java.classpath")

local M = {}

local home = os.getenv("HOME")

--[[ local mockito_core_version = "5.20.0"
local mockito_core_jar = string.format(
    "%s/.m2/repository/org/mockito/mockito-core/%s/mockito-core-%s.jar",
    home,
    mockito_core_version,
    mockito_core_version
)
if common_util.is_file_exists(mockito_core_jar) then
    table.insert(setting.jvm_args, "-javaagent:" .. mockito_core_jar)
end ]]

-- Resolve latest byte-buddy-agent version from local maven cache
local byte_buddy_agent_dir = home .. "/.m2/repository/net/bytebuddy/byte-buddy-agent"
local byte_buddy_agent_jar = vim.fn.glob(byte_buddy_agent_dir .. "/*/byte-buddy-agent-*.jar", false, true)
-- glob returns sorted, last entry is latest version
byte_buddy_agent_jar = byte_buddy_agent_jar[#byte_buddy_agent_jar]

local jmockit_jar = string.format("%s/tools/java-extensions/jmockit/jmockit.jar", home)
local install_launcher_hint = "run ~/dotfiles/scripts/java/install_junit_console_launcher.sh"

local setting = {
    -- Existence is checked per build (see build_junit_tests_cmd), not globbed at load: a jar
    -- installed later in the session is picked up, and a missing one gets a clear message
    -- instead of the JVM's "Error: Unable to access jarfile".
    junit_jar = string.format("%s/tools/java-extensions/junit/junit-platform-console-standalone.jar", home),
    jvm_args = {
        "--enable-native-access=ALL-UNNAMED",
        "-Dspring.output.ansi.enabled=NEVER",
        -- "-Djavax.net.ssl.trustStore=~/serhii.home/tools/kafka-keys-new/*.jks",
        -- "-Djavax.net.ssl.trustStorePassword=secret",
    },
}

local warned_missing_jmockit = false

--- Java agents, resolved per build. A missing agent jar makes the JVM refuse to start
--- ("Error opening zip file or JAR manifest missing"), so JMockit is skipped with a one-time
--- warning when absent, like byte-buddy-agent already is. Order matters: JMockit first.
---@return string[]
local function agent_args()
    local args = {}
    if vim.fn.filereadable(jmockit_jar) == 1 then
        table.insert(args, "-javaagent:" .. jmockit_jar)
    elseif not warned_missing_jmockit then
        warned_missing_jmockit = true
        vim.notify(
            "junit: jmockit.jar not found at " .. jmockit_jar .. "; running tests without the JMockit agent",
            vim.log.levels.WARN
        )
    end
    if byte_buddy_agent_jar then
        table.insert(args, "-javaagent:" .. byte_buddy_agent_jar)
    end
    return args
end

---@param module_path string
---@return string
local function module_test_classes(module_path)
    return reef_java_common.get_build_layout(module_path).test_classes_dir
end

---@param module_path string
---@return string
local function module_report_dir(module_path)
    return reef_java_common.get_build_layout(module_path).report_dir
end

-- Memoized per build_junit_tests_cmd() call: the multi-module flow checks every module twice
-- (pre-filter for the picker + build), and each check globs the module's compiled classes.
local has_test_classes_cache = {}

---@param module_path string
---@return boolean
local function has_test_classes(module_path)
    local cached = has_test_classes_cache[module_path]
    if cached ~= nil then
        return cached
    end
    local result = false
    local test_classes_dir = module_test_classes(module_path)
    local test_sources_dir = module_path .. "/src/test"
    if vim.fn.isdirectory(test_sources_dir) == 1 and vim.fn.isdirectory(test_classes_dir) == 1 then
        -- Only candidates whose name can match the test-class regex are globbed; the regex check
        -- below stays as the single source of truth (keep in sync with --include-classname).
        local class_files = vim.fn.glob(test_classes_dir .. "/**/*{Test,Tests,IT,Spec}.class", false, true)
        for _, file in ipairs(class_files) do
            local basename = vim.fn.fnamemodify(file, ":t:r")
            if basename:match("Tests?$") or basename:match("IT$") or basename:match("Spec$") then
                result = true
                break
            end
        end
    end
    has_test_classes_cache[module_path] = result
    return result
end

local state = {
    parametrized_test_num = 0,
}

vim.api.nvim_create_user_command("ParamTestNum", function(opts)
    -- 0-based JUnit iteration index (what `--select-iteration=...[N]` expects).
    local num = tonumber(opts.args)
    if not num then
        vim.notify("ParamTestNum expects a number, got: " .. tostring(opts.args), vim.log.levels.WARN)
        return
    end
    state.parametrized_test_num = num
end, { nargs = 1 })

-- Forward declaration: defined below, after the selector resolvers it depends on.
-- (Without `local` this leaked into _G.)
local build_junit_tests_cmd

---@param context task.lang.Context
---@return task.lang.test.TestCmd
function M.build_run_test_cmd(context)
    return build_junit_tests_cmd(context)
end

-- Second return value of a resolver when the user dismissed the implementation picker of an
-- abstract test class: not a context error, just nothing to run.
local PICK_CANCELLED = "Test run cancelled: no implementation selected"

-- Each resolver returns the JUnit selector, or nil plus an optional abort reason.
local test_selector_resolver = {
    [task.test_type.ALL_TESTS] = function()
        local module_path = reef_java_common.get_buffer_project_path()
        local test_classes = module_test_classes(module_path)
        return "--scan-class-path=" .. test_classes
    end,
    [task.test_type.ALL_DIR_TESTS] = function(context)
        local test_package = context and context.package_name or java_ts.get_class_package()
        if test_package == nil then
            vim.notify("Wrong junit selector context to: ALL_DIR_TESTS", vim.log.levels.WARN)
            return nil
        end
        return "--select-package=" .. test_package
    end,
    [task.test_type.FILE_TESTS] = function()
        local current_class = java_ts.get_class_name_with_abstract()
        if current_class == nil or vim.tbl_isempty(current_class) then
            current_class = java_ts.get_root_class_with_abstract()
            if current_class == nil then
                vim.notify("Wrong junit selector context to: FILE_TESTS", vim.log.levels.WARN)
                return nil
            end
        end
        local current_class_fqn = current_class.fqn
        if not current_class.is_abstract then
            return "--select-class=" .. current_class_fqn
        end

        local impls = jdtls_util.jdt_find_implementations_nio(current_class_fqn)
        if not vim.tbl_isempty(impls) then
            if #impls == 1 then
                return "--select-class=" .. impls[1]
            end
            local picked_impl = nio_util.select(impls, "Select implementation to run")
            if picked_impl == nil then
                return nil, PICK_CANCELLED
            end
            return "--select-class=" .. picked_impl
        end
        vim.notify("No any implementations found for: " .. current_class_fqn)
        return "--select-class=" .. current_class_fqn
    end,
    [task.test_type.CURRENT_TEST] = function()
        local current_test_method = java_ts.get_full_method_with_params_and_abstract("#")
        if current_test_method == nil then
            vim.notify("Wrong junit selector context to: CURRENT_TEST", vim.log.levels.WARN)
            return nil
        end

        local module_path = reef_java_common.get_buffer_project_path()
        local test_classes = module_test_classes(module_path)
        local current_test_method_fsignature =
            javap_util.resolve_parametrized_method_signature(current_test_method.fsignature, test_classes)
        -- vim.notify("signature: " .. current_test_method_fqn, vim.log.levels.WARN)

        if not current_test_method.is_abstract then
            return "--select-method=" .. current_test_method_fsignature
        end

        local current_test_method_parts = string_util.split(current_test_method_fsignature, "#")
        local current_class_fqn = current_test_method_parts[1]
        local method_signature = current_test_method_parts[2]

        local impls = jdtls_util.jdt_find_implementations_nio(current_class_fqn)
        if not vim.tbl_isempty(impls) then
            if #impls == 1 then
                return "--select-method=" .. impls[1] .. "#" .. method_signature
            end
            local picked_impl = nio_util.select(impls, "Select implementation to run")
            if picked_impl == nil then
                return nil, PICK_CANCELLED
            end
            return "--select-method=" .. picked_impl .. "#" .. method_signature
        end
        vim.notify("No any implementations found for: " .. current_class_fqn)
        return "--select-method=" .. current_test_method_fsignature
    end,
    [task.test_type.CURRENT_PARAMETRIZED_NUM_TEST] = function()
        local current_test_method_fqn = java_ts.get_full_method_with_params("#")
        if current_test_method_fqn == nil then
            vim.notify("Wrong junit selector context to: CURRENT_TEST", vim.log.levels.WARN)
            return nil
        end
        -- Prompt is 1-based (what the test report / IDE shows); JUnit iterations are 0-based.
        local answer = nio_util.input("Test Number")
        local num = tonumber(answer)
        if not num then
            vim.notify("Parametrized test number required (got: " .. tostring(answer) .. ")", vim.log.levels.WARN)
            return nil
        end
        state.parametrized_test_num = num - 1
        local module_path = reef_java_common.get_buffer_project_path()
        local test_classes = module_test_classes(module_path)
        current_test_method_fqn =
            javap_util.resolve_parametrized_method_signature(current_test_method_fqn, test_classes)
        -- vim.notify("signature: " .. current_test_method_fqn, vim.log.levels.WARN)
        return "--select-iteration=method:" .. current_test_method_fqn .. "[" .. state.parametrized_test_num .. "]"
    end,
}

--- Test-report scope of a JUnit selector, for the tree view's running marks: the method or
--- class it names. Report ids are "<classname>#<method>" with parameter lists and iteration
--- indexes stripped. Nil (= no exact scope) for packages and class-path scans.
---@param selector string
---@return test_report.RunScope|nil
local function selector_scope(selector)
    local class, method = selector:match("^%-%-select%-method=([^#]+)#([^%(%)%[%]]+)")
    if not class then
        class, method = selector:match("^%-%-select%-iteration=method:([^#]+)#([^%(%)%[%]]+)")
    end
    if class then
        return { kind = "container", container = class, member = method }
    end
    class = selector:match("^%-%-select%-class=(.+)$")
    if class then
        return { kind = "container", container = class }
    end
    return nil
end

---@param opts { classpath: string, report_dir: string, test_selector: string, is_debug?: boolean }
---@return string[]
local function build_single_module_cmd(opts)
    local debug_param = opts.is_debug and "-agentlib:jdwp=transport=dt_socket,server=y,suspend=y,address=5005" or nil

    return vim.iter({
        java_util.java_bin,
        debug_param,
        setting.jvm_args,
        agent_args(),
        "-jar",
        setting.junit_jar,
        "execute",
        "--classpath=" .. opts.classpath,
        "--reports-dir=" .. opts.report_dir,
        "--fail-if-no-tests",
        "--disable-banner",
        -- "--single-color",
        -- "--disable-ansi-colors",
        "--details=testfeed", -- tree (default) broke logs hightlight roles
        "--config=junit.platform.output.capture.stdout=true",
        "--config=junit.platform.output.capture.stderr=true",
        "--include-engine=junit-jupiter",
        "--include-classname=(^.*Tests?$|^.*IT$|^.*Spec$)",
        opts.test_selector,
    })
        :flatten()
        :filter(function(v)
            return v ~= nil
        end)
        :totable()
end

local function cmd_to_string(cmd_table)
    local parts = {}
    for _, arg in ipairs(cmd_table) do
        if arg:find("[%s%(%)%$%|%*%^&;><\"'\\#?!{}%[%]~`]") then
            table.insert(parts, "'" .. arg:gsub("'", "'\\''") .. "'")
        else
            table.insert(parts, arg)
        end
    end
    return table.concat(parts, " ")
end

--- Build a chained shell command running tests for each module
---@param modules { uri: string, path: string, name: string }[]
---@return task.lang.test.TestCmd
local function build_multi_module_cmd(modules)
    local cmds = {}
    local report_dirs = {}

    for _, mod in ipairs(modules) do
        local test_classes = module_test_classes(mod.path)
        if has_test_classes(mod.path) then
            local classpath = jdtls_classpath.get_classpath_for_module_uri(mod.uri)
            if classpath then
                local report_dir = module_report_dir(mod.path)
                local cmd_table = build_single_module_cmd({
                    classpath = classpath,
                    report_dir = report_dir,
                    test_selector = "--scan-class-path=" .. test_classes,
                })
                table.insert(cmds, cmd_to_string(cmd_table))
                table.insert(report_dirs, report_dir)
            end
        end
    end

    if #cmds == 0 then
        vim.notify("No modules with test-classes found", vim.log.levels.WARN)
        return { cmd = { "echo", "No modules with test-classes found" } }
    end

    local isParallelRun = false -- just for testing for now
    local chained = "r=0"
    if isParallelRun then
        -- Run modules in parallel, collect exit codes
        for i, cmd_str in ipairs(cmds) do
            chained = chained .. "; " .. cmd_str .. " & p" .. i .. "=$!"
        end
        for i = 1, #cmds do
            chained = chained .. "; wait $p" .. i .. " || r=1"
        end
    else
        for _, cmd_str in ipairs(cmds) do
            chained = chained .. "; " .. cmd_str .. " || r=1"
        end
    end
    chained = chained .. "; exit $r"
    return { cmd = chained, report_dir = report_dirs }
end

---@param context task.lang.Context
---@return task.lang.test.TestCmd
function build_junit_tests_cmd(context)
    local type = context.test_type
    local is_debug = context.is_debug
    has_test_classes_cache = {}

    if vim.fn.filereadable(setting.junit_jar) == 0 then
        local msg = "JUnit console launcher not found at " .. setting.junit_jar .. " (" .. install_launcher_hint .. ")"
        vim.notify(msg, vim.log.levels.ERROR)
        return { cmd = { "echo", msg } }
    end

    if type == task.test_type.ALL_MODULES_TESTS or type == task.test_type.SELECTED_MODULES_TESTS then
        local modules = jdtls_classpath.get_all_project_modules()
        if not modules then
            return { cmd = { "echo", "No modules found from jdtls" } }
        end
        modules = vim.tbl_filter(function(m)
            return has_test_classes(m.path)
        end, modules)
        if type == task.test_type.SELECTED_MODULES_TESTS then
            modules = nio_util.multi_select(modules, "Select modules to test")
            if not modules then
                return { cmd = { "echo", "No modules selected" } }
            end
        end
        return build_multi_module_cmd(modules) or { cmd = { "echo", "No testable modules found" } }
    end

    if type == task.test_type.TOGGLE_LAST_DEBUG then
        if not task.last_test.type then
            return { cmd = { "echo", tostring(type) .. " there no registered last run cmd" } }
        end
        if not task.last_test.bufnr or not vim.api.nvim_buf_is_valid(task.last_test.bufnr) then
            vim.notify("Last test buffer no longer valid", vim.log.levels.WARN)
            return { cmd = { "echo", "Last test buffer no longer valid" } }
        end
        if
            task.last_test.type == task.test_type.CURRENT_TEST
            or task.last_test.type == task.test_type.CURRENT_PARAMETRIZED_NUM_TEST
        then
            local classpath = require("reef.java.classpath").get_classpath_for_main_method({
                scope = "test",
                bufnr = task.last_test.bufnr,
            })
            if not classpath then
                vim.notify("Could not resolve test classpath from jdtls (not ready?)", vim.log.levels.WARN)
                return { cmd = { "echo", "Could not resolve test classpath from jdtls" } }
            end
            local module_path = reef_java_common.get_buffer_project_path(task.last_test.bufnr)
            if not module_path then
                vim.notify("Could not resolve module for last test buffer", vim.log.levels.WARN)
                return { cmd = { "echo", "Could not resolve module for last test buffer" } }
            end
            local current_report_dir = module_report_dir(module_path)

            return {
                cmd = build_single_module_cmd({
                    classpath = classpath,
                    report_dir = current_report_dir,
                    test_selector = task.last_test.test_selector,
                    is_debug = task.last_test.is_debug,
                }),
                report_dir = current_report_dir,
                scope = selector_scope(task.last_test.test_selector),
            }
        end
        vim.notify(tostring(type) .. " is not supported to toggle last run cmd", vim.log.levels.WARN)
        return { cmd = { "echo", tostring(type) .. " is not supported to toggle last run cmd" } }
    end

    local resolver = test_selector_resolver[type]
    if not resolver then
        vim.notify("Unsupported junit test type: " .. tostring(type), vim.log.levels.WARN)
        return { cmd = { "echo", "Unsupported junit test type: " .. tostring(type) } }
    end
    local test_selector, abort_reason = resolver(context)
    if test_selector == nil then
        if abort_reason == PICK_CANCELLED then
            vim.notify("junit: no implementation selected, test run cancelled", vim.log.levels.INFO)
            return { cmd = { "echo", PICK_CANCELLED } }
        end
        return { cmd = { "echo", "Wrong test selector context!" } }
    end

    local classpath = require("reef.java.classpath").get_classpath_for_main_method({ scope = "test" })
    if not classpath then
        vim.notify("Could not resolve test classpath from jdtls (not ready?)", vim.log.levels.WARN)
        return { cmd = { "echo", "Could not resolve test classpath from jdtls" } }
    end
    local module_path = reef_java_common.get_buffer_project_path()
    if not module_path then
        vim.notify("Could not resolve the module of the current buffer", vim.log.levels.WARN)
        return { cmd = { "echo", "Could not resolve the module of the current buffer" } }
    end
    local current_report_dir = module_report_dir(module_path)

    task.last_test.test_selector = test_selector
    task.last_test.is_debug = (is_debug ~= nil and is_debug ~= false) and true or false
    task.last_test.type = type
    task.last_test.bufnr = vim.api.nvim_get_current_buf()
    return {
        cmd = build_single_module_cmd({
            classpath = classpath,
            report_dir = current_report_dir,
            test_selector = test_selector,
            is_debug = is_debug,
        }),
        report_dir = current_report_dir,
        scope = selector_scope(test_selector),
    }
end

return M
