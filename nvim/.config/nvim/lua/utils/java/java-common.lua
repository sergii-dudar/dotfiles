-- Core Java helpers: trace line parsing, maven output parsing, path/FQN resolution, project detection.
--
-- • parse_java_class_trace_line — parse "at com.Foo.bar(Foo.java:10)" into components
-- • parse_mvn_compile_java_line / _text — parse maven compile error lines
-- • parse_java_mvn_run_class_text — extract class from maven run output
-- • if_java_file_outside — check if file is outside project sources
-- • get_root_src_main_package / get_root_src_test_package — resolve src root paths
-- • detect_project_type / is_java_project — project type detection

local M = {}

local uv = vim.uv
local maven_util = require("utils.java.maven-util")
local util = require("reef.util")
-- local util = require("reef.util")
local home = os.getenv("HOME")

-- sdk list java
-- sdk install java 25xxx-amzn
-- sdk list maven
-- sdk install maven 3.9.xxx
local java_dir = vim.fn.glob(home .. "/.sdkman/candidates/java/current")
local java_bin = java_dir .. "/bin/java"
--local java_google_style_file = home .. "/dotfiles/work/formatter/intellij-java-google-style.xml"
--local java_google_style_file = home .. "/dotfiles/work/formatter/default_intellij_eclipse.xml"

-- https://github.com/google/styleguide/blob/gh-pages/eclipse-java-google-style.xml
-- https://github.com/redhat-developer/vscode-java/blob/main/formatters/eclipse-formatter.xml
-- local java_google_style_file = home .. "/dotfiles/work/formatter/eclipse-java-google-style.xml"
local java_intellij_default_style_file = global.dotfiles_path("work/formatter/eclipse-java-intellij-style.xml")

M.java_dir = java_dir
M.java_bin = java_bin
M.java_formatter = {
    -- file_url = java_google_style_file,
    -- profile_name = "GoogleStyle"
    file_url = java_intellij_default_style_file,
    profile_name = "Default",
}

-- local trace_class_pattern = "(.-)([^/]-)%.([^%.]+)%((.-):(%d+)%)"
-- cp_path, method, file, line in string.gmatch(trace, "([%w%.%/%_-]*)%.([%w_-]+)%(([%w%.%/%_-]+%.java):(%d+)") do
local java_mvn_class_pattern = "at%s+([^%s]-)([^/^%s]-)%.([^%.]+)%((.-)%.java:(%d+)%)"

-- local java_class_pattern = "%[([A-Z]+)%]%s+([^:]+)%:%[(%d+),(%d+)%]%s*([^\n]*)" -- for gmatch
local java_compile_java_pattern = "%[([A-Z]+)%]%s+([^:]+):%[(%d+),(%d+)%]%s*(.*)"

---@return { class_path: string,
---class_path_root: string,
---class_line_number: integer,
---line_start_position: integer,
---line_end_position: integer,
---method: string} | nil
function M.parse_java_class_trace_line(line)
    -- line = util.strip_ansi(line)
    local prefix, class_path, method, file_name, line_num = line:match(java_mvn_class_pattern)
    if class_path then
        return {
            class_path = class_path,
            class_path_root = vim.split(class_path, "%$")[1],
            class_line_number = (tonumber(line_num) or 1),
            line_start_position = string.find(line, prefix .. class_path) - 1,
            line_end_position = #line,
            method = method,
        }
    end
    return nil
end

---@return { file: string,
---lnum: integer,
---col: integer,
---end_col: integer,
---message: string,
---severity: string} | nil
function M.parse_mvn_compile_java_line(line)
    -- line = util.strip_ansi(line)
    local level, file, lnum, col, msg = line:match(java_compile_java_pattern)
    if file then
        col = (tonumber(col) or 1) - 1
        return {
            file = file,
            lnum = (tonumber(lnum) or 1) - 1,
            col = col,
            end_col = col + 20,
            message = msg,
            -- severity = vim.diagnostic.severity.ERROR,
            severity = maven_util.to_severity(level),
        }
    end
    return nil
end

---@return [{ class_path: string,
---class_path_root: string,
---class_line_number: integer,
---line_start_position: integer,
---line_end_position: integer,
---method: string}]
function M.parse_java_mvn_run_class_text(text)
    local items = {}
    for line in text:gmatch("[^\n]+") do
        local p = M.parse_java_class_trace_line(line)
        if p then
            items[#items + 1] = p
        end
    end
    return items
end

---@return [{ file: string,
---lnum: integer,
---col: integer,
---end_col: integer,
---message: string,
---severity: string}]
function M.parse_mvn_compile_java_text(text)
    local items = {}
    -- for line in trace:gmatch("[^\r\n]+") do
    for line in text:gmatch("[^\n]+") do
        local p = M.parse_mvn_compile_java_line(line)
        if p then
            items[#items + 1] = p
        end
    end
    return items
end

-- local root = vim.fn.getcwd()
-- local root = vim.fs.root(0, { ".git", "pom.xml", "mvnw", "gradlew", "build.gradle", "build.gradle.kts" })
-- local src_dir = root .. "/src/main/java/"
-- local test_dir = root .. "/src/test/java/"

-- has_abbreviated_segments, abbreviated_package_matches, build_abbreviated_query, get_buffer_project_path,
-- file_to_fqcn, is_test_file, java_class_to_proj_path, detect_project_type_at and get_build_layout moved to
-- reef.nvim (`reef.java.common`), the shared library of this config and the own plugins.
local reef_java_common = require("reef.java.common")

--[[ function M.edit_java_resourse_file(resource_package_url)
    resource_package_url = resource_package_url or util.get_token_under_cursor('%"')
    local main_resource = string.format("%s/src/main/resources/%s", cwd, resource_package_url)
    local test_resource = string.format("%s/src/test/resources/%s", cwd, resource_package_url)
    local valid_url
    if util.is_file_exists(main_resource) then
        valid_url = main_resource
    elseif util.is_file_exists(test_resource) then
        valid_url = test_resource
    end
    if valid_url then
        util.edit_file("file:" .. valid_url)
    else
        vim.notify(string.format("⚠️ No such file %s exists", resource_package_url), vim.log.levels.INFO)
    end
end ]]

--- Check whether the current Java file (or `bufnr`'s file) is outside the cwd.
---@param bufnr? integer buffer to check; defaults to the current buffer
function M.if_java_file_outside(bufnr)
    local fname = vim.api.nvim_buf_get_name(bufnr or 0)
    local cwd = vim.fn.getcwd()
    return not vim.startswith(fname, cwd)
end

--[[ local get_root_src_package_inner = function(src_dir)
    -- run your fd command
    local cmd = "fd -e java --type f . " .. src_dir .. " --exec dirname {} \\; | sort -u | head -n 1"
    local handle = io.popen(cmd)
    if not handle then
        return nil
    end

    local folder = handle:read("*a"):gsub("%s+$", "") -- trim newline

    handle:close()

    if folder == "" then
        return nil
    end

    -- find index of src/main/java inside path
    local idx = folder:find(src_dir)
    if not idx then
        return nil
    end

    -- extract everything after src/main/java/
    local pkg = folder:sub(idx + #src_dir + 1)

    -- convert path to package: "/" -> "."
    pkg = pkg:gsub("/", ".")

    return pkg
end

local root_src_package_cache = {} ]]

--[[ function M.get_root_src_package(src_dir)
    src_dir = src_dir or "src/main/java"
    local result = root_src_package_cache[src_dir]
    if result then
        return result
    end

    result = get_root_src_package_inner(src_dir)
    root_src_package_cache[src_dir] = result
    return result
end

--- Get the src/main/java root package.
function M.get_root_src_main_package()
    return M.get_root_src_package("src/main/java")
end

--- Get the src/test/java root package.
function M.get_root_src_test_package()
    return M.get_root_src_package("src/test/java")
end ]]

local project_type_loc = nil
--- Detect the current Java project build tool (cached for the session).
function M.detect_project_type()
    if project_type_loc ~= nil then
        return project_type_loc
    end
    project_type_loc = reef_java_common.detect_project_type_at(0)
    return project_type_loc
end

local is_java_project_loc = nil
--- Check whether the current workspace is a Java project.
function M.is_java_project()
    if global.is_limited then
        return false
    end

    if is_java_project_loc ~= nil then
        return is_java_project_loc
    end

    -- Find project root by looking for common project markers
    local root_markers = {
        "pom.xml", -- Maven
        "build.gradle", -- Gradle
        "build.gradle.kts", -- Gradle Kotlin DSL
        "settings.gradle", -- Gradle multi-project
        "settings.gradle.kts",
        "gradlew", -- Gradle wrapper
        "mvnw", -- Maven wrapper
        "build.xml", -- Ant
    }

    local root_dir = vim.fs.root(0, root_markers)
    is_java_project_loc = root_dir ~= nil
    -- vim.notify("it's NOT java proj")
    return is_java_project_loc
end

return M
