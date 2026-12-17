local xml = require("reef.xml")
local file = require("reef.file")
local log = require("reef.log").new({
    name = "test-report-xml",
    filename = "test-report.log",
    level = vim.log.levels.DEBUG,
})

local M = {}

---@param report_dir string
---@return string[]
function M.list_report_files(report_dir)
    log.debug("list_report_files: " .. report_dir)
    local files = vim.fn.glob(report_dir .. "/TEST-*.xml", false, true)
    log.debug("found " .. #files .. " XML files")
    if #files == 0 then
        -- The core notifies once for the whole run ("no results from parser"); a second
        -- notification here was pure noise.
        log.warn("No JUnit XML reports found in: " .. report_dir)
    end
    return files
end

---@param filepath string
---@return table<string, test_report.TestResult>
function M.parse_file(filepath)
    local results = {}
    local hr = vim.uv.hrtime
    local t0 = hr()
    log.debug("parsing: " .. filepath)
    local content = file.read_file(filepath)
    local t_read = hr()
    local t_parse, t_process
    if content then
        log.debug("file content length: " .. #content)
        local ok, parsed = pcall(xml.parse, content)
        t_parse = hr()
        if ok and parsed and parsed.testsuite then
            log.debug("XML parsed OK, processing testsuite")
            M._process_testsuite(parsed.testsuite, results)
            t_process = hr()
        elseif not ok then
            log.error("XML parse error: " .. tostring(parsed))
            vim.notify("test-report: failed to parse XML: " .. filepath, vim.log.levels.ERROR)
        else
            log.warn("parsed OK but no testsuite key found")
            vim.notify("test-report: no testsuite in XML: " .. filepath, vim.log.levels.ERROR)
        end
    else
        log.error("could not read file: " .. filepath)
        vim.notify("test-report: could not read file: " .. filepath, vim.log.levels.ERROR)
    end
    log.debug("parse_file done, " .. vim.tbl_count(results) .. " results")
    log.info(
        string.format(
            "[perf parse_file] %s size=%.1fKB read=%.1fms xml.parse=%.1fms process=%.1fms total=%.1fms cases=%d",
            vim.fn.fnamemodify(filepath, ":t"),
            content and (#content / 1024) or 0,
            (t_read - t0) / 1e6,
            (t_parse and (t_parse - t_read) or 0) / 1e6,
            (t_process and t_parse and (t_process - t_parse) or 0) / 1e6,
            (hr() - t0) / 1e6,
            vim.tbl_count(results)
        )
    )
    return results
end

--- Delete the report files of a previous run so a run that dies before writing its own
--- (JVM crash, OOM) cannot be mistaken for fresh results.
---@param report_dir string
---@return integer deleted
function M.clear_report_files(report_dir)
    local deleted = 0
    for _, filepath in ipairs(vim.fn.glob(report_dir .. "/TEST-*.xml", false, true)) do
        if vim.fn.delete(filepath) == 0 then
            deleted = deleted + 1
        else
            log.warn("could not delete stale report: " .. filepath)
        end
    end
    log.debug("clear_report_files: " .. report_dir .. " deleted=" .. deleted)
    return deleted
end

---@param report_dir string
---@return table<string, test_report.TestResult>
function M.parse_report_dir(report_dir)
    local results = {}
    log.debug("parse_report_dir: " .. report_dir)
    for _, filepath in ipairs(M.list_report_files(report_dir)) do
        for id, r in pairs(M.parse_file(filepath)) do
            results[id] = r
        end
    end
    log.debug("parse_report_dir done, " .. vim.tbl_count(results) .. " results")
    return results
end

---@param testsuite table
---@param results table<string, test_report.TestResult>
function M._process_testsuite(testsuite, results)
    local testcases = testsuite.testcase
    if not testcases then
        return
    end

    -- Single testcase may not be wrapped in array
    if testcases._attr then
        testcases = { testcases }
    end

    for _, tc in ipairs(testcases) do
        local attr = tc._attr
        if attr then
            local classname = attr.classname or ""
            local name = attr.name or ""
            -- Strip parameterized suffixes like "()" or "[1]"
            local method_name = name:match("^([^%(%)%[%]]+)") or name
            local id = classname .. "#" .. method_name

            -- Capture output streams (separate JUnit metadata from actual stdout)
            local metadata, stdout = M._extract_system_out(tc["system-out"])
            local stderr = M._extract_text(tc["system-err"])
            local time = tonumber(attr.time)

            local status, errors, stacktrace
            if tc.failure then
                errors, stacktrace = M._extract_errors(classname, tc.failure)
                status = "failed"
            elseif tc.error then
                errors, stacktrace = M._extract_errors(classname, tc.error)
                status = "failed"
            elseif tc.skipped then
                status = "skipped"
            else
                status = "passed"
            end

            local invocation = {
                name = name,
                status = status,
                metadata = metadata,
                stdout = stdout,
                stderr = stderr,
                stacktrace = stacktrace,
                time = time,
            }

            -- Merge parameterized invocations into a single result. Aggregate status is
            -- failed > passed > skipped: one failing invocation fails the test, and a test
            -- with a skipped invocation (assumption) but a passing one is passed, not skipped.
            local existing = results[id]
            if existing then
                if status == "failed" then
                    existing.status = "failed"
                elseif status == "passed" and existing.status == "skipped" then
                    existing.status = "passed"
                end
                if errors then
                    existing.errors = existing.errors or {}
                    vim.list_extend(existing.errors, errors)
                end
                existing.time = (existing.time or 0) + (time or 0)
                table.insert(existing.invocations, invocation)
            else
                results[id] = {
                    status = status,
                    errors = errors,
                    time = time,
                    invocations = { invocation },
                }
            end
        end
    end
end

---@param a string|nil
---@param b string|nil
---@return string|nil
function M._concat_text(a, b)
    if a and b then
        return a .. b
    end
    return a or b
end

--- Recursively collects all string fragments from a parsed XML node.
---@param node table|string|nil
---@param parts string[]
local function collect_text(node, parts)
    if type(node) == "string" then
        parts[#parts + 1] = node
    elseif type(node) == "table" then
        for _, v in ipairs(node) do
            collect_text(v, parts)
        end
    end
end

--- Splits system-out into JUnit metadata (first element) and actual stdout (rest).
--- The first <system-out> CDATA always contains unique-id/display-name metadata.
---@param node table|string|nil
---@return string|nil metadata, string|nil stdout
function M._extract_system_out(node)
    if not node then
        return nil, nil
    end
    -- Single <system-out> tag (reduced to string): metadata only, no stdout
    if type(node) == "string" then
        return node, nil
    end
    -- Multiple <system-out> tags: first is metadata, rest is stdout
    if type(node) == "table" and #node > 0 then
        local metadata = M._extract_text(node[1])
        local parts = {}
        for i = 2, #node do
            collect_text(node[i], parts)
        end
        local stdout = #parts > 0 and table.concat(parts) or nil
        return metadata, stdout
    end
    return nil, nil
end

--- Extracts text from a parsed XML node.
--- Handles single tag (string after reduce), multiple tags (array of strings),
--- and nested tables from split CDATA sections (e.g. escaped ]]> in content).
---@param node table|string|nil
---@return string|nil
function M._extract_text(node)
    if not node then
        return nil
    end
    local parts = {}
    collect_text(node, parts)
    if #parts > 0 then
        return table.concat(parts)
    end
    return nil
end

--- Recover the assertion message from a stacktrace string. Used when the
--- `<failure message="...">` attribute is absent or empty (some engines only set
--- `type`). Historically it also covered reef.xml mangling raw `>` inside attribute
--- values (JUnit Jupiter's `message="expected: &lt;2> but was: &lt;1>"`); that
--- parser bug is fixed (reef.nvim lua/reef/xml/parser.lua `_ATTRERR1`), so this is now a safety
--- net only. The stacktrace's first exception line
--- (`<FQCN>(Error|Exception|Throwable): <msg>`) is reliable either way.
---@param stacktrace string
---@return string|nil
local function message_from_stacktrace(stacktrace)
    if not stacktrace or stacktrace == "" then
        return nil
    end
    for _, suffix in ipairs({ "Error", "Exception", "Throwable" }) do
        local line = stacktrace:match("[%w%._%$]+" .. suffix .. "[^\n:]*:[^\n]+")
        if line then
            return line
        end
    end
    -- Fallback: first non-stack-frame line
    for line in stacktrace:gmatch("[^\n]+") do
        if not line:match("^%s*at%s") and line:match("%S") then
            return line
        end
    end
    return nil
end

---@param classname string
---@param failure_node table|string
---@return { message: string, line: number|nil }[], string
function M._extract_errors(classname, failure_node)
    local errors = {}
    local full_stacktrace = ""

    -- failure_node can be a single table or an array of failures
    local failures = failure_node
    if failures._attr or type(failures) == "string" then
        failures = { failures }
    end

    for _, f in ipairs(failures) do
        local message = ""
        local stacktrace = ""

        if type(f) == "table" then
            if f._attr then
                message = f._attr.message or f._attr.type or ""
            end
            -- Text content of the failure element is the stacktrace.
            -- Defensive: should attribute parsing ever break again, f[1] would be
            -- the residue of mangled attrs and f[2] the real CDATA content;
            -- concatenate so message_from_stacktrace can still find the exception line.
            if f[1] and type(f[1]) == "string" then
                stacktrace = f[1]
            end
            if f[2] and type(f[2]) == "string" then
                stacktrace = stacktrace .. f[2]
            end
        elseif type(f) == "string" then
            stacktrace = f
        end

        if message == "" then
            message = message_from_stacktrace(stacktrace) or ""
        end

        if stacktrace ~= "" then
            full_stacktrace = full_stacktrace .. stacktrace
        end

        local line = M._extract_error_line(classname, stacktrace)
        table.insert(errors, { message = message, line = line })
    end

    return errors, full_stacktrace
end

---@param classname string
---@param stacktrace string
---@return number|nil
function M._extract_error_line(classname, stacktrace)
    if not stacktrace or stacktrace == "" then
        return nil
    end
    -- Extract simple class name from fully-qualified (e.g., "com.example.MyTest" -> "MyTest").
    -- Stack frames name the SOURCE FILE, which for a nested class ("com.example.MyTest$Inner")
    -- is still "MyTest.java", so drop everything from the first `$`.
    local simple_name = classname:match("([^%.]+)$") or classname
    simple_name = simple_name:match("^([^%$]+)") or simple_name
    -- Match "ClassName.java:123" (escape pattern-special chars in the name). The frontier
    -- anchors the name at a word boundary so "FooTest" cannot match a superclass frame like
    -- "AbstractFooTest.java:30" (a different file, which would misplace the diagnostic).
    local pattern = "%f[%w_]" .. simple_name:gsub("(%W)", "%%%1") .. "%.java:(%d+)"
    local line_str = stacktrace:match(pattern)
    if line_str then
        return tonumber(line_str)
    end
    return nil
end

return M
