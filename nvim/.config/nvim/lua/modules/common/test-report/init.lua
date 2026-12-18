-- Generic test-report core: filetype-agnostic orchestration of test result
-- parsing, signs/diagnostics placement, output panel, and tree view.
--
-- Language-specific behavior is delegated to a `LangAdapter` (see types.lua),
-- looked up from `registry` by filetype.

require("modules.common.test-report.types")
local registry = require("modules.common.test-report.registry")
local spinner = require("reef.ui.spinner")
local nio = require("nio")
local log = require("reef.log").new({
    name = "test-report",
    filename = "test-report.log",
    level = vim.log.levels.DEBUG,
})

local M = {}

--- Lazily resolved tree view (avoids a require cycle: the view requires this module).
---@return table
local function view()
    return require("modules.common.test-report.report-view")
end

local process_generation = 0

-- Track adapters loaded this session (for cache invalidation in M.clear)
local loaded_adapters = {}

---@type test_report.Config
local config = {
    load_buffers = false,
    load_only_buffers_with_error = false,
    open_tree_view_on_finish = true,
}

---@param opts? test_report.Config
function M.setup(opts)
    config = vim.tbl_extend("force", config, opts or {})
end

-- persistent-state-util key of the `open_tree_view_on_finish` toggle; once toggled, the stored
-- value wins over the config default (also in later sessions).
local OPEN_ON_FINISH_KEY = "test-report.open_tree_view_on_finish"

---@return boolean
local function open_tree_view_on_finish()
    return require("utils.persistent-state-util").get(OPEN_ON_FINISH_KEY, config.open_tree_view_on_finish) == true
end

--- Flip "open the tree view when a run finishes" (`<leader>tV`, `V` in the tree view); persisted.
---@return boolean enabled the new value
function M.toggle_open_tree_view_on_finish()
    local enabled = require("utils.persistent-state-util").toggle(OPEN_ON_FINISH_KEY, config.open_tree_view_on_finish)
    vim.notify("test-report: open the tree view after a test run: " .. (enabled and "ON" or "OFF"))
    return enabled
end

local ns_diag = vim.api.nvim_create_namespace("test_report_diag")
local ns_signs = vim.api.nvim_create_namespace("test_report_signs")

local sign_config = {
    passed = { text = "", hl = "DiagnosticOk" },
    failed = { text = "", hl = "DiagnosticError" },
    skipped = { text = "", hl = "DiagnosticWarn" },
    -- shown instead of the last result while a run covering the test is in flight
    running = { text = vim.fn.nr2char(0xEB37), hl = "DiagnosticInfo" }, -- codicon debug-rerun, as in the tree view
}

-- Track buffers where we placed signs for efficient cleanup
local signed_buffers = {}

-- The sign extmarks placed per buffer, so a starting run can turn the ones it covers into
-- the running icon and a run that ends without a report can turn them back:
-- { [bufnr] = { [key] = { id = extmark id, status = last result, running = boolean } } },
-- key = "<container_id>#<member>" for a test, FILE_SIGN_KEY for the file-level (class) sign.
local sign_marks = {}
local FILE_SIGN_KEY = "#file"
-- Running signs placed for tests that have no result sign yet (first run): { { bufnr, id } }.
local temp_running_signs = {}

--- Place (or, with `id`, restyle in place) a result sign: gutter sign plus the same icon at
--- the end of the line.
---@param bufnr integer
---@param line integer 0-indexed
---@param sign { text: string, hl: string }
---@param id? integer extmark to update
---@return integer id
local function set_sign(bufnr, line, sign, id)
    return vim.api.nvim_buf_set_extmark(bufnr, ns_signs, line, 0, {
        id = id,
        sign_text = sign.text,
        sign_hl_group = sign.hl,
        virt_text = { { " " .. sign.text, sign.hl } },
        virt_text_pos = "eol",
        priority = 20,
    })
end

--- Restyle a tracked sign where the extmark is now (it follows edits). False when the
--- extmark is gone (lines deleted, namespace cleared).
---@param bufnr integer
---@param mark { id: integer, status: string, running: boolean }
---@param sign { text: string, hl: string }
---@return boolean
local function restyle_sign(bufnr, mark, sign)
    local pos = vim.api.nvim_buf_get_extmark_by_id(bufnr, ns_signs, mark.id, {})
    if not pos[1] then
        return false
    end
    set_sign(bufnr, pos[1], sign, mark.id)
    return true
end

-- Accumulated state (merged across runs)
local last_results = {} -- { [container_id#member] = TestResult }
local last_positions = {} -- { [file_path] = { [member_name] = 0-indexed line } }
-- { [file_path] = { ["<container display>#<member>"] = 0-indexed line } }: adapters that can
-- tell same-named members of different containers in one file apart (Java @Nested) fill it.
local last_qualified_positions = {}
local last_container_files = {} -- { [container_id] = file_path }
local last_filetype = nil -- filetype used to process results
local output_bufnr = nil -- scratch buffer for test output
local output_method = nil -- key currently shown in output buffer (file#member)

-- Test run in flight, tracked from the Overseer components' lifecycle hooks: the task id
-- (nil = no run) and the filetype it runs for. Events of any other task leave it alone.
local running_task_id = nil
local running_filetype = nil
local running_scope = nil ---@type test_report.RunScope|nil nil = the whole report
local running_ids = nil ---@type table<string, boolean>|nil the scope's member ids; nil = every test
-- Ids of the results the last processed report held, i.e. what the last run executed (the
-- report files are cleared before every run). The tree view puts its cursor there.
local last_run_ids = nil ---@type table<string, boolean>|nil

---@param id string
---@return string|nil container_id, string|nil member
local function split_id(id)
    return id:match("^(.+)#(.+)$")
end

--- Line of `member` in `container_id`: the container-qualified position when the adapter
--- provides one, else the bare member position.
---@param adapter test_report.LangAdapter
---@param qualified table<string, number>
---@param positions table<string, number>
---@param container_id string
---@param member string
---@return number|nil
local function member_line(adapter, qualified, positions, container_id, member)
    local display = adapter.id_to_display(container_id .. "#" .. member)
    local line = display and display.container and qualified[display.container .. "#" .. member]
    if line ~= nil then
        return line
    end
    return positions[member]
end

--- Called by the Overseer components before the test process spawns: lets the adapter drop
--- the previous run's report files, so a run that dies before writing its own is reported
--- as "no results" instead of the stale ones. Adapters without `clear_reports` are left alone.
---@param report_dir string|string[]
---@param filetype string
function M.prepare_run(report_dir, filetype)
    local adapter = registry.get(filetype)
    if not adapter or not adapter.clear_reports then
        return
    end
    local dirs = type(report_dir) == "table" and report_dir or { report_dir }
    local ok, err = pcall(adapter.clear_reports, dirs)
    if not ok then
        log.error("clear_reports failed: " .. tostring(err))
    else
        log.info("prepare_run: cleared previous reports in " .. vim.inspect(dirs))
    end
end

--- Member ids of the accumulated results covered by `scope`. Nil without a scope (= every
--- test) and when nothing matches it (tests the report does not know yet, a path spelled
--- differently): callers tell the two apart by the scope and mark no known test for the latter.
---@param scope test_report.RunScope|nil
---@return table<string, boolean>|nil
local function scope_ids(scope)
    if not scope then
        return nil
    end
    ---@param container_id string
    local function covers(container_id)
        local file_path = last_container_files[container_id]
        if scope.kind == "file" then
            return file_path ~= nil and file_path == scope.path
        elseif scope.kind == "dir" then
            return file_path ~= nil and scope.path ~= nil and vim.startswith(file_path, scope.path .. "/")
        elseif scope.kind == "container" and scope.container then
            if container_id == scope.container then
                return true
            end
            -- A container nested in the scope's one: "<id>$Inner", never "<id>Other".
            return vim.startswith(container_id, scope.container)
                and container_id:sub(#scope.container + 1, #scope.container + 1) == "$"
        end
        return false
    end
    local ids, found = {}, false
    local covered = {} -- container_id -> boolean
    for id in pairs(last_results) do
        local container_id, member = split_id(id)
        if container_id and member then
            if covered[container_id] == nil then
                covered[container_id] = covers(container_id)
            end
            if covered[container_id] and (scope.member == nil or member == scope.member) then
                ids[id] = true
                found = true
            end
        end
    end
    return found and ids or nil
end

--- Turn the result signs of the tests a starting run covers into the running icon, in the
--- buffers that carry signs (tests without a previous result have no sign to turn). The
--- file-level sign follows when any test of the buffer is covered.
---@param ids table<string, boolean>|nil nil = every test
local function mark_signs_running(ids)
    for bufnr, marks in pairs(sign_marks) do
        if not vim.api.nvim_buf_is_valid(bufnr) then
            sign_marks[bufnr] = nil
        else
            local any = false
            for key, mark in pairs(marks) do
                if key ~= FILE_SIGN_KEY and (ids == nil or ids[key]) then
                    mark.running = restyle_sign(bufnr, mark, sign_config.running)
                    any = any or mark.running
                end
            end
            local file_mark = marks[FILE_SIGN_KEY]
            if any and file_mark then
                file_mark.running = restyle_sign(bufnr, file_mark, sign_config.running)
            end
        end
    end
end

--- Running signs for the tests of one loaded source buffer that a run in flight covers and
--- that carry no sign yet (first run, new test), from the adapter's test positions. Without
--- results the scope cannot be matched against ids, so it is matched against the file: no
--- scope = every buffer of the filetype, file / dir = the buffers there, container = the file
--- the run was started from (`scope.path`), narrowed to `scope.member` when set.
---@param bufnr integer
---@param filetype string
---@param scope test_report.RunScope|nil
local function mark_buffer_tests_running(bufnr, filetype, scope)
    local adapter = registry.get(filetype)
    if not adapter or not vim.api.nvim_buf_is_loaded(bufnr) then
        return
    end
    local file = vim.api.nvim_buf_get_name(bufnr)
    if file == "" or vim.bo[bufnr].buftype ~= "" or vim.bo[bufnr].filetype ~= filetype then
        return
    end
    if scope then
        if scope.path == nil then
            return
        elseif scope.kind == "dir" then
            if not vim.startswith(file, scope.path .. "/") then
                return
            end
        elseif file ~= scope.path then -- file, container
            return
        end
    end
    local member = scope and scope.kind == "container" and scope.member or nil

    local ok, positions, container_line, qualified = pcall(adapter.find_test_positions, file, { silent = true })
    if not ok then
        log.warn("find_test_positions failed for " .. file .. ": " .. tostring(positions))
        return
    end
    local lines = {} -- 0-indexed line -> true
    for key, line in pairs(qualified or {}) do
        if not member or key:match("#(.+)$") == member then
            lines[line] = true
        end
    end
    for name, line in pairs(positions or {}) do
        if not member or name == member then
            lines[line] = true
        end
    end
    if next(lines) and container_line then
        lines[container_line] = true
    end
    -- Lines that already carry a sign: result signs were handled by mark_signs_running(),
    -- running ones were placed by an earlier pass over this buffer.
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(bufnr, ns_signs, 0, -1, {})) do
        lines[mark[2]] = nil
    end
    local line_count = vim.api.nvim_buf_line_count(bufnr)
    for line in pairs(lines) do
        if line < line_count then
            local id = set_sign(bufnr, line, sign_config.running)
            temp_running_signs[#temp_running_signs + 1] = { bufnr = bufnr, id = id }
            signed_buffers[bufnr] = true
        end
    end
end

local running_signs_group = vim.api.nvim_create_augroup("TestReportRunningSigns", { clear = true })

--- Running signs for the covered tests without a sign yet, in every loaded source buffer now
--- and in the ones opened while the run is in flight (FileType; removed by restore_signs()).
---@param filetype string
---@param scope test_report.RunScope|nil
local function mark_new_tests_running(filetype, scope)
    for _, bufnr in ipairs(vim.api.nvim_list_bufs()) do
        mark_buffer_tests_running(bufnr, filetype, scope)
    end
    vim.api.nvim_clear_autocmds({ group = running_signs_group })
    vim.api.nvim_create_autocmd("FileType", {
        group = running_signs_group,
        pattern = filetype,
        callback = function(args)
            -- After the buffer finished loading (treesitter needs its text).
            vim.schedule(function()
                if running_task_id ~= nil and vim.api.nvim_buf_is_valid(args.buf) then
                    mark_buffer_tests_running(args.buf, filetype, running_scope)
                end
            end)
        end,
    })
end

--- Turn every running sign back into its last result (the run ended; process() re-places
--- the signs of the files it has results for afterwards).
local function restore_signs()
    vim.api.nvim_clear_autocmds({ group = running_signs_group })
    for _, temp in ipairs(temp_running_signs) do
        if vim.api.nvim_buf_is_valid(temp.bufnr) then
            pcall(vim.api.nvim_buf_del_extmark, temp.bufnr, ns_signs, temp.id)
        end
    end
    temp_running_signs = {}
    for bufnr, marks in pairs(sign_marks) do
        if not vim.api.nvim_buf_is_valid(bufnr) then
            sign_marks[bufnr] = nil
        else
            for _, mark in pairs(marks) do
                if mark.running then
                    mark.running = false
                    local sign = sign_config[mark.status]
                    if sign then
                        restyle_sign(bufnr, mark, sign)
                    end
                end
            end
        end
    end
end

--- Called by the Overseer components once the test process is spawned. Until that task
--- completes, is canceled, reset or disposed, the tree view and the source buffer signs show
--- the tests it covers as running.
---@param task_id integer
---@param filetype string
---@param scope? test_report.RunScope What the run covers; nil = the whole report
function M.run_started(task_id, filetype, scope)
    running_task_id = task_id
    running_filetype = filetype
    running_scope = scope
    running_ids = scope_ids(scope)
    -- The signs are decoration: a failure there must not cost the run its tracking.
    local ok, err = pcall(function()
        restore_signs() -- a run replacing one still in flight
        -- A scope that matches no known result (a file run for the first time) leaves the
        -- result signs of other files alone: its own tests get their signs from
        -- mark_new_tests_running().
        if scope == nil or running_ids ~= nil then
            mark_signs_running(running_ids)
        end
        mark_new_tests_running(filetype, scope)
    end)
    if not ok then
        log.error("run_started: running signs failed: " .. tostring(err))
    end
    log.info(
        "run_started: task="
            .. tostring(task_id)
            .. " ft="
            .. tostring(filetype)
            .. " scope="
            .. vim.inspect(scope, { newline = " ", indent = "" })
    )
    view().refresh_running()
end

--- Whether a test run is in flight.
---@return boolean
function M.is_running()
    return running_task_id ~= nil
end

--- Scope of the run in flight; nil = no run, or a run covering the whole report.
---@return test_report.RunScope|nil
function M.run_scope()
    return running_scope
end

--- Member ids the run in flight covers (its scope resolved against the accumulated results
--- when it started); nil = no run, every test (no `run_scope()`), or a scope matching none.
---@return table<string, boolean>|nil
function M.running_ids()
    return running_ids
end

--- Ids of the tests the last processed run executed; nil before the first report.
---@return table<string, boolean>|nil
function M.last_run_ids()
    return last_run_ids
end

--- Forget the run in flight, unless `task_id` names another task than the tracked one
--- (a late event of an older task must not end the current run).
---@param task_id integer|nil nil = whichever run is tracked
---@return boolean ended false when the event belongs to an older task
local function finish_run(task_id)
    if task_id ~= nil and running_task_id ~= nil and task_id ~= running_task_id then
        return false
    end
    running_task_id = nil
    running_filetype = nil
    running_scope = nil
    running_ids = nil
    local ok, err = pcall(restore_signs)
    if not ok then
        log.error("finish_run: restoring signs failed: " .. tostring(err))
    end
    return true
end

---@param report_dir string|string[]
---@param filetype string
---@param task_id? integer Overseer task whose run produced the report (ends the tracked run)
function M.process(report_dir, filetype, task_id)
    if task_id ~= nil then
        finish_run(task_id)
    end
    -- Cancel any in-flight processing but don't wipe accumulated state
    process_generation = process_generation + 1
    spinner.cancel({ id = "test_report" })
    local my_gen = process_generation

    nio.run(function()
        nio.scheduler()
        if process_generation ~= my_gen then
            return
        end

        local sp = { id = "test_report", title = "Test Report" }
        local sp_stop = vim.tbl_extend("force", sp, { timeout = 1500 })
        spinner.start("Processing Test Report…", sp)

        local hr = vim.uv.hrtime
        local t_start = hr()

        local spinner_resolved = false
        local ok, pcall_err = pcall(function()
            local dirs = type(report_dir) == "table" and report_dir or { report_dir }
            log.info("process: dirs=" .. vim.inspect(dirs) .. " ft=" .. tostring(filetype))

            local adapter = registry.get(filetype)
            if not adapter then
                log.error("no adapter for filetype: " .. tostring(filetype))
                vim.notify("test-report: no adapter for filetype: " .. filetype, vim.log.levels.ERROR)
                spinner_resolved = true
                spinner.stop(false, "No adapter for filetype: " .. tostring(filetype), sp_stop)
                view().clear_running()
                return
            end
            loaded_adapters[filetype] = adapter

            local t_list = hr()
            local results = adapter.parse_results(dirs)
            local t_parse = hr()

            if vim.tbl_isempty(results) then
                -- Typical after a compile failure or a run that produced no report: not an
                -- error of ours, and the tree view must drop its "running" marks.
                log.warn("no results from parser")
                vim.notify("test-report: no results from parser in: " .. vim.inspect(dirs), vim.log.levels.WARN)
                spinner_resolved = true
                spinner.stop(false, "No results from parser", sp_stop)
                view().clear_running()
                return
            end

            log.info("parsed " .. vim.tbl_count(results) .. " test results")
            last_run_ids = {}
            for id in pairs(results) do
                last_run_ids[id] = true
            end
            for id, r in pairs(results) do
                last_results[id] = r
            end
            last_filetype = filetype

            local affected_containers = {}
            for id in pairs(results) do
                local container_id = id:match("^(.+)#.+$")
                if container_id then
                    affected_containers[container_id] = true
                end
            end

            -- Resolve container -> source file for the containers touched by this run.
            local affected_files = {} -- { [file_path] = true }
            for container_id in pairs(affected_containers) do
                local file_path
                for _, dir in ipairs(dirs) do
                    file_path = adapter.id_to_file(container_id, dir)
                    if file_path then
                        break
                    end
                end

                if not file_path then
                    log.error("id_to_file returned nil for: " .. container_id)
                    vim.notify("test-report: could not resolve file for: " .. container_id, vim.log.levels.ERROR)
                else
                    file_path = vim.fn.fnamemodify(file_path, ":p")
                    last_container_files[container_id] = file_path
                    affected_files[file_path] = true
                end
            end

            -- Group ALL accumulated results by FILE, restricted to the files touched by this
            -- run. One file can host several containers (JUnit @Nested classes, Rust `mod`
            -- blocks): signs/diagnostics are cleared once per file and every accumulated
            -- result for that file is re-placed, so containers never wipe each other and a
            -- partial rerun of one container keeps its siblings' marks. Containers from
            -- earlier runs are included through last_container_files.
            local by_file = {} -- { [file_path] = { [container_id] = { [member] = TestResult } } }
            for id, result in pairs(last_results) do
                local container_id, member = split_id(id)
                if container_id and member then
                    local file_path = last_container_files[container_id]
                    if file_path and affected_files[file_path] then
                        local containers = by_file[file_path]
                        if not containers then
                            containers = {}
                            by_file[file_path] = containers
                        end
                        local members = containers[container_id]
                        if not members then
                            members = {}
                            containers[container_id] = members
                        end
                        members[member] = result
                    end
                end
            end

            local t_byclass = hr()
            local total_containers = vim.tbl_count(affected_containers)
            local total_files = vim.tbl_count(by_file)

            for file_path, containers in pairs(by_file) do
                local file_has_failure = false
                for _, members in pairs(containers) do
                    for _, r in pairs(members) do
                        if r.status == "failed" then
                            file_has_failure = true
                            break
                        end
                    end
                    if file_has_failure then
                        break
                    end
                end
                local silent = not (config.load_buffers or (config.load_only_buffers_with_error and file_has_failure))

                -- One treesitter pass per file (not per container).
                local test_positions, container_line, qualified_positions =
                    adapter.find_test_positions(file_path, { silent = silent })
                qualified_positions = qualified_positions or {}
                last_positions[file_path] = test_positions
                last_qualified_positions[file_path] = qualified_positions

                -- bufadd() returns the buffer the adapter loaded (exact name, no pattern
                -- matching like bufnr(name) does).
                local bufnr = vim.fn.bufadd(file_path)
                if not vim.api.nvim_buf_is_loaded(bufnr) then
                    log.error("buffer not loaded for: " .. file_path)
                    vim.notify("test-report: buffer not loaded for: " .. file_path, vim.log.levels.ERROR)
                    goto continue
                end

                vim.api.nvim_buf_clear_namespace(bufnr, ns_signs, 0, -1)
                vim.diagnostic.reset(ns_diag, bufnr)
                local marks = {}
                sign_marks[bufnr] = marks

                local line_count = vim.api.nvim_buf_line_count(bufnr)
                -- The file-level sign reflects every result of the file, positioned or not
                -- (a failing test inherited from a base class has no line here but still fails
                -- this class).
                local has_failure = file_has_failure
                local diagnostics = {}

                for container_id, members in pairs(containers) do
                    for member_name, result in pairs(members) do
                        local line =
                            member_line(adapter, qualified_positions, test_positions, container_id, member_name)
                        if line == nil then
                            log.warn("no treesitter position for member: " .. container_id .. "#" .. member_name)
                            -- Not declared in this file (inherited from a base class): keep the
                            -- failure visible by anchoring its diagnostics to the class line.
                            if result.status == "failed" and result.errors then
                                for _, e in ipairs(result.errors) do
                                    diagnostics[#diagnostics + 1] = {
                                        lnum = container_line or 0,
                                        col = 0,
                                        message = member_name .. ": " .. e.message,
                                        severity = vim.diagnostic.severity.ERROR,
                                        source = adapter.diagnostic_source,
                                    }
                                end
                            end
                            goto next_member
                        end

                        if result.status == "failed" then
                            has_failure = true
                        end

                        local sign = sign_config[result.status]
                        if sign then
                            marks[container_id .. "#" .. member_name] =
                                { id = set_sign(bufnr, line, sign), status = result.status, running = false }
                            signed_buffers[bufnr] = true
                        end

                        if result.status == "failed" and result.errors then
                            for _, e in ipairs(result.errors) do
                                -- Error line comes from the stacktrace; fall back to the method
                                -- line when absent or outside the buffer (stale/foreign trace).
                                local lnum = e.line and (e.line - 1) or nil
                                if lnum == nil or lnum < 0 or lnum >= line_count then
                                    lnum = line
                                end
                                diagnostics[#diagnostics + 1] = {
                                    lnum = lnum,
                                    col = 0,
                                    message = e.message,
                                    severity = vim.diagnostic.severity.ERROR,
                                    source = adapter.diagnostic_source,
                                }
                            end
                        end

                        ::next_member::
                    end
                end

                if #diagnostics > 0 then
                    vim.diagnostic.set(ns_diag, bufnr, diagnostics)
                end

                if container_line ~= nil then
                    local container_sign = sign_config[has_failure and "failed" or "passed"]
                    if container_sign then
                        marks[FILE_SIGN_KEY] = {
                            id = set_sign(bufnr, container_line, container_sign),
                            status = has_failure and "failed" or "passed",
                            running = false,
                        }
                        signed_buffers[bufnr] = true
                    end
                end

                ::continue::
            end

            local t_classloop = hr()

            require("overseer").close()

            local has_any_failures = false
            for _, r in pairs(last_results) do
                if r.status == "failed" then
                    has_any_failures = true
                    break
                end
            end
            if has_any_failures and adapter.trouble_source then
                vim.cmd("Trouble " .. adapter.trouble_source .. " open")
            end

            -- Time is the sum of the reported per-test times of this run (same figure as the
            -- tree view header), not the wall-clock of the task (JVM/context startup excluded).
            local total = vim.tbl_count(results)
            local failed = 0
            local total_time = 0
            for _, r in pairs(results) do
                if r.status == "failed" then
                    failed = failed + 1
                end
                total_time = total_time + (r.time or 0)
            end
            local time_str = require("modules.common.test-report.format").time(total_time)
            local suffix = time_str ~= "" and (" in " .. time_str) or ""
            local stop_opts = suffix ~= "" and vim.tbl_extend("force", sp_stop, { dim_tail = suffix }) or sp_stop
            if failed > 0 then
                spinner.stop(
                    false,
                    "Tests Finished with failed " .. failed .. "/" .. total .. " tests" .. suffix,
                    stop_opts
                )
            else
                spinner.stop(true, total .. " Tests Passed" .. suffix, stop_opts)
            end
            spinner_resolved = true

            require("modules.common.test-report.report-view").refresh_if_open(M.get_report_snapshot())
            if open_tree_view_on_finish() then
                view().open_unfocused(M.get_report_snapshot())
            end

            log.info(
                string.format(
                    "[perf process] total=%.1fms list=%.1fms parse=%.1fms byclass=%.1fms classloop=%.1fms(%d containers, %d files)",
                    (hr() - t_start) / 1e6,
                    (t_list - t_start) / 1e6,
                    (t_parse - t_list) / 1e6,
                    (t_byclass - t_parse) / 1e6,
                    (t_classloop - t_byclass) / 1e6,
                    total_containers,
                    total_files
                )
            )
        end)

        if not ok then
            log.error("process error: " .. tostring(pcall_err))
            spinner.stop(false, "Test Report processing failed", sp_stop)
            pcall(function()
                view().clear_running()
            end)
        elseif not spinner_resolved then
            log.warn("process exited without resolving spinner")
            spinner.cancel(sp)
        end

        log.info("process complete")
    end)
end

---@param filetype? string Override filetype detection (defaults to current buffer's).
function M.load_existing(filetype)
    local ft = filetype or vim.bo.filetype
    local adapter = registry.get(ft)
    if not adapter then
        vim.notify("test-report: no adapter for filetype: " .. ft, vim.log.levels.WARN)
        return
    end
    local report_dir = adapter.get_test_report_dir()
    local dirs = type(report_dir) == "table" and report_dir or { report_dir }
    local any_exists = false
    for _, d in ipairs(dirs) do
        if vim.fn.isdirectory(d) == 1 then
            any_exists = true
            break
        end
    end
    if not any_exists then
        vim.notify("test-report: no report dir found: " .. vim.inspect(dirs), vim.log.levels.WARN)
        return
    end
    M.clear()
    M.process(report_dir, ft)
end

function M.clear()
    process_generation = process_generation + 1
    spinner.cancel({ id = "test_report" })
    log.info("clear")
    for bufnr, _ in pairs(signed_buffers) do
        if vim.api.nvim_buf_is_valid(bufnr) then
            vim.api.nvim_buf_clear_namespace(bufnr, ns_signs, 0, -1)
        end
    end
    signed_buffers = {}
    last_run_ids = nil
    sign_marks = {}
    temp_running_signs = {}
    vim.diagnostic.reset(ns_diag)
    last_results = {}
    last_positions = {}
    last_qualified_positions = {}
    last_container_files = {}
    last_filetype = nil
    for _, adapter in pairs(loaded_adapters) do
        if adapter.clear_cache then
            adapter.clear_cache()
        end
    end
    if output_bufnr and vim.api.nvim_buf_is_valid(output_bufnr) then
        for _, win in ipairs(vim.api.nvim_list_wins()) do
            if vim.api.nvim_win_get_buf(win) == output_bufnr then
                vim.api.nvim_win_close(win, true)
            end
        end
    end
    -- The tree view owns a copy of the accumulated state; drop it too, otherwise a
    -- clear+process (e.g. load_existing) would merge fresh results into stale ones.
    view().reset_if_open()
end

--- Cancel in-flight processing without wiping accumulated state.
---@param task_id? integer Overseer task the event belongs to
function M.cancel(task_id)
    local run_ended = finish_run(task_id)
    process_generation = process_generation + 1
    spinner.cancel({ id = "test_report" })
    -- Close any test-related Trouble views at test start; the right one (if any)
    -- will be reopened in process() once results are in.
    for _, adapter in pairs(loaded_adapters) do
        if adapter.trouble_source then
            pcall(vim.cmd, "Trouble " .. adapter.trouble_source .. " close")
        end
    end
    -- A canceled/stopped run never reaches process(), so the view's "running" marks
    -- would stick. (A rerun started from the view sets them only AFTER the previous
    -- task was disposed - nio.run executes synchronously up to the first yield.)
    -- An event of an older task (e.g. its dispose) keeps the marks of the run in flight.
    if run_ended then
        view().clear_running()
    end
    log.info("cancel (preserving accumulated state)")
end

local function close_output_win()
    if output_bufnr and vim.api.nvim_buf_is_valid(output_bufnr) then
        for _, win in ipairs(vim.api.nvim_list_wins()) do
            if vim.api.nvim_win_get_buf(win) == output_bufnr then
                vim.api.nvim_win_close(win, true)
                return true
            end
        end
    end
    return false
end

--- Closest test declared at or above `cursor_line`. Prefers the container-qualified
--- positions (unambiguous across @Nested classes) and falls back to the bare ones.
---@return string|nil member, string|nil container_display
local function find_member_at_cursor(file_path, cursor_line)
    local best_member, best_container, best_line = nil, nil, -1
    for key, line in pairs(last_qualified_positions[file_path] or {}) do
        if line <= cursor_line and line > best_line then
            local container_display, member = split_id(key)
            if member then
                best_member, best_container, best_line = member, container_display, line
            end
        end
    end
    if best_member then
        return best_member, best_container
    end
    for member, line in pairs(last_positions[file_path] or {}) do
        if line <= cursor_line and line > best_line then
            best_member = member
            best_line = line
        end
    end
    return best_member, nil
end

--- All containers whose source is `file_path` (several for a file with @Nested classes).
---@return string[]
local function find_container_ids_for_file(file_path)
    local ids = {}
    for container_id, path in pairs(last_container_files) do
        if path == file_path then
            ids[#ids + 1] = container_id
        end
    end
    table.sort(ids)
    return ids
end

--- Result for `member_name` among the containers hosted by `file_path`; `container_display`
--- (from a qualified position) pins the exact container. Deliberately no project-wide
--- fallback by bare member name: "shouldReturnNull" exists in many classes and showing
--- another class's output is worse than showing none.
---@return test_report.TestResult|nil
local function find_result_for_member(file_path, member_name, container_display)
    local adapter = last_filetype and registry.get(last_filetype)
    for _, container_id in ipairs(find_container_ids_for_file(file_path)) do
        local id = container_id .. "#" .. member_name
        local matches_container = container_display == nil
            or (adapter ~= nil and adapter.id_to_display(id).container == container_display)
        if matches_container and last_results[id] then
            return last_results[id]
        end
    end
    return nil
end

local ns_output = vim.api.nvim_create_namespace("test_report_output")

local function make_separator(label)
    local total = 80
    local pad = total - #label - 2
    local left = math.floor(pad / 2)
    local right = pad - left
    return string.rep("=", left) .. " " .. label .. " " .. string.rep("=", right)
end

local function open_output(member_name, result)
    local lines = { "Test: " .. member_name, "Status: " .. result.status }
    if result.time then
        table.insert(lines, string.format("Time: %.3fs (total)", result.time))
    end
    table.insert(lines, "")

    local highlights = {}
    local function hl(hl_group)
        highlights[#highlights + 1] = { #lines - 1, hl_group }
    end

    local function add_section(label, text, hl_group)
        if text and text ~= "" then
            table.insert(lines, make_separator(label))
            hl(hl_group)
            vim.list_extend(lines, vim.split(text, "\n"))
            table.insert(lines, "")
        end
    end

    for i, inv in ipairs(result.invocations) do
        if #result.invocations > 1 then
            local inv_label = string.format("[%d] %s (%s, %.3fs)", i, inv.name, inv.status, inv.time or 0)
            table.insert(lines, make_separator(inv_label))
            hl(inv.status == "failed" and "DiagnosticError" or "DiagnosticOk")
        end

        if inv.metadata and inv.metadata ~= "" then
            local sep = string.rep("=", 80)
            table.insert(lines, sep)
            hl("DiagnosticHint")
            for _, meta_line in ipairs(vim.split(inv.metadata, "\n")) do
                if meta_line ~= "" then
                    table.insert(lines, meta_line)
                    hl("DiagnosticHint")
                end
            end
            table.insert(lines, sep)
            hl("DiagnosticHint")
        end

        add_section("stdout", inv.stdout, "DiagnosticOk")
        add_section("stderr", inv.stderr, "DiagnosticError")
        add_section("stacktrace", inv.stacktrace, "DiagnosticError")
    end

    require("overseer").close()
    output_bufnr = vim.api.nvim_create_buf(false, true)
    vim.api.nvim_buf_set_lines(output_bufnr, 0, -1, false, lines)
    for _, entry in ipairs(highlights) do
        vim.api.nvim_buf_set_extmark(output_bufnr, ns_output, entry[1], 0, {
            line_hl_group = entry[2],
        })
    end

    require("reef.buffer").open_scratch_split(
        output_bufnr,
        { max_height = require("utils.constants").output.height_rows }
    )
end

function M.show_test_output()
    local file_path = vim.api.nvim_buf_get_name(0)
    local cursor_line = vim.api.nvim_win_get_cursor(0)[1] - 1 -- 0-indexed

    local best_member, best_container = find_member_at_cursor(file_path, cursor_line)

    local output_key = file_path .. "#" .. (best_member or "")
    if close_output_win() and output_method == output_key then
        return
    end

    if not last_positions[file_path] then
        vim.notify("test-report: no test results for this file", vim.log.levels.WARN)
        return
    end

    if not best_member then
        vim.notify("test-report: no test member found at cursor", vim.log.levels.WARN)
        return
    end

    local result = find_result_for_member(file_path, best_member, best_container)
    if not result then
        vim.notify("test-report: no output for " .. best_member, vim.log.levels.WARN)
        return
    end

    open_output(best_member, result)
    output_method = output_key
end

function M.hide_test_output()
    close_output_win()
    require("utils.dap-util").reset()
end

--- Show test output for a specific member and result (used by tree view).
---@param member_name string Display name for the output header.
---@param result test_report.TestResult
---@param opts? { file_path?: string, member_key?: string } Identity of the shown test, so a
--- later `show_test_output()` from the source buffer toggles instead of re-opening.
function M.show_output_for(member_name, result, opts)
    close_output_win()
    open_output(member_name, result)
    opts = opts or {}
    output_method = (opts.file_path or "") .. "#" .. (opts.member_key or member_name)
end

--- Return a snapshot of the last processed results for the tree view.
---@return test_report.Snapshot
function M.get_report_snapshot()
    return {
        results = last_results,
        positions = last_positions,
        qualified_positions = last_qualified_positions,
        container_files = last_container_files,
        filetype = last_filetype,
    }
end

--- Open or toggle the test report tree view.
function M.open_tree_view()
    local snapshot = M.get_report_snapshot()
    if vim.tbl_isempty(snapshot.results) then
        if not M.is_running() then
            vim.notify("test-report: no test results available. Run tests first.", vim.log.levels.WARN)
            return
        end
        -- First run still in flight: the view opens with a "tests running" line and is
        -- filled by process() through refresh_if_open().
        snapshot.filetype = snapshot.filetype or running_filetype
    end
    -- The view puts its cursor on the test / class the current buffer position belongs to.
    local from = { file = vim.api.nvim_buf_get_name(0), line = vim.api.nvim_win_get_cursor(0)[1] - 1 }
    require("modules.common.test-report.report-view").toggle(snapshot, from)
end

return M
