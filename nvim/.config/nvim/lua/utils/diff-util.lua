-- Diff utilities: open two files in a side-by-side diff view.
--
-- • diff_files — open diff for two absolute file paths
-- • diff_selected — open diff for two picker-selected items
-- • diff_with_clipboard — current buffer against pasted content (<leader>Cd, :DiffClipboard)
-- • diff_selection_with_clipboard — selected lines against pasted content (visual <leader>Cd, :'<,'>DiffClipboard)
--
-- Paste diffs open in a new tab: the left side is the buffer (or the selected lines), the right side is an
-- empty scratch buffer with the cursor in it: copy the other content anywhere and paste it there, the diff
-- follows. `q` in a scratch side closes the tab. The selection side is a copy of the lines: `:w` there writes
-- them back into the source buffer (the source file itself is not saved), without `:w` it is a plain compare.

local M = {}

---@param item { file?: string, cwd?: string }
---@return string?
local resolve_path = function(item)
    local file = item.file
    if not file then
        return nil
    end
    if item.cwd and not vim.startswith(file, "/") then
        file = item.cwd .. "/" .. file
    end
    return vim.fs.normalize(file)
end

---Open two files side-by-side in diff mode in a new tab.
---@param file1 string absolute path to the first file
---@param file2 string absolute path to the second file
function M.diff_files(file1, file2)
    vim.cmd("tabnew " .. vim.fn.fnameescape(file1))
    vim.cmd("diffthis")
    vim.cmd("vsplit " .. vim.fn.fnameescape(file2))
    vim.cmd("diffthis")
end

---Validate and diff two selected items. Shows a warning if not exactly 2 items.
---@param items { file?: string, cwd?: string }[]
---@return boolean ok true if diff was initiated
function M.diff_selected(items)
    if #items ~= 2 then
        local msg = #items < 2 and "Select exactly 2 files to diff (use <Tab> to select)"
            or ("Select exactly 2 files to diff (got " .. #items .. ")")
        vim.notify(msg, vim.log.levels.WARN)
        return false
    end
    local file1 = resolve_path(items[1])
    local file2 = resolve_path(items[2])
    if not file1 or not file2 then
        vim.notify("Could not resolve file paths", vim.log.levels.ERROR)
        return false
    end
    M.diff_files(file1, file2)
    return true
end

---Namespace of the extmarks that track a selection in its source buffer (created on first use).
---@return integer
local function selection_namespace()
    return vim.api.nvim_create_namespace("diff_util_selection")
end

---Highlight a scratch buffer like the given filetype without setting 'filetype', so no FileType autocmd
---(LSP attach, file templates, ftplugins) runs for it.
---@param buf integer
---@param filetype string
local function highlight_like(buf, filetype)
    if filetype == "" then
        return
    end
    local lang = vim.treesitter.language.get_lang(filetype) or filetype
    if not pcall(vim.treesitter.start, buf, lang) then
        vim.bo[buf].syntax = filetype
    end
end

---Create a scratch buffer that is wiped together with its window.
---@param name string buffer name (made unique with the buffer number)
---@param lines string[]
---@param buftype "nofile"|"acwrite"
---@param filetype string filetype used for highlighting only
---@return integer buf
local function create_scratch(name, lines, buftype, filetype)
    local buf = vim.api.nvim_create_buf(false, true)
    vim.bo[buf].buftype = buftype
    vim.bo[buf].bufhidden = "wipe"
    vim.bo[buf].swapfile = false
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.api.nvim_buf_set_name(buf, ("%s#%d"):format(name, buf))
    vim.bo[buf].modified = false
    highlight_like(buf, filetype)
    return buf
end

---Close the diff tab of a scratch buffer. A selection side with changes that were not written back asks first.
---@param tab integer tabpage handle of the diff
---@param selection_buf integer? the write-back side, when the diff has one
local function close_diff_tab(tab, selection_buf)
    if selection_buf and vim.api.nvim_buf_is_valid(selection_buf) and vim.bo[selection_buf].modified then
        local choice = vim.fn.confirm("Write the changed selection back to the source buffer?", "&Yes\n&No\n&Cancel", 3)
        if choice == 1 then
            vim.api.nvim_buf_call(selection_buf, function()
                vim.cmd("silent write")
            end)
        elseif choice ~= 2 then
            return
        end
        if vim.api.nvim_buf_is_valid(selection_buf) then
            vim.bo[selection_buf].modified = false
        end
    end
    if not vim.api.nvim_tabpage_is_valid(tab) then
        return
    end
    if #vim.api.nvim_list_tabpages() > 1 then
        vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(tab))
    else
        vim.cmd("diffoff!")
    end
end

---Map `q` in the scratch buffers of a diff tab to close that tab.
---@param bufs integer[] scratch buffers of the diff
---@param tab integer tabpage handle of the diff
---@param selection_buf integer? the write-back side, when the diff has one
local function map_close(bufs, tab, selection_buf)
    for _, buf in ipairs(bufs) do
        vim.keymap.set("n", "q", function()
            close_diff_tab(tab, selection_buf)
        end, { buffer = buf, nowait = true, silent = true, desc = "Close clipboard diff" })
    end
end

---Remove the blank line that the first paste into the empty scratch buffer leaves behind: `p` puts the text
---below the initial empty line, `P` (and a terminal paste ending in a newline) above it, and that line would
---show up as a diff hunk of its own. Only the first change counts. It is handled once the buffer has been quiet
---for a moment, because a large terminal paste arrives in several chunks; typed text (insert mode) is left alone.
---@param buf integer the empty paste scratch buffer
local function drop_first_paste_blank_line(buf)
    local done = false
    local generation = 0
    vim.api.nvim_buf_attach(buf, false, {
        on_lines = function()
            if done then
                return true -- detach
            end
            generation = generation + 1
            local current = generation
            vim.defer_fn(function()
                if done or current ~= generation or not vim.api.nvim_buf_is_valid(buf) then
                    return
                end
                done = true
                if vim.api.nvim_get_mode().mode:sub(1, 1) == "i" or vim.api.nvim_buf_line_count(buf) < 2 then
                    return
                end
                if vim.api.nvim_buf_get_lines(buf, 0, 1, false)[1] == "" then
                    vim.api.nvim_buf_set_lines(buf, 0, 1, false, {})
                elseif vim.api.nvim_buf_get_lines(buf, -2, -1, false)[1] == "" then
                    vim.api.nvim_buf_set_lines(buf, -2, -1, false, {})
                end
            end, 80)
        end,
    })
end

---Open the empty paste scratch buffer in a vertical split right of the current window and diff both windows.
---It is deliberately not pre-filled from the clipboard: the content to compare is copied after the diff is open.
---@param filetype string filetype used for highlighting the paste side
---@return integer buf the paste scratch buffer
local function open_clipboard_side(filetype)
    local buf = create_scratch("clipboard://diff", { "" }, "nofile", filetype)
    -- :diffthis switches 'wrap' off; long lines are easier to compare wrapped (:diffoff restores the old value)
    vim.cmd("diffthis")
    vim.cmd("setlocal wrap")
    vim.cmd("rightbelow vsplit")
    vim.api.nvim_win_set_buf(0, buf)
    vim.cmd("diffthis")
    vim.cmd("setlocal wrap")
    drop_first_paste_blank_line(buf)
    return buf
end

---Diff the current buffer against pasted content in a new tab.
---The left side is the real buffer (editable, `do`/`dp` work), the right side an empty scratch buffer to paste into.
---@return integer? clipboard_buf the scratch buffer, nil when nothing was opened
function M.diff_with_clipboard()
    local filetype = vim.bo.filetype
    vim.cmd("tab split")
    local tab = vim.api.nvim_get_current_tabpage()
    local source_win = vim.api.nvim_get_current_win()
    local source_wrap = vim.wo[source_win].wrap
    local clipboard_buf = open_clipboard_side(filetype)
    map_close({ clipboard_buf }, tab)
    -- closing only the clipboard side (:q) must not leave the buffer window in diff mode
    vim.api.nvim_create_autocmd("BufWipeout", {
        buffer = clipboard_buf,
        once = true,
        callback = function()
            vim.schedule(function()
                if vim.api.nvim_win_is_valid(source_win) then
                    vim.api.nvim_win_call(source_win, function()
                        vim.cmd("diffoff")
                        vim.wo.wrap = source_wrap -- :diffoff keeps a 'wrap' that was changed during the diff
                    end)
                end
            end)
        end,
    })
    return clipboard_buf
end

---Write the lines of a selection scratch buffer back over the lines they were copied from.
---The range is tracked with two extmarks (first and last line), so edits elsewhere in the source buffer move it.
---@param state { source: integer, first: integer, last: integer, empty: boolean, buf: integer }
---@return boolean ok
local function write_selection_back(state)
    local source = state.source
    local selection_ns = selection_namespace()
    if not vim.api.nvim_buf_is_loaded(source) then
        vim.notify("Source buffer is gone, nothing to write back to", vim.log.levels.ERROR)
        return false
    end
    if not vim.bo[source].modifiable then
        vim.notify("Source buffer is not modifiable", vim.log.levels.ERROR)
        return false
    end
    local first = vim.api.nvim_buf_get_extmark_by_id(source, selection_ns, state.first, {})[1]
    local last = vim.api.nvim_buf_get_extmark_by_id(source, selection_ns, state.last, {})[1]
    if not first or not last then
        vim.notify("Lost the position of the selection in the source buffer", vim.log.levels.ERROR)
        return false
    end
    local line_count = vim.api.nvim_buf_line_count(source)
    first = math.min(first, line_count)
    local stop = state.empty and first or math.min(math.max(last + 1, first), line_count)
    local lines = vim.api.nvim_buf_get_lines(state.buf, 0, -1, false)
    if #lines == 1 and lines[1] == "" then
        lines = {}
    end
    vim.api.nvim_buf_set_lines(source, first, stop, false, lines)
    state.empty = #lines == 0
    local new_last = first + math.max(#lines, 1) - 1
    local max_row = vim.api.nvim_buf_line_count(source) - 1
    vim.api.nvim_buf_set_extmark(
        source,
        selection_ns,
        math.min(first, max_row),
        0,
        { id = state.first, right_gravity = false }
    )
    vim.api.nvim_buf_set_extmark(
        source,
        selection_ns,
        math.min(new_last, max_row),
        0,
        { id = state.last, right_gravity = false }
    )
    vim.bo[state.buf].modified = false
    vim.notify(
        ("Wrote %d line(s) back to %s (buffer not saved)"):format(
            #lines,
            vim.fn.fnamemodify(vim.api.nvim_buf_get_name(source), ":t")
        ),
        vim.log.levels.INFO
    )
    return true
end

---Diff a line range of the current buffer against pasted content in a new tab.
---Without arguments the range is the active visual selection (charwise selections are widened to whole lines).
---The left side is a copy of the lines; `:w` there writes it back over the original lines of the source buffer.
---@param first integer? first line, 1-based
---@param last integer? last line, 1-based inclusive
---@return integer? selection_buf the left scratch buffer, nil when nothing was opened
---@return integer? clipboard_buf the right scratch buffer
function M.diff_selection_with_clipboard(first, last)
    if not first or not last then
        first, last = vim.fn.line("v"), vim.fn.line(".")
        vim.cmd("normal! \27")
    end
    if first > last then
        first, last = last, first
    end
    local source = vim.api.nvim_get_current_buf()
    local filetype = vim.bo[source].filetype
    local lines = vim.api.nvim_buf_get_lines(source, first - 1, last, false)
    if #lines == 0 then
        vim.notify("No lines selected to diff", vim.log.levels.WARN)
        return nil
    end
    local source_name = vim.fn.fnamemodify(vim.api.nvim_buf_get_name(source), ":t")
    local name = ("selection://%s:%d-%d"):format(source_name ~= "" and source_name or "[No Name]", first, last)
    local selection_buf = create_scratch(name, lines, "acwrite", filetype)
    local selection_ns = selection_namespace()
    local state = {
        source = source,
        buf = selection_buf,
        empty = false,
        first = vim.api.nvim_buf_set_extmark(source, selection_ns, first - 1, 0, { right_gravity = false }),
        last = vim.api.nvim_buf_set_extmark(source, selection_ns, last - 1, 0, { right_gravity = false }),
    }
    vim.api.nvim_create_autocmd("BufWriteCmd", {
        buffer = selection_buf,
        callback = function()
            write_selection_back(state)
        end,
    })
    vim.api.nvim_create_autocmd("BufWipeout", {
        buffer = selection_buf,
        once = true,
        callback = function()
            if vim.api.nvim_buf_is_valid(source) then
                pcall(vim.api.nvim_buf_del_extmark, source, selection_ns, state.first)
                pcall(vim.api.nvim_buf_del_extmark, source, selection_ns, state.last)
            end
        end,
    })

    vim.cmd("tabnew")
    vim.bo.bufhidden = "wipe" -- the empty buffer of :tabnew goes away once the selection replaces it
    local tab = vim.api.nvim_get_current_tabpage()
    vim.api.nvim_win_set_buf(0, selection_buf)
    local clipboard_buf = open_clipboard_side(filetype)
    map_close({ selection_buf, clipboard_buf }, tab, selection_buf)
    return selection_buf, clipboard_buf
end

return M
