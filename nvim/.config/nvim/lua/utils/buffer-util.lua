-- Buffer management utilities: list active buffers, open/close/focus by path.
--
-- • get_active_ls_buffers — list loaded work-filetype buffers (like :ls)
-- • close_buffer_by_path — close a buffer matching a path
-- • open_buffer_by_path — open or focus a buffer by path
-- • focus_right_if_neotree — move focus right when neo-tree is active
--
-- find_buf_by_path and open_scratch_split moved to reef.nvim (`reef.buffer`), the shared library of this config and
-- the own plugins.

local reef_buffer = require("reef.buffer")
local M = {}

local work_buffer_types = {
    java = true,
    lua = true,
    rust = true,
}

-- get loaded bufferIds list, same as by `:ls` command or telescope buffers
--- Return loaded buffers with work filetypes.
function M.get_active_ls_buffers()
    local buffers = vim.api.nvim_list_bufs()
    local active_buffers = {}
    for _, buf in ipairs(buffers) do
        -- local buff_file_type = vim.api.nvim_buf_get_option(buf, "filetype")
        local buff_file_type = vim.api.nvim_get_option_value("filetype", { buf = buf })
        if
            vim.api.nvim_buf_is_loaded(buf)
            -- and (vim.api.nvim_buf_get_option(buf, "buflisted") or work_buffer_types[buff_file_type])
            and (vim.api.nvim_get_option_value("buflisted", { buf = buf }) or work_buffer_types[buff_file_type])
        then
            table.insert(active_buffers, buf)
        end
    end

    return active_buffers
end

--- Close the buffer matching the given path.
function M.close_buffer_by_path(path)
    local buf = reef_buffer.find_buf_by_path(path)
    if buf then
        vim.api.nvim_buf_delete(buf, { force = false })
        return true
    end
    return false
end

--- Open or switch to the buffer at the given path.
function M.open_buffer_by_path(path)
    vim.cmd.edit(path)
end

--- Move focus right if neo-tree is active.
function M.focus_right_if_neotree()
    local buff_name = vim.fn.expand("%") -- neo-tree filesystem [1]
    if require("utils.string-util").starts_with(buff_name, "neo-tree filesystem") then
        vim.cmd("wincmd l")
    end
end

return M
