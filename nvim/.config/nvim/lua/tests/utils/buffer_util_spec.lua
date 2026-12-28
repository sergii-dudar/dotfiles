local helper = require("reef.spec_helper")

describe("utils.buffer-util", function()
    local buffer_util
    ---@type table<string, any>
    local state

    before_each(function()
        _, state = helper.reset_vim()
        buffer_util = helper.reload("utils.buffer-util")
    end)

    after_each(function()
        helper.clear_stub_modules({ "utils.buffer-util", "utils.nvim.window-util" })
    end)

    it("returns loaded listed buffers and loaded work-filetype buffers", function()
        -- given
        state.buffers = { 1, 2, 3, 4 }
        state.loaded_buffers = { [1] = true, [2] = true, [3] = true, [4] = false }
        state.buffer_options = {
            [1] = { filetype = "txt", buflisted = true },
            [2] = { filetype = "java", buflisted = false },
            [3] = { filetype = "help", buflisted = false },
            [4] = { filetype = "lua", buflisted = true },
        }

        -- when
        local active = buffer_util.get_active_ls_buffers()

        -- then
        assert.are.same({ 1, 2 }, active)
    end)

    it("deletes the matching buffer by path", function()
        -- given
        state.buffers = { 9 }
        state.loaded_buffers = { [9] = true }
        state.buffer_names = { [9] = "/repo/delete.lua" }

        -- when
        local closed = buffer_util.close_buffer_by_path("/repo/delete.lua")

        -- then
        assert.is_true(closed)
        assert.are.same({ bufnr = 9, opts = { force = false } }, state.deleted_buffer)
    end)

    it("returns false when closing a missing buffer by path", function()
        -- given
        state.buffers = {}

        -- when
        local closed = buffer_util.close_buffer_by_path("/repo/missing.lua")

        -- then
        assert.is_false(closed)
        assert.is_nil(state.deleted_buffer)
    end)

    it("opens a path through vim.cmd.edit", function()
        -- given
        local path = "/repo/open.lua"

        -- when
        buffer_util.open_buffer_by_path(path)

        -- then
        assert.are.equal("edit /repo/open.lua", state.commands[1])
    end)

    it("moves focus right only from a neo-tree buffer", function()
        -- given
        vim.fn.expand = function()
            return "neo-tree filesystem [1]"
        end

        -- when
        buffer_util.focus_right_if_neotree()

        -- then
        assert.are.equal("wincmd l", state.commands[1])
    end)

    it("does not move focus from a regular buffer", function()
        -- given
        vim.fn.expand = function()
            return "/repo/init.lua"
        end

        -- when
        buffer_util.focus_right_if_neotree()

        -- then
        assert.are.same({}, state.commands)
    end)
end)
