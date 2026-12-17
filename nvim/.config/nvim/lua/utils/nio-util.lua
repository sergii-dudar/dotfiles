-- Async nvim-nio wrappers: bridging Snacks pickers and vim.ui to coroutine-based flow.
--
-- • select — async single-item picker (wraps Snacks.picker.select)
-- • input — async text input (wraps Snacks.input)
-- • multi_select — async multi-select picker with tab-toggle (the picker is reef.snacks.picker.multi_select)
-- • run — run an async function in a new nio coroutine

local nio = require("nio")
local reef_picker = require("reef.snacks.picker")

local M = {}

M.select = nio.wrap(function(items, prompt, callback)
    Snacks.picker.select(items, { prompt = prompt }, callback)
end, 3)

M.input = nio.wrap(function(prompt, callback)
    Snacks.input({ prompt = prompt }, callback)
end, 2)

--- Multi-select picker bridged to nio.
--- Items must have a `.name` field for display.
--- Optional item `.chunks` or `.format()` customizes Snacks-highlighted display.
--- Tab toggles selection, Enter confirms.
--- Returns selected items list or nil on cancel.
---@param items table[]
---@param prompt string
---@return table[]|nil
M.multi_select = nio.wrap(reef_picker.multi_select, 3)

M.run = nio.run

return M
