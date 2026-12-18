-- Overseer panel helper.
--
-- • overseer_open — open overseer panel at bottom
--
-- save_position, preserve_cursor, restore_position and bot_split moved to reef.nvim (`reef.window`), the shared
-- library of this config and the own plugins: one saved position for both.

local reef_window = require("reef.window")

local M = {}

---@param opts nil|overseer.WindowOpts
function M.overseer_open(opts)
    reef_window.save_position()
    require("overseer").open(opts)
    reef_window.preserve_cursor()
end

return M
