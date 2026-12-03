-- https://github.com/folke/snacks.nvim/blob/main/docs/debug.md
_G.dd = function(...)
    -- Show a notification with a pretty printed dump of the object(s) with lua treesitter highlighting and the location of the caller
    Snacks.debug.inspect(...)
end
_G.bt = function()
    -- Show a notification with a pretty backtrace
    Snacks.debug.backtrace()
end
-- vim.print shows through Snacks; before Snacks is loaded (first install, an error early in startup) it falls back
-- to the built-in, so the real error is printed instead of "attempt to index global 'Snacks'".
local builtin_print = vim.print
vim.print = function(...)
    if _G.Snacks then
        return _G.dd(...)
    end
    return builtin_print(...)
end
require("utils.global-util")

-- bootstrap lazy.nvim, LazyVim and your plugins
require("config.lazy")

-- Snacks.debug.inspect("Testing", 123, nil, { dsf = "sdfsd" })
