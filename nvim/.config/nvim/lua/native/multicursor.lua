-- Native multicursor keys (`:h multicursor`), set on require from `config/keymaps.lua`.
-- Built in: `Q` toggles a cursor (then only the primary moves), `{Visual}Q` a cursor per line, `zq{motion}` cursors
-- at every target (`zq*` = each match of the word), `gQ` restores, `g<C-a>` counter, `<C-LeftMouse>` toggles at the
-- click. Added below: a second `<C-q>` turns the Visual block started with `<C-q>` into cursors (`{Visual}Q`).
-- The native clear (`CTRL-L`) is tmux navigation here and `q=` cannot work because `q` is <Nop>, so `<Esc>`
-- below covers both. Native `]C` / `[C` (jump to the next/prev cursor) are left unmapped on purpose: not part of the
-- workflow, and in treesitter buffers LazyVim's "Next/Prev Class End" keys hide them anyway.
-- The multicursor.nvim setup this replaced is kept in `lua/plugins/archive/multicursor.lua`.

local mc_ns = vim.api.nvim_create_namespace("nvim.multicursor")

--- Whether the current buffer has native multicursors placed.
---@return boolean
local function has_cursors()
    return #vim.api.nvim_buf_get_extmarks(0, mc_ns, 0, -1, { limit = 1 }) > 0
end

--- Leaves a cursor at the primary and moves the primary one line down (1) or up (-1), [count] times; motions then
--- move all cursors ('follow').
---@param dir 1|-1
local function add_cursor_line(dir)
    for _ = 1, vim.v.count1 do
        local row, col = unpack(vim.api.nvim_win_get_cursor(0))
        vim.api.nvim_buf_set_extmark(0, mc_ns, row - 1, col, {})
        vim.cmd("normal! " .. (dir > 0 and "j" or "k"))
    end
    vim.bo.follow = true
end

vim.keymap.set("n", "<M-m>", function()
    add_cursor_line(1)
end, { desc = "Multicursor: add cursor below" })
vim.keymap.set("n", "<M-b>", function()
    add_cursor_line(-1)
end, { desc = "Multicursor: add cursor above" })

-- `<C-q>` starts a Visual block, and a second `<C-q>` turns the block into cursors (`{Visual}Q`: one per line, at
-- the cursor column, 'follow' on) instead of leaving Visual mode. From `v` / `V` it still switches to the block.
vim.keymap.set("x", "<C-q>", function()
    return vim.fn.mode() == "\22" and "Q" or "<C-q>"
end, { expr = true, desc = "Multicursor: Visual block to cursors" })

-- Clear highlights on search when pressing <Esc> in normal mode. With multicursors: after `Q` (only the primary
-- moves) the first press makes motions follow again; otherwise it clears the cursors (`gQ` brings them back).
vim.keymap.set("n", "<Esc>", function()
    if has_cursors() and not vim.bo.follow then
        vim.bo.follow = true
        return
    end
    vim.api.nvim_buf_clear_namespace(0, mc_ns, 0, -1)
    vim.cmd.nohlsearch()
end, { desc = "Clear search highlight / multicursors" })