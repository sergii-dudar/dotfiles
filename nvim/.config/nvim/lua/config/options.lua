-- Options are automatically loaded before lazy.nvim startup
-- Default options that are always set: https://github.com/LazyVim/LazyVim/blob/main/lua/lazyvim/config/options.lua
-- Add any additional options here

vim.opt.tabstop = 4 -- spaces for tabs
vim.opt.shiftwidth = 4 -- spaces for indent width
vim.opt.softtabstop = 4
vim.opt.expandtab = true
vim.opt.autoindent = true -- copy indent from current line when starting new one

vim.g.mapleader = " "
vim.g.maplocalleader = " "
vim.g.have_nerd_font = true
vim.g.lazyvim_picker = "snacks"
-- vim.o.mousemoveevent = true

vim.opt.wrap = false
-- vim.opt.showtabline = 2
-- vim.opt.cursorcolumn = true

-- Enable syntax highlighting
--vim.cmd('syntax on')

vim.opt.hlsearch = true
vim.opt.ignorecase = true
vim.opt.smartcase = false -- in case search by mixed case text, apply case-sensitive search (false, as in case pojo can be inconvenient to search getter\setter by field name etc)
vim.opt.incsearch = true

vim.opt.swapfile = false
vim.opt.number = true
vim.opt.relativenumber = true
vim.opt.numberwidth = 2 -- set width of line number column
vim.opt.backup = false

-- buffer
-- vim.opt.hidden = true
-- vim.opt.autowrite = true
-- vim.opt.autowriteall = true

-- clipboard
-- vim.opt.clipboard:append("unnamedplus") -- use system clipboard as default register
--vim.opt.clipboard = 'unnamedplus'
--vim.opt.clipboard = ''
-- Sync clipboard between OS and Neovim.
vim.schedule(function()
    vim.opt.clipboard = "unnamedplus"
end)

-- Preview substitutions live, as you type!
vim.opt.inccommand = "split"

-- Session
-- vim.opt.sessionoptions = {
--     "buffers",
--     "tabpages",
--     "globals",
-- }

vim.opt.showmode = false
vim.opt.scrolloff = 10 -- number of lines to keep above/below cursor
vim.opt.sidescrolloff = 2 -- number of columns to keep to the left/right of cursor
-- vim.opt.scrolloff = 0
vim.opt.signcolumn = "yes"
vim.opt.smartindent = true -- enable smart indentation
vim.opt.breakindent = true -- enable line breaking indentation

vim.opt.termguicolors = true
vim.opt.background = "dark"

vim.opt.cursorline = true

-- Enable mouse mode, useful for resizing splits, debugging etc
vim.opt.mouse = "a"
vim.opt.backspace = "indent,eol,start" -- allow backspace on indent, end of line or insert mode start position

-- split windows
vim.opt.splitright = true -- split vertical window to the right
vim.opt.splitbelow = true -- split horizontal window to the bottom

-- Set borders for all floating windows
vim.o.winborder = "rounded"
vim.opt.pumborder = "rounded" -- border for native popup-menu (completion/wildmenu/mouse popup), see :help 'pumborder'

-- Save undo history
vim.opt.undofile = true

-- Autoreload when file was changed outside of nvim
vim.opt.autoread = true

--LazyVim
vim.g.trouble_lualine = false
vim.g.lazyvim_lua_lsp = "emmylua_ls"

-- gf, gF (to file and line), gx
vim.opt.path:append("**")

-- disable snack annimations
vim.g.snacks_animate = false

-- unblevable/quick-scope
vim.g.qs_highlight_on_keys = { "f", "F", "t", "T" }

-- Improve diff experience
-- vim.opt.diffopt:append("algorithm:patience")
-- vim.opt.diffopt:append("indent-heuristic")

if vim.o.diff then
    vim.b.autoformat = false
    vim.diagnostic.enable(false)
    vim.b.completion = false
    -- vim.notify("Started in diff mode!", vim.log.levels.INFO)
    return
end

-- language
vim.opt.keymap = "ukrainian-custom"
vim.opt.iminsert = 0 -- English by default
vim.opt.imsearch = 0 -- English in search by default

local function open_tree_on_start()
    local project_util = require("utils.project-util")
    if project_util.is_multifile_proj() then
        -- vim.notify("opening neo tree...", vim.log.levels.INFO)
        if global.is_not_limited and project_util.is_init_open_neotree() then
            vim.schedule(function()
                -- `show` opens the tree without taking the focus (the restored file window keeps it), so nothing
                -- has to jump back to the right window afterwards
                -- vim.cmd("Neotree filesystem reveal left")
                vim.cmd("Neotree filesystem show reveal left")
            end)
        end

        -- restore current proj session
        --if vim.fn.argc(-1) == 0 and not vim.g.using_stdin then
        -- Save these to a different directory, so our manual sessions don't get polluted
        -- require("resession").load(vim.fn.getcwd(), { dir = "dirsession", silence_errors = true })

        -- if global.is_not_limited then
        require("persistence").load()
        -- end
        -- vim.cmd("clearjumps") -- clear jumplist from previous sessions so <C-o>/<C-i> stay within current project

        -- Snacks.picker.explorer()
    end
end

local init_nvim_group = vim.api.nvim_create_augroup("init_nvim_group", { clear = true })
vim.api.nvim_create_autocmd("UiEnter", {
    desc = "Open Neotree automatically",
    group = init_nvim_group,
    --pattern = { "*" },
    -- nested: the session is sourced inside this callback, and without it the BufRead/FileType autocmds of the
    -- restored buffers do not fire (no filetype, no treesitter, no LSP). That is what the 100 ms
    -- `wincmd l | e` timer below repaired by re-reading the buffer; with `nested` they fire during the restore.
    nested = true,
    callback = function()
        open_tree_on_start()

        -- open load buffer if opened in tab, or skip
        -- (replaced 2026-12-03 by `nested = true` above + `Neotree ... show`, which need no timing)
        -- local timer = vim.uv.new_timer()
        -- timer:start(
        --     100,
        --     0,
        --     vim.schedule_wrap(function()
        --         -- if pcall(vim.cmd, "wincmd l") then
        --         --     vim.schedule(function()
        --         --         -- pcall(vim.cmd, "e")
        --         --         pcall(vim.cmd, "filetype detect")
        --         --         -- pcall(vim.cmd, "bufdo e") -- reload all opened tabs (buffers) after startup
        --         --     end)
        --         -- end
        --         -- pcall(vim.cmd, "wincmd l | filetype detect")
        --         pcall(vim.cmd, "wincmd l | e")
        --         timer:close()
        --     end)
        -- )

        -- vim.schedule(function()
        --     if pcall(vim.cmd, "wincmd l") then
        --         Snacks.notify.info("Here 1")
        --         vim.schedule(function()
        --         Snacks.notify.info("Here 2")
        --             pcall(vim.cmd, "e")
        --         end)
        --     end
        -- end)
        -- end
    end,
})
