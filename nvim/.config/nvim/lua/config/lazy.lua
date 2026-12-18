local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
if not (vim.uv or vim.loop).fs_stat(lazypath) then
    local lazyrepo = "https://github.com/folke/lazy.nvim.git"
    local out = vim.fn.system({ "git", "clone", "--filter=blob:none", "--branch=stable", lazyrepo, lazypath })
    if vim.v.shell_error ~= 0 then
        vim.api.nvim_echo({
            { "Failed to clone lazy.nvim:\n", "ErrorMsg" },
            { out, "WarningMsg" },
            { "\nPress any key to exit..." },
        }, true, {})
        vim.fn.getchar()
        os.exit(1)
    end
end
vim.opt.rtp:prepend(lazypath)

-- Own plugins live in this folder (see `dev` below).
local dev_path = vim.fn.expand("~/tools/nvim.projects")

-- reef.nvim: the shared library of this config and the own plugins. Some spec files require it while
-- lazy reads the specs, before lazy puts any plugin on the rtp. So
-- it is put on the rtp here, like lazy.nvim itself: the local clone in `dev_path`, else a GitHub clone
-- in lazy's plugin folder. `performance.rtp.paths` keeps it there through lazy's rtp reset, and the
-- `reef.nvim` spec (`dev = true`, same folders) lets `:Lazy update` update that clone.
local reefpath = dev_path .. "/reef.nvim"
if not (vim.uv or vim.loop).fs_stat(reefpath) then
    reefpath = vim.fn.stdpath("data") .. "/lazy/reef.nvim"
    if not (vim.uv or vim.loop).fs_stat(reefpath) then
        local reefrepo = "https://github.com/sergii-dudar/reef.nvim.git"
        local out = vim.fn.system({ "git", "clone", "--filter=blob:none", reefrepo, reefpath })
        if vim.v.shell_error ~= 0 then
            vim.api.nvim_echo({
                { "Failed to clone reef.nvim:\n", "ErrorMsg" },
                { out, "WarningMsg" },
                { "\nPress any key to exit..." },
            }, true, {})
            vim.fn.getchar()
            os.exit(1)
        end
    end
end
vim.opt.rtp:prepend(reefpath)

require("lazy").setup({
    -- stylua: ignore
    spec = {
        -- add LazyVim and import its plugins
        { "LazyVim/LazyVim", import = "lazyvim.plugins" },

        -- shared library of this config and the own plugins (on the rtp already, see reefpath above)
        { "sergii-dudar/reef.nvim", dev = true, lazy = true },

        -- import any extras modules here

        { import = "lazyvim.plugins.extras.dap.core" },
        { import = "lazyvim.plugins.extras.dap.nlua" }, -- jbyuki/one-small-step-for-vimkind config
        -- { import = "lazyvim.plugins.extras.test.core" },
        { import = "lazyvim.plugins.extras.ui.treesitter-context" },
        { import = "lazyvim.plugins.extras.coding.mini-surround" },
        -- { import = "lazyvim.plugins.extras.coding.mini-comment" },

        -- { import = "lazyvim.plugins.extras.formatting.prettier" },

        -- ========= editor =========
        -- { import = "lazyvim.plugins.extras.editor.telescope" },
        -- { import = "lazyvim.plugins.extras.editor.fzf" },
        { import = "lazyvim.plugins.extras.editor.neo-tree" },
        { import = "lazyvim.plugins.extras.editor.snacks_picker" },
        -- { import = "lazyvim.plugins.extras.editor.snacks_explorer" },

        -- { import = "lazyvim.plugins.extras.editor.harpoon2" }, -- own config using
        -- Off 2026-12-09: it asks the language server on every cursor move and every typed key, and snacks.words
        -- gives the same highlight in LSP buffers. To bring it back: uncomment, and remove
        -- `words = { enabled = true }` from plugins/snacks/init.lua, otherwise both run at once (the extra
        -- switches snacks.words off, that line switches it on again).
        -- { import = "lazyvim.plugins.extras.editor.illuminate" },
        { import = "lazyvim.plugins.extras.editor.mini-move" },
        -- { import = "lazyvim.plugins.extras.editor.inc-rename" }, -- issues with `spring-boot ls` disabled for now
        { import = "lazyvim.plugins.extras.coding.neogen" },
        --{ import = "lazyvim.plugins.extras.editor.navic" },
        { import = "lazyvim.plugins.extras.editor.outline" },
        -- { import = "lazyvim.plugins.extras.editor.overseer" },
        --{ import = "lazyvim.plugins.extras.editor.fzf" },
        -- { import = "lazyvim.plugins.extras.editor.refactoring" },
        --{ import = "lazyvim.plugins.extras.vscode" },

        --comment it if want to use `nvim-snippets`
        { import = "lazyvim.plugins.extras.coding.luasnip" },
        --{ import = "lazyvim.plugins.extras.coding.nvim-cmp" },
        { import = "lazyvim.plugins.extras.coding.blink" },

        -- ========= lang =========
        { import = "lazyvim.plugins.extras.lang.markdown" },
        { import = "lazyvim.plugins.extras.lang.json" },
        { import = "lazyvim.plugins.extras.lang.python" },
        { import = "lazyvim.plugins.extras.lang.yaml" },
        { import = "lazyvim.plugins.extras.lang.helm" },
        { import = "lazyvim.plugins.extras.lang.rego" },

        -- { import = "lazyvim.plugins.extras.lang.java" }, using exended own version
        { import = "lazyvim.plugins.extras.lang.sql" },
        { import = "lazyvim.plugins.extras.lang.terraform" },
        { import = "lazyvim.plugins.extras.lang.docker" },
        { import = "lazyvim.plugins.extras.lang.git" },
        { import = "lazyvim.plugins.extras.lang.toml" },
        { import = "lazyvim.plugins.extras.lang.rust" },
        -- { import = "lazyvim.plugins.extras.lang.haskell" },
        { import = "lazyvim.plugins.extras.lang.clangd" },
        -- { import = "lazyvim.plugins.extras.lang.cmake" },

        -- ========= langs that using not very often: =========
        -- { import = "lazyvim.plugins.extras.lang.go" },
        -- { import = "lazyvim.plugins.extras.lang.dotnet" },
        -- { import = "lazyvim.plugins.extras.lang.kotlin" },
        -- { import = "lazyvim.plugins.extras.lang.scala" },
        -- { import = "lazyvim.plugins.extras.lang.typescript" },

        -- ========= util =========
        --{ import = "lazyvim.plugins.extras.util.rest" },
        --{ import = "lazyvim.plugins.extras.util.project" },
        { import = "lazyvim.plugins.extras.util.dot" },

        -- ========= ai ==========
        { import = "lazyvim.plugins.extras.ai.sidekick" },
        -- { import = "lazyvim.plugins.extras.ai.copilot" },

        -- ========= git/gh ==========
        -- { import = "lazyvim.plugins.extras.util.octo" },

        -- ========= import/override with your plugins =========

        -- Per-language (main language) editor configs are loaded only for their project type, so
        -- e.g. java keymaps/plugins never appear in a rust project and vice-versa.
        { import = "plugins.editor.java", cond = function() return global.is_all or require("utils.lang.lang-project").is("java") end, },
        { import = "plugins.editor.rust", cond = function() return global.is_all or require("utils.lang.lang-project").is("rust") end, },
        -- { import = "plugins.editor.go", cond = function() return global.is_all or require("utils.lang.lang-project").is("go") end, },
        -- add more, or another main language, in can your proffessional language for example is `go` (see current infrastructure for details)

        -- general
        { import = "plugins.ui" },
        { import = "plugins.navigation" },
        { import = "plugins.editor" },
        -- the specs of the own plugins (`sergii-dudar/*`, see `dev` below), one file for each plugin
        { import = "plugins.editor.own" },
        { import = "plugins.editor.shell" },
        { import = "plugins.editor.lua" },
        { import = "plugins.snacks" },
        { import = "plugins.tools" },
        -- { import = "plugins.fun" },
        { import = "plugins" },
    },
    defaults = {
        -- By default, only LazyVim plugins will be lazy-loaded. Your custom plugins will load during startup.
        -- If you know what you're doing, you can set this to `true` to have all your custom plugins lazy-loaded by default.
        lazy = false,
        -- It's recommended to leave version=false for now, since a lot the plugin that support versioning,
        -- have outdated releases, which may break your Neovim install.
        version = false, -- always use the latest git commit
        -- version = "*", -- try installing the latest stable version for plugins that support semver
    },
    -- Own plugins: a spec with `dev = true` loads from `<path>/<repo name>` (no git pull, not in lazy-lock.json).
    -- Without that folder (another machine) lazy clones the plugin from GitHub instead.
    dev = {
        path = dev_path,
        fallback = true,
    },
    --install = { colorscheme = { "tokyonight", "habamax" } },
    checker = {
        -- off: every start ran a synchronous fast_check (190-280 ms) plus one `git log` spawn per plugin
        -- (~100, each blocking the main thread 4-27 ms on this Mac), measured 2026-11-19. Run `:Lazy check`.
        enabled = false, -- check for plugin updates periodically
        notify = false, -- notify on update
    }, -- automatically check for plugin updates
    performance = {
        rtp = {
            -- added after lazy's rtp reset: reef.nvim must be on the rtp while lazy reads the specs
            paths = { reefpath },
            -- disable some rtp plugins
            disabled_plugins = {
                "gzip",
                -- "matchit",
                -- "matchparen",
                -- "netrwPlugin",
                "tarPlugin",
                "tohtml",
                "tutor",
                "zipPlugin",
            },
        },
    },
})
