local neotree_util = require("utils.neotree-util")

return {
    "nvim-neo-tree/neo-tree.nvim",
    -- tag = "3.41.0",
    -- cond = require("utils.project-util").is_multifile_proj,
    keys = {
        -- Both open the tree in its current mode (files / changes / changes vs default branch), switched with
        -- E / C / M inside the tree
        { "<leader>e", neotree_util.toggle_context_explorer, desc = "Toggle Context Explorer" },
        { "<leader>E", neotree_util.toggle_explorer, desc = "Toggle Explorer (current mode)" },
        -- LazyVim's Git explorer key; the changes views are modes of the tree now
        { "<leader>ge", false },
    },
    opts = {
        source_selector = {
            winbar = false,
            statusline = false,
        },
        commands = {
            shared_copy = neotree_util.shared_copy,
            shared_copy_visual = neotree_util.shared_copy_visual,
            shared_paste = neotree_util.shared_paste,
            toggle_position = neotree_util.toggle_position,
            show_files = neotree_util.show_files,
            show_changes = neotree_util.show_changes,
            show_branch_changes = neotree_util.show_branch_changes,
        },
        window = {
            mappings = {
                --    e = 'none'
                -- ["l"] = "noop",
                -- ["h"] = "noop",
                ["/"] = "noop",
                ["\\"] = "open_vsplit",
                ["<esc>"] = "noop",
                -- No buffer-local mapping, so the global flash.nvim `s` jump works here too
                ["s"] = "none",
                ["|"] = "open_split",
                ["F"] = { "toggle_position", desc = "Toggle float / left sidebar" },
                -- Modes of the tree, remembered per tab while Neovim runs (<leader>e / <leader>E open the current one):
                -- Explorer (files), uncommitted Changes, changes vs Master. `C` was close_node, which `h` also does
                ["E"] = { "show_files", desc = "Mode: files" },
                ["C"] = { "show_changes", desc = "Mode: uncommitted changes" },
                ["M"] = { "show_branch_changes", desc = "Mode: changes vs default branch" },
                ["Y"] = "shared_copy",
                ["P"] = "shared_paste",
                ["c"] = {
                    function(state)
                        local node = state.tree:get_node()
                        local path = node:get_id()
                        vim.fn.setreg("+", path, "c")
                        vim.notify("Copied path: " .. path)
                    end,
                    desc = "[C]opy Path to [C]lipboard",
                },
                ["gc"] = {
                    function(state)
                        local node = state.tree:get_node()
                        local name = node.name
                        vim.fn.setreg("+", name, "c")
                        vim.notify("Copied name: " .. name)
                    end,
                    desc = "Copy file/dir name to clipboard",
                },
                ["gd"] = {
                    function(state)
                        state.group_empty_dirs = not state.group_empty_dirs
                        local manager = require("neo-tree.sources.manager")
                        manager.refresh(state.name)
                        vim.notify("group_empty_dirs: " .. tostring(state.group_empty_dirs))
                    end,
                    desc = "Toggle group empty dirs",
                },
            },
            --position = "float",
            popup = { -- settings that apply to float position only
                size = { height = "90%", width = "70%" },
                position = "50%", -- 50% means center it
            },
        },
        popup_border_style = "rounded", --'solid',
        filesystem = {
            filtered_items = {
                visible = false,
                hide_dotfiles = false,
                hide_gitignored = false,
                hide_by_name = {
                    ".neotreeignore",
                    ".ignore",
                    ".git",
                    ".idea",
                    ".settings",
                    ".project",
                    ".factorypath",
                    ".DS_Store",
                    "target",
                    "bin",
                    -- "gradle",
                    ".gradle",
                    "gradlew",
                    "gradlew.bat",
                    "build",
                    ".classpath",
                    -- ".rgignore"
                },
                hide_by_pattern = { -- uses glob style patterns
                    ".classpath.*",
                },
            },
            follow_current_file = {
                enabled = false, -- This will find and focus the file in the active buffer every time
                --               -- the current file is changed while the tree is open.
                leave_dirs_open = true, -- `false` closes auto expanded dirs, such as with `:Neotree reveal`
            },
            group_empty_dirs = true,
            -- Neo-tree does not need to be manually refreshed.
            -- manuall refresh if need: require("neo-tree.command").execute({ action = "refresh" })
            use_libuv_file_watcher = true,
        },
        git_status = {
            window = {
                mappings = {
                    -- neo-tree's default here is git_commit_and_push; keep Vim's `gg` (go to the top)
                    ["gg"] = "none",
                },
            },
        },
        event_handlers = {
            -- add relativenumber to neo-tree buffer
            {
                event = "neo_tree_buffer_enter",
                handler = function()
                    vim.opt_local.relativenumber = true
                    vim.opt_local.number = true
                    -- neo-tree sets cursorlineopt=line, which leaves the current line number on LineNr;
                    -- "both" also applies CursorLineNr (bold, see color-schema.lua)
                    vim.opt_local.cursorlineopt = "both"
                end,
            },
            {
                event = "after_render",
                --- Remember the tab's view (its mode) for <leader>e / <leader>E.
                handler = neotree_util.on_after_render,
            },
            {
                event = "file_opened",
                --- Files opened from the Git explorer: jump to the first change and align gitsigns with its base.
                handler = neotree_util.on_file_opened,
            },
            {
                event = "neo_tree_popup_input_ready",
                --- Keep rename inputs open when leaving insert mode with Esc, and go to normal mode.
                ---@param args { bufnr: integer }
                handler = function(args)
                    vim.keymap.set("i", "<esc>", vim.cmd.stopinsert, { noremap = true, buffer = args.bufnr })
                end,
            },
            -- automatically toggle file preview, not working if neotree opened, need manually toggle, but works great
            -- in case close\open tree that fully ok for my flow
            -- {
            --     event = 'after_render',
            --     handler = function ()
            --         local state = require('neo-tree.sources.manager').get_state('filesystem')
            --         if not require('neo-tree.sources.common.preview').is_active() then
            --             state.config = { use_float = false } -- or whatever your config is
            --             state.commands.toggle_preview(state)
            --         end
            --     end
            -- }
        },
        default_component_configs = {
            container = {
                -- The default "100%" clips every row to the window width (the clipped text is not in the buffer, so
                -- `zl` has nothing to scroll to). Size the container to the row instead, but never narrower than the
                -- window so right-aligned content (git status, last modified) keeps hugging the right edge.
                width = neotree_util.container_width,
            },
            type = {
                enabled = false,
                width = 10, -- width of the column
                required_width = 100, -- min width of window required to show this column
            },
            last_modified = {
                enabled = true,
                required_width = 100,
            },
            file_size = {
                enabled = false,
            },
        },
    },
}