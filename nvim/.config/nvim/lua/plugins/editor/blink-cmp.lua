-- local buffer_util = require("utils.buffer-util")

-- local json_string = '{"name": "Neovim", "version": 0.10, "is_editor": true, "plugins": ["telescope", "lsp"]}'
-- local data_table = vim.json.decode(json_string)
-- dd(data_table)

--- Whether the current buffer is a DAP REPL or a dap-ui element. The same test as
--- `require("cmp_dap").is_dap_buffer()`, written out here: blink calls this for every buffer, and requiring
--- cmp_dap loads cmp-dap and nvim-dap with it.
---@return boolean
local function is_dap_buffer()
    -- return require("cmp_dap").is_dap_buffer()
    local filetype = vim.bo.filetype
    return filetype == "dap-repl" or vim.startswith(filetype, "dapui_")
end

return {
    {
        -- Completion source for the DAP REPL (the `dap` provider below, through blink.compat). Loaded with the
        -- first REPL / dap-ui input buffer: as a dependency of blink.cmp it pulled nvim-dap and dap-ui in together
        -- with blink, before the first paint of a Java project and at the first insert elsewhere (~60 ms,
        -- measured 2026-12-09).
        "rcarriga/cmp-dap",
        ft = { "dap-repl", "dapui_watches", "dapui_hover" },
    },
    {
        "saghen/blink.compat",
        version = "*",
        lazy = true,
        opts = {},
    },
    {
        -- Own plugin: MapStruct `@Mapping` path completion (the `mapstruct` blink provider below), path
        -- goto and the MapStruct-aware `gr` (utils/lang/java/lsp-java.lua), method types for
        -- diagnostics-resolver.nvim. Not in plugins/editor/java: blink asks for the source in every `java` buffer,
        -- also outside a Java project. lazy loads it at the first require("mapstruct...") and then calls
        -- require("mapstruct").setup(opts).
        "sergii-dudar/mapstruct.nvim",
        dev = true,
        lazy = true,
        dependencies = { "sergii-dudar/reef.nvim" },
        opts = {
            -- Defaults: mapstruct.nvim lua/mapstruct/config.lua.
            --
            -- Required, no default in the plugin: the server jar (scripts/java/install_mapstruct_path_explorer_server.sh).
            jar_path = "~/tools/java-extensions/mapstruct/mapstruct-path-explorer-repo/target/mapstruct-path-explorer.jar",
            --
            -- Keep this at WARN. The level is forwarded to the out-of-process Java
            -- server via -Dmapstruct.log.level, and at DEBUG the server dumps its
            -- entire project classpath (~334 lines) on *every* explore_path request.
            -- Neovim then mirrors all of that server stdout to disk on its event loop
            -- (server.lua on_stdout -> log.debug -> io.open/write/close per line),
            -- which starves the socket-read/response callbacks and makes completion
            -- feel slow even though the server answers in ~10ms. WARN silences the
            -- per-request firehose on both sides. Raise to DEBUG only when actively
            -- troubleshooting the MapStruct engine.
            log_level = vim.log.levels.WARN,
            -- `gr` picker: the same layout as the standard lsp_references picker (plugins/snacks/configs).
            picker_layout = "custom_vertical",
            -- Plain `gr` in a project file searches with jdtls `java.search.scope` = projectOnly (~1 s); the
            -- configured `all` (utils/java/jdtls-config-util.lua) parses every attached library source (minutes).
            project_search_scope = "projectOnly",
            -- Class names of the files where MapStruct completion, path goto and the MapStruct `gr` work
            -- (Lua patterns, unanchored). The plugin default is { "Mapper" }; "Builder" adds builder classes.
            mapper_file_patterns = { "Mapper", "Builder" },
        },
    },
    {
        "saghen/blink.cmp",
        enabled = true,
        dependencies = {
            --"hrsh7th/cmp-cmdline",
            "nvim-tree/nvim-web-devicons",
            "onsails/lspkind.nvim",
            --"echasnovski/mini.icons",
            -- "rcarriga/cmp-dap", -- own spec above, loaded by filetype
        },
        opts = {
            keymap = {
                -- https://cmp.saghen.dev/configuration/keymap.html#presets
                preset = "enter",
                -- ["<Tab>"] = {
                --     LazyVim.cmp.map({ "snippet_forward", "ai_accept" }),
                --     "fallback",
                -- },
                -- ["<C-k>"] = { "select_prev", "fallback" },
                -- ["<C-j>"] = { "select_next", "fallback" },
                -- ["<C-h>"] = {
                --     function()
                --         require("pretty_hover").close()
                --     end,
                -- },
                ["<C-u>"] = { "scroll_signature_up", "fallback" },
                ["<C-d>"] = { "scroll_signature_down", "fallback" },

                -- default in all keymap presets
                ["<C-k>"] = { "show_signature", "hide_signature", "fallback" },

                -- ["<Space>"] = { "select_and_accept", "fallback" },
                -- ["<C-h>"] = { "show_signature", "hide_signature", "fallback" },
                -- show_and_insert_or_accept_single
                -- ["<C-space>"] = { "show_and_insert_or_accept_single", "show_documentation", "hide_documentation" },

                -- show with a list of providers
                -- ["<C-space>"] = {
                --     function(cmp)
                --         cmp.show({ providers = { "snippets" } })
                --     end,
                -- },
                -- control whether the next command will be run when using a function
            },
            fuzzy = {
                implementation = "rust", -- prefer_rust_with_warning(default)|prefer_rust|rust|lua
            },
            enabled = function()
                -- vim.bo.buftype ~= 'prompt' and vim.b.completion ~= false -- default
                return vim.bo.buftype ~= "prompt" or is_dap_buffer()
            end,
            completion = {
                accept = {
                    -- How long an accept waits for `completionItem/resolve` before inserting the item as it came
                    -- in the list; on timeout blink inserts WITHOUT the resolved additionalTextEdits, i.e. without
                    -- the import. jdtls (like most servers) defers imports and text edits to resolve; measured
                    -- 2026-10-30 on a warm jdtls: 2-85 ms per resolve, 100-265 ms right after start, while the
                    -- default here is 100 ms — an item accepted quickly after the server started lost its import.
                    resolve_timeout_ms = 500,
                },
                menu = {
                    auto_show = true,
                    scrollbar = false,
                    border = "rounded",
                    draw = {
                        columns = {
                            { "kind_icon", "label", "label_description", gap = 2 },
                            { "kind" },
                            { "source_name" },
                            -- { "source_id" },
                        },
                        -- components = { -- mini.icons
                        --     kind_icon = {
                        --         text = function(ctx)
                        --             local kind_icon, _, _ = require("mini.icons").get("lsp", ctx.kind)
                        --             return kind_icon
                        --         end,
                        --         -- (optional) use highlights from mini.icons
                        --         highlight = function(ctx)
                        --             local _, hl, _ = require("mini.icons").get("lsp", ctx.kind)
                        --             return hl
                        --         end,
                        --     },
                        --     kind = {
                        --         -- (optional) use highlights from mini.icons
                        --         highlight = function(ctx)
                        --             local _, hl, _ = require("mini.icons").get("lsp", ctx.kind)
                        --             return hl
                        --         end,
                        --     },
                        -- },
                        components = { -- nvim-web-devicons
                            kind_icon = {
                                text = function(ctx)
                                    local icon = ctx.kind_icon
                                    if vim.tbl_contains({ "Path" }, ctx.source_name) then
                                        local dev_icon, _ = require("nvim-web-devicons").get_icon(ctx.label)
                                        if dev_icon then
                                            icon = dev_icon
                                        end
                                    elseif ctx.source_name == "mapstruct" then
                                        -- Use appropriate icon for MapStruct fields/methods
                                        icon = require("lspkind").symbol_map[ctx.kind] or "󰜢"
                                    else
                                        icon = require("lspkind").symbol_map[ctx.kind]
                                    end

                                    return (icon or "󰦗") .. ctx.icon_gap
                                end,

                                -- Optionally, use the highlight groups from nvim-web-devicons
                                -- You can also add the same function for `kind.highlight` if you want to
                                -- keep the highlight groups in sync with the icons.
                                highlight = function(ctx)
                                    local hl = ctx.kind_hl
                                    if vim.tbl_contains({ "Path" }, ctx.source_name) then
                                        local dev_icon, dev_hl = require("nvim-web-devicons").get_icon(ctx.label)
                                        if dev_icon then
                                            hl = dev_hl
                                        end
                                    end
                                    return hl
                                end,
                            },
                            source_name = {
                                text = function(ctx)
                                    if ctx.source_name == "mapstruct" then
                                        -- return "[MS]" -- Short display for MapStruct
                                        return "MapStruct"
                                    end
                                    return ctx.source_name
                                end,
                            },
                        },
                    },
                },
                documentation = {
                    auto_show = true,
                    window = {
                        border = "rounded",
                    },
                    draw = function(opts)
                        if opts.item and opts.item.documentation and opts.item.documentation.value then
                            if opts.item.client_name == "jdtls" then
                                -- opts.item.documentation.value = require("utils.java.jdtls-util").fix_hover_links(opts.item.documentation.value)
                                opts.item.documentation.value =
                                    require("utils.java.jdtls-util").convert_markdown_links_to_references(
                                        opts.item.documentation.value
                                    )
                            end
                            local out = require("pretty_hover.parser").parse(opts.item.documentation.value)
                            opts.item.documentation.value = out:string()
                        end

                        opts.default_implementation(opts)
                    end,
                },
                ghost_text = {
                    enabled = true,
                    show_with_menu = true,
                },
            },
            -- Experimental signature help support
            signature = { -- disabled as using lsp doc
                enabled = true,
                window = {
                    border = "rounded",
                    show_documentation = true, -- to only show the signature, and not the documentation.
                    -- direction_priority = { "n", "s" },
                    direction_priority = { "s" }, -- Options are 'n' (north/up) or 's' (south/down)
                },
            },
            cmdline = {
                keymap = {
                    -- recommended, as the default keymap will only show and select the next item
                    -- ["<Tab>"] = { "show", "accept" },
                    -- ["<Tab>"] = { "accept" },
                    ["<CR>"] = { "accept_and_enter", "fallback" },
                    ["<C-k>"] = { "select_prev", "fallback" },
                    ["<C-j>"] = { "select_next", "fallback" },
                    -- ["<C-k>"] = { "show_signature", "hide_signature", "fallback" },
                    -- ["C-<Space>"] = { "accept", "fallback" },
                },
                enabled = true,
                -- keymap = { preset = "inherit" },
                -- completion = { menu = { auto_show = true } },
                sources = function()
                    local type = vim.fn.getcmdtype()
                    if type == "/" or type == "?" then
                        return { "buffer" }
                    end
                    if type == ":" then
                        return { "cmdline", "path" }
                    end
                    return {}
                end,
            },
            sources = {
                providers = {
                    lsp = { fallbacks = {} },
                    path = {
                        opts = {
                            show_hidden_files_by_default = true,
                            -- ignore_root_slash = true,
                        },
                    },
                    dap = {
                        name = "dap",
                        module = "blink.compat.source",
                        enabled = is_dap_buffer,
                    },
                    -- Buffer completion from all open buffers
                    -- buffer = {
                    --     opts = {
                    --         -- get all buffers, even ones like neo-tree
                    --         -- get_bufnrs = vim.api.nvim_list_bufs,
                    --
                    --         -- or (recommended) filter to only "normal" buffers
                    --         -- get_bufnrs = function()
                    --         --     return vim.tbl_filter(function(bufnr)
                    --         --         return vim.bo[bufnr].buftype == ""
                    --         --     end, vim.api.nvim_list_bufs())
                    --         -- end,
                    --
                    --         get_bufnrs = buffer_util.get_active_ls_buffers,
                    --     },
                    -- },
                    mapstruct = {
                        name = "mapstruct",
                        -- mapstruct.nvim (own plugin, spec above); its options are in that spec's `opts`.
                        module = "mapstruct.blink",
                        -- The source is IPC-backed (out-of-process Java server) and its context
                        -- resolution warms caches off the main loop, so it answers late relative
                        -- to the keystroke that triggered it. Declaring it async makes blink emit
                        -- list.show/hide at request time, which stops the 500ms loading timer up
                        -- front — otherwise a response that arrives after the context id has moved
                        -- on (e.g. you keep typing past the `.`) is silently dropped and the
                        -- `󰦗 Loading...` menu strands forever. This is only safe now that the
                        -- resolver no longer blocks the main loop (see mapstruct.nvim lua/mapstruct/context.lua).
                        async = true,
                    },
                },
                per_filetype = {
                    ["dap-repl"] = { "dap", "lsp", "path", "buffer" },
                    ["dapui_watches"] = { "dap", "lsp", "path", "buffer" },
                    ["dapui_hover"] = { "dap", "lsp", "path", "buffer" },
                    java = { inherit_defaults = true, "mapstruct" },
                },
                default = { "lsp", "path", "snippets", "buffer" },
                -- default = { "mapstruct" },
            },
            -- snippets = { preset = 'default' | 'luasnip' | 'mini_snippets' },
            snippets = { preset = "luasnip" },
        },
    },
}
