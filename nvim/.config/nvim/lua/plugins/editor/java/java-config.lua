-- local jdtlsc_util = require("utils.java.jdtls-config-util")
local java_util = require("utils.java.java-common")
-- local notify_title = { title = "Spring Boot Tools LS" }
--vim.lsp.set_log_level("warn")

-- Source of jdtls. `true`: the jdtls and/or the lombok.jar downloaded by hand into ~/tools/lsp/jdtls, each
-- one only when it is there (jdtls_home / jdtls_lombok_jar in jdtls-config.lua). `false`: always the Mason
-- package. Restart nvim after a change.
--
-- How to use a manual jdtls (for example when the latest Mason jdtls has an issue):
--   1. Download the archive, for example
--      https://download.eclipse.org/jdtls/snapshots/jdt-language-server-1.61.0-202609031315.tar.gz
--      (other versions: https://download.eclipse.org/jdtls/).
--   2. Unpack it into ~/tools/lsp/jdtls, so that ~/tools/lsp/jdtls/bin/jdtls exists.
--   3. Optional: put a lombok.jar into ~/tools/lsp/jdtls (https://projectlombok.org/downloads/lombok.jar,
--      edge release: https://projectlombok.org/download-edge). Without it the Mason lombok.jar is used.
--   4. Set the flag below to `true`.
--   5. Start nvim again.
--   6. Read the last `jdtls:` line in ~/.local/state/nvim/logs/jdtls-config.log to see the source in use.
vim.g.java_jdtls_manual = true

-- stylua: ignore start

-- ---------------------------- java parse trace ----------------------------
vim.keymap.set("v", "<leader>jtp", function() require("utils.java.java-trace").parse_selected_trace_to_qflist() end, { desc = "[J]ava selected [t]race [p]arse to qflist" })
vim.keymap.set("n", "<leader>jtp", function() require("utils.java.java-trace").parse_buffer_trace_to_qflist() end, { desc = "[J]ava buffer [t]race [p]arse to qflist" })
vim.keymap.set("n", "<leader>jtl", function() require("utils.java.java-trace").parse_current_line_trace_to_qflist() end, { desc = "[J]ava [t]race current [l]ine parse to qflist" })
vim.keymap.set("n", "<leader>jtb", function() require("utils.java.java-trace").parse_trace_under_cursor_and_open_in_buffer() end, { desc = "[J]ava [t]race current line open in [b]uffer" })
-- vim.keymap.set("n", "<leader>jts", function() Snacks.scratch({ name = "Stack Trace Scratch", ft = "log" }) end, { desc = "[J]ava [t]race [s]cratch buffer" })
vim.keymap.set("n", "<leader>jts", function() require("utils.java.java-trace-scratch").openStackTraceScratch() end, { desc = "[J]ava [t]race [s]cratch buffer" })

-- map("n", "<leader>xh", function() require("utils.java.java-trace").highlight_java_test_trace_current_buf() end, { desc = "Highlight java stack trace" })
-- map("v", "<leader>xh", function() require("utils.java.java-trace").highlight_java_trace_selected() end, { desc = "Highlight java stack trace" })

-- ---------------------------- jdt links navigations, especially useful on jdtls hover navigations to decompiles classes
vim.keymap.set("n", "<leader>jla", function() require("utils.java.jdtls-util").extract_and_open_current_line_all_jdt_link() end, { desc = "Open [j]dt [l]inks [a]ll" })
vim.keymap.set("n", "<leader>jlc", function() require("utils.java.jdtls-util").extract_and_open_cursor_position_jdt_link() end, { desc = "Open [j]dt [l]ink Under [c]ursor" })
vim.keymap.set("n", "<leader>jlf", function() require("utils.java.jdtls-util").extract_and_open_current_line_first_jdt_link() end, { desc = "Open [j]dt [l]ink [f]irst" })

-- ---------------------------- class <-> record conversion (treesitter based)
vim.keymap.set("n", "<leader>jC", function() require("utils.java.class-record-converter").toggle() end, { desc = "[J]ava toggle [C]lass <-> record" })

-- ---------------------------- jdtls clean up (java.cleanup.actions, on demand) ----------------------------
-- :JavaCleanup (diff preview, <CR> applies) / :JavaCleanup! (apply) / :JavaCleanupNotifyToggle (on-save report)
-- / :JavaCleanupHintsToggle (on-save hint diagnostics, <leader>cj applies the one under the cursor).
-- Keep only the on-demand picker: setup({ notify_on_save = false, hints_on_save = false }).
-- Switch the feature off entirely: comment this call and the <leader>jcu / <leader>jcU keys below.
require("utils.java.jdtls-cleanup").setup()

-- ---------------------------- code actions & lsp based extensions
-- vim.keymap.set("n", "<leader>cI", function() require("utils.java.java-import-util").import_class_and_replace() end, { desc = "[I]mport fqn class package and apply simple name" })
-- -- { "<leader>ci", function() require("utils.lsp-util").code_action.apply("Add all missing imports") end, desc = "Add all missing imports [jdtls]", }),
-- vim.keymap.set("n", "<leader>ce", function() require("utils.lsp-util").code_action.toggle("Change body expression to block", "Change body block to expression") end, { desc = "Toggle method body block/expression [jdtls]" })
-- vim.keymap.set("n", "<leader>ci", function() require("utils.lsp-util").code_action.resolve_imports() end, { desc = "Resolve imports [jdtls]" })
-- vim.keymap.set("n", "<leader>cc", function()
--     local action_names = require("utils.lang.java.lsp-java").code_action_auto_resolve_match_names
--     require("utils.lsp-util").code_action.resolve_context(action_names)
-- end, { desc = "Context Apply First Code Action [jdtls]" })

-- stylua: ignore end

--- Dispatch Java context navigation, preferring Spring Boot property targets when available.
local function goto_java_context_under_cursor()
    if require("utils.java.spring-boot-properties-goto").goto_property_definition() then
        return
    end
    require("utils.java.goto-file-under-cursor").goto_under_cursor()
end

return {
    {
        "folke/which-key.nvim",
        optional = true,
        opts = {
            spec = {
                { "<leader>j", group = "+java" },
                { "<leader>jt", group = "+java traces" },
                { "<leader>jl", group = "+jdtls links" },
                { "<leader>jc", group = "+jdtls code/compile" },
                { "<leader>jd", group = "+jdtls data control" },
            },
        },
    },
    {
        "folke/snacks.nvim",
        -- stylua: ignore
        keys = {
            -- { "<leader>b,", function() LazyVim.pick("files", { root = false, cwd = require("reef.java.common").get_buffer_project_path() }) end, desc = "Find File (Root of buffer)" },
            -- { "<leader>b/", function() LazyVim.pick("live_grep", { root = false, cwd = require("reef.java.common").get_buffer_project_path() }) end, desc = "Grep (Root of buffer)" },
            { "<leader>b,", function()
                local path = require("reef.java.common").get_buffer_project_path()
                local name = vim.fn.fnamemodify(path, ":t:r")
                Snacks.picker.files({ cwd = path, title = "Files in: " .. name })
            end, desc = "Find File (Root of buffer)" },
            { "<leader>b/", function()
                local path = require("reef.java.common").get_buffer_project_path()
                local name = vim.fn.fnamemodify(path, ":t:r")
                Snacks.picker.grep({ cwd = path, title = "Grep in: " .. name })
            end, desc = "Grep (Root of buffer)" },
        },
    },
    -- java code actions & lsp based extensions
    {
        "neovim/nvim-lspconfig",
        opts = {
            servers = {
                jdtls = {
                    -- stylua: ignore
                    keys = {
                        { "<leader>cI", function() require("utils.java.java-import-util").import_class_and_replace() end,  desc = "[I]mport fqn class package and apply simple name" },
                        { "<leader>cR", function() require("java-refactor-resolver.integrations").snacks_rename_current() end, desc = "Rename File (Java)" },
                        -- { "<leader>ci", function() require("utils.lsp-util").code_action.apply("Add all missing imports") end, desc = "Add all missing imports [jdtls]", }),
                        { "<leader>ce", function() require("utils.lsp-util").code_action.toggle("Change body expression to block", "Change body block to expression") end, desc = "Toggle method body block/expression [jdtls]" },
                        { "<leader>ci", function() require("utils.lang.java.lsp-java").resolve_imports() end, desc = "Resolve imports [jdtls]" },
                        { "<leader>cj", function() require("diagnostics-resolver").resolve_current() end, desc = "Resolve Java Diagnostic" },
                        { "<leader>jr", function() require("utils.java.method-reference-toggle").toggle() end, desc = "Toggle Java Method Reference [jdtls]" },
                        -- `java.search.scope` - all | main | projectOnly (see jdtls config)
                        { "gR", function() require("utils.lang.lsp-navigation").references({ scope = "all" }) end, desc = "References (all scope: + libraries + tests)", nowait = true },
                        { "gM", function() require("utils.lang.lsp-navigation").references({ scope = "main" }) end, desc = "References (main scope: + libraries, no tests)" },
                        { "<leader>cc", function()
                            local action_names = require("utils.lang.java.lsp-java").code_action_auto_resolve_match_names
                            require("utils.lsp-util").code_action.resolve_context(action_names)
                        end,  desc = "Context Apply First Code Action [jdtls]" }
                    },
                },
            },
        },
    },
    -- JDTLS config based on LazyVim with Spring-Boot Tools LS support
    {
        "mfussenegger/nvim-jdtls",
        -- cond = java_util.is_java_project(),
        -- cond = global.is_not_limited,
        dependencies = {
            "mason-org/mason.nvim",
            "JavaHello/spring-boot.nvim",
        },
        -- stylua: ignore
        keys = {
            { "<leader>jcc", ":JdtCompile<CR>", desc = "JDTLS Compile" },
            { "<leader>jcf", ":JdtCompile full<CR>", desc = "JDTLS [C]ompile [F]ull" },
            { "<leader>jci", ":JdtCompile incremental<CR>", desc = "JDTLS [C]ompile [I]ncremental" },
            { "<leader>jcu", ":JavaCleanup<CR>", desc = "JDTLS Clean [U]p preview (diff, <CR> applies)" },
            { "<leader>jcU", ":JavaCleanup!<CR>", desc = "JDTLS Clean [U]p apply" },
            -- In general, when something is not working, “:JdtRestart” might fix things.
            { "<leader>jdr", ":JdtRestart<CR>", desc = "JDTLS [R]estart" },
            { "<leader>jdt", ":JdtlsToggle<CR>", desc = "JDTLS [T]oggle" },
            -- { "<leader>jds", ":JdtlsStop<CR>", desc = "JDTLS [s]top" },
            -- { "<leader>jdS", ":JdtlsStart<CR>", desc = "JDTLS [S]tart" },
            -- If you add a dependency to the POM or change one of the existing dependencies version, 
            -- you must run “:JdtUpdateConfig” so the Java LSP can download the new dependencies.
            -- { "<leader>jdu", ":JdtUpdateConfig<CR>", desc = "JDTLS Update Config" },
            { "<leader>jdu", function()
                -- jdtls' update_project_config() sends the deprecated singular
                -- `java/projectConfigurationUpdate` as an LSP *request*, but the server
                -- implements it as a @JsonNotification -> newer lsp4j throws
                -- "Local endpoint returned null from its request method". Send the
                -- non-deprecated plural method as a notification, scoped to this buffer.
                -- Works from a Java file and from the build file itself (pom.xml, build.gradle): jdtls is not
                -- attached to build files, so utils.java.jdtls-project-config finds the client through its
                -- workspace root (and writes an unsaved build file first). Manual counterpart of
                -- `java.configuration.updateBuildConfiguration = "disabled"`: no prompt on pom changes.
                require("utils.java.jdtls-project-config").update(0)
            end, desc = "JDTLS Update Config [module of current buf / pom.xml]" },
            { "<leader>jdU", function()
                require("jdtls").update_projects_config({ select_mode = "all" })
                require("deps-explorer").reset()
            end, desc = "JDTLS Update Config [all modules]" },
            -- In case of misalignments of the workspace, e.g., if you wipe the local Maven cache (“~/.m2/repository”) when restarting 
            -- an already opened project, you get errors due to unresolved dependencies, you can run “:JdtWipeDataAndRestart”
            -- which will resolve the Maven dependencies from scratch
            { "<leader>jdf", ":JdtWipeDataAndRestart<CR>", desc = "JDTLS Wipe Data and [F]ull Restart" },
            { "<leader>jdg", function()
                local path = require("reef.java.common").get_buffer_project_path()
                local dir = require("reef.java.common").get_build_layout(path).generated_annotations_dir
                vim.fn.delete(dir, "rf")
                vim.notify("Cleared: " .. dir)
                require("jdtls").update_project_config()
            end, desc = "Clear generated-sources and refresh JDTLS" },
            -- pkill -f jdtls; pkill -f 'org.eclipse.equinox.launcher'   # kill all JDTLS java procs
            -- rm -rf ~/.cache/nvim/jdtls/<project>                       # then wipe
            { "<leader>tg", function() require("jdtls.tests"):generate() end, desc = "[G]enerate Tests (jdtls)", },
            { "<leader>tj", function() require("jdtls.tests").goto_subjects() end, desc = "[J]ump to tests (jdtls)", },
            -- Proj Dependency Search: 
            { "<leader>j,", function() require("deps-explorer").find_files() end, desc = "Find File in Dependencies", },
            { "<leader>j/", function() require("deps-explorer").grep() end, desc = "Grep in Dependencies", },
            { "<leader>jw", function() require("deps-explorer").grep_word() end, desc = "Grep Word (cword) in Dependencies", },
            { "<leader>je", function() require("deps-explorer").explore() end, desc = "Explore Dependency (jar)" },
            { "<leader>jj", goto_java_context_under_cursor, desc = "Spring property goto/grep / FQN / file" },
            { "<leader>ji", function() require("deps-explorer").quick_import() end, desc = "Static Import Quick" },
            { "<leader>jI", function() require("deps-explorer").find_import() end, desc = "Static Import Search" },
        },
        opts = {
            --[[jdtls = {
                on_attach = function()
                    require("spring_boot").init_lsp_commands()
                    LazyVim.info("jdtls lsp initialized", notify_title)
                end,
            },]]
            -- extend_jdtls_bundles = function(bundles)
            --     vim.list_extend(bundles, require("spring_boot").java_extensions())
            --     vim.notify("jdtls bundles extende ", vim.log.levels.INFO)
            -- end,
            -- not applicable here, see how applied in java-immutable.lua
            --[[ settings = jdtlsc_util.jdtls_settings,
            test = false, -- issue with java-test in latest mason module, using from vscode build instead ]]
        },
    },
    -- vs spring-boot tools ls to integrate in jdtls
    {
        "JavaHello/spring-boot.nvim", --"eslam-allam/spring-boot.nvim"
        version = "*",
        -- `.properties` files get the `jproperties` filetype, `.yml` the `yaml` one
        ft = { "java", "yaml", "jproperties" },
        dependencies = {
            "mfussenegger/nvim-jdtls",
        },
        ---@diagnostic disable-next-line: type-not-found
        ---@type bootls.Config
        opts = function()
            local util = require("spring_boot.util")
            return {
                ls_path = vim.fn.glob("$MASON/share/vscode-spring-boot-tools/*.jar"),
                log_file = vim.fn.stdpath("log") .. "/spring-boot-ls.log",
                -- Start the LS only in workspaces that look like Spring Boot projects: reads
                -- pom.xml / build.gradle(.kts) (submodules too, breadth-first, max depth 3 / 50 files)
                -- and looks for `spring-boot` / `springframework.boot`. Runs after the cwd + file-name
                -- gates, verdict memoized per workspace root (fail-open with a warning if it errors).
                -- Re-run `require("spring_boot").setup({})` to re-evaluate after adding the dependency.
                project_filter = function(root_dir)
                    return util.has_spring_boot_dependency(root_dir)
                end,
                -- highest-priority layer of the `spring-boot` LSP config merge chain
                server = {
                    -- Only start the LS for files within the current working directory
                    -- (multi-microservice setups). `on_dir` is never called for a rejected buffer,
                    -- so the client simply does not start; the plugin's own gate
                    -- (application.yml / .properties name check, `project_filter`) runs after ours.
                    root_dir = function(bufnr, on_dir)
                        if java_util.if_java_file_outside(bufnr) then
                            return
                        end
                        require("spring_boot.launch").root_dir(bufnr, on_dir)
                    end,
                    on_init = function(client, ctx)
                        client.server_capabilities.inlayHintProvider = false -- disable to not conflict with jdtls inlay hint
                        client.server_capabilities.documentHighlightProvider = false
                        util.boot_ls_init(client, ctx)
                    end,
                    settings = {
                        -- options: ~/.local/share/nvim/mason/packages/vscode-spring-boot-tools/extension/package.json
                        -- `boot-java` is merged over the plugin's defaults (spring_boot/settings.lua).
                        ["boot-java"] = {
                            validation = {
                                java = {
                                    -- Boot version validation GETs https://api.spring.io/projects at
                                    -- every start (ProjectVersionDiagnosticProvider); it fails behind the
                                    -- corporate proxy (PKIX) and only yields "newer Boot available" hints.
                                    ["version-validation"] = "OFF",
                                },
                            },
                        },
                        ["spring-boot"] = {
                            ls = {
                                problem = {
                                    -- [ IGNORE, INFO, WARNING, HINT, ERROR ]
                                    ["application-properties"] = {
                                        -- spring-boot.ls.problem.application-properties.PROP_UNKNOWN_PROPERTY
                                        PROP_UNKNOWN_PROPERTY = "IGNORE",
                                    },
                                    ["application-yaml"] = {
                                        -- pring-boot.ls.problem.application-yaml.YAML_UNKNOWN_PROPERTY
                                        YAML_UNKNOWN_PROPERTY = "IGNORE",
                                        YAML_SHOULD_ESCAPE = "IGNORE",
                                        YAML_VALUE_TYPE_MISMATCH = "IGNORE",
                                        YAML_INVALID_BEAN_PROPERTY = "IGNORE",
                                    },
                                    boot2 = {
                                        JAVA_PUBLIC_BEAN_METHOD = "IGNORE",
                                        MISSING_CONFIGURATION_ANNOTATION = "IGNORE",
                                        JAVA_CONSTRUCTOR_PARAMETER_INJECTION = "IGNORE",
                                        JAVA_AUTOWIRED_CONSTRUCTOR = "IGNORE",
                                        DOMAIN_ID_FOR_REPOSITORY = "IGNORE",
                                    },
                                },
                            },
                        },
                    },
                },
            }
        end,
        config = function(_, opts)
            -- registers `vim.lsp.config("spring-boot", opts.server)` and enables it (`auto_enable`
            -- defaults to true), which also attaches to the already open buffer that loaded us.
            -- The cwd check that used to live in a custom `spring_boot_ls_custom` FileType
            -- autocmd is now the `server.root_dir` override above.
            require("spring_boot").setup(opts)
        end,
    },
    {
        "JavaHello/java-deps.nvim",
        -- "sergii-dudar/java-deps.nvim",
        -- No `ft`: the view opens with <leader>jdd or from neo-tree (`utils/neotree-util.lua`); the key or the
        -- first `require("java-deps")` loads the plugin. With `ft` it and outline.nvim loaded with the first Java
        -- buffer of every start (~40 ms before the first paint, measured 2026-12-09).
        -- ft = { "java" },
        lazy = true,
        -- stylua: ignore
        keys = {
            { "<leader>jdd", function() require('java-deps').toggle_outline() end, desc = "Toggle Java Dependencies" },
            -- :lua require('java-deps').open_outline()
            -- :lua require('java-deps').close_outline()
        },
        dependencies = {
            { "mfussenegger/nvim-jdtls" },
            { "hedyhli/outline.nvim" },
        },
        opts = {
            -- jdtls_name = "jdtls",
            options = {
                width = 60,
                show_relative_numbers = true,
                show_non_java_resources = true,
                position = "right",
                --     show_guides = true,
                --     auto_close = false,
                --     show_numbers = false,
                --     preview_bg_highlight = "Pmenu",
                --     winblend = 0,
                --     fold_markers = { "", "" },
                --     position = "right",
                --     wrap = false,
                --     hierarchical_view = true,
                --     keymaps = {
                --         close = "q",
                --         toggle_fold = "o",
                --     },
                --     symbols = {
                --         icons = {},
                --     },
            },
        },
        -- config = true,
        config = function(_, opts)
            require("java-deps").setup(opts)
            -- Folders inside a jar (META-INF, schema.xsd, ...) that the jdtls bundle fails to list are read from
            -- the jar itself. Dropping this call only brings the empty folders back.
            require("utils.java.java-deps-jar-resources").setup()
        end,
    },
    -- -- Rename packages and imports also when renaming/moving files via nvim-tree (for Java) -- replaced with own refactor module
    -- {
    --     -- "simaxme/java.nvim",
    --     "sergii-dudar/java.nvim", -- my fork with [ neo-tree, oil.nvim, snacks rename ] support
    --     cond = lang_project.is("java") and global.is_not_limited,
    --     ft = "java",
    --     -- stylua: ignore
    --     keys = {
    --         { "<leader>cR", function() require("simaxme-java").snacks.rename_current() end, desc = "Rename File (Java)" },
    --     },
    --     dependencies = {
    --         "mfussenegger/nvim-jdtls",
    --         "nvim-tree/nvim-tree.lua",
    --     },
    --     config = function()
    --         require("simaxme-java").setup({
    --             rename = {
    --                 nvimtree = false,
    --                 neotree = true,
    --                 oilnvim = true,
    --             },
    --         })
    --     end,
    -- },
    -- Nice dependency tree viewers for Maven \ Gradle
    -- {
    --     "oclay1st/maven.nvim", -- "oclay1st/gradle.nvim",
    --     cmd = { "Maven", "MavenInit", "MavenExec", "MavenFavorites" },
    --     dependencies = {
    --         "nvim-lua/plenary.nvim",
    --         "MunifTanjim/nui.nvim",
    --     },
    --     opts = {}, -- options, see default configuration
    --     keys = {
    --         { "<leader>M", desc = "+Maven", mode = { "n", "v" } },
    --         { "<leader>Mm", "<cmd>Maven<cr>", desc = "Maven Projects" },
    --         { "<leader>Mf", "<cmd>MavenFavorites<cr>", desc = "Maven Favorite Commands" },
    --     },
    -- },
    -- {
    --     "neovim/nvim-lspconfig",
    --     cond = not java_util.is_java_project(),
    --     opts = {
    --         servers = {
    --             java_language_server = {},
    --         },
    --     },
    -- },
    -- {
    --     "elmcgill/springboot-nvim",
    --     ft = "java",
    --     dependencies = {
    --         "neovim/nvim-lspconfig",
    --         "mfussenegger/nvim-jdtls",
    --     },
    --     -- stylua: ignore
    --     config = function()
    --         local springboot_nvim = require("springboot-nvim")
    --         -- vim.keymap.set("n", "<leader>cjr", springboot_nvim.boot_run, { desc = "Spring Boot Run Project" })
    --         vim.keymap.set("n", "<leader>cjc", springboot_nvim.generate_class, { desc = "[J]ava Create [C]lass" })
    --         vim.keymap.set("n", "<leader>cji", springboot_nvim.generate_interface, { desc = "[J]ava Create [I]nterface" })
    --         vim.keymap.set("n", "<leader>cje", springboot_nvim.generate_enum, { desc = "[J]ava Create [E]num" })
    --         springboot_nvim.setup({})
    --     end,
    -- },
}
