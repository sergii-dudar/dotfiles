return {
    {
        -- Own plugin: runs the tests of the current buffer through Overseer and shows the results (signs, diagnostics,
        -- tree view, test output, Trouble). Java, Rust, Lua, Python and Bash are on here; Go, JS/TS and C# are off.
        -- The plugin sets the <leader>t* keys itself. Four of them call code of this config (the rerun and the stop
        -- that <leader>r* and <leader>t* share, the DAP log window, the debug toggle only after a test), so they are
        -- off in the plugin and mapped below.
        -- The `User PolyTestPrepare` / `PolyTestStart` events keep "one task at a time" and the <leader>rl rerun of
        -- the last test (handlers in plugins/overseer/overseer-util.lua).
        "sergii-dudar/poly-test.nvim",
        dev = true,
        event = "VeryLazy",
        -- overseer.nvim and nvim-nio are not listed: lazy loads them at the first test run (require), as before
        -- the move (a dependency would load overseer at every start).
        dependencies = { "sergii-dudar/reef.nvim", "folke/snacks.nvim" },
        opts = {
            languages = {
                java = {
                    junit_jar = "~/tools/java-extensions/junit/junit-platform-console-standalone.jar",
                    -- SDKMAN java (current); a function, so utils.java.java-common loads only at a Java run
                    java_cmd = function()
                        return require("utils.java.java-common").java_bin
                    end,
                    jvm_args = {
                        "--enable-native-access=ALL-UNNAMED",
                        "-Dspring.output.ansi.enabled=NEVER",
                        -- "-Djavax.net.ssl.trustStore=~/serhii.home/tools/kafka-keys-new/*.jks",
                        -- "-Djavax.net.ssl.trustStorePassword=secret",
                    },
                    -- Order matters: JMockit first, then the newest byte-buddy-agent of the local Maven cache.
                    agents = {
                        "~/tools/java-extensions/jmockit/jmockit.jar",
                        "~/.m2/repository/net/bytebuddy/byte-buddy-agent/*/byte-buddy-agent-*.jar",
                    },
                    -- Before any test run: make jdtls bring the class files up to date (full build when an output
                    -- folder was wiped, e.g. target/test-classes after `mvn clean compile`).
                    prepare = function()
                        return require("utils.java.jdtls-test-build").ensure_built()
                    end,
                    -- The variables of <module>/src/main/resources/dev.application.properties.env
                    env = function()
                        return require("plugins.overseer.tasks.lang.java-runner").get_envs()
                    end,
                    dap_attach = function(port)
                        require("utils.java.jdtls-config-dap-util").attach_to_remote(port)
                    end,
                },
                bash = { bashunit_bin = require("utils.constants").bash.bashunit_bin },
                python = { python_bin = require("utils.constants").python.python_bin },
                -- To use one of these, remove its `false` (and enable its runner in utils/lang/registry.lua and its
                -- LazyVim extra in config/lazy.lua).
                go = false,
                js = false,
                cs = false,
            },
            keys = { run_last = false, stop = false, hide_output = false, toggle_debug = false },
        },
        -- stylua: ignore
        keys = {
            -- { "<leader>tr", build_run_test(task.test_type.CURRENT_TEST), desc = "Run Current Test", },
            -- { "<leader>tF", build_run_test(task.test_type.ALL_DIR_TESTS), desc = "Run All Files in Current Package", },
            { "<leader>tl", function() require("plugins.overseer.overseer-util").restart_last() end, desc = "Re-Run Last" },
            { "<leader>ts", function() require("plugins.overseer.overseer-util").stop_all() end, desc = "Stop All" },
            { "<leader>tO", function() require("poly-test").hide_output() require("utils.dap-util").reset() end, desc = "Hide Test Output" },
            { "<leader>tD", function() require("plugins.overseer.overseer-util").toggle_last_test_debug() end, desc = "Toggle Debug of Last Test Cmd" },
        },
        config = function(_, opts)
            require("poly-test").setup(opts)
            local group = vim.api.nvim_create_augroup("poly_test_config", { clear = true })
            vim.api.nvim_create_autocmd("User", {
                group = group,
                pattern = "PolyTestPrepare",
                callback = function()
                    require("plugins.overseer.overseer-util").on_test_prepare()
                end,
            })
            vim.api.nvim_create_autocmd("User", {
                group = group,
                pattern = "PolyTestStart",
                callback = function(ev)
                    require("plugins.overseer.overseer-util").on_test_start(ev.data)
                end,
            })
        end,
    },
}