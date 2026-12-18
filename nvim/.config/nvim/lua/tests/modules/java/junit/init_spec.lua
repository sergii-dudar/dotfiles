local helper = require("reef.spec_helper")

describe("modules.java.junit", function()
    local junit
    local current_class
    local current_method
    local old_task

    before_each(function()
        helper.reset_vim()
        old_task = _G.task
        _G.task = {
            test_type = {
                ALL_TESTS = "ALL_TESTS",
                ALL_DIR_TESTS = "ALL_DIR_TESTS",
                FILE_TESTS = "FILE_TESTS",
                CURRENT_TEST = "CURRENT_TEST",
                CURRENT_PARAMETRIZED_NUM_TEST = "CURRENT_PARAMETRIZED_NUM_TEST",
                ALL_MODULES_TESTS = "ALL_MODULES_TESTS",
                SELECTED_MODULES_TESTS = "SELECTED_MODULES_TESTS",
                TOGGLE_LAST_DEBUG = "TOGGLE_LAST_DEBUG",
            },
            last_test = {},
        }
        current_class = nil
        current_method = nil

        vim.fn.glob = function(pattern, _, list)
            if list then
                return {}
            end
            if pattern:match("junit%-platform%-console%-standalone%.jar") then
                return "/tools/junit-platform-console-standalone.jar"
            end
            return "/sdk/java/current"
        end
        -- The launcher jar and the JMockit agent are checked per build; both present by default.
        vim.fn.filereadable = function(path)
            if path:match("junit%-platform%-console%-standalone%.jar$") or path:match("jmockit%.jar$") then
                return 1
            end
            return 0
        end

        helper.stub_module("utils.java.java-common", {
            java_bin = "/sdk/java/current/bin/java",
            get_build_layout = function(module_path)
                return {
                    test_classes_dir = module_path .. "/target/test-classes",
                    report_dir = module_path .. "/target/junit-report",
                }
            end,
        })
        helper.stub_module("reef.java.common", {
            get_buffer_project_path = function()
                return "/repo/module"
            end,
        })
        helper.stub_module("reef.java.ts", {
            get_class_package = function()
                return "com.acme"
            end,
            get_class_name_with_abstract = function()
                return current_class
            end,
            get_root_class_with_abstract = function()
                return nil
            end,
            get_full_method_with_params_and_abstract = function()
                return current_method
            end,
            get_full_method_with_params = function()
                return current_method and current_method.fsignature or nil
            end,
        })
        helper.stub_module("utils.java.javap-util", {
            resolve_parametrized_method_signature = function(signature)
                return signature
            end,
        })
        helper.stub_module("utils.java.jdtls-util", {
            jdt_find_implementations_nio = function()
                return {}
            end,
        })
        helper.stub_module("utils.nio-util", {
            input = function()
                return "1"
            end,
            multi_select = function(items)
                return items
            end,
            select = function(items)
                return items[1]
            end,
        })
        helper.stub_module("reef.java.classpath", {
            get_classpath_for_main_method = function(opts)
                assert.are.equal("test", opts.scope)
                return "/repo/module/target/test-classes:/repo/module/target/classes"
            end,
            get_all_project_modules = function()
                return nil
            end,
        })

        junit = helper.reload("modules.java.junit")
    end)

    after_each(function()
        _G.task = old_task
        helper.clear_stub_modules({
            "modules.java.junit",
            "utils.java.java-common",
            "reef.java.common",
            "reef.java.ts",
            "utils.java.javap-util",
            "utils.java.jdtls-util",
            "utils.nio-util",
            "reef.java.classpath",
        })
    end)

    it("builds a command that scans the current module test classes", function()
        -- given
        local context = { test_type = task.test_type.ALL_TESTS }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.are.equal("/repo/module/target/junit-report", result.report_dir)
        assert.is_true(vim.tbl_contains(result.cmd, "--scan-class-path=/repo/module/target/test-classes"))
        assert.is_true(
            vim.tbl_contains(result.cmd, "--classpath=/repo/module/target/test-classes:/repo/module/target/classes")
        )
        assert.are.equal(task.test_type.ALL_TESTS, task.last_test.type)
    end)

    it("builds a command for the current concrete test class", function()
        -- given
        current_class = { fqn = "com.acme.FooTest", is_abstract = false }
        local context = { test_type = task.test_type.FILE_TESTS }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.is_true(vim.tbl_contains(result.cmd, "--select-class=com.acme.FooTest"))
        assert.are.equal("--select-class=com.acme.FooTest", task.last_test.test_selector)
    end)

    it("builds a command for the current concrete test method", function()
        -- given
        current_method = {
            fsignature = "com.acme.FooTest#works(java.lang.String)",
            is_abstract = false,
        }
        local context = { test_type = task.test_type.CURRENT_TEST }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.is_true(vim.tbl_contains(result.cmd, "--select-method=com.acme.FooTest#works(java.lang.String)"))
        assert.are.equal("--select-method=com.acme.FooTest#works(java.lang.String)", task.last_test.test_selector)
    end)

    it("returns an echo command when the current test selector cannot be resolved", function()
        -- given
        current_method = nil
        local context = { test_type = task.test_type.CURRENT_TEST }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.are.same({ "echo", "Wrong test selector context!" }, result.cmd)
    end)

    it("selects the 0-based iteration for a 1-based parametrized test number", function()
        -- given
        current_method = { fsignature = "com.acme.FooTest#works(int)", is_abstract = false }
        require("utils.nio-util").input = function()
            return "3"
        end
        local context = { test_type = task.test_type.CURRENT_PARAMETRIZED_NUM_TEST }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.is_true(vim.tbl_contains(result.cmd, "--select-iteration=method:com.acme.FooTest#works(int)[2]"))
    end)

    it("returns an echo command when the parametrized test number prompt is cancelled", function()
        -- given
        current_method = { fsignature = "com.acme.FooTest#works(int)", is_abstract = false }
        require("utils.nio-util").input = function()
            return nil
        end
        local context = { test_type = task.test_type.CURRENT_PARAMETRIZED_NUM_TEST }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.are.same({ "echo", "Wrong test selector context!" }, result.cmd)
    end)

    it("returns an echo command for an unsupported test type", function()
        -- when
        local result = junit.build_run_test_cmd({ test_type = "NOPE" })

        -- then
        assert.are.same({ "echo", "Unsupported junit test type: NOPE" }, result.cmd)
    end)

    it("returns an echo command when jdtls cannot provide a test classpath", function()
        -- given
        require("reef.java.classpath").get_classpath_for_main_method = function()
            return nil
        end
        local context = { test_type = task.test_type.ALL_TESTS }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.are.same({ "echo", "Could not resolve test classpath from jdtls" }, result.cmd)
    end)

    it("runs the picked implementation of an abstract test class", function()
        -- given
        current_class = { fqn = "com.acme.AbstractFooIT", is_abstract = true }
        require("utils.java.jdtls-util").jdt_find_implementations_nio = function()
            return { "com.acme.FooOneIT", "com.acme.FooTwoIT" }
        end
        require("utils.nio-util").select = function(items)
            return items[2]
        end

        -- when
        local result = junit.build_run_test_cmd({ test_type = task.test_type.FILE_TESTS })

        -- then
        assert.is_true(vim.tbl_contains(result.cmd, "--select-class=com.acme.FooTwoIT"))
    end)

    it("returns an echo command when the implementation picker of an abstract class is dismissed", function()
        -- given
        current_class = { fqn = "com.acme.AbstractFooIT", is_abstract = true }
        current_method = { fsignature = "com.acme.AbstractFooIT#works(int)", is_abstract = true }
        require("utils.java.jdtls-util").jdt_find_implementations_nio = function()
            return { "com.acme.FooOneIT", "com.acme.FooTwoIT" }
        end
        require("utils.nio-util").select = function()
            return nil
        end

        -- when
        local file_result = junit.build_run_test_cmd({ test_type = task.test_type.FILE_TESTS })
        local method_result = junit.build_run_test_cmd({ test_type = task.test_type.CURRENT_TEST })

        -- then
        local expected = { "echo", "Test run cancelled: no implementation selected" }
        assert.are.same(expected, file_result.cmd)
        assert.are.same(expected, method_result.cmd)
        local infos = vim.tbl_filter(function(n)
            return n.message:match("no implementation selected") ~= nil
        end, vim._test_state.notifications)
        assert.are.equal(2, #infos)
    end)

    it("loads the JMockit agent before byte-buddy when the jar is present", function()
        -- given
        local context = { test_type = task.test_type.ALL_TESTS }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        local agents = vim.tbl_filter(function(arg)
            return arg:match("^%-javaagent:") ~= nil
        end, result.cmd)
        assert.are.equal(1, #agents)
        assert.is_truthy(agents[1]:match("jmockit%.jar$"))
    end)

    it("runs without the JMockit agent and warns once when its jar is missing", function()
        -- given
        vim.fn.filereadable = function(path)
            return path:match("junit%-platform%-console%-standalone%.jar$") and 1 or 0
        end
        local context = { test_type = task.test_type.ALL_TESTS }

        -- when
        local first = junit.build_run_test_cmd(context)
        local second = junit.build_run_test_cmd(context)

        -- then
        for _, result in ipairs({ first, second }) do
            assert.is_true(vim.tbl_contains(result.cmd, "-jar"))
            for _, arg in ipairs(result.cmd) do
                assert.is_nil(arg:match("jmockit"))
            end
        end
        local warnings = vim.tbl_filter(function(n)
            return n.message:match("jmockit%.jar not found") ~= nil
        end, vim._test_state.notifications)
        assert.are.equal(1, #warnings)
    end)

    it("returns an echo command with an install hint when the console launcher jar is missing", function()
        -- given
        vim.fn.filereadable = function()
            return 0
        end
        local context = { test_type = task.test_type.ALL_TESTS }

        -- when
        local result = junit.build_run_test_cmd(context)

        -- then
        assert.are.equal("echo", result.cmd[1])
        assert.is_truthy(
            result.cmd[2]:match("^JUnit console launcher not found at .*junit%-platform%-console%-standalone%.jar")
        )
        assert.is_truthy(result.cmd[2]:match("install_junit_console_launcher%.sh"))
    end)
end)
