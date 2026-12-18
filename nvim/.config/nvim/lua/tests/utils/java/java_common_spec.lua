local helper = require("reef.spec_helper")

describe("utils.java.java-common", function()
    local java_common

    before_each(function()
        helper.reset_vim()
        helper.unload({ "utils.java.maven-util", "utils.java.java-common" })
        java_common = require("utils.java.java-common")
    end)

    it("parses a Java stack-trace frame", function()
        -- given
        local line = "    at ua.example.Outer$Inner.call(Outer.java:42)"

        -- when
        local parsed = java_common.parse_java_class_trace_line(line)

        -- then
        assert.are.equal("ua.example.Outer$Inner", parsed.class_path)
        assert.are.equal("ua.example.Outer", parsed.class_path_root)
        assert.are.equal("call", parsed.method)
        assert.are.equal(42, parsed.class_line_number)
    end)

    it("parses Maven compile diagnostics with zero-based positions", function()
        -- given
        local line = "[WARNING] /repo/src/main/java/Foo.java:[12,7] cannot find symbol"

        -- when
        local parsed = java_common.parse_mvn_compile_java_line(line)

        -- then
        assert.are.equal("/repo/src/main/java/Foo.java", parsed.file)
        assert.are.equal(11, parsed.lnum)
        assert.are.equal(6, parsed.col)
        assert.are.equal("cannot find symbol", parsed.message)
        assert.are.equal(vim.diagnostic.severity.WARN, parsed.severity)
    end)

    it("collects only parseable Maven compile lines from text", function()
        -- given
        local text = table.concat({
            "[INFO] nothing useful",
            "[ERROR] /repo/A.java:[1,2] first",
            "[ERROR] /repo/B.java:[3,4] second",
        }, "\n")

        -- when
        local parsed = java_common.parse_mvn_compile_java_text(text)

        -- then
        assert.are.equal(2, #parsed)
        assert.are.equal("/repo/A.java", parsed[1].file)
        assert.are.equal("/repo/B.java", parsed[2].file)
    end)

    it("resolves class files directly or with abbreviated package fallback", function()
        -- given
        local glob_calls = {}
        vim.fn.glob = function(pattern)
            table.insert(glob_calls, pattern)
            if pattern == "*/**/ua/example/Foo.java" then
                return "/repo/src/main/java/ua/example/Foo.java"
            end
            if pattern == "*/**/u*/e*/Bar.java" then
                return "/repo/src/main/java/ua/example/Bar.java"
            end
            return ""
        end

        -- when
        local direct = java_common.java_class_to_proj_path("ua.example.Foo")
        local abbreviated = java_common.java_class_to_proj_path("u.e.Bar")

        -- then
        assert.are.equal("/repo/src/main/java/ua/example/Foo.java", direct)
        assert.are.equal("/repo/src/main/java/ua/example/Bar.java", abbreviated)
        assert.are.same({
            "*/**/ua/example/Foo.java",
            "*/**/u/e/Bar.java",
            "*/**/u*/e*/Bar.java",
        }, glob_calls)
    end)

    it("selects the nearest build tool marker for project type detection", function()
        -- given
        vim.fs.root = function(_, markers)
            if markers[1] == "pom.xml" then
                return "/repo"
            end
            return "/repo/module"
        end

        -- when
        local project_type = java_common.detect_project_type_at("/repo/module/src/Foo.java")

        -- then
        assert.are.equal("gradle", project_type)
    end)

    it("returns Gradle build layout while preferring existing JDTLS bin output", function()
        -- given
        vim.fs.root = function(_, markers)
            if markers[1] == "pom.xml" then
                return nil
            end
            return "/repo/module"
        end
        vim.fn.isdirectory = function(path)
            return path == "/repo/module/bin/main" and 1 or 0
        end

        -- when
        local layout = java_common.get_build_layout("/repo/module")

        -- then
        assert.are.equal("gradle", layout.tool)
        assert.are.equal("/repo/module/bin/main", layout.classes_dir)
        assert.are.equal("/repo/module/build/classes/java/test", layout.test_classes_dir)
    end)
end)
