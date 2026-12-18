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
end)
