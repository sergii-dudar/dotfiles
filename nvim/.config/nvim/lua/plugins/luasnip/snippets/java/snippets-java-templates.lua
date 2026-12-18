-- Whole-file Java templates of this config, used by file-template.nvim
-- (spec and rules: `lua/plugins/editor/own/file-template.lua`).
--
-- These are registered under the synthetic LuaSnip filetype `java-template`
-- instead of `java`, so they never show up in normal completion while typing;
-- they are looked up by trigger only when a new empty `.java` file is created.
-- A `java-template` snippet wins over a built-in template of the plugin with the
-- same trigger (`test`: this one also imports AssertJ).
-- The plain templates (class, abstract, interface, enum, record, exception) are
-- built into the plugin (`lua/file-template/lang/java/templates.lua`).
-- Regular `java` snippets (util, usecase, component, controller, mapper,
-- immutable, mutable, properties, gateway) are reused as templates directly and
-- are intentionally NOT duplicated here.

local M = {}

function M.snippets()
    local snip_utils = require("utils.java.snippets-java-util")
    local ls = require("luasnip")
    local s = ls.snippet
    local sn = ls.snippet_node
    local t = ls.text_node
    local i = ls.insert_node
    local f = ls.function_node
    local c = ls.choice_node
    local d = ls.dynamic_node
    local r = ls.restore_node

    return {
        s("repository", {
            f(snip_utils.current_java_package),
            t({
                "",
                "",
                "import org.springframework.data.jpa.repository.JpaRepository;",
                "import org.springframework.stereotype.Repository;",
                "",
                "@Repository",
                "public interface ",
            }),
            f(snip_utils.current_java_class_name),
            t(" extends JpaRepository<"),
            i(1, "Entity"),
            t(", "),
            i(2, "Long"),
            t({ "> {", "", "\t" }),
            i(0),
            t({ "", "}" }),
        }),
        s("test", {
            f(snip_utils.current_java_package),
            t({
                "",
                "",
                "import org.assertj.core.api.Assertions;",
                "import org.junit.jupiter.api.Test;",
                "",
                "class ",
            }),
            f(snip_utils.current_java_class_name),
            t({ " {", "", "\t@Test", "\tvoid " }),
            i(1, "shouldDoSomething"),
            t({ "() {", "\t\t" }),
            i(0),
            t({ "", "\t}", "}" }),
        }),
    }
end

return M
