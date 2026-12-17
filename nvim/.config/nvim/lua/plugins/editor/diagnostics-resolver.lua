return {
    {
        -- Own plugin: fixes for supported diagnostics at the cursor (<leader>cj, a jdtls key in
        -- plugins/editor/java/java-config.lua). The core is not tied to one language: language modules load by
        -- filetype (Java: MapStruct fixes, which call mapstruct.nvim when they run). Not in plugins/editor/java,
        -- because the core is not only for Java. lazy loads it at the first require("diagnostics-resolver") and
        -- then runs config, which registers the resolvers of this config.
        "sergii-dudar/diagnostics-resolver.nvim",
        dev = true,
        lazy = true,
        dependencies = { "sergii-dudar/reef.nvim" },
        config = function()
            -- Hints published by utils.java.jdtls-cleanup after a save ("Clean-up: → ..."): apply the hunk under the
            -- cursor. Required lazily so the resolver stays free of jdtls dependencies until a hint is resolved.
            require("diagnostics-resolver").register("java", "^Clean%-up: ", function(ctx)
                return require("utils.java.jdtls-cleanup").resolve_diagnostic(ctx)
            end)
        end,
    },
}
