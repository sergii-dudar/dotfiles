return {
    {
        -- Own plugin: MapStruct `@Mapping` path completion (the `mapstruct` blink provider in
        -- plugins/editor/blink-cmp.lua), path goto and the MapStruct-aware `gr` (utils/lang/java/lsp-java.lua),
        -- method types for diagnostics-resolver.nvim. Not in plugins/editor/java: blink asks for the source in
        -- every `java` buffer, also outside a Java project. lazy loads it at the first require("mapstruct...") and
        -- then calls require("mapstruct").setup(opts).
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
}