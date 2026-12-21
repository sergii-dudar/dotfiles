return {
    {
        -- Own plugin: search and browse the source code of the project dependencies, insert static imports from it.
        -- The core is not tied to one language: language modules resolve the dependencies (Java: Maven and Gradle
        -- through jdtls). Not in plugins/editor/java, because the core is not only for Java. The keys (<leader>j, j/
        -- jw je ji jI) are jdtls keys in plugins/editor/java/java-config.lua; lazy loads the plugin at the first
        -- require("deps-explorer") and then calls setup(opts).
        "sergii-dudar/deps-explorer.nvim",
        dev = true,
        lazy = true,
        dependencies = { "sergii-dudar/reef.nvim", "folke/snacks.nvim" },
        opts = {
            java = {
                -- Include the standard Java library: the sources of the JDK that jdtls uses for the project, from its
                -- `lib/src.zip`, extracted one time into `lib/src/` next to it (about 235 MB for one JDK). Its name in
                -- the lists below is "jdk". The default files/grep search has it only with "jdk" in `include`; <C-a>
                -- and <C-s> in the picker always have it.
                include_jdk = true,
                -- Control the default dependency search scope by dependency coordinates: "groupId" matches every
                -- artifact in that group, "groupId:artifactId" matches one artifact (Maven and Gradle).
                --
                -- When include is non-empty, ONLY matching jars are included (whitelist mode).
                -- When it's empty, ignore is used as a blacklist instead.
                --
                -- The default files/grep picker searches this filtered set because it is faster and avoids noisy
                -- third-party libraries. Press <C-a> inside the picker to search every loaded dependency.
                include = {
                    -- "org.mapstruct",
                    -- "com.fasterxml.jackson.core:jackson-databind",
                    "ua.raiffeisen.payments",
                    "org.assertj:assertj-core",
                    -- "org.apache.commons:commons-collections4",
                },
                ignore = {
                    "software.amazon.awssdk",
                    "org.springdoc",
                    "org.springframework",
                    "com.google",
                    "org.apache",
                    -- "org.springframework.boot:spring-boot-starter-actuator",
                    -- "org.springframework.boot:spring-boot-health",
                },
                -- Decompile the dependency jars without sources with Fernflower, one time, in the background, into
                -- `<jar>-decompiled/` next to the jar (sources always win). The jar needs Java 21 or later; build it
                -- with `./gradlew jar` in ~/tools/java-extensions/decompiler/fernflower-repo. Defaults: java_cmd =
                -- "java", args = { "-dgs=1", "-mpm=60", "-log=ERROR" }, jobs = 2, timeout = 600 (s, 0 = no limit).
                -- enabled = false: no new decompile; the decompiled folders that exist stay in the search (after a change,
                -- run :DepsExplorerReset or restart Neovim).
                -- `:checkhealth deps-explorer` shows what the search uses for each dependency.
                decompiler = {
                    enabled = true,
                    jar = "~/tools/java-extensions/decompiler/fernflower.jar",
                },
                import = {
                    -- "wildcard": import static pkg.Class.*;
                    -- "explicit": import static pkg.Class.memberName;
                    mode = "explicit",
                    -- auto-import without showing multiselect when only one result found
                    auto_apply_single = true,
                    -- fallback to the import picker when quick import has no results or user cancels select
                    fallback_to_find = true,
                    -- EXPERIMENTAL (plugin default: false): quick import leaves out the candidates that do not fit the
                    -- code at the cursor: the exact name, a visible declaration, the number of arguments of the call.
                    -- When the correct class is not in the preferred dependencies, one wrong candidate can stay and
                    -- is imported at once. Set it to false to see all candidates again.
                    filter_by_usage = true,
                    -- include generated Java sources from target/generated-sources and build/generated/sources
                    include_generated_sources = false,
                    -- Preferred dependencies included in the default import search alongside module src/.
                    -- Prefix with "!" to exclude a matched dependency, or append "#sub/path;other/path"
                    -- to restrict a dependency to selected packages/directories.
                    preferred_main = {
                        -- "org.apache.commons",
                        -- "com.fasterxml.jackson.core:jackson-databind",
                        -- "org.apache.commons.collections4",
                        -- "org.apache.commons.lang3",
                        -- "org.apache.commons.commons-text",
                        "org.apache.commons",
                        "!org.apache.commons.commons-compress",
                        "com.google.guava.guava",
                        -- only the java.* packages of java.base: the rest of the JDK is mostly internal code
                        "jdk#java.base/java",
                    },
                    -- test scope: these + preferred_main
                    preferred_test = {
                        -- "org.assertj",
                        "org.assertj:assertj-core#org/assertj/core/util;org/assertj/core/api",
                        "org.mockito.mockito-core",
                    },
                },
            },
        },
    },
}
