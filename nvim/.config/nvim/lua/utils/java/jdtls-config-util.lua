-- JDTLS server configuration: builds the jdtls launch config (cmd, settings, capabilities, handlers).

local java_util = require("utils.java.java-common")
local home = os.getenv("HOME")
-- local project_name = vim.fn.fnamemodify(vim.fn.getcwd(), ":p:h:t")
-- local workspace_dir = vim.env.HOME .. "/jdtls-workspace/" .. project_name

local M = {}

-- ============================================================================
-- JDTLS FULL SETTINGS CONFIGURATION
-- config params schema: ~/.local/share/nvim/mason/packages/jdtls/mason-schemas/lsp.json
--
-- PERFORMANCE OPTIMIZATIONS:
-- ✅ inlayHints: enabled (useful, low cost)
-- ✅ autobuild: enabled (needed with many generated sources, see java.autobuild below)
-- ❌ referencesCodeLens: disabled (HIGH COST - performance killer)
-- ❌ downloadSources: disabled (HIGH COST - auto-download slows indexing)
-- ✅ references.includeDecompiledSources: enabled (gr in project files searches projectOnly, see java.search.scope)
-- ✅ edit.validateAllOpenBuffersOnChanges: disabled (only the changed buffer is re-validated, see java.edit below)
-- ❌ selectionRange: disabled (VERY LOW COST - safe to re-enable)
-- ❌ format.comments: disabled (LOW COST - safe to re-enable)
-- ❌ importHint: disabled (VERY LOW COST - safe to re-enable)
-- ❌ foldingRange: disabled (LOW-MEDIUM COST - safe to re-enable if you use folding)
-- NOTE: JDTLS still validates code in real-time without autobuild!
-- Importers: `settings_for_root` below enables only the Maven/Gradle importer matching the root.
-- ============================================================================

--[[ M.jdtls_settings = {
    java = {
        inlayHints = {
            parameterNames = {
                enabled = "all",
            },
        },
    },
} ]]
M.jdtls_settings = {
    java = {
        -- ====================================================================
        -- GENERAL JAVA SETTINGS
        -- ====================================================================
        -- Specify Java home directory
        home = java_util.java_dir,
        -- JDK detection and configuration
        jdt = {
            ls = {
                -- Lombok support from project classpath
                lombokSupport = {
                    enabled = true,
                },
                -- Protocol Buffers support (jdtls generates sources with protoc for projects using it)
                protobufSupport = {
                    enabled = true,
                },
                -- [Experimental] Specify whether to enable Javac-based compilation in the language server. Requires running this extension with Java 25
                javac = {
                    enabled = "off", -- "on"|"off"
                },
            },
        },
        -- ====================================================================
        -- BUILD CONFIGURATION
        -- ====================================================================
        -- Automatic build settings
        autobuild = {
            -- Enable/disable the 'auto build'
            -- better to keep enabled in case many generated-sources using (issue with requiring two full compile on startup)
            enabled = true,
        },
        -- Max number of concurrent builds
        maxConcurrentBuilds = 4,
        -- Compilation settings
        compile = {
            -- Null analysis annotations
            nullAnalysis = {
                -- NOTE: disabled, as nullAnalysis conflicting with lombok, expecially issues with apply project lombok.config
                mode = "disabled", -- "disabled", "interactive", or "automatic"
                nullable = {
                    "jakarta.annotation.Nullable",
                    --[[ "javax.annotation.Nullable",
                    "org.eclipse.jdt.annotation.Nullable",
                    "org.springframework.lang.Nullable",
                    "org.jetbrains.annotations.Nullable", ]]
                },
                nonnull = {
                    "jakarta.annotation.Nonnull",
                    --[[ "javax.annotation.Nonnull",
                    "org.eclipse.jdt.annotation.NonNull",
                    "org.springframework.lang.NonNull",
                    "org.jetbrains.annotations.NotNull", ]]
                },
            },
        },
        -- ====================================================================
        -- RUNTIME CONFIGURATION
        -- ====================================================================
        configuration = {
            -- -- Multiple JDK runtimes for different Java versions
            -- runtimes = {
            --     -- {
            --     --     name = "JavaSE-17",
            --     --     path = vim.fn.glob(home .. "/.sdkman/candidates/java/17.*-oracle/"),
            --     -- },
            --     {
            --         name = "JavaSE-25",
            --         path = java_util.java_dir,
            --     },
            -- },
            -- -- If changes to the project will require the developer to update the projects configuration advise the developer before accepting the change
            -- updateBuildConfiguration = "interactive", -- disabled, interactive, automatic
            -- disabled: a changed pom.xml / Gradle file is neither re-imported nor prompted for. jdtls only marks
            -- the build file ("The build file has been changed and may need reload to make it effective");
            -- <leader>jdu (utils.java.jdtls-project-config) re-reads it on demand, from a Java file or from the
            -- build file itself. `interactive` asks Yes / Always / Never through
            -- utils.java.jdtls-actionable-notification (a popup at every pom save), `automatic` re-imports
            -- on every save.
            updateBuildConfiguration = "disabled",
            maven = {
                -- userSettings = home .. "/.m2/settings.xml",
                -- globalSettings = home .. "/.m2/settings.xml",
                -- Lifecycle mappings for m2e to execute codegen plugins (e.g. graphql-codegen) - that can't be picked automatically to classpath
                lifecycleMappings = global.dotfiles_path("work/maven/m2e-lifecycle-mappings.xml"),
                -- Specifies default mojo execution action when no associated metadata can be detected.
                -- defaultMojoExecutionAction = "execute", -- "ignore","warn","error","execute"
            },
        },
        -- ====================================================================
        -- IMPORT SETTINGS (Maven/Gradle)
        -- ====================================================================
        import = {
            exclusions = {
                "**/.idea/**",
                "**/.settings/**",
                "**/.github/**",
                "**/node_modules/**",
                "**/.metadata/**",
                "**/archetype-resources/**",
                "**/META-INF/maven/**",
                "**/.git/**",
                "**/build/**",
                -- "**/target/classes/**",
                -- "**/target/test-classes/**",
                "**/target/**",
                "**/build/**",
            },
            maven = {
                enabled = true,
                offline = {
                    enabled = false,
                },
                -- disableTestClasspathFlag: false
                -- executable = home .. "/.sdkman/candidates/maven/current/bin/mvn",
            },
            gradle = {
                enabled = true,
                offline = {
                    enabled = false,
                },
                wrapper = {
                    enabled = true,
                },
            },
            -- [Experimental] Specifies how to select build configuration files to import. \nNote: Currently, `Gradle` projects cannot be partially imported.
            -- projectSelection = "automatic", -- "manual"|"automatic"
        },
        -- ====================================================================
        -- EDITING
        -- ====================================================================
        edit = {
            -- jdtls' default (true) re-validates EVERY open working copy on each change of one buffer. Measured
            -- 2026-10-30 (A/B harness ~/tools/tests/jdtls-ab, 15 open buffers, 5 edits): 7.9 s / 7.2 s of server
            -- CPU with the default vs 1.3 s / 1.4 s without, same or better latency for the edited buffer.
            -- utils.java.jdtls-document-validation fills the gap like vscode-java: `java/validateDocument` for a
            -- buffer on BufEnter (when something changed since) and for the other open buffers after a save.
            -- jdtls honours that notification only while this is false.
            validateAllOpenBuffersOnChanges = false,
        },
        -- ====================================================================
        -- CODE COMPLETION
        -- ====================================================================
        completion = {
            maxResults = 0, -- Set to 0 to remove truncation limit, to rely on blink.cmp frizbee (fuzzy like) filtering
            enabled = true,
            -- DOM completion requires java.jdt.ls.javac.enabled="on"; keep ECJ
            -- while Javac support is disabled to avoid fast empty completion lists.
            engine = "ecj", -- "ecj"|"dom"
            -- IntelliJ-style postfix templates offered as completion items after a `.` on an expression. The 20
            -- shipped in jdtls 1.61: var, par, cast, not, if, else, while, for, fori, forr, nnull, null, opt,
            -- throw, assert, format, sysout, sysoutv, sysouf, syserr.
            -- jdtls defaults this to true; set explicitly so it survives a default change.
            postfix = {
                enabled = true,
            },
            -- matchCase = "off", -- "firstLetter" | "off"
            -- Defines a list of static members or types with static members. Content
            -- assist will propose those static members even if the import is missing.
            favoriteStaticMembers = {
                -- "org.hamcrest.MatcherAssert.assertThat",
                -- "org.hamcrest.Matchers.*",
                -- "org.hamcrest.CoreMatchers.*",
                -- "org.junit.jupiter.api.Assertions.*",
                -- "java.util.Objects.requireNonNull",
                -- "java.util.Objects.requireNonNullElse",

                -- "org.junit.Assert.*",
                -- "org.junit.Assume.*",
                -- "org.junit.jupiter.api.Assertions.*",
                -- "org.junit.jupiter.api.Assumptions.*",
                -- "org.junit.jupiter.api.DynamicContainer.*",
                -- "org.junit.jupiter.api.DynamicTest.*",

                "java.lang.String",
                "java.util.function.Function",
                -- "java.lang.Integer",

                "org.assertj.core.api.Assertions",
                "org.assertj.core.api.Assertions.*",
                "org.assertj.core.api.Assertions.assertThat",
                "org.assertj.core.api.Assertions.assertThatThrownBy",
                "org.assertj.core.api.Assertions.assertThatExceptionOfType",
                "org.assertj.core.api.Assertions.catchThrowable",
                "Assertions.as",
                -- "java.util.Objects.requireNonNull",
                -- "java.util.Objects.requireNonNullElse",
                "org.mockito.Mockito.*",
                "org.mockito.Mockito.when",
                "org.mockito.Mockito.verify",
                "org.mockito.Mockito.times",
                "org.mockito.Mockito.never",
                "org.springframework.http.HttpHeaders.*",
                "org.springframework.http.HttpStatus.*",
                "org.springframework.http.MediaType.*",
                "java.time.temporal.ChronoUnit.*",
                "java.math.BigDecimal.*",
                "org.apache.commons.collections4.CollectionUtils",
                "org.apache.commons.collections4.IterableUtils",
                "org.apache.commons.collections4.ComparatorUtils",
                "org.apache.commons.collections4.EnumerationUtils",
                "org.apache.commons.collections4.ArrayUtils",
                "org.apache.commons.collections4.ListUtils",
                "org.apache.commons.collections4.MapUtils",
                "org.apache.commons.collections4.SetUtils",
                -- project
                "ua.raiffeisen.payments.infra.test.wiremock.util.MockUtil",
                "ua.raiffeisen.payments.infra.test.core.util.TestUtil",
                "ua.raiffeisen.payments.infra.test.wiremock.util.MockUtil",
                "java.util.Optional.*",
            },
            -- the selected filter strings will be ignored in content assist or quick
            -- fix proposals and when organizing imports. For example 'java.awt.*' will
            -- hide all types from the awt packages.
            filteredTypes = {
                "com.sun.*",
                "io.micrometer.shaded.*",
                "java.awt.*",
                "org.graalvm.*",
                "jdk.*",
                "sun.*",
                "org.glassfish.jaxb.*",
                "com.nimbusds.oauth2.*",
                "org.apache.el.*",
                "io.grpc.*",
                "net.logstash.*",
                "io.netty.util.*",
                "io.opentelemetry.api.*",
                "io.micrometer.common.*",
                "io.swagger.*",
                "org.springframework.util.*",
                "ch.qos.logback.*",
                "software.amazon.awssdk.utils.*",
                "com.nimbusds.jose.*",
                "org.springframework.cglib.*",
            },
            -- Defines the sorting order of import statements. A package or type name prefix (e.g. 'org.eclipse') is a valid entry.
            -- An import is always added to the most specific group. As a result, the empty string (e.g. '') can be used to group all other imports.
            -- Static imports are prefixed with a '#'
            importOrder = {
                "", -- Import all other imports
                "java", -- java.*
                "javax", -- javax.*
                -- "jakarta", -- jakarta.*
                "#", -- Import static all other imports
            },

            -- "com",
            -- "lombok",
            -- "org",
            -- "ua",
            -- "java", -- java.*
            -- "javax", -- javax.*
            -- "jakarta", -- jakarta.*
            -- "", -- Import all other imports
            -- "#", -- Import static all other imports
            chain = {
                enabled = false,
            },
            -- guessMethodArguments = {
            --     -- enabled = true,
            --     enabled = {
            --         off = "off",
            --         insertParameterNames = "insertParameterNames",
            --         insertBestGuessedArguments = "insertBestGuessedArguments",
            --     },
            -- },
        },
        -- ====================================================================
        -- CODE FORMATTING
        -- ====================================================================
        format = {
            enabled = true,
            -- Use the Google Style guide for code formattingh
            settings = {
                url = java_util.java_formatter.file_url,
                -- Optional formatter profile name from the Eclipse formatter settings.
                profile = java_util.java_formatter.profile_name,
            },
            -- Enable/disable automatic block formatting when typing `;`, `<enter>` or `}`
            onType = {
                enabled = true,
            },
            -- Disable comment formatting (LOW COST - only affects explicit formatting)
            comments = {
                enabled = false,
            },
        },
        -- ====================================================================
        -- SAVE ACTIONS
        -- ====================================================================
        saveActions = {
            -- Setup automatical package import oranization on file save
            organizeImports = false, -- sometime anoying during working with raw code during complex development
            -- cleanup = true, -- little buggy in v1.57.0, disabled for now
            -- Explicit: clean-ups stay on demand (:JavaCleanup). jdtls itself defaults this to false, but the
            -- VS Code schema (mason-schemas/lsp.json) defaults it to true, so do not rely on the default.
            cleanup = false,
        },
        cleanup = {
            -- The list of clean ups to be run on the current document when it's saved or when the cleanup command is issued.
            -- Clean ups can automatically fix code style or programming mistakes.
            -- https://github.com/redhat-developer/vscode-java/blob/HEAD/document/_java.learnMoreAboutCleanUps.md#java-clean-ups
            -- Run on demand with :JavaCleanup (jdtls `java/cleanup` request); the on-save run additionally needs
            -- saveActions.cleanup = true. Behaviour of every id below was verified against jdtls 1.61 (2026-09-30).
            actions = {
                "renameFileToType",
                -- "organizeImports",
                -- simplifications
                "redundantIfCondition", -- if (A) {..} else if (!A) {..}  ->  else {..}
                "redundantComparisonStatement", -- if (x != C) return x; else return C;  ->  return x;
                "redundantFallingThroughBlockEnd", -- drop a block tail that duplicates the code following the block
                "lambdaExpression", -- (s) -> s.foo() -> String::foo, single-return block -> expression body
                "lambdaExpressionFromAnonymousClass", -- anonymous functional-interface class -> lambda
                "instanceofPatternMatch", -- if (o instanceof T) { T t = (T) o; }  ->  if (o instanceof T t)
                "switchExpression", -- assigning/returning switch statement -> switch expression (arrow labels)
                "useSwitchForInstanceofPattern", -- instanceof if/else-if chain -> pattern switch (Java 21)
                "invertEquals", -- x.equals("C") -> "C".equals(x) (literal / constant / enum on the left)
                "stringConcatToTextBlock", -- "a\n" + "b\n" + "c\n" -> text block (3+ literals)
                "tryWithResource", -- R r = open(); try {..} finally { r.close(); }  ->  try (r) {..}
                "redundantModifiers", -- public/abstract on interface members, static on nested enum/interface, ...
                "redundantSuperCall", -- bare super(); in constructors
                "addOverride", -- @Override on overriding/implementing methods
                "addDeprecated", -- @Deprecated where the javadoc has @deprecated
                "renameUnusedLocalVariables", -- unused for-each/lambda/try/pattern variable -> _ (Java 22)
                -- "addFinalModifier", -- adds final to every private field, parameter and local it can; too noisy
                -- "qualifyMembers", -- prefixes field/method accesses with this.
                -- "qualifyStaticMembers", -- qualifies static member accesses with the declaring class
            },
        },
        -- ====================================================================
        -- ORGANIZE IMPORTS
        -- ====================================================================
        sources = {
            -- How many classes from a specific package should be imported before automatic imports combine them all into a single import
            organizeImports = {
                -- Specifies the number of imports added before a star-import declaration is used.
                starThreshold = 9999,
                -- starThreshold = 5,
                -- Specifies the number of static imports added before a star-import declaration is used.
                staticStarThreshold = 9999,
                -- staticStarThreshold = 1,
            },
        },
        -- ====================================================================
        -- CODE GENERATION
        -- ====================================================================
        codeGeneration = {
            -- Generate method comments
            generateComments = false,
            -- Use blocks for generated code
            useBlocks = true,
            -- Insertion location
            insertionLocation = "afterCursor", -- or "beforeCursor", "lastMember"
            -- When generating toString use a json format
            toString = {
                template = "${object.className}{${member.name()}=${member.value}, ${otherMembers}}",
                codeStyle = "STRING_CONCATENATION", -- or "STRING_BUILDER", "STRING_FORMAT"
                skipNullValues = false,
                listArrayContents = true,
                limitElements = 0, -- 0 = unlimited
            },
            -- When generating hashCode and equals methods use the java 7 objects method
            hashCodeEquals = {
                useJava7Objects = true,
                useInstanceof = false,
            },
        },
        -- ====================================================================
        -- INLAY HINTS
        -- ====================================================================
        inlayHints = {
            -- enable inlay hints for parameter names,
            parameterNames = {
                enabled = "all", -- 'none', 'literals', 'all'
            },
        },
        -- ====================================================================
        -- SIGNATURE HELP
        -- ====================================================================
        signatureHelp = {
            -- Enable/disable methods the signature help.
            enabled = true,
            description = {
                -- Enable/disable to show the description in signature help.
                enabled = true,
            },
        },
        -- ====================================================================
        -- CONTENT PROVIDER
        -- ====================================================================
        contentProvider = {
            -- Use the fernflower decompiler when using the javap command to decompile byte code back to java code
            preferred = "fernflower",
        },
        maven = {
            -- Enable/disable download of Maven source artifacts as part of importing Maven projects.
            downloadSources = false, -- manually download when needed
        },
        references = {
            includeDecompiledSources = true,
        },
        -- Scope of textDocument/references (jdtls 1.61 ReferencesHandler.createSearchScope) AND of
        -- workspace/symbol (WorkspaceSymbolHandler.createSearchScope):
        --   all         = project sources + referenced projects + application libraries (+ JRE when inside it) - default
        --   main        = same as all, but test code (src/test) excluded
        --   projectOnly = project sources + referenced projects only (no libraries)
        -- "project sources" = every source folder of every Java project in the jdtls workspace (m2e registers
        -- src/main/java, src/test/java and target/generated-sources/* as source folders); "referenced projects" =
        -- other workspace projects a project depends on through a project classpath entry (sibling modules of a
        -- multi-module Maven build under workspace resolution); jars from ~/.m2 are "libraries".
        -- With `all`, a search for a common identifier (`name`, `type`) parses every library source
        -- (-sources.jar) that mentions it: minutes per request, and jetty-ee10-webapp's attached source
        -- crashes JDT (detectAPILeaks NPE -> "Internal error"). `projectOnly` answers in ~1 s.
        -- Kept on `all` nevertheless: on `projectOnly` workspace/symbol finds no library class
        -- (dependency-search opens, stack traces, the workspace-symbols picker: "Class not found").
        -- `gr` in a project file switches to `projectOnly` for its own requests and restores `all`
        -- (mapstruct.nvim lua/mapstruct/reference_finder.lua); `gr` in library code searches on `all`.
        search = { scope = "all" }, -- all | main | projectOnly
    },
}

-- Build-tool markers deciding which jdtls importers a workspace root needs.
local GRADLE_MARKERS = { "build.gradle", "build.gradle.kts", "settings.gradle", "settings.gradle.kts", "gradlew" }
local MAVEN_MARKERS = { "pom.xml", "mvnw" }

--- Return whether the directory holds any of the files.
---@param dir string
---@param names string[]
---@return boolean
local function has_any_file(dir, names)
    for _, name in ipairs(names) do
        if vim.uv.fs_stat(dir .. "/" .. name) then
            return true
        end
    end
    return false
end

--- Return the jdtls settings for a workspace root: a deep copy of the base settings with the
--- Maven and Gradle importers enabled only for the build tool present at the root. With both left
--- on, Buildship boots inside jdtls for every Maven project and asks services.gradle.org for the
--- Gradle version list at each start ("Could not load Gradle version information" in the workspace
--- log). A root without any build file (plain sources, nested modules only) keeps both importers on.
---@param root_dir string|nil
---@param base table|nil defaults to M.jdtls_settings
---@return table
function M.settings_for_root(root_dir, base)
    local settings = vim.deepcopy(base or M.jdtls_settings)
    if type(root_dir) ~= "string" or root_dir == "" then
        return settings
    end
    local gradle = has_any_file(root_dir, GRADLE_MARKERS)
    local maven = has_any_file(root_dir, MAVEN_MARKERS)
    if gradle or maven then
        settings.java = settings.java or {}
        settings.java.import = settings.java.import or {}
        settings.java.import.gradle = settings.java.import.gradle or {}
        settings.java.import.maven = settings.java.import.maven or {}
        settings.java.import.gradle.enabled = gradle
        settings.java.import.maven.enabled = maven
    end
    return settings
end

-- ============================================================================
-- Per-root jdtls cache directories (`-configuration` / `-data`)
-- ============================================================================

--- Return the cache project name of a workspace root: `<basename>-<8 hex of sha256(root)>`. The name keys
--- `~/.cache/nvim/jdtls/<name>/{config,workspace}`, and two clones of one repository (e.g. `git.work/X` and
--- `git.work.payments.all/X`) must never share a workspace: jdtls re-points the existing Eclipse projects at
--- the new root while m2e keeps the cached Maven model of the other clone, so the module ends up with linked
--- source folders into the other clone and an absolute APT output folder nested inside itself — every
--- generated type then exists twice ("The type XImpl is already defined", 2026-10-30, ua-payments-common-infra).
---@param root_dir string|nil
---@return string|nil
function M.cache_project_name(root_dir)
    if type(root_dir) ~= "string" or root_dir == "" then
        return nil
    end
    return vim.fs.basename(root_dir) .. "-" .. vim.fn.sha256(root_dir):sub(1, 8)
end

--- Return the cache directory holding a project's `config` and `workspace` dirs.
---@param project_name string
---@return string
function M.cache_dir(project_name)
    return vim.fn.stdpath("cache") .. "/jdtls/" .. project_name
end

--- Return the filesystem path an Eclipse project `.location` file points at, or nil for a project at its
--- default location (no `.location` file or no URI in it).
---@param location_file string
---@return string|nil
local function project_location(location_file)
    local f = io.open(location_file, "rb")
    if not f then
        return nil
    end
    local content = f:read("a")
    f:close()
    -- A Java DataOutput.writeUTF string: two length bytes, then "URI//file:/…".
    local s = content:find("URI//", 1, true)
    if not s or s < 3 then
        return nil
    end
    local len = content:byte(s - 2) * 256 + content:byte(s - 1)
    local uri = content:sub(s + 5, s + len - 1)
    if not uri:match("^file:") then
        return nil
    end
    local path = vim.uri.decode((uri:gsub("^file:/*", "/")))
    return (path:gsub("/+$", ""))
end

--- Move a pre-2026-10-30 `~/.cache/nvim/jdtls/<basename>/` cache dir to this root's hashed name so the
--- workspace is not re-imported, but only when every project in it lives under this root — a dir holding
--- another clone's projects is left alone (and ages out through scripts/java/jdtls_workspace_prune.sh).
---@param root_dir string
---@param project_name string the hashed name from M.cache_project_name
---@return string|nil legacy the moved directory, nil when nothing was moved
---@return string|nil reason why nothing was moved
function M.migrate_legacy_cache_dir(root_dir, project_name)
    local legacy = M.cache_dir(vim.fs.basename(root_dir))
    local target = M.cache_dir(project_name)
    if legacy == target or vim.uv.fs_stat(target) or not vim.uv.fs_stat(legacy) then
        return nil, "nothing to migrate"
    end
    local projects = legacy .. "/workspace/.metadata/.plugins/org.eclipse.core.resources/.projects"
    local matched = 0
    root_dir = root_dir:gsub("/+$", "")
    for name, kind in vim.fs.dir(projects) do
        if kind == "directory" then
            local location = project_location(projects .. "/" .. name .. "/.location")
            if location and location:sub(1, #legacy) ~= legacy then
                if location == root_dir or location:sub(1, #root_dir + 1) == root_dir .. "/" then
                    matched = matched + 1
                else
                    return nil, ("project %s lives at %s"):format(name, location)
                end
            end
        end
    end
    if matched == 0 then
        return nil, "no project of this root in " .. legacy
    end
    local ok, err = vim.uv.fs_rename(legacy, target)
    if not ok then
        return nil, ("rename failed: %s"):format(err)
    end
    return legacy, nil
end

return M
