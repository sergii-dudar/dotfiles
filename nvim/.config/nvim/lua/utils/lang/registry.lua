-- Language registry utilities: central metadata for project detection and
-- run/debug runners. (Tests: poly-test.nvim, spec in plugins/editor/own/poly-test.lua.)
--
-- - all - return every language registry entry
-- - primary - return project-detectable primary languages
-- - by_filetype - build/cache the filetype lookup index
-- - for_filetype - resolve registry metadata for a filetype

local M = {}
local entries_by_filetype ---@type table<string, lang.RegistryEntry>|nil

---Project-root detection metadata for a primary language.
---Consumed by `utils.lang.lang-project` to decide which primary editor config can load.
---@class lang.RegistryProject
---@field markers string[] Root marker filenames used by `utils.lang.lang-project` to detect a primary project from the current working directory. Examples: `pom.xml`, `Cargo.toml`, `go.mod`.
---@field exts table<string, boolean> Source-file extensions, without the leading dot, used as a marker-less fallback when no project root marker is found. Example: `{ rs = true }`.

---Overseer runner registration metadata.
---Connects Neovim filetypes to a runner module that implements the shared `task.lang.Runner` contract.
---@class lang.RegistryRunner
---@field module string Lua module path for the Overseer runner contract implementation under `lua/plugins/overseer/tasks/lang/`. The module should return a `task.lang.Runner`.
---@field filetypes string[] Neovim filetypes handled by this runner. These become keys in `lang-runner-resolver` and drive run/debug template availability.

---Top-level language metadata entry.
---A single entry can describe primary-language project detection and supported-language runners.
---@class lang.RegistryEntry
---@field name string Stable language identifier used in docs, registry checks, and primary-language detection results. Examples: `java`, `rust`, `python`.
---@field primary? boolean Marks this language as a primary/main language. Primary entries participate in project detection and can gate `plugins.editor.<lang>` imports.
---@field project? lang.RegistryProject Project detection metadata. Required when `primary = true`; ignored for supported-only languages.
---@field runner? lang.RegistryRunner Overseer run/test/debug metadata. Omit when a language has no custom runner integration.

-- To disable any language, just uncomment it (and don't forget uncomment related language extras `lazyvim.plugins.extras.lang...` in `config.lazy.lua`)
-- to validate from cmd directly, can be used: `cd ~/.config/nvim && nvim --headless "+lua require('utils.lang.registry-check').run({ raise = true })" +qa`
---@type lang.RegistryEntry[]
local entries = {
    {
        name = "java",
        primary = true,
        project = {
            markers = {
                "pom.xml",
                "build.gradle",
                "build.gradle.kts",
                "settings.gradle",
                "settings.gradle.kts",
                "gradlew",
                "mvnw",
                "build.xml",
                "settings.xml", -- Maven settings at the repo root for parent/BOM-only repos that have no top-level pom.xml
            },
            exts = { java = true },
        },
        runner = {
            module = "plugins.overseer.tasks.lang.java-runner",
            filetypes = { "java" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    },
    {
        name = "rust",
        primary = true,
        project = {
            markers = { "Cargo.toml" },
            exts = { rs = true },
        },
        runner = {
            module = "plugins.overseer.tasks.lang.rust-runner",
            filetypes = { "rust" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    },
    {
        name = "python",
        runner = {
            module = "plugins.overseer.tasks.lang.python-runner",
            filetypes = { "python" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    },
    {
        name = "bash",
        runner = {
            module = "plugins.overseer.tasks.lang.sh-runner",
            filetypes = { "sh" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    },
    {
        name = "lua",
        runner = {
            module = "plugins.overseer.tasks.lang.lua-runner",
            filetypes = { "lua" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    },
    {
        name = "c",
        runner = {
            module = "plugins.overseer.tasks.lang.clang-runner",
            filetypes = { "c" },
        },
    },
    {
        -- html/xhtml/markdown/asciidoc/svg: <leader>rr opens the browser live preview (live-preview.nvim), run only
        name = "markup",
        runner = {
            module = "plugins.overseer.tasks.lang.markup-runner",
            filetypes = { "html", "xhtml", "markdown", "asciidoc", "svg" },
        },
    },
    --[[ {
        name = "cpp",
        runner = {
            module = "plugins.overseer.tasks.lang.cpp-runner",
            filetypes = { "cpp" },
        },
    }, ]]
    --[[ {
        name = "go",
        primary = true,
        project = {
            markers = {
                "go.mod",
            },
            exts = { go = true },
        },
        runner = {
            module = "plugins.overseer.tasks.lang.go-runner",
            filetypes = { "go" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    }, ]]
    --[[ {
        name = "javascript",
        runner = {
            module = "plugins.overseer.tasks.lang.js-runner",
            filetypes = { "javascript", "typescript", "javascriptreact", "typescriptreact" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    }, ]]
    --[[ {
        name = "cs",
        runner = {
            module = "plugins.overseer.tasks.lang.cs-runner",
            filetypes = { "cs" },
        },
        -- tests: poly-test.nvim (plugins/editor/own/poly-test.lua)
    }, ]]
}

--- Add a set of filetypes to an index for one registry entry.
---@param index table<string, lang.RegistryEntry>
---@param entry lang.RegistryEntry
---@param filetypes string[]|nil
local function add_entry_filetypes(index, entry, filetypes)
    for _, ft in ipairs(filetypes or {}) do
        index[ft] = entry
    end
end

--- Build the filetype-to-registry-entry lookup table.
---@return table<string, lang.RegistryEntry>
local function build_filetype_index()
    local result = {}
    for _, entry in ipairs(entries) do
        if entry.runner then
            add_entry_filetypes(result, entry, entry.runner.filetypes)
        end
    end
    return result
end

--- Check whether a filetype is present in a registry filetype list.
---@param filetype string
---@param filetypes string[]|nil
---@return boolean
local function contains_filetype(filetype, filetypes)
    for _, ft in ipairs(filetypes or {}) do
        if ft == filetype then
            return true
        end
    end
    return false
end

--- Return the complete registry table.
--- Includes primary languages, runner-only languages, and currently disabled
--- examples left commented in the registry source for future re-enablement.
---@return lang.RegistryEntry[]
function M.all()
    return entries
end

--- Return language entries that can identify the active project.
--- Only entries marked `primary` and carrying project detection metadata are
--- included, because these are safe to use for editor-config gating.
---@return lang.RegistryEntry[]
function M.primary()
    local result = {}
    for _, entry in ipairs(entries) do
        if entry.primary and entry.project then
            table.insert(result, entry)
        end
    end
    return result
end

--- Return the cached filetype-to-language index.
--- The index is built lazily from runner filetypes, then reused for
--- all filetype lookups during the session.
---@return table<string, lang.RegistryEntry>
function M.by_filetype()
    if not entries_by_filetype then
        entries_by_filetype = build_filetype_index()
    end
    return entries_by_filetype
end

--- Resolve a registry entry for a Neovim filetype.
--- Accepts nil or empty filetypes and returns nil so callers can pass buffer
--- filetypes directly without pre-validation.
---@param filetype string|nil
---@return lang.RegistryEntry|nil
function M.for_filetype(filetype)
    if not filetype or filetype == "" then
        return nil
    end
    return M.by_filetype()[filetype]
end

return M
