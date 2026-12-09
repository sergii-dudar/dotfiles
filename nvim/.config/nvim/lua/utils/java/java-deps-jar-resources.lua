-- java-deps.nvim: children of jar resource folders that the jdtls bundle cannot list.
--
-- The tree asks jdtls for the children of every node with `java.getPackageData` (vscode-java-dependency
-- bundle, `PackageCommand`). For a folder inside a jar (kind = Folder) `getFolderChildren` walks ALL top-level
-- resource folders of the jar and adds `Arrays.asList(findJarDirectoryChildren(folder, path))` for each one. That
-- is null for every folder that does not contain the path (the null check tests the wrong variable), so a jar with
-- two or more top-level resource folders (`META-INF` + `schema.xsd`, `META-INF` + `OSGI-INF`, ...) answers every
-- folder request with a NullPointerException. A resource folder inside a package (`org/foo/my-templates/`) is
-- never found either: only the top-level folders are searched. java-deps.nvim drops the LSP error, so such a
-- folder just expands to nothing (bundle 0.24.1 of vscode-java-dependency 0.27.5, checked 2026-12-09).
--
-- The files themselves stay readable: `java/classFileContents` serves
-- `jdt://jarentry/<path in the jar>?<handle of the jar's package root>`, and the folder node carries that handle
-- in its own uri. So when jdtls returns nothing for a folder of a jar on disk, the children are read from the
-- jar's own listing (`unzip -Z1`, cached per jar) and returned as the nodes jdtls would have sent: same name,
-- path (`/META-INF/JAXB`) and uri. A fixed bundle answers by itself and the listing is then never used.

local M = {}

-- NodeKind values of the vscode-java-dependency protocol (`java-deps.java.enums`)
local KIND_FOLDER = 9
local KIND_FILE = 10

local JAR_ENTRY_URI = "jdt://jarentry"

-- Bytes `java.net.URI` leaves unquoted in a path. Its multi-argument constructors quote everything else
-- ("%" included) and `toASCIIString` the non-ASCII rest, so the paths equal the ones of `ExtUtils.toUri`.
local PATH_UNQUOTED = "A-Za-z0-9%-_%.!~%*'%(%):@&=%+%$,;/"

local LIST_TIMEOUT_MS = 10000

---@class JavaDepsJarListing
---@field mtime integer
---@field size integer
---@field entries string[]

---@type table<string, JavaDepsJarListing>
local listings = {}

---@type function?
local wrapper

---Percent-encode every byte of a path that `java.net.URI` would quote.
---@param path string
---@return string
local function quote_path(path)
    local quoted = path:gsub("[^" .. PATH_UNQUOTED .. "]", function(char)
        return ("%%%02X"):format(char:byte())
    end)
    return quoted
end

---Collect the direct children of a folder from a jar listing, shaped like the nodes of `java.getPackageData`.
---@param entries string[] entry names of the jar (`META-INF/MANIFEST.MF`; a folder entry ends with `/`)
---@param folder_path string folder inside the jar with a leading slash, e.g. `/META-INF`
---@param query string query of the folder's own uri: the encoded handle of the jar's package root
---@return table[] nodes folders first, each group sorted by name
function M.children(entries, folder_path, query)
    local folder = folder_path:gsub("^/+", ""):gsub("/+$", "")
    local prefix = folder .. "/"

    ---@type table<string, integer>
    local kinds = {}
    for _, entry in ipairs(entries) do
        -- As in JDT only files count: a folder exists through the files below it, and the classes of a
        -- multi-release jar (`META-INF/versions/9/...`) belong to their packages, not to META-INF.
        local is_file = entry:sub(-1) ~= "/" and not entry:match("^META%-INF/versions/%d+/.+%.class$")
        if is_file and #entry > #prefix and entry:sub(1, #prefix) == prefix then
            local rest = entry:sub(#prefix + 1)
            local name = rest:match("^[^/]+")
            if name and #rest > #name then
                kinds[name] = KIND_FOLDER
            elseif name then
                kinds[name] = kinds[name] or KIND_FILE
            end
        end
    end

    local names = {}
    for name in pairs(kinds) do
        names[#names + 1] = name
    end
    table.sort(names, function(a, b)
        if kinds[a] ~= kinds[b] then
            return kinds[a] < kinds[b]
        end
        return a < b
    end)

    local nodes = {}
    for _, name in ipairs(names) do
        local path = "/" .. prefix .. name
        nodes[#nodes + 1] = {
            name = name,
            path = path,
            uri = JAR_ENTRY_URI .. quote_path(path) .. "?" .. query,
            kind = kinds[name],
        }
    end
    return nodes
end

---Read the entry names of a jar, cached until the file changes.
---@param jar_path string
---@param stat table `vim.uv.fs_stat` of the jar
---@return string[]? entries nil when the jar cannot be listed
local function jar_entries(jar_path, stat)
    local cached = listings[jar_path]
    if cached and cached.mtime == stat.mtime.sec and cached.size == stat.size then
        return cached.entries
    end

    -- vim.system throws when `unzip` is not installed
    local ok, result = pcall(function()
        return vim.system({ "unzip", "-Z1", jar_path }, { text = true }):wait(LIST_TIMEOUT_MS)
    end)
    if not ok or result.code ~= 0 then
        return nil
    end

    local entries = vim.split(result.stdout or "", "\n", { plain = true, trimempty = true })
    listings[jar_path] = { mtime = stat.mtime.sec, size = stat.size, entries = entries }
    return entries
end

---List a folder of a jar on disk.
---@param jar_path string? path of the jar's package root node
---@param folder_path string? path of the folder node, e.g. `/META-INF`
---@param folder_uri string? uri of the folder node, `jdt://jarentry/META-INF?<handle>`
---@return table[]? nodes nil when this is not a folder of a readable jar
function M.list_folder(jar_path, folder_path, folder_uri)
    if type(jar_path) ~= "string" or type(folder_path) ~= "string" or type(folder_uri) ~= "string" then
        return nil
    end
    -- a folder of the workspace has a file:// uri
    local query = folder_uri:match("^jdt://jarentry/[^?]*%?(.+)$")
    if not query then
        return nil
    end
    -- every JDK module has lib/jrt-fs.jar as its root path, and the listing of that file is not the module
    if jar_path:match("[^/]+$") == "jrt-fs.jar" then
        return nil
    end
    local stat = vim.uv.fs_stat(jar_path)
    if not stat or stat.type ~= "file" then
        return nil
    end

    local entries = jar_entries(jar_path, stat)
    if not entries then
        return nil
    end
    return M.children(entries, folder_path, query)
end

---List the children of a java-deps.nvim folder node from its jar.
---@param node table DataNode: `_nodeData` is the jdtls node, `_rootNode` the node of the package root
---@return table[]? nodes nil when the node is not a folder of a readable jar
local function list_node(node)
    local data = node._nodeData
    local root = node._rootNode and node._rootNode._nodeData
    if type(data) ~= "table" or type(root) ~= "table" or data.kind ~= KIND_FOLDER then
        return nil
    end
    return M.list_folder(root.path, data.path, data.uri)
end

---Wrap `DataNode:load_data` of java-deps.nvim: an empty answer for a jar folder is filled from the jar listing.
function M.setup()
    local ok, DataNode = pcall(require, "java-deps.views.data_node")
    if not ok or type(DataNode) ~= "table" or type(DataNode.load_data) ~= "function" then
        vim.notify(
            "java-deps-jar-resources: java-deps.nvim has no DataNode.load_data, jar folders stay as jdtls lists them",
            vim.log.levels.WARN
        )
        return
    end
    if wrapper and DataNode.load_data == wrapper then
        return
    end

    local load_data = DataNode.load_data
    wrapper = function(node)
        local data = load_data(node)
        if type(data) == "table" and #data > 0 then
            return data
        end
        local listed = list_node(node)
        if not listed or #listed == 0 then
            return data
        end
        return require("java-deps.java.node_data_factory").create_list(listed)
    end
    DataNode.load_data = wrapper
end

return M