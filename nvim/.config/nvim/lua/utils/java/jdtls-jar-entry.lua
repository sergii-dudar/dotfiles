-- jdtls: load a non-Java file of a jar (`jdt://jarentry/...`) with its own filetype.
--
-- nvim-jdtls loads every `jdt://` buffer with `open_classfile`: content from `java/classFileContents`, jdtls
-- attached, and the filetype `java` unless the uri is a `jdt://contents/...` one. So a resource of a jar opened
-- from the java-deps tree (`jdt://jarentry/schema.xsd/ack/Ack.xsd?<handle>`: xsd, xml, yaml, properties,
-- MANIFEST.MF) got Java highlighting and the Java language server, for a file that is not Java.
--
-- `setup()` wraps `open_classfile`: a jar entry is loaded here instead. Same request, sent to a jdtls client
-- without attaching it to the buffer, then the filetype is detected from the entry's name and content
-- (`vim.filetype.match`), which starts the matching highlighting. The buffer stays what nvim-jdtls makes of a
-- class file: read-only and `buftype=nofile`, so no language server attaches at all (nothing to edit in a jar).
-- Class files and their sources (`jdt://contents/...`) still go through nvim-jdtls.

local M = {}

local JAR_ENTRY_PREFIX = "jdt://jarentry/"
local CONTENT_METHOD = "java/classFileContents"
local DEFAULT_TIMEOUT_MS = 5000

---@type function?
local wrapper

---Tell whether a buffer name is the uri of a jar entry.
---@param name any
---@return boolean
function M.is_jar_entry(name)
    return type(name) == "string" and name:sub(1, #JAR_ENTRY_PREFIX) == JAR_ENTRY_PREFIX
end

---Return the decoded path of an entry inside its jar, e.g. `schema.xsd/ack/Ack.xsd`.
---@param uri string
---@return string? path nil when the uri is not a jar entry
function M.entry_path(uri)
    if not M.is_jar_entry(uri) then
        return nil
    end
    local path = uri:sub(#JAR_ENTRY_PREFIX + 1):match("^[^?]*")
    return vim.uri_decode(path)
end

---Return how long nvim-jdtls waits for the content of a `jdt://` buffer.
---@return integer
local function timeout_ms()
    local ok, jdtls = pcall(require, "jdtls")
    local settings = ok and type(jdtls.settings) == "table" and jdtls.settings or {}
    return settings.jdt_uri_timeout_ms or DEFAULT_TIMEOUT_MS
end

---List the jdtls clients to ask: the ones of the buffer the entry was opened from first, then the others.
---@return vim.lsp.Client[]
local function jdtls_clients()
    local clients, seen = {}, {}
    ---@param found vim.lsp.Client[]
    local function add(found)
        for _, client in ipairs(found) do
            if not seen[client.id] then
                seen[client.id] = true
                clients[#clients + 1] = client
            end
        end
    end

    local alternate = vim.fn.bufnr("#")
    if alternate > 0 then
        add(vim.lsp.get_clients({ name = "jdtls", bufnr = alternate }))
    end
    add(vim.lsp.get_clients({ name = "jdtls" }))
    return clients
end

---Ask the jdtls clients for the content of a jar entry; the client that knows the project of the uri answers.
---@param buf integer
---@param uri string
---@return string? content
local function request_content(buf, uri)
    local timeout = timeout_ms()
    for _, client in ipairs(jdtls_clients()) do
        local response = client:request_sync(CONTENT_METHOD, { uri = uri }, timeout, buf)
        local content = response and response.result
        if type(content) == "string" then
            return content
        end
    end
    return nil
end

---Load a jar entry into its buffer, read-only, with the filetype of the entry and no language server.
---@param buf integer
---@param uri string
---@return boolean loaded false when no jdtls client returned the content
function M.open(buf, uri)
    local content = request_content(buf, uri)
    if not content then
        return false
    end

    local lines = vim.split((content:gsub("\r\n", "\n")), "\n", { plain = true })
    if #lines > 1 and lines[#lines] == "" then
        table.remove(lines) -- the newline that ends the file is not one more line
    end

    vim.bo[buf].swapfile = false
    vim.bo[buf].buftype = "nofile"
    vim.bo[buf].modifiable = true
    vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
    vim.bo[buf].modifiable = false
    vim.bo[buf].modified = false

    -- by name first; the content decides when the name says nothing (`episode.xjb` starts with `<?xml`)
    local filetype = vim.filetype.match({ buf = buf, filename = M.entry_path(uri) })
    if filetype then
        vim.bo[buf].filetype = filetype
    end
    return true
end

---Wrap `open_classfile` of nvim-jdtls so jar entries are loaded by `open`.
function M.setup()
    local ok, jdtls = pcall(require, "jdtls")
    if not ok or type(jdtls.open_classfile) ~= "function" then
        vim.notify(
            "jdtls-jar-entry: nvim-jdtls has no open_classfile, files of a jar keep the java filetype",
            vim.log.levels.WARN
        )
        return
    end
    if wrapper and jdtls.open_classfile == wrapper then
        return
    end

    local open_classfile = jdtls.open_classfile
    wrapper = function(buf, fname, ...)
        -- nvim-jdtls calls it with (bufnr, uri); anything else, or no content, is left to nvim-jdtls
        if type(buf) == "number" and M.is_jar_entry(fname) and M.open(buf, fname) then
            return
        end
        return open_classfile(buf, fname, ...)
    end
    jdtls.open_classfile = wrapper
end

return M