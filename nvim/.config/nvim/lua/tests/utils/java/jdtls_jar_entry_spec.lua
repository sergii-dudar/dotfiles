local helper = require("reef.spec_helper")

describe("utils.java.jdtls-jar-entry", function()
    ---@type any, table<string, any>
    local M, state
    ---@type any, any, any, any, any[]
    local clients, attached, alternate, detected, requests

    local QUERY = "?=svc/%5C/m2%5C/api-4.0.8.jar"
    local XSD = "jdt://jarentry/schema.xsd/ack/Ack.xsd" .. QUERY
    local CLASS = "jdt://contents/api-4.0.8.jar/ua.demo/Api.class" .. QUERY
    local BUF, ALT = 7, 3

    --- Fake jdtls client answering `java/classFileContents` with a fixed content (nil: unknown project).
    ---@param id integer
    ---@param content string?
    local function make_client(id, content)
        local client = { id = id, name = "jdtls" }
        function client:request_sync(method, params, timeout, bufnr)
            table.insert(
                requests,
                { id = self.id, method = method, uri = params.uri, timeout = timeout, bufnr = bufnr }
            )
            return { result = content }
        end
        return client
    end

    before_each(function()
        _, state = helper.reset_vim()
        clients, attached, requests = {}, {}, {}
        alternate = ALT
        detected = { ["schema.xsd/ack/Ack.xsd"] = "xsd" }

        vim.uri.decode = function(text)
            return (
                text:gsub("%%(%x%x)", function(hex)
                    return string.char(tonumber(hex, 16))
                end)
            )
        end
        vim.fn.bufnr = function()
            return alternate
        end
        vim.lsp.get_clients = function(filter)
            assert.are.equal("jdtls", filter.name)
            return filter.bufnr and (attached[filter.bufnr] or {}) or clients
        end
        vim.filetype = {
            match = function(args)
                assert.are.equal(BUF, args.buf)
                return detected[args.filename]
            end,
        }
        helper.stub_module("jdtls", { settings = { jdt_uri_timeout_ms = 1234 } })
        M = helper.reload("utils.java.jdtls-jar-entry")
    end)

    after_each(function()
        helper.clear_stub_modules({ "utils.java.jdtls-jar-entry", "jdtls" })
    end)

    it("recognises the uri of a jar entry and decodes its path", function()
        assert.is_true(M.is_jar_entry(XSD))
        assert.is_false(M.is_jar_entry(CLASS))
        assert.is_false(M.is_jar_entry("/repo/svc/src/main/resources/Ack.xsd"))
        assert.is_false(M.is_jar_entry(nil))

        assert.are.equal("schema.xsd/ack/Ack.xsd", M.entry_path(XSD))
        assert.are.equal("docs/read me.txt", M.entry_path("jdt://jarentry/docs/read%20me.txt" .. QUERY))
        assert.is_nil(M.entry_path(CLASS))
    end)

    describe("open", function()
        it("loads the content read-only with the filetype of the entry", function()
            clients = { make_client(1, '<?xml version="1.0"?>\r\n<xs:schema/>\r\n') }

            assert.is_true(M.open(BUF, XSD))
            assert.are.same({ '<?xml version="1.0"?>', "<xs:schema/>" }, state.buffer_lines[BUF])
            assert.are.equal("xsd", vim.bo[BUF].filetype)
            assert.are.equal("nofile", vim.bo[BUF].buftype)
            assert.is_false(vim.bo[BUF].modifiable)
            assert.is_false(vim.bo[BUF].modified)
            assert.is_false(vim.bo[BUF].swapfile)
            assert.are.same(
                { { id = 1, method = "java/classFileContents", uri = XSD, timeout = 1234, bufnr = BUF } },
                requests
            )
        end)

        it("asks the client of the buffer it was opened from first, then the others until one answers", function()
            -- the client of the alternate buffer does not know the project: the next one answers, the last is not asked
            local unknown, owner, other = make_client(1, nil), make_client(2, "a\nb"), make_client(3, "never asked")
            clients = { owner, other, unknown }
            attached[ALT] = { unknown }

            assert.is_true(M.open(BUF, XSD))
            assert.are.same({ "a", "b" }, state.buffer_lines[BUF])
            assert.are.same({ 1, 2 }, { requests[1].id, requests[2].id })
            assert.are.equal(2, #requests)
        end)

        it("leaves the filetype alone when nothing is detected and keeps an empty file empty", function()
            clients = { make_client(1, "") }
            vim.bo[BUF].filetype = ""

            assert.is_true(M.open(BUF, "jdt://jarentry/META-INF/MANIFEST.MF" .. QUERY))
            assert.are.same({ "" }, state.buffer_lines[BUF])
            assert.are.equal("", vim.bo[BUF].filetype)
        end)

        it("returns false and touches nothing when no jdtls client has the content", function()
            clients = { make_client(1, nil) }
            alternate = -1

            assert.is_false(M.open(BUF, XSD))
            assert.is_nil(state.buffer_lines[BUF])
            assert.is_nil(vim.bo[BUF].buftype)

            clients = {}
            assert.is_false(M.open(BUF, XSD))
        end)
    end)

    describe("setup", function()
        local jdtls, original_calls

        before_each(function()
            original_calls = {}
            jdtls = {
                open_classfile = function(...)
                    table.insert(original_calls, { ... })
                    return "from nvim-jdtls"
                end,
            }
            helper.stub_module("jdtls", jdtls)
        end)

        it("loads a jar entry itself and leaves classes to nvim-jdtls", function()
            clients = { make_client(1, "<xs:schema/>") }
            M.setup()

            assert.is_nil(jdtls.open_classfile(BUF, XSD))
            assert.are.same({}, original_calls)
            assert.are.equal("xsd", vim.bo[BUF].filetype)

            assert.are.equal("from nvim-jdtls", jdtls.open_classfile(BUF, CLASS))
            assert.are.same({ { BUF, CLASS } }, original_calls)
        end)

        it("falls back to nvim-jdtls when the content cannot be loaded or the call has another shape", function()
            M.setup()

            assert.are.equal("from nvim-jdtls", jdtls.open_classfile(BUF, XSD)) -- no client
            assert.are.equal("from nvim-jdtls", jdtls.open_classfile(XSD)) -- old signature: (uri)
            assert.are.same({ { BUF, XSD }, { XSD } }, original_calls)
        end)

        it("wraps only once", function()
            M.setup()
            local wrapped = jdtls.open_classfile
            M.setup()
            assert.are.equal(wrapped, jdtls.open_classfile)
        end)

        it("warns and changes nothing when nvim-jdtls has no open_classfile", function()
            helper.stub_module("jdtls", { settings = {} })
            M.setup()
            assert.are.equal(1, #vim._test_state.notifications)
            assert.truthy(vim._test_state.notifications[1].message:find("open_classfile", 1, true))
        end)
    end)
end)