local helper = require("tests.utils.spec_helper")

describe("utils.java.jdtls-client-command", function()
    local M
    local client
    local METHOD = "workspace/executeClientCommand"
    local CTX = { client_id = 7, method = METHOD }

    --- The request the Spring Boot jdt.ls extension sends once jdtls has imported a Spring Boot project.
    local function ls_start()
        return { command = "vscode-spring-boot.ls.start", arguments = {} }
    end

    before_each(function()
        helper.reset_vim()
        client = { id = 7, name = "jdtls", commands = {} }
        vim.lsp.handlers = {}
        vim.lsp.commands = {}
        vim.lsp.protocol.ErrorCodes = { MethodNotFound = -32601, InternalError = -32603 }
        vim.lsp.rpc_response_error = function(code, message)
            return { code = code, message = message }
        end
        vim.lsp.get_client_by_id = function(id)
            if id == client.id then
                return client
            end
        end
        M = helper.reload("utils.java.jdtls-client-command")
    end)

    after_each(function()
        helper.clear_stub_modules({ "utils.java.jdtls-client-command" })
    end)

    describe("with a global handler (nvim-jdtls / spring-boot.nvim)", function()
        it("answers JSON null when the global handler returns nothing", function()
            vim.lsp.handlers[METHOD] = function() end

            local result, err = M.handler(nil, ls_start(), CTX)

            assert.are.equal(vim.NIL, result)
            assert.is_nil(err)
        end)

        it("passes the handler arguments through", function()
            local seen
            vim.lsp.handlers[METHOD] = function(...)
                seen = { ... }
            end
            local params, config = ls_start(), { name = "jdtls" }

            M.handler(nil, params, CTX, config)

            assert.is_nil(seen[1])
            assert.are.equal(params, seen[2])
            assert.are.equal(CTX, seen[3])
            assert.are.equal(config, seen[4])
        end)

        it("keeps a result as it is, false included", function()
            local bundles = { "/bundles/a.jar" }
            vim.lsp.handlers[METHOD] = function()
                return bundles
            end
            assert.are.equal(bundles, (M.handler(nil, ls_start(), CTX)))

            vim.lsp.handlers[METHOD] = function()
                return false
            end
            assert.is_false((M.handler(nil, ls_start(), CTX)))
        end)

        it("keeps an error as it is", function()
            local failure = { code = -32603, message = "boom" }
            vim.lsp.handlers[METHOD] = function()
                return nil, failure
            end

            local result, err = M.handler(nil, ls_start(), CTX)

            assert.is_nil(result)
            assert.are.equal(failure, err)
        end)

        it("answers JSON null after a command that yields", function()
            -- spring-boot.nvim's command yields the request coroutine until the Spring Boot LS has answered
            vim.lsp.handlers[METHOD] = function()
                coroutine.yield()
            end
            local co = coroutine.create(function()
                return M.handler(nil, ls_start(), CTX)
            end)

            assert.is_true(coroutine.resume(co))
            assert.are.equal("suspended", coroutine.status(co))
            local ok, result, err = coroutine.resume(co)

            assert.is_true(ok)
            assert.are.equal(vim.NIL, result)
            assert.is_nil(err)
        end)

        it("does not call itself when it is the global handler", function()
            vim.lsp.handlers[METHOD] = M.handler
            vim.lsp.commands["vscode-spring-boot.ls.start"] = function() end

            assert.are.equal(vim.NIL, (M.handler(nil, ls_start(), CTX)))
        end)
    end)

    describe("without a global handler", function()
        it("runs the client's command and answers JSON null for no return value", function()
            local calls = {}
            client.commands["vscode-spring-boot.ls.start"] = function(arguments, ctx)
                table.insert(calls, { arguments = arguments, ctx = ctx })
            end
            vim.lsp.commands["vscode-spring-boot.ls.start"] = function()
                error("the client's command wins")
            end
            local params = ls_start()

            local result, err = M.handler(nil, params, CTX)

            assert.are.equal(vim.NIL, result)
            assert.is_nil(err)
            assert.are.equal(1, #calls)
            assert.are.equal(params.arguments, calls[1].arguments)
            assert.are.equal(CTX, calls[1].ctx)
        end)

        it("falls back to vim.lsp.commands and returns its result", function()
            vim.lsp.commands["_java.reloadBundles.command"] = function()
                return { "/bundles/a.jar" }
            end

            local result, err = M.handler(nil, { command = "_java.reloadBundles.command" }, CTX)

            assert.are.same({ "/bundles/a.jar" }, result)
            assert.is_nil(err)
        end)

        it("answers MethodNotFound for an unknown command", function()
            local result, err = M.handler(nil, { command = "no.such.command" }, CTX)

            assert.is_nil(result)
            assert.are.equal(-32601, err.code)
            assert.is_truthy(err.message:find("no.such.command", 1, true))
        end)

        it("answers InternalError when the command fails", function()
            vim.lsp.commands["vscode-spring-boot.ls.start"] = function()
                error("boom")
            end

            local result, err = M.handler(nil, ls_start(), CTX)

            assert.is_nil(result)
            assert.are.equal(-32603, err.code)
            assert.is_truthy(err.message:find("boom", 1, true))
        end)
    end)
end)
