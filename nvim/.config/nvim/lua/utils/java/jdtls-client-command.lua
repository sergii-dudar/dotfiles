-- Handler for `workspace/executeClientCommand` on the jdtls client: jdtls, or one of its extension bundles, asks
-- the editor to run a client command and waits for the answer.
--
-- A JSON-RPC response needs a result or an error. The handler nvim-jdtls installs globally (`jdtls.lua`) answers
-- with whatever the command function returned, and a command without a return value returns nil. The case seen
-- here: `vscode-spring-boot.ls.start`, sent by the Spring Boot jdt.ls extension (JdtLsExtensionPlugin) once jdtls
-- has imported a Spring Boot project, and registered by spring-boot.nvim as a function that returns nothing.
-- Neovim raises 'method "workspace/executeClientCommand": either a result or an error must be sent to the server
-- in response' for that:
--   0.13  reports it (LSP[jdtls]: Error SERVER_REQUEST_HANDLER_ERROR) and answers jdtls with InternalError
--   0.12  raised it inside the request coroutine; the command had yielded and was resumed by an unchecked
--         coroutine.resume in spring-boot.nvim, so the error was lost and jdtls never got an answer
-- The command itself ran in both cases (found 2026-12-10 after the 0.12.7 -> 0.13.0 update).
--
-- This handler is registered on the jdtls client (`handlers` in `jdtls-config.lua`), where it wins over the global
-- one. It does not replace the plugins' logic: it calls the global handler, whichever plugin provides it, and only
-- turns "no result and no error" into JSON null (`vim.NIL`). A plugin update that fixes its handler makes this a
-- pass-through; one that stops installing a global handler leaves the command lookup below (the client's
-- `commands`, then `vim.lsp.commands`: the order and the call both plugins use).
local M = {}

local METHOD = "workspace/executeClientCommand"

--- Run a client command the way the plugins' handlers do; used when no global handler is installed.
---@param params lsp.ExecuteCommandParams
---@param ctx lsp.HandlerContext
---@return any result
---@return lsp.ResponseError? err
local function run_command(params, ctx)
    local client = vim.lsp.get_client_by_id(ctx.client_id) or {}
    local fn = (client.commands or {})[params.command] or (vim.lsp.commands or {})[params.command]
    if not fn then
        return nil,
            vim.lsp.rpc_response_error(
                vim.lsp.protocol.ErrorCodes.MethodNotFound,
                "Command " .. tostring(params.command) .. " not supported on client"
            )
    end
    local ok, result = pcall(fn, params.arguments, ctx)
    if not ok then
        return nil, vim.lsp.rpc_response_error(vim.lsp.protocol.ErrorCodes.InternalError, tostring(result))
    end
    return result
end

--- Answer jdtls' `workspace/executeClientCommand`: delegate to the global handler (or run the command when there
--- is none) and send JSON null when the command produced neither a result nor an error.
---@param err lsp.ResponseError?
---@param params lsp.ExecuteCommandParams
---@param ctx lsp.HandlerContext
---@param config table?
---@return any result
---@return lsp.ResponseError? err
function M.handler(err, params, ctx, config)
    local global = vim.lsp.handlers[METHOD]
    local result, rpc_err
    if global and global ~= M.handler then
        result, rpc_err = global(err, params, ctx, config)
    else
        result, rpc_err = run_command(params, ctx)
    end
    if result == nil and rpc_err == nil then
        return vim.NIL
    end
    return result, rpc_err
end

return M
