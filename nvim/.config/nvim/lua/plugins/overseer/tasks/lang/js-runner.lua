local M = {}

---@return table
function M.build_run_cmd()
    local file = vim.fn.expand("%:p")
    return { "deno", "run", file }
end

-- Debug plain js/ts scripts via Deno + the pwa-node (js-debug) adapter.
-- Deno runs both .js and .ts natively, so a single config covers both.
-- `--inspect-wait` makes Deno pause until the debugger attaches; js-debug
-- attaches to the inspector via `attachSimplePort`.
function M.dap_launch()
    require("dap").run({
        type = "pwa-node",
        request = "launch",
        name = "Deno: Launch file",
        runtimeExecutable = "deno",
        runtimeArgs = { "run", "--inspect-wait", "--allow-all" },
        program = "${file}",
        cwd = "${workspaceFolder}",
        attachSimplePort = 9229,
        sourceMaps = true,
        skipFiles = {
            "<node_internals>/**",
            "node_modules/**",
        },
        resolveSourceMapLocations = {
            "${workspaceFolder}/**",
            "!**/node_modules/**",
        },
    })
end

function M.dap_launch_rerun()
    M.dap_launch()
end

--------------------------------------------------------------------------------
-- jest test integration: poly-test.nvim (`poly-test.lang.js`).
-- Works for both JavaScript and TypeScript projects (ts-jest transpiles `.ts`).

return M
