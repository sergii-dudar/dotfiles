local M = {}

function M.build_compile_cmd()
    local dir = vim.fn.expand("%:p:h")
    return {
        "sh",
        "-c",
        "cd " .. dir .. " && cargo build",
    }
end

---@return table
function M.build_run_cmd()
    local dir = vim.fn.expand("%:p:h")
    return {
        "sh",
        "-c",
        "cd " .. dir .. " && cargo -q run",
    }
end

-- ---@return table
-- function M.build_debug_cmd()
-- end

-- function M.dap_attach_to_remote(port)
-- end

---@return table|nil
local function get_rust_binary_info()
    local dir = vim.fn.expand("%:p:h")
    local cargo_metadata_cmd = string.format("cd %s && cargo metadata --format-version 1 --no-deps 2>/dev/null", dir)
    local handle = io.popen(cargo_metadata_cmd)
    if not handle then
        vim.notify("Failed to spawn cargo metadata", vim.log.levels.ERROR)
        return nil
    end
    local metadata_json = handle:read("*a")
    handle:close()

    local ok, metadata = pcall(vim.fn.json_decode, metadata_json)
    if not ok or type(metadata) ~= "table" or not metadata.workspace_root or not metadata.packages then
        vim.notify("Failed to parse Cargo metadata", vim.log.levels.ERROR)
        return nil
    end

    local workspace_root = metadata.workspace_root

    -- Find the first binary target
    local binary_name = nil
    for _, package in ipairs(metadata.packages) do
        for _, target in ipairs(package.targets or {}) do
            if vim.tbl_contains(target.kind or {}, "bin") then
                binary_name = target.name
                break
            end
        end
        if binary_name then
            break
        end
    end

    if not binary_name then
        vim.notify("No binary target found in Cargo project", vim.log.levels.ERROR)
        return nil
    end

    local program = workspace_root .. "/target/debug/" .. binary_name

    return {
        program = program,
        workspace_root = workspace_root,
    }
end

function M.dap_launch()
    vim.cmd.RustLsp("debug")
    --[[ require("plugins.overseer.overseer-task-util").run_compile(function()
        local binary_info = get_rust_binary_info()
        if not binary_info then
            return
        end

        require("dap").run({
            name = "LLDB: Launch",
            type = "codelldb",
            request = "launch",
            program = binary_info.program,
            cwd = binary_info.workspace_root,
            stopOnEntry = false,
            args = {},
            -- codelldb uses `terminal` (not `console`); values: console|integrated|external.
            terminal = "integrated",
            -- Enable Rust language features in LLDB (pretty-printing, traits, etc.).
            sourceLanguages = { "rust" },
            -- Tell codelldb to use its native expression evaluator (better Rust support
            -- than the default `simple` evaluator).
            expressions = "native",
            -- Source map: rustc embeds the rustc commit hash in source paths for stdlib;
            -- remap so stepping into std works if the user has rust-src installed.
            initCommands = {
                "settings set target.inline-breakpoint-strategy always",
            },
        })
    end) ]]
end

function M.dap_launch_rerun()
    M.dap_launch()
end

-- Guard against the <leader>r… / <leader>t… mix-up. Rust has no `src/test`
-- convention and a binary's `main.rs` often holds both `fn main` and a
-- `#[cfg(test)]` module, so detection is cursor-scoped: it asks where the cursor
-- actually is rather than what the file contains.
-- The <leader>t… half (`can_test`) is in poly-test.nvim (`poly-test.lang.rust`).
---@type task.lang.RunGuard
M.run_guard = {
    -- Gate <leader>r… (cargo run / debug the binary).
    can_run = function()
        if require("reef.rust.ts").is_test_context_at_cursor() then
            return false, "✋ Cursor is in a test — use <leader>t… (test runner), not <leader>r…"
        end
        return true
    end,
}

return M