-- Shared annotations for language runner modules.
-- Runtime code is intentionally empty; requiring this file makes the contract
-- available to LuaLS wherever runner metadata is consumed.

-- The test contract (context, test command, the test functions of a language) is in poly-test.nvim
-- (`poly_test.Context`, `poly_test.TestCmd`, `poly_test.Language` in lua/poly-test/types.lua).

---@class task.lang.DapOutputAttacher
---@field name string                          Identifier for logging.
---@field match fun(line:string):any|nil       Scan one output line; return a target (port/pid) or nil.
---@field attach fun(target:any)               Attach the debugger using the matched target.

---@class task.lang.RunGuard
---@field can_run? fun():boolean,string|nil  Gate <leader>r… run/debug-current; return false + message to block.
---                                         (The <leader>t… half is `can_test` of the poly-test.nvim languages.)

---@class task.lang.Runner
---@field get_envs? fun():table<string, string>
---@field build_run_cmd fun():string[]
---@field run_direct? fun() - in-process run instead of a RUN_CURRENT overseer task (like dap_launch for debug); <leader>rl calls it again
---@field stop_direct? fun():boolean - stop what run_direct started (<leader>rs, after tasks and DAP); true when something was stopped
---@field build_debug_cmd? fun():string[] - requires dap_attach_to_remote
---@field dap_attach_to_remote? fun()
---@field dap_launch? fun() - requires dap_launch_rerun for rerun support
---@field dap_launch_rerun? fun()
---@field build_compile_cmd? fun()
---@field make_compile? fun()
---@field dap_output_attacher? task.lang.DapOutputAttacher - output-driven DAP attach for the overseer debug-task flow.
---@field run_guard? task.lang.RunGuard - optional run key-mix-up guard (e.g. block <leader>r… on a test).

-- NOTE: LSP code-action match-names are an LSP concern, not part of the run/test/debug
-- runner contract. See `lang.LspCodeActions` in `utils.lang.lsp-common`.

return {}
