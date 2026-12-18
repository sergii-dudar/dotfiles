## Context information for JUnit Implementation

### Overview

The Java JUnit test integration is the Java language of the own plugin **poly-test.nvim**
(`~/tools/nvim.projects/poly-test.nvim`, GitHub `sergii-dudar/poly-test.nvim`). A test run writes JUnit XML to
`<module>/target/junit-report`; the plugin parses it and shows the results as gutter signs, EOL virtual text,
`vim.diagnostic` entries (source `junit`), a Trouble view, a tree sidebar, and a detailed output panel.

The same plugin serves Rust, Go, Python, Bash, Lua, C# and JS/TS with their own language modules; Java/JUnit is one
of them. See [`REGISTERING_NEW_MAIN_LANG_INFO.md`](./REGISTERING_NEW_MAIN_LANG_INFO.md) for the per-language
picture, and the plugin docs `docs/java.md` and `docs/ARCHITECTURE.md` for the details.

### Plugins Used

- **overseer.nvim** — runs the test tasks (and the `<leader>r*` code runner of this config)
- **nvim-nio** — async runtime (pickers, report parsing)
- **trouble.nvim** — failure diagnostics (`Trouble poly_test_java ...`)
- **snacks.nvim** — diagnostics picker (filtered by `source == "junit"`)

> The custom runner **replaces** `neotest` / `neotest-java` (kept only under `archive/` for reference).

### Key Files

**poly-test.nvim (the plugin)**

- `lua/poly-test/run.lua` — run layer: builds the test task, runs it through Overseer, rerun, debug toggle, stop,
  `User PolyTestPrepare` / `PolyTestStart` events
- `lua/poly-test/report/` — report core (parse → signs / diagnostics / output panel / tree view)
- `lua/poly-test/lang/java/` — the Java language: `junit.lua` (JUnit console launcher commands, classpath from
  jdtls, parametrized signatures via `javap.lua`, implementations of abstract classes via `jdtls.lua`),
  `junit-xml.lua` (XML parser), `report.lua` (class index, Tree-sitter positions), `init.lua` (guards, JDWP attach)
- `lua/overseer/component/poly_test/` — `report.lua` (report component of each test task), `dap_attach.lua`
  (DAP console + JDWP attach of a debug task)

**This config**

- `lua/plugins/editor/own/poly-test.lua` — spec + options: launcher jar, SDKMAN java (`utils.java.java-common`),
  JMockit + byte-buddy agents, `prepare` = `utils.java.jdtls-test-build.ensure_built` (jdtls build before each
  run), `env` = `java-runner.get_envs` (`dev.application.properties.env`), `dap_attach` =
  `utils.java.jdtls-config-dap-util.attach_to_remote`; the 4 keys that call config code
- `lua/plugins/overseer/overseer-util.lua` — `on_test_prepare` (stop all previous Overseer tasks),
  `on_test_start` (last run = test, end a live preview, reset the DAP log), `restart_last` (`<leader>rl` /
  `<leader>tl`: rerun the last run or test), `toggle_last_test_debug` (`<leader>tD`: only after a test), `stop_all`
- `lua/plugins/overseer/init.lua` — Overseer setup, `_G.task.run_type`, the `<leader>r*` keys

**Java support utilities**

- `lua/utils/java/java-trace.lua` — Java stack-trace highlighting + navigation in the output buffer
  (`find_edit_win()` opens files in a normal editing window)
- `reef.java.common` (reef.nvim) — `get_buffer_project_path`, `get_build_layout`, `java_class_to_proj_path`,
  test-file detection
- `reef.java.ts` (reef.nvim) — treesitter helpers (class name, method signature)
- `reef.java.classpath` (reef.nvim) — classpath from jdtls; `reef.java.jdtls.symbol_fqn` — FQN of a symbol
- `reef.xml` (reef.nvim) — XML parser

### Architecture Flow

```
Keys (<leader>t*) / :PolyTest / tree view rerun                  [poly-test.nvim]
  -> run.run(context)
    -> can_test guard -> User PolyTestPrepare (config: stop_all_prev_tasks)
    -> prepare hook (config: jdtls build) -> User PolyTestStart (config: last run = test)
    -> lang/java/junit.lua build_run_test_cmd -> overseer task (RUN_TESTS / DEBUG_TESTS)
      -> poly_test.report component -> report.process()
           |-- lang/java/report.lua   (class index, positions)
           |-- lang/java/junit-xml.lua (XML parsing)
           |-- java-trace.lua          (output-buffer trace highlighting, this config)
```

### Key Design Details

- Generic core + one language module per language (`lang.lua`: filetype → language, loaded on first use).
- Treesitter-based test position detection (`@Test`, `@ParameterizedTest`, `@TestFactory`, `@CartesianTest`).
- Parameterized tests are merged under `classname#methodName`, individual invocations preserved.
- First `<system-out>` in JUnit XML is treated as JUnit5 metadata; the rest is real stdout.
- Report directory convention: `<module>/target/junit-report` (Gradle: `build/junit-report`).
- Results displayed via: extmark signs + EOL virtual text, `vim.diagnostic` (source `junit`); failures open
  Trouble `poly_test_java`; tree view via `<leader>tv`.
- Summary notification: "🚀 N Tests Passed" or "🚫 Tests Finished with failed X/Y tests".
- Output buffer has Java stack-trace highlighting (project classes vs external); extmarks use `line_hl_group`.
- Stop-all (`<leader>ts` / `<leader>rs`) stops running Overseer tasks and terminates the DAP session.

### Snacks Picker Integration

- `Snacks.picker.diagnostics` supports a `severity` option (passed to `vim.diagnostic.get`).
- `filter.filter` is `fun(item, filter): boolean`; `item.item` is the raw `vim.Diagnostic`, so
  `item.item.source == "junit"` filters by source.
- Wired via `<leader>txd` → `require("poly-test").diagnostics()`.

### Keybindings — code runner (`<leader>r*`, this config)

- `<leader>rr` — Run Current  (visual mode: Run Selected Lua)
- `<leader>rd` — Debug Current
- `<leader>rl` — Re-Run Last (the last run or the last test)
- `<leader>rD` — Toggle Debug of Last Run Cmd
- `<leader>ro` — Task list
- `<leader>rt` — Task action
- `<leader>rs` — Stop All (overseer tasks + DAP)

### Keybindings — tests runner (`<leader>t*`, poly-test.nvim defaults)

- `<leader>tt` — Run Current Test
- `<leader>td` — Debug Current Test
- `<leader>tD` — Toggle Debug of Last Test Cmd (this config: only when the last run/test action was a test)
- `<leader>tf` — Run File Tests · `<leader>tF` — Debug File Tests
- `<leader>ta` — Run All Tests
- `<leader>tp` — Run Current Parametrized Single Test · `<leader>tP` — Debug it
- `<leader>tm` — Run All Tests in Selected Modules · `<leader>tM` — in All Modules
- `<leader>tl` — Re-Run Last (this config: the shared `restart_last`)
- `<leader>ts` — Stop All (this config: the shared `stop_all`)
- `<leader>to` — Toggle Test Output (stack-trace highlighted) · `<leader>tO` — Hide (this config: also closes the
  DAP log)
- `<leader>tL` — Load Last Test Report
- `<leader>tv` — Test Report Tree View · `<leader>tV` — Toggle Tree View Auto-Open After Run
- `<leader>txx` — Tests diagnostics (Trouble) · `<leader>txd` — Tests diagnostics (picker)

> The test types are `require("poly-test").test_type`: `ALL_TESTS`, `FILE_TESTS`, `CURRENT_TEST`,
> `CURRENT_PARAMETRIZED_NUM_TEST`, `ALL_DIR_TESTS`, `ALL_MODULES_TESTS`, `SELECTED_MODULES_TESTS`,
> `TOGGLE_LAST_DEBUG`.
