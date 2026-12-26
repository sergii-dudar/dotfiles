# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

Personal Neovim configuration built on **LazyVim** (folke/LazyVim) distribution with **lazy.nvim** plugin manager. **Language-agnostic by construction**: "primary" languages (currently **Java** + Spring/JDTLS and **Rust**) get full IDE-level, per-project-isolated tooling, while Go/Python/Bash/Lua/C#/JS-TS/C-C++ are supported out of the box for run/test/debug. See `REGISTERING_NEW_MAIN_LANG_INFO.md` for the primary-vs-supported model and how to register a new main language. Part of a larger dotfiles repo (stow-managed).

## Formatting

Lua files are formatted with **StyLua**: 4-space indentation, 120-column width, double quotes preferred. Config is in `stylua.toml`. Run `stylua .` to format.

## Editing conventions

- **Preserve existing code**: do not remove unused methods/functions, comments, or commented-out code unless explicitly asked to. Keep dead-but-intentional code in place (complements the `archive/` pattern); refactors should migrate such code, not silently delete it.

## Architecture

### Entry Point

`init.lua` -> sets up `_G.dd` (Snacks debug), loads `utils.global-util` (sets `_G.global`), then bootstraps via `config.lazy`.

### Core Config (`lua/config/`)

- `lazy.lua` - Plugin spec imports: LazyVim base -> LazyVim extras -> custom plugin groups
- `options.lua` - Vim options + auto-session restore + Neo-tree open on startup
- `keymaps.lua` - Custom keymaps (leader=Space). Notable remaps: `K`/`J` = 8-line jump, `H`/`L` = `^`/`$`, `q` = disabled (no macro recording)
- `autocmds.lua` - Auto-save on focus loss, session save/restore (persistence.nvim), Trouble quickfix integration, Overseer WatchRun command

### Plugin Organization (`lua/plugins/`)

Plugin specs are imported in `lua/config/lazy.lua`. Imports actually wired:
`plugins.ui`, `plugins.navigation`, `plugins.editor`, `plugins.editor.own`, `plugins.editor.shell`,
`plugins.editor.lua`, `plugins.snacks`, `plugins.tools`, plus a catch-all `plugins`
import that picks up subdirs with `init.lua` (`overseer/`, `luasnip/`). The
per-language editor groups `plugins.editor.java` and `plugins.editor.rust` are imported
**conditionally** — `{ import = …, cond = require("utils.lang.lang-project").is("<lang>") }`
— so a project only loads its own language's editor config.

- `editor/` — LSP (`lsp.lua`, `lsp-yaml.lua`, `lsp-servers.lua`, `mason.lua`), completion (`blink-cmp.lua`), formatting (`conform.nvim.lua`), DAP (`nvim-dap.lua`), treesitter, git, linting, AI (`ai.lua`, sidekick), session, trouble
- `editor/java/` — JDTLS, Spring Boot LS, java-deps, Java file rename with package update *(loaded only in Java projects)*
- `editor/rust/` — rustaceanvim + rust-analyzer keymaps/code-actions *(loaded only in Rust projects)*
- `editor/lua/` — lua_ls, lua DAP
- `editor/shell/` — bash LSP
- `editor/own/` — the specs of the own plugins (`sergii-dudar/*`), one file for each plugin (see "Own plugins" below)
- `ui/` — colorscheme, lualine, bufferline, noice, which-key, yazi
- `navigation/` — neo-tree, harpoon, buffers, tmux navigation
- `snacks/` — Snacks.nvim config (picker, explorer, dashboard, zen mode, images, scratch)
- `tools/` — standalone tool integrations (`kulala.lua`; `live-preview.lua` — live-preview.nvim spec: Brave, `.xhtml`/`.htm` shim, replaces the markdown extra's markdown-preview.nvim. The preview itself is started with `<leader>rr` through `tasks/lang/markup-runner.lua` (`run_direct`, in-process like `dap_launch`), stopped with `<leader>rs`, no key of its own)
- `overseer/` — Task runner, templates per language under `tasks/lang/`, plus `overseer-util.lua`, `overseer-task-util.lua`. The tests (`<leader>t*`) are the own plugin **poly-test.nvim** (see "Own plugins"); `overseer-util.lua` has its two event handlers (`on_test_prepare`, `on_test_start`) and the rerun of `<leader>rl` / `<leader>tl` that it shares
- `luasnip/` — Snippet engine + custom snippets per language (heavy Java/Spring/MapStruct/JUnit snippets)
- `fun/` — extra "fun" plugins (drop-nvim, hardtime, precognition, meow.yarn). **Currently commented out in `lazy.lua`** — not loaded
- `archive/` — Disabled/replaced plugins kept for reference (do not import these)

### Custom Overseer Components (`lua/overseer/component/`)

Separate from `lua/plugins/overseer/`. Holds custom Overseer component
definitions registered at runtime: `debug/` (DAP integration of `DEBUG_CURRENT`). The test components
(`poly_test.report`, `poly_test.dap_attach`) are in poly-test.nvim.

### Custom Modules (`lua/modules/`)

Complex features extracted into standalone modules. Only `plantuml/` is still here; the other features of this
section are own plugins now (see "Own plugins" below).

- The test framework (run and debug the tests of 8 languages through Overseer, report signs + diagnostics, tree
  view, output split, Trouble) is the own plugin **poly-test.nvim** (module `poly-test`). Its core and run layer are
  language-agnostic; a language module `lang/<id>/` joins the report side and the test command builder (Java:
  JUnit console launcher, classpath from jdtls; Rust, Go, Python, Bash, Lua, JS/TS, C#). Spec and options:
  `plugins/editor/own/poly-test.lua` (the Java values of this config: launcher jar, SDKMAN java, JMockit +
  byte-buddy agents, the jdtls build step `jdtls-test-build.ensure_built` as `prepare`, `java-runner.get_envs` as
  `env`, `jdtls-config-dap-util.attach_to_remote` as `dap_attach`; Go, JS/TS and C# are off). The plugin sets the
  `<leader>t*` keys; the spec turns off `run_last`, `stop`, `hide_output`, `toggle_debug` and maps `<leader>tl` /
  `<leader>ts` / `<leader>tO` / `<leader>tD` to the shared code of `overseer-util.lua` (rerun of the last run or test,
  stop all, close the DAP log, the debug toggle only when the last action was a test)
- MapStruct `@Mapping` path completion, path goto and the MapStruct-aware `gr` are the own
  plugin **mapstruct.nvim** (module `mapstruct`, blink source `mapstruct.blink`; see "Own
  plugins" below). It runs an out-of-process Java server (`mapstruct-path-explorer.jar`) over
  a Unix socket. Its lazy spec and options are in `plugins/editor/own/mapstruct.lua`, the blink
  provider is in `plugins/editor/blink-cmp.lua`; the config
  calls it from `utils/lang/java/lsp-java.lua` (gd/gr) and `utils/java/jdtls-workspace-watcher.lua`
  (cache reset, only when already loaded); diagnostics-resolver.nvim asks it for the types of
  its MapStruct fixes
- The batch fixer for moved/renamed Java files & packages (ripgrep + GNU sed; `import-fixer`,
  `sibling-usage-fixer`) is the own plugin **java-refactor-resolver.nvim** (module `java-refactor-resolver`;
  see "Own plugins" below). Spec: `plugins/editor/own/java-refactor-resolver.lua` (not in `plugins/editor/java`,
  see its comment). The plugin has no project check: the config calls `java-refactor-resolver.integrations`
  only in Java projects — `config/autocmds.lua` (fyler autocmd), `plugins/navigation/fyler-nvim.lua`
  (`on_rename` hook; other projects get the `Snacks.rename` LSP rename), `plugins/editor/java/jdtls-config.lua`
  (`setup()`: neo-tree, oil.nvim, fyler.nvim) and `<leader>cR` in `java-config.lua`
- The fix of the diagnostic at the cursor (`<leader>cj`: MapStruct diagnostics, jdtls clean-up hints) is the own
  plugin **diagnostics-resolver.nvim** (module `diagnostics-resolver`; see "Own plugins" below). Its core is
  language-agnostic: language modules (`lang/<filetype>/`, today Java with the MapStruct fixes) load by filetype.
  Spec: `plugins/editor/own/diagnostics-resolver.lua` (not in `plugins/editor/java`); its `config` registers the jdtls
  clean-up hints of `utils/java/jdtls-cleanup.lua`. `<leader>cj` is a jdtls key in `java-config.lua`
- The search in the dependency sources (files, grep and tree explorer pickers) and the static import search
  (ripgrep + Snacks picker, for `import static` that jdtls does not offer) are the own plugin
  **deps-explorer.nvim** (module `deps-explorer`; see "Own plugins" below). Its core is language-agnostic: a
  language module (`lang/<id>/`, today Java) resolves the dependencies. Java reads the Maven and Gradle jars from
  the jdtls classpath, extracts each `-sources.jar` with `unzip` and opens classes through jdtls. The sources are
  kept for each project module (the nearest Maven/Gradle directory with `src`) and load at the first command in
  it; a buffer that is in no module (a `jdt://` class, a dependency file) uses the module of the last command.
  Spec and options (`include`, `ignore`, `import.preferred_main` / `preferred_test`):
  `plugins/editor/own/deps-explorer.lua` (not in `plugins/editor/java`). The keys are jdtls keys in `java-config.lua`:
  `<leader>j,` (files), `<leader>j/` (grep), `<leader>jw` (grep word), `<leader>je` (explore), `<leader>ji`
  (quick import), `<leader>jI` (import picker). In the pickers: `<C-a>` all/filtered, `<C-s>` one dependency,
  `<C-o>` jdtls vs plain file. `<leader>jdu` / `<leader>jdU` and the build-file notification call its `reset()`
- `gr` scope — jdtls scopes references AND `workspace/symbol` with its `java.search.scope`
  preference, configured as `all` in `utils/java/jdtls-config-util.lua`: on `projectOnly`
  no library class is found by FQN (dependency-search opens, stack traces, workspace-symbols
  picker). For references `all` (+ libraries + tests) parses every attached library source
  that mentions a common name: minutes per search, and one Jetty source crashes JDT. So
  plain `gr` in a file of the project (real file under the jdtls root) runs with
  `projectOnly` (project main + test sources, no libraries; ~1 s) for that one search:
  `mapstruct.reference_finder.find_references` (mapstruct.nvim option
  `project_search_scope = "projectOnly"`, set in the spec in `plugins/editor/own/mapstruct.lua`; the plugin
  default `false` never switches) switches the live setting via
  `workspace/didChangeConfiguration` right before its requests and restores `all` explicitly
  when they have answered. `gr` in library code (jdt:// class file, file outside the root)
  stays on `all`. `gR` / `gM` (java-config.lua) force `all` / `main` (`main` = libraries but
  no test code) the same way: `find_references({ scope = … })`. The former ripgrep+treesitter `gR` (`modules/java/project-references`)
  was removed 2026-10-28: methods only, blind to the gitignored `target/`
- The new-file templates (a freshly created empty buffer gets a LuaSnip template chosen by ordered rules;
  `:FileTemplate [trigger]` applies one manually) are the own plugin **file-template.nvim** (module `file-template`;
  see "Own plugins" below). Triggered from the buffer itself (blank buffer + empty/missing file), so it works with
  neo-tree, fyler, oil, snacks explorer and plain `:e` alike. Its core is language-agnostic: the rules of a filetype
  are options, and a language module (`lang/<lang>/`, today Java) adds context (package + maven/gradle source set),
  a guard, default rules and plain built-in templates (`class`, `abstract`, `interface`, `enum`, `record`,
  `exception`, `test`). Spec and the Java rule list of this config: `plugins/editor/own/file-template.lua` (not in
  `plugins/editor/java`). The rules of the config come before the plugin defaults and end with a catch-all, so the
  defaults are unused here (e.g. `*.util` → `util`, `*.service` → `component` with `@Service`, `*Test` → `test`).
  A trigger is searched in the `java-template` LuaSnip filetype first (whole-file templates of this config, `test`
  and `repository` in `plugins/luasnip/snippets/java/snippets-java-templates.lua`; they stay out of normal
  completion), then in the built-in templates, then in the `java` snippets. The spec loads the plugin at the moment
  LazyVim loads `config/autocmds.lua` (at once with file arguments, else on VeryLazy), so a new file given on the
  command line gets its template; LuaSnip loads only when a template expands

### Utilities (`lua/utils/`)

Shared helpers used across the config. The **language registry layer** lives under
`utils/lang/`; Java-specific helpers under `utils/java/`; the rest is general-purpose.
Notable subdirs: `lang/` (language registries — see below), `nvim/` (Neovim internals
helpers), `tests/` (test-runner utilities), `ui/` (UI helpers), `linter/`, `json/`,
`archive/`. Top-level files include:

- `project-util.lua` — Multi-file project detection (controls Neo-tree/session auto-open)
- `lsp-util.lua` — code-action helpers (apply by title, toggle between action pairs); the LSP client lookup (`get_client_by_name` / `get_clients_by_name`) is `reef.lsp`
- `dap-util.lua` — DAP helpers (clipboard copy of evaluated values, etc.)
- `cache-util.lua` — infrastructure (the file logger is `reef.log`; the former `nio-util.lua` is `poly-test.async`
  of poly-test.nvim, its only user)
- `persistent-state-util.lua` — the config's persistent key/value store: a `reef.state` store
  (`get(key, default)`, `set(key, value)`, `toggle(key, default)`) over one flat JSON object in
  `persistant.state.json` at the config root (`get` reads once into a cached table, `set`
  re-reads the file, changes the key, rewrites it whole and refreshes the cache). Keys are
  dotted and prefixed with the owning language/area, e.g. `neotree.float`.
  mapstruct.nvim keeps its own store (`stdpath("state")/mapstruct.nvim.json`, the `gr` picker's
  <C-t> toggle), and poly-test.nvim too (`stdpath("state")/poly-test.nvim.json`, the auto-open toggle of the tree view)
- `resource-cwd-resolver.lua` — resolve resources relative to project root
- `indent-util.lua`, `buffer-util.lua`, `string-util.lua`,
  `list-util.lua`, `diff-util.lua`, `envs-util.lua`, `neotree-util.lua` — general (the
  former `common-util.lua` is `reef.util`; `string-util.contains` is `reef.string`, `buffer-util.find_buf_by_path`
  and `open_scratch_split` are `reef.buffer`; the window position helpers of `nvim/window-util.lua` are `reef.window`,
  only `overseer_open` stays there)
- `global-util.lua` — sets `_G.global` (loaded from `init.lua`)
- `decode-util.lua` — `<leader>Cjb` (visual): decode the selection as a JWT (header, payload, `iat`/`nbf`/`exp` in UTC + relative, signature; JWE header only) or as base64 (JSON pretty-printed, text, binary as xxd hex dump) into a bottom scratch split closed with `q`. Lenient input: quotes, `Bearer `, URL-safe alphabet, missing padding, line wraps
- `constants.lua` — shared constants

Java helpers under `utils/java/`:

- `java-common.lua` — Java project detection (`is_java_project()`), the cached project type (Maven/Gradle), Java binary paths (SDKMAN); `java_class_to_proj_path`, `detect_project_type_at` and `get_build_layout` are `reef.java.common`; the abbreviated-package search (`c.e.s.MyClass`) is `reef.java.common`
- `jdtls-util.lua` — JDTLS-specific: JDT link extraction/navigation, hover markdown link conversion, find implementations; "find a class by name and open it" (`jdt_load_unique_class[_list]`) is `reef.java.jdtls`
- The jdtls classpath (former `jdtls-classpath-util.lua`) is `reef.java.classpath`, the Java Treesitter queries
  (former `java-ts-util.lua`) are `reef.java.ts`
- `jdtls-config-util.lua` — the `java.*` settings table; `settings_for_root(root_dir)` hands each client a copy
  with only the Maven/Gradle importer of the build tool present at the root (no Buildship on Maven roots)
- `jdtls-config.lua` passes the per-root settings both as `settings` and as `init_options.settings`: delivered only via
  didChangeConfiguration, `java.format.settings.url` makes jdtls run a "Clean workspace..." CLEAN build at every start
  (StandardProjectsManager.configureSettings(prefs, true)); keep both in sync. It also refuses to start without a project
  root (no root means no `-data`, i.e. the launcher's shared default workspace). The `-configuration`/`-data` dirs are
  `~/.cache/nvim/jdtls/<basename>-<8 hex of sha256(root)>/{config,workspace}` (`jdtls-config-util.cache_project_name`,
  also used by `jdtls-recovery` to wipe): two clones of one repo sharing a basename-keyed workspace made m2e configure
  one clone's module with the other clone's Maven model (linked source folders + absolute APT output folder nested in
  the module, every generated type "already defined", 2026-10-30); `migrate_legacy_cache_dir` renames a pre-hash dir
  once when all its projects live under the root.
- `jdtls-config.lua` can start a jdtls downloaded by hand instead of the Mason package, so one bad jdtls release needs
  no pin of the whole Mason registry. The switch is `vim.g.java_jdtls_manual` at the top of
  `plugins/editor/java/java-config.lua` (its comment has the download steps; `false` = always Mason; read once when
  nvim-jdtls loads, so restart nvim after a change). With `true` two independent lookups in `~/tools/lsp/jdtls` apply:
  `bin/jdtls` selects the manual server (`jdtls_home()`: started as `python3 <dir>/bin/jdtls` like the Mason wrapper;
  the ASM version check and the duplicate-bundle check of the java-test bundles read its `plugins/`), `lombok.jar`
  selects the manual Lombok agent (`jdtls_lombok_jar()`; the eclipse.org archive has none, Mason downloads the latest
  stable one). A missing file falls back to Mason. `jdtls-config.log` gets one line per session:
  `jdtls: <home> (manual|mason), lombok.jar: <jar> (manual|mason)`.
- `jdtls-actionable-notification.lua` — handler for jdtls' `language/actionableNotification` (a message plus
  command buttons; Neovim and nvim-jdtls drop the method). Registered in `jdtls-config.lua` as the client's
  `handlers[...]` together with `commands` = the client commands the buttons invoke: `java.projectConfiguration.status`
  ("A build file was modified. Do you want to synchronize ...?" Yes / Always / Never; Yes sends the plural
  `java/projectConfigurationsUpdate` like `<leader>jdu`, Always/Never change `updateBuildConfiguration` for the running
  client via a didChangeConfiguration carrying the FULL settings table, jdtls rebuilds all preferences from it) and
  `java.compile.nullAnalysis.setMode` (Enable / Disable). Prompts go through `vim.ui.select`, one at a time, deduplicated
  by message, only in normal mode; unknown command ids fall back to `workspace/executeCommand`. Spec:
  `lua/tests/utils/java/jdtls_actionable_notification_spec.lua`.
- `jdtls-client-command.lua` — handler for `workspace/executeClientCommand` on the jdtls client (`handlers[...]` in
  `jdtls-config.lua`, wins over the global one). nvim-jdtls' global handler answers with the command's return value,
  and spring-boot.nvim's `vscode-spring-boot.ls.start` (sent by the Spring Boot jdt.ls extension after the import)
  returns nothing: Neovim 0.13 reports "either a result or an error must be sent" as SERVER_REQUEST_HANDLER_ERROR at
  every start of a Spring Boot project (0.12 lost the same error in a coroutine and jdtls got no answer at all,
  2026-12-10). The module calls the global handler, whichever plugin provides it, and only turns "no result, no error"
  into JSON null; without a global handler it runs the command itself (the client's `commands`, then
  `vim.lsp.commands`). A fixed plugin makes it a pass-through. Spec:
  `lua/tests/utils/java/jdtls_client_command_spec.lua`.
- `jdtls-project-config.lua` — `<leader>jdu`: manual "reload the build configuration". `updateBuildConfiguration` is
  `disabled` in `jdtls-config-util.lua` (no prompt, no auto re-import; jdtls only marks the changed build file with a
  diagnostic), so this is the trigger: plural `java/projectConfigurationsUpdate` notification for the current buffer,
  a Java file or the build file itself. jdtls is not attached to pom.xml buffers, so the client is found through its
  workspace root (deepest root wins, symlinks resolved); an unsaved build file is written first. With the setting
  on `interactive` the prompt of `jdtls-actionable-notification.lua` comes back. Spec:
  `lua/tests/utils/java/jdtls_project_config_spec.lua`.
- `jdtls-document-validation.lua` — companion of `java.edit.validateAllOpenBuffersOnChanges = false`
  (`jdtls-config-util.lua`): jdtls then re-validates only the changed buffer, and this module (set up from the
  LspAttach handler in `jdtls-config.lua`) sends `java/validateDocument` for a buffer on BufEnter when any attached
  buffer of the client changed since, and for the other open buffers shortly after a save. jdtls ignores the
  notification while validate-all is on, so the setting and the module belong together. Measured 2026-10-30 with 15 open
  buffers: 7.9 s vs 1.3 s server CPU per five edits. Spec: `lua/tests/utils/java/jdtls_document_validation_spec.lua`.
- `jdtls-workspace-watcher.lua` — per-client post-start watcher. After ServiceReady it waits for the initial
  build through a synchronous `java/buildWorkspace` barrier, then verifies the generated sources (stale MapStruct
  APT diagnostic, unresolved types with a WITHERROR build, `.classpath` generated folders present on disk,
  every `@Mapper` has its `Impl`) and sends `java/projectConfigurationsUpdate` only on a hit; the refresh is
  followed by jdtls' `language/status` ProjectStatus (end of the update job) and another build barrier, no idle
  timers; `language/eventNotification` ClasspathUpdated (100) arrives inside the job and only caps the wait. The
  first barrier waits for jdtls' "Register Watchers" progress / didChangeWatchedFiles registration (end of the
  startup build jobs) plus idle quiet; verifications wait for the publishDiagnostics burst to settle and a healthy
  verdict is re-checked once (`healthy_recheck`). Recovery restarts (`mark_recovery_refresh`) force the refresh plus a full build. The refresh itself
  deletes and regenerates every generated source, so a healthy workspace skips it (`_workspace_watcher_state` on
  the client shows the lifecycle; `M.config` holds timings and toggles)
- `jdtls-test-build.lua` — build barrier in front of every Java test run (the `languages.java.prepare` option of
  poly-test.nvim in `plugins/editor/own/poly-test.lua`; the JUnit runner only executes what jdtls compiled). A class output folder of a
  workspace project's `.classpath` that is missing or empty while its source folder holds Java sources
  (`mvn clean compile` before nvim leaves no `target/test-classes`, jdtls' saved build state says "built") gets a
  full `java/buildWorkspace`; otherwise an incremental one waits for a pending autobuild. Not done at start-up on
  purpose (most sessions run no test). Never blocks the run: requests time out (`*_timeout_ms`), a failed build only
  warns, an output folder still empty after a full build is not retried in the session; `M.config.enabled` /
  `incremental` switch it off
- `jdtls-cleanup.lua` — on-demand jdtls clean-ups (`java.cleanup.actions` in `jdtls-config-util.lua`) via the
  client-specific `java/cleanup` request: `:JavaCleanup` / `<leader>jcu` diff-preview picker (one item per hunk;
  `<CR>` applies the current or `<Tab>`-marked hunks, the ALL row everything), `:JavaCleanup!` / `<leader>jcU`
  applies directly. On save it publishes one HINT diagnostic per hunk (`java-cleanup` namespace, message
  `Clean-up: → <first new line>`) plus a notification (`:JavaCleanupHintsToggle`, `:JavaCleanupNotifyToggle`);
  `<leader>cj` on a hint applies that hunk through diagnostics-resolver.nvim (`plugins/editor/own/diagnostics-resolver.lua`
  registers it on the `^Clean%-up: ` message pattern, re-requests before applying so a stale hint is never used).
  jdtls returns one merged edit, so clean-up names per hunk are not available; which clean-ups take part is the
  `java.cleanup.actions` list. `setup(opts)` in `java-config.lua` overrides `M.config`
  (`{ notify_on_save = false, hints_on_save = false }` keeps only the picker); dropping the call and the two
  `<leader>jc[uU]` keys removes the feature
- `java-deps-jar-resources.lua` — fallback for the java-deps.nvim tree (`<leader>jdd`), set up in the plugin's
  `config` in `java-config.lua`. The jdtls bundle (vscode-java-dependency 0.27.5, `PackageCommand.getFolderChildren`)
  answers a folder request inside a jar with a NullPointerException when the jar has two or more top-level
  resource folders (`META-INF` + `schema.xsd`), and never finds a resource folder inside a package; the plugin
  drops the error, so the folder expands to nothing. The module wraps `DataNode:load_data`: an empty answer for a
  folder of a jar on disk is filled from the jar's listing (`unzip -Z1`, cached per jar until the file changes)
  with the nodes jdtls would send (same name, path, `jdt://jarentry/...` uri; the handle comes from the folder's
  own uri, because "Referenced Libraries" roots carry no `handlerIdentifier`). As in JDT only files make a folder
  and multi-release classes (`META-INF/versions/N/*.class`) are left out. Never used when jdtls answers, so a
  fixed bundle needs no change here. Spec: `lua/tests/utils/java/java_deps_jar_resources_spec.lua`
- `jdtls-jar-entry.lua` — a non-Java file of a jar (`jdt://jarentry/...`, opened from the java-deps tree) with its
  own filetype. nvim-jdtls' `open_classfile` gives every `jdt://` buffer that is not `jdt://contents/...` the
  filetype `java` and attaches jdtls, so an xsd got Java highlighting. `setup()` (first line of the nvim-jdtls
  `config` in `jdtls-config.lua`) wraps `open_classfile`: a jar entry is loaded here with the same
  `java/classFileContents` request (the alternate buffer's jdtls client first, then the others, none attached),
  read-only + `buftype=nofile` like a class file, filetype from `vim.filetype.match` on the entry's name and
  content (xsd, `.xjb` → xml by its `<?xml` line, jproperties; `MANIFEST.MF` has no filetype on disk either). By
  the user's decision no language server at all (read-only files; `vim.lsp.enable` skips `nofile` buffers anyway).
  Classes still go through nvim-jdtls. Followers: `jdtls-recovery.lua` does not re-attach jdtls to jar entries,
  and the `jdt://` route of `neotree-util.lua` no longer asks for filetype `java`. Spec:
  `lua/tests/utils/java/jdtls_jar_entry_spec.lua`
- `java-trace.lua` — Parse Java stack traces to quickfix list, highlight traces in buffers
- `maven-util.lua`, `maven-compile.lua` — Maven build integration
- `class-record-converter.lua` — Treesitter-based class <-> record conversion
  (`<leader>jC`). class→record turns instance fields into components, the
  canonical constructor into a compact one, drops trivial accessors and strips
  Lombok annotations records reject; record→class produces a Lombok `@Value`
  class. All other annotations (`@Builder`, `@Slf4j`, Spring/Jackson, …)
  round-trip untouched

Language registry layer under `utils/lang/`:

- `registry.lua` — ordered language metadata: primary project markers/exts and enabled runner modules (the test languages are in poly-test.nvim)
- `registry-check.lua` — validates language metadata, runner modules and duplicate filetype mappings; exposed as `:LangRegistryCheck` (the test languages: `:checkhealth poly-test`)
- `lang-project.lua` — generic project/language **detection** from primary entries in `registry.lua`, `M.current()` / `M.is(lang)` / `M.reset()`; the modern replacement for `java_util.is_java_project()` and the gate used by `config/lazy.lua`
- `lsp-common.lua` — generic `apply_lsp_action` (code-action resolve / edit / command execution)
- `lsp-lang-handlers-resolver.lua` — loads a language's custom LSP handlers for the active project (only Java registers any today; Rust/others register none)
- `java/lsp-java.lua`, `rust/lsp-rust.lua` — per-language code-action match-name data + (Java) import-resolve flow
- `java/lsp-java-handlers.lua` — Java-only global LSP handler overrides (jdtls hover-link conversion + diagnostics post-processing), installed only in Java projects

### Libraries (`lua/lib/`)

Pure utility code: memoization (`memoize.lua`). The XML parser and the file helper moved to reef.nvim
(`reef.xml`, `reef.file`).

### Own plugins (`~/tools/nvim.projects`)

- `config/lazy.lua` sets `dev = { path = "~/tools/nvim.projects", fallback = true }`: a spec with `dev = true`
  loads the local clone, else the GitHub repo. Local plugins get no git tasks and no `lazy-lock.json` line.
  The specs of the own plugins are in `plugins/editor/own/`, one file for each plugin (import `plugins.editor.own`
  in `config/lazy.lua`). Two specs are in other places: the theme in `plugins/ui/color-schema.lua` and reef.nvim
  in `config/lazy.lua`, next to its bootstrap
- `reef.nvim` — shared library of this config and the own plugins: `reef.log`, `reef.state`, `reef.util`,
  `reef.buffer`, `reef.window`, `reef.lsp`, `reef.list`, `reef.string`, `reef.file`, `reef.xml`, `reef.ui.spinner`,
  `reef.snacks.picker`, `reef.dap.lua`, `reef.rust.ts`, `reef.java.{classpath,ts,jdtls,common,pom}`. Require `reef.*` directly (there are no
  `utils.*` wrappers).
  `config/lazy.lua` puts it on the runtimepath before `require("lazy").setup()` (local clone, else a clone in
  the lazy folder; also in `performance.rtp.paths`), because some spec files require it while lazy reads the specs.
  It is also a normal `dev = true` spec, so `:Lazy update` updates the fallback clone
- `mapstruct.nvim` — MapStruct completion, path goto and `gr` (spec in `plugins/editor/own/mapstruct.lua`, blink provider in
  `plugins/editor/blink-cmp.lua`)
- `java-refactor-resolver.nvim` — fixes packages, imports and usages after Java files or packages move
  (spec in `plugins/editor/own/java-refactor-resolver.lua`). Its regression suite: `tests/regression/runall.sh` in
  the plugin repo
- `diagnostics-resolver.nvim` — fixes the diagnostic at the cursor (`<leader>cj`): a language-agnostic core and
  language modules `lang/<filetype>/` (Java: the MapStruct fixes); spec in `plugins/editor/own/diagnostics-resolver.lua`
- `deps-explorer.nvim` — search and browse the sources of the project dependencies, and the static import search:
  a language-agnostic core and language modules `lang/<id>/` (Java: Maven and Gradle through jdtls); the sources
  are kept for each project module; spec and options in `plugins/editor/own/deps-explorer.lua`
- `file-template.nvim` — fills a new empty file with a template (LuaSnip snippets chosen by ordered rules): a
  language-agnostic core and optional language modules `lang/<lang>/` (Java: package, source set, default rules,
  plain templates); spec and the Java rules of this config in `plugins/editor/own/file-template.lua`. It needs LuaSnip
  and no reef.nvim (only its specs use the reef test helper)
- `poly-test.nvim` — runs and debugs the tests of 8 languages through Overseer and shows the report (signs,
  diagnostics, tree view, output, Trouble): a language-agnostic core and run layer, language modules `lang/<id>/`;
  spec, options and the 4 keys of this config in `plugins/editor/own/poly-test.lua`. It needs overseer.nvim,
  nvim-nio, snacks.nvim and reef.nvim; the spec lists only reef and snacks, so Overseer still loads at the first run
- `islands-colorscheme.nvim` — the `islands-dark` theme (`plugins/ui/color-schema.lua`)
- Tests: each repo runs `busted` from its root (here: `make test`). The fake `vim` is reef.nvim
  `tests/reef/spec_helper.lua` (`require("reef.spec_helper")`); every `.busted` (also `lua/tests/.busted`)
  finds reef through `$REEF_PATH`, else `~/tools/nvim.projects/reef.nvim`, else the lazy folder. Specs of code that
  moved to a plugin live in that plugin's repo

### Per-project LSP overrides

`.neoconf.json` at the config root holds project-scoped LSP/server overrides
(via folke/neoconf.nvim). Edit it for per-project settings rather than
hardcoding into plugin specs.

### Globals

- `_G.global.dotfiles_path(rel)` - Resolves path relative to `~/dotfiles/`
- `_G.dd(...)` - Debug inspect via Snacks
- `_G.task.run_type` / `_G.task.last_run` - Enum and state of the Overseer run commands (the test types are `require("poly-test").test_type`)

## Key Design Patterns

- **Per-language isolation**: each primary language's custom editor config is imported only for its project type via `{ import = …, cond = require("utils.lang.lang-project").is("<lang>") }` in `lazy.lua` — a Java project never loads Rust custom keymaps/config and vice-versa. `lang-project.current()`/`is()` is the generic detector (root markers + exts from `utils.lang.registry`); `java_util.is_java_project()` still exists for Java-internal checks
- **Outside-file guard**: `java_util.if_java_file_outside()` prevents LSP attachment for Java files outside the current working directory (important for multi-microservice setups)
- **Per-language LSP handlers**: `lsp.lua` is generic — it calls `utils.lang.lsp-lang-handlers-resolver.setup()`, which loads the active language's handler module. Java's (`utils/lang/java/lsp-java-handlers.lua`) wraps `vim.lsp.buf_request_all` to filter empty hover results + convert JDTLS markdown links, and post-processes diagnostics (generated sources under `target/generated-sources/` / `build/generated/` only show Error-severity from JDTLS; an empty publish for a file that has no buffer is dropped: jdtls sends one per project file after a build, and each used to create a hidden buffer and read the file from disk, about 200 buffers per start of one service, 2026-12-09. A file with real diagnostics still gets its buffer, so the empty publish that clears them passes). Non-Java projects load none of this
- **Overseer task templates**: Language-specific runners in `plugins/overseer/tasks/lang/` resolved by filetype via `lang-runner-resolver`
- **Runner contract**: shared runner annotations live in `plugins/overseer/tasks/lang/types.lua`; run `:LangRegistryCheck` after changing language metadata
- **Picker**: Uses Snacks picker (not Telescope/fzf). Set via `vim.g.lazyvim_picker = "snacks"`
- **Session**: folke/persistence.nvim (`plugins/editor/session.lua`; the resession.nvim + scope.nvim spec is kept there with `enabled = false`). Saved per directory on `VimLeavePre` (`config/autocmds.lua`, virtual `jdt://` etc. buffers are closed first), restored on `UiEnter` for multi-file projects (`config/options.lua`)
- **Completion**: blink.cmp; the custom MapStruct source is offered only in Java buffers (`per_filetype.java`), and jdtls hover-link conversion is lazy-loaded only for jdtls items. LSP fallbacks disabled. DAP REPL completion enabled (cmp-dap has its own spec and loads with the first `dap-repl` / `dapui_watches` / `dapui_hover` buffer; as a blink.cmp dependency it loaded nvim-dap at every start, so `is_dap_buffer` in `blink-cmp.lua` tests the filetype itself instead of requiring `cmp_dap`)
