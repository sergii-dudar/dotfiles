-- Neo-tree helpers: context-aware explorer routing and cross-instance shared clipboard.
--
-- • Modes: the tree shows one of three views, switched with keys inside the tree (switch_mode): `E` files (the
--   file tree), `C` uncommitted changes, `M` changes against the default branch (the Git explorer with a base).
--   The mode is per tab and lives in memory only (what the tree of the tab showed last, see on_after_render), so
--   every Neovim starts in the file tree; <leader>e / <leader>E open the tree in the current mode
-- • toggle_context_explorer — route special buffers to their explorer, otherwise reveal them in the
--   Neo-tree view of the current mode (file tree, git changes, …)
-- • toggle_explorer — <leader>E: open the tree of the current mode with focus, or close it
-- • on_after_render — `after_render` handler: remembers the view of the tab (its mode); a mode switch only says
--   which mode is on in a notification (Files / Changes (uncommitted) / Changes vs <ref>)
-- • open_explorer — open a Neo-tree source in the sidebar, revealing the current file; the Git explorer leaves
--   deleted files out (`config.hide_deleted_in_git_status`)
-- • toggle_git_explorer — open_explorer bound to the git_status source
-- • git_base / set_git_base — read or set the git ref the trees of this tab compare against (what `:Neotree <ref>`
--   does, but from the ref's fork point with HEAD: only what the branch changed) without opening a closed sidebar
-- • apply_git_base — set_git_base plus the Git explorer in the sidebar (a sidebar that is open switches to the
--   changes view, without taking focus). No caller since the zdiff panel was removed (2026-12-13)
-- • remember_git_base / restore_git_base — snapshot the bases and put them back, for a view that borrows the trees
--   for a while. No caller since the zdiff panel was removed (2026-12-13)
-- • show_git_base / toggle_git_base — `:NeotreeGitBase [ref]`: Git explorer comparing against a ref (the toggle,
--   no key since `C` / `M` replaced <leader>gE, flips between uncommitted and the default branch: origin/HEAD,
--   else main/master/…); gitsigns of the files on screen follow
-- • on_file_opened — `file_opened` handler: a file opened from the Git explorer lands on its first change and
--   gets gitsigns' base aligned with the explorer (utils/git-review-util); other sources untouched
-- • copy_to_shared_clipboard — copy file/dir to shared clipboard
-- • paste_from_shared_clipboard — paste from shared clipboard into neo-tree target
-- • shared_copy / shared_copy_visual — copy current/selected buffer lines to clipboard file
-- • shared_paste — paste from clipboard file into current buffer

local M = {}

M.config = {
    -- leave deleted files (and folders left empty by that) out of the Git explorer; Neo-tree has no option for it
    hide_deleted_in_git_status = true,
}

--- Where the explorers open: "left" (sidebar) or "float" (centred popup); switched by toggle_position()
--- (`F` in the tree) and kept for the session.
---@type "left"|"float"
M.position = "left"

---@type table<integer, string> per tab page: the source its tree showed last ("filesystem" / "git_status"), set by
--- on_after_render() and, at the moment of a switch, by show_view(); in memory only, so every Neovim starts in the
--- file tree
local last_source_by_tab = {}

--- Name of a view for the notification on a mode switch.
---@param source string Neo-tree source
---@param ref string|nil git ref the trees compare against (nil = uncommitted, Neo-tree's default)
---@return string|nil nil for a source that is not one of the modes
local function view_label(source, ref)
    if source == "filesystem" then
        return "Files"
    end
    if source == "git_status" then
        return ref and ("Changes vs " .. ref) or "Changes (uncommitted)"
    end
    return nil
end

---@class NeoTreeExplorerContext
---@field bufnr integer
---@field filetype string
---@field name string

---@class NeoTreeExplorerRoute
---@field matches fun(context: NeoTreeExplorerContext): boolean
---@field toggle fun(context: NeoTreeExplorerContext)

---@type NeoTreeExplorerRoute[]
local explorer_routes = {
    {
        --- Check whether the current buffer is a Java dependency opened by JDTLS: a class (filetype java) or
        --- a resource of a jar, which has its own filetype (xml, yaml, ...; `utils/java/jdtls-jar-entry`).
        ---@param context NeoTreeExplorerContext
        ---@return boolean
        matches = function(context)
            -- return context.filetype == "java" and vim.startswith(context.name, "jdt://")
            return vim.startswith(context.name, "jdt://")
        end,
        --- Open the Java dependency outline, recreating it when already open.
        toggle = function()
            local java_deps = require("java-deps")
            java_deps.toggle_outline()
            java_deps.open_outline()
        end,
    },
}

local clipboard_dir = vim.fn.stdpath("data") .. "/neo-tree-clipboard"

local function ensure_clipboard_dir()
    vim.fn.mkdir(clipboard_dir, "p")
end

local function clear_clipboard_dir()
    if vim.fn.isdirectory(clipboard_dir) == 1 then
        vim.fn.delete(clipboard_dir, "rf")
    end
    vim.fn.mkdir(clipboard_dir, "p")
end

local function get_folder_for_node(node)
    if node.type == "directory" then
        return node:get_id()
    end
    return vim.fn.fnamemodify(node:get_id(), ":h")
end

--- Return the source of the Neo-tree window on screen in the current tab, if any (a tree in another tab has a mode
--- of its own).
---@return string|nil
local function visible_explorer_source()
    for _, winid in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
        local bufnr = vim.api.nvim_win_get_buf(winid)
        local ok, source = pcall(vim.api.nvim_buf_get_var, bufnr, "neo_tree_source")
        if ok and source then
            return source
        end
    end
    return nil
end

--- Source of the current mode in this tab: the tree on screen, else the view the tab showed last, else the file tree.
---@return string
local function current_source()
    return visible_explorer_source() or last_source_by_tab[vim.api.nvim_get_current_tabpage()] or "filesystem"
end

local EXPLORER_GUARD_ID = "neotree_util_explorer_guard"

--- Stop watching renders for the Git explorer (see guard_explorer_window()); every explicit explorer action
--- cancels it so the guard never fights a deliberate switch.
local function cancel_explorer_guard()
    if package.loaded["neo-tree"] then
        local events = require("neo-tree.events")
        events.unsubscribe({ event = events.AFTER_RENDER, id = EXPLORER_GUARD_ID })
    end
end

--- Toggle the explorer registered for the current buffer, or reveal it in Neo-tree.
function M.toggle_context_explorer()
    cancel_explorer_guard()
    local bufnr = vim.api.nvim_get_current_buf()
    local context = {
        bufnr = bufnr,
        filetype = vim.api.nvim_get_option_value("filetype", { buf = bufnr }),
        name = vim.api.nvim_buf_get_name(bufnr),
    }

    for _, route in ipairs(explorer_routes) do
        if route.matches(context) then
            route.toggle(context)
            return
        end
    end

    -- Follow the current mode (the tree on screen, else the view this tab showed last), so this reveals inside
    -- the git changes view instead of swapping it back to the file tree. Plain filesystem keeps the original
    -- `Neotree reveal show`, whose out-of-cwd prompt is the way to jump the tree to another repo.
    local source = current_source()
    if M.position == "float" then
        -- a float is only useful focused, and pressing the key again (from the float) closes it
        vim.cmd("Neotree reveal toggle float " .. source)
        return
    end
    if source ~= "filesystem" then
        M.open_explorer({ source = source, action = "show", toggle = false })
        return
    end

    vim.cmd("Neotree reveal show left")
end

--- Resolve the path to reveal for the current buffer, or nil when it cannot be revealed safely.
--- Neo-tree prompts to change the cwd when the revealed file lives outside of it, and virtual
--- buffers (jdt://, term://, …) are not files at all, so both cases skip the reveal instead.
---@return string|nil
local function resolve_reveal_file()
    local path = require("neo-tree.sources.manager").get_path_to_reveal()
    if not path or vim.fn.filereadable(path) == 0 then
        return nil
    end
    if not require("neo-tree.utils").is_subpath(vim.uv.cwd(), path) then
        return nil
    end
    return path
end

--- Remove deleted files from a Git explorer item tree, in place, together with folders that end up empty.
--- Statuses are two letters (index, worktree): "D.", ".D", "DD"; a deletion against a review base is "D." too.
--- The status alone is not enough: Neo-tree applies the working-tree map and the base-diff map to the same item
--- and the base one wins, so a file added on the branch and then deleted from the working tree reads "A." while
--- it no longer exists, hence the check on disk.
---@param items table[] children of a directory item
local function prune_deleted(items)
    local kept = {}
    for _, item in ipairs(items) do
        if item.type == "directory" then
            prune_deleted(item.children or {})
            if #(item.children or {}) > 0 then
                kept[#kept + 1] = item
            end
        else
            local status = item.extra and item.extra.git_status
            local deleted = (type(status) == "string" and (status:sub(1, 1) == "D" or status:sub(2, 2) == "D"))
                or (type(item.path) == "string" and vim.uv.fs_stat(item.path) == nil)
            if not deleted then
                kept[#kept + 1] = item
            end
        end
    end
    for i = #items, 1, -1 do
        items[i] = nil
    end
    for i, item in ipairs(kept) do
        items[i] = item
    end
end

local show_nodes_patched = false

--- The Git explorer builds its items from the status lookups and hands them to Neo-tree's single render entry
--- point; filter them there when `hide_deleted_in_git_status` is on (Neo-tree fires `before_render` before the
--- nodes are set, too early to prune the tree). Applied once, the first time an explorer is opened through here.
local function patch_show_nodes()
    if show_nodes_patched then
        return
    end
    show_nodes_patched = true
    local renderer = require("neo-tree.ui.renderer")
    local original = renderer.show_nodes
    renderer.show_nodes = function(items, state, ...)
        if M.config.hide_deleted_in_git_status and type(items) == "table" and state and state.name == "git_status" then
            for _, root in ipairs(items) do
                if type(root) == "table" and root.children then
                    prune_deleted(root.children)
                end
            end
        end
        return original(items, state, ...)
    end
end

--- Open a Neo-tree source in the sidebar, revealing the current file when it is part of the cwd.
--- With `action = "show"` the cursor stays in the current file and a repeated call re-reveals it
--- (the reveal path forces a re-navigate), so leave `toggle` off for that variant.
---@param opts { source: string?, position: string?, action: string?, toggle: boolean?, reveal_file: string? }?
---       defaults: "filesystem" / M.position / "focus" / true (a float is always focused) / the current file
function M.open_explorer(opts)
    cancel_explorer_guard()
    patch_show_nodes()
    opts = opts or {}
    local source = opts.source or "filesystem"
    local reveal_file = opts.reveal_file or resolve_reveal_file()
    local position = opts.position or M.position
    -- Neo-tree checks the path against the root of the tree it is about to show, not the cwd, and asks to change
    -- that root for a path outside it (the file tree keeps a root set with `.`: LazyVim turns bind_to_cwd off).
    -- Keep the root and skip the reveal instead
    if reveal_file then
        local root = require("neo-tree.sources.manager").get_state(source).path
        if root and not require("neo-tree.utils").is_subpath(root, reveal_file) then
            reveal_file = nil
        end
    end

    require("neo-tree.command").execute({
        source = source,
        action = position == "float" and "focus" or opts.action or "focus",
        position = position,
        toggle = opts.toggle ~= false,
        reveal = reveal_file ~= nil,
        reveal_file = reveal_file,
    })
end

--- <leader>E: open the tree of the current mode with focus (the file tree at the cwd, like LazyVim's `<leader>fE`),
--- or close it when it is on screen.
function M.toggle_explorer()
    cancel_explorer_guard()
    patch_show_nodes()
    local source = current_source()
    require("neo-tree.command").execute({
        source = source,
        position = M.position,
        toggle = true,
        dir = source == "filesystem" and vim.uv.cwd() or nil,
    })
end

--- Path of the node under the cursor to reveal after the tree moved or changed its view: a file or folder that
--- exists inside the cwd (Neo-tree prompts to change the cwd for anything outside it), else nil.
---@param state table Neo-tree state
---@return string|nil
local function node_reveal_path(state)
    -- a key pressed before a new window's first render: the tree still belongs to the buffer of the closed window,
    -- and get_node() fails to find that buffer's window
    local ok, node = pcall(function()
        return state.tree and state.tree:get_node()
    end)
    local path = ok and node and node.path or nil
    if
        type(path) == "string"
        and vim.uv.fs_stat(path) ~= nil
        and require("neo-tree.utils").is_subpath(vim.uv.cwd(), path)
    then
        return path
    end
    return nil
end

--- Neo-tree command (`F` in the tree): move the tree between the left sidebar and a float, keeping its source and
--- the node under the cursor; the choice becomes M.position for the explorers opened later.
---@param state table Neo-tree state of the tree the key was pressed in
function M.toggle_position(state)
    cancel_explorer_guard()
    M.position = state.current_position == "float" and "left" or "float"
    local path = node_reveal_path(state)
    require("neo-tree.ui.renderer").close(state)
    require("neo-tree.command").execute({
        source = state.name,
        action = "focus",
        position = M.position,
        reveal = path ~= nil,
        reveal_file = path,
    })
end

--- Open the Neo-tree git_status view; see `open_explorer` for the accepted options.
---@param opts { position: string?, action: string?, toggle: boolean? }?
function M.toggle_git_explorer(opts)
    return M.open_explorer(vim.tbl_extend("keep", opts or {}, { source = "git_status" }))
end

--- Snapshot taken by remember_git_base(): the base each Neo-tree state had (false = Neo-tree's default).
---@type table<table, string|false>|nil
local remembered_git_base = nil

--- Per worktree root, the ref name behind each commit set_git_base() stored. Neo-tree diffs `git diff <base> HEAD`,
--- i.e. the tip of the ref: once the ref moved on after branching, that lists files the branch never touched.
--- Storing the fork point (`<ref>...HEAD`) lists only what the branch changed, and this map gives the name back
--- for display and toggling (also after restore_git_base() puts a stored commit back).
---@type table<string, table<string, string>>
local base_names = {}

---@type table<string, string|false> worktree root per tree path (false = not in a repository); Neo-tree's own
--- lookup runs `git rev-parse` every time for these paths and tab_states() is called several times per action
local root_for_path = {}

--- Worktree root of the tree a Neo-tree state shows (false = not in a repository); a state that has not been
--- navigated yet will open on the cwd.
---@param state table
---@return string|false
local function state_root(state)
    local path = state.path or vim.uv.cwd()
    local root = root_for_path[path]
    if root == nil then
        root = require("neo-tree.git").find_worktree_info(path) or false
        root_for_path[path] = root
    end
    return root
end

--- Git ref a Neo-tree state compares against, by the name it was asked for (see base_names); nil = Neo-tree's
--- default (plain `git status`).
---@param state table
---@return string|nil
local function state_base_name(state)
    local root = state_root(state)
    local stored = root and state.git_base_by_worktree and state.git_base_by_worktree[root]
    if not stored then
        return nil
    end
    local names = base_names[root]
    return names and names[stored] or stored
end

--- Existing Neo-tree states of the current tab, each with its worktree root (no state is created here).
---@return {state: table, root: string}[]
local function tab_states()
    local tabid = vim.api.nvim_get_current_tabpage()
    local states = {}
    -- `_get_all_states` is a private neo-tree function: without it (renamed/removed upstream) there are simply
    -- no states to report instead of an error in every caller.
    local ok, all_states = pcall(function()
        return require("neo-tree.sources.manager")._get_all_states()
    end)
    if not ok or type(all_states) ~= "table" then
        return states
    end
    for _, state in ipairs(all_states) do
        if state.tabid == tabid then
            local root = state_root(state)
            if root then
                table.insert(states, { state = state, root = root })
            end
        end
    end
    return states
end

--- Drop neo-tree's cached `git status` text for the given worktree roots. git.status() returns its cached result
--- whenever that text is unchanged and then skips the diff against the base (git/init.lua,
--- `raw_status_text_cache`), so a base change alone would leave the Git explorer's list stale. The cache is a
--- local upvalue; if the lookup fails after an upstream rename, the trees still refresh and only the git_status
--- list may lag until the working tree changes.
---@type function|nil Neo-tree's own git.status(), kept when patch_status_over_base() wraps it: the cache below
--- is an upvalue of the original, not of the wrapper
local original_git_status = nil

---@param roots table<string, true>
local function invalidate_status_cache(roots)
    local status = original_git_status or require("neo-tree.git").status
    local i = 1
    while true do
        local name, value = debug.getupvalue(status, i)
        if not name then
            return
        end
        if name == "raw_status_text_cache" and type(value) == "table" then
            for root in pairs(roots) do
                value[root] = nil
            end
            return
        end
        i = i + 1
    end
end

local status_patched = false

--- Same cache, other symptom: on that early return git.status() yields only the plain status and drops the diff
--- against the base it computed before, so every re-navigate of the Git explorer that is not ours (a reveal from
--- <leader>e, Neo-tree's own refreshes) loses the files that differ against the base only. Neo-tree still holds
--- that diff per worktree; hand it back on that path. A no-op once upstream returns it itself.
local function patch_status_over_base()
    if status_patched then
        return
    end
    status_patched = true
    local git = require("neo-tree.git")
    local original = git.status
    original_git_status = original
    git.status = function(path, base_lookup, ...)
        local status, root, over_base = original(path, base_lookup, ...)
        if root and over_base == nil and base_lookup and base_lookup[root] then
            local worktree = git.worktrees and git.worktrees[root]
            if worktree and worktree.status_diff then
                over_base = worktree.status_diff[base_lookup[root]]
            end
        end
        return status, root, over_base
    end
end

--- Re-render the visible trees of this tab (recomputing git status for the given worktree roots) and mark the
--- closed ones dirty so they re-navigate when shown.
---@param roots table<string, true>
local function refresh_trees(roots)
    invalidate_status_cache(roots)
    require("neo-tree.sources.manager").refresh("git_base")
end

--- Make sure the file tree and the Git explorer have a state in this tab, so a base set now reaches a view that
--- is shown for the first time later (states are created lazily by Neo-tree otherwise).
local function ensure_states()
    local manager = require("neo-tree.sources.manager")
    for _, source in ipairs({ "filesystem", "git_status" }) do
        manager.get_state(source)
    end
end

--- Git ref the trees of this tab compare against, by the name it was asked for; nil = Neo-tree's default (plain
--- `git status`). A base set by hand (`:Neotree <ref>`) is returned as stored.
---@return string|nil
function M.git_base()
    if not package.loaded["neo-tree"] then
        return nil
    end
    for _, entry in ipairs(tab_states()) do
        local name = state_base_name(entry.state)
        if name then
            return name
        end
    end
    return nil
end

--- Neo-tree `after_render` handler: remember the view of the tab, the mode <leader>e / <leader>E open in (also when
--- something other than the mode keys changed it: `:Neotree git_status`). Sources that are not a
--- mode (buffers, …) are left alone.
---@param state table
function M.on_after_render(state)
    if type(state) ~= "table" or not state.tabid or not view_label(state.name) then
        return
    end
    local winid = state.winid
    -- a scan that finishes after another source took the window renders a tree that is not on screen
    if not winid or not vim.api.nvim_win_is_valid(winid) or vim.api.nvim_win_get_buf(winid) ~= state.bufnr then
        return
    end
    last_source_by_tab[state.tabid] = state.name
end

--- Write the base for ref (its fork point with HEAD) into every state of this tab without rendering anything.
---@param ref string|nil
---@return table<string, true> changed worktree roots
local function store_git_base(ref)
    ensure_states()
    if ref then
        patch_status_over_base()
    end
    local review = require("utils.git-review-util")
    local changed = {}
    local resolved = {} ---@type table<string, string> fork point per worktree root, one git call per root
    for _, entry in ipairs(tab_states()) do
        local state = entry.state
        local base = nil
        if ref then
            resolved[entry.root] = resolved[entry.root] or review.merge_base(entry.root, ref) or ref
            base = resolved[entry.root]
        end
        if base then
            base_names[entry.root] = base_names[entry.root] or {}
            base_names[entry.root][base] = ref
        end
        state.git_base_by_worktree = state.git_base_by_worktree or {}
        if state.git_base_by_worktree[entry.root] ~= base then
            state.git_base_by_worktree[entry.root] = base
            changed[entry.root] = true
        end
    end
    return changed
end

--- Compare the Neo-tree sources of this tab against a git ref, from its fork point with HEAD (the status of
--- `git diff <fork point> HEAD` merged into the tree markers), without opening a closed sidebar. nil goes back
--- to Neo-tree's default. No-op while Neo-tree is not loaded.
---@param ref string|nil
function M.set_git_base(ref)
    if not package.loaded["neo-tree"] then
        return
    end
    local changed = store_git_base(ref)
    if next(changed) then
        refresh_trees(changed)
    end
end

--- Remember the current base of every tree so restore_git_base() can put it back; a snapshot already held is
--- kept (the first caller owns it). An explicit choice (the mode keys, `:NeotreeGitBase`, see choose_view())
--- updates a held snapshot, so a choice made while the owner holds it survives the restore.
function M.remember_git_base()
    if remembered_git_base or not package.loaded["neo-tree"] then
        return
    end
    ensure_states()
    remembered_git_base = setmetatable({}, { __mode = "k" })
    for _, entry in ipairs(tab_states()) do
        local lookup = entry.state.git_base_by_worktree
        remembered_git_base[entry.state] = lookup and lookup[entry.root] or false
    end
end

--- Put back the bases remembered by remember_git_base() and drop the snapshot.
function M.restore_git_base()
    local snapshot = remembered_git_base
    remembered_git_base = nil
    if not snapshot or not package.loaded["neo-tree"] then
        return
    end
    local changed = {}
    for _, entry in ipairs(tab_states()) do
        -- a state Neo-tree created after the snapshot was taken had no base of its own: back to the default
        local previous = snapshot[entry.state] or false
        local lookup = entry.state.git_base_by_worktree or {}
        entry.state.git_base_by_worktree = lookup
        local want = previous or nil
        if lookup[entry.root] ~= want then
            lookup[entry.root] = want
            changed[entry.root] = true
        end
    end
    if next(changed) then
        refresh_trees(changed)
    end
end

--- Source of the Neo-tree window in the current tab, if any (other tabs may show trees of their own). The same
--- lookup as visible_explorer_source() since that one looks at the current tab only.
---@type fun(): string|nil
local tab_explorer_source = visible_explorer_source

--- A scan still running when another source took the sidebar paints its tree over it when it finishes (Neo-tree
--- renders into the window a state remembers, also after another source took it): the file tree over the
--- explorer, or a late explorer refresh over the file tree. For a few seconds after show_view() switched the
--- sidebar, hand it back to the chosen source when that happens; any explicit explorer action cancels the watch.
---@param source string the source show_view() put on screen
---@param action string "focus" / "show", as it was opened
---@param position string|nil as it was opened (nil = M.position)
local function guard_explorer_window(source, action, position)
    cancel_explorer_guard()
    local events = require("neo-tree.events")
    local deadline = vim.uv.now() + 5000
    vim.defer_fn(cancel_explorer_guard, 5500) -- no lingering subscription when nothing renders any more
    events.subscribe({
        event = events.AFTER_RENDER,
        id = EXPLORER_GUARD_ID,
        handler = function(state)
            local name = type(state) == "table" and state.name or nil
            -- a deliberate navigate (`:Neotree filesystem`) clears `dirty` before it renders; a scan that was
            -- already running when show_view() marked the tree dirty renders with the flag still set
            local lost = name ~= nil and name ~= source and state.dirty == true and tab_explorer_source() == name
            if lost or vim.uv.now() > deadline then
                cancel_explorer_guard()
            end
            if lost then
                vim.schedule(function()
                    M.open_explorer({ source = source, toggle = false, action = action, position = position })
                end)
            end
        end,
    })
end

--- Set the base (nil = Neo-tree's default) and put source in the tree: always with `opts.open`, otherwise only
--- when a tree showing another source is on screen (a closed sidebar stays closed). The tree is focused with
--- `opts.focus`, shown without taking focus otherwise; `opts.position` / `opts.reveal_file` go to open_explorer().
---@param source "filesystem"|"git_status"
---@param base string|nil
---@param opts { open: boolean, focus: boolean, position: string?, reveal_file: string? }
local function show_view(source, base, opts)
    local visible = tab_explorer_source()
    if visible == source or (visible == nil and not opts.open) then
        M.set_git_base(base)
        return
    end
    -- The view is about to take the tree. Refreshing now would start an asynchronous scan of the view on screen
    -- that finishes after the switch and paints it over the new one, so only store the base (the new view's
    -- first draw uses it; the hidden trees re-navigate with it when shown again).
    local changed = store_git_base(base)
    if next(changed) then
        invalidate_status_cache(changed)
    end
    -- the flag also lets guard_explorer_window() recognise a render the user did not ask for
    for _, entry in ipairs(tab_states()) do
        entry.state.dirty = true
    end
    -- the mode changes now, not when the view has rendered: the Git explorer's first draw waits for `git status`,
    -- and a tree closed before it renders into no window (on_after_render() skips that)
    last_source_by_tab[vim.api.nvim_get_current_tabpage()] = source
    local action = opts.focus and "focus" or "show"
    M.open_explorer({
        source = source,
        toggle = false,
        action = action,
        position = opts.position,
        reveal_file = opts.reveal_file,
    })
    guard_explorer_window(source, action, opts.position)
end

--- Set the base (nil = Neo-tree's default) and put the Git explorer in the sidebar: always with `opts.open`,
--- otherwise only when a sidebar showing another source is on screen (a closed sidebar stays closed). The
--- explorer is focused with `opts.focus`, shown without taking focus otherwise.
---@param base string|nil
---@param opts { open: boolean, focus: boolean }
function M.apply_git_base(base, opts)
    if not package.loaded["neo-tree"] then
        return
    end
    show_view("git_status", base, opts)
end

--- An explicit choice of view and base (the mode keys in the tree, `:NeotreeGitBase`): show it, make it what a
--- held snapshot (remember_git_base()) puts back, align gitsigns of the files on screen with the base and say
--- which mode is on.
---@param source "filesystem"|"git_status"
---@param base string|nil
---@param opts { focus: boolean, position: string?, reveal_file: string? }
local function choose_view(source, base, opts)
    local review = require("utils.git-review-util")
    show_view(source, base, {
        open = true,
        focus = opts.focus,
        position = opts.position,
        reveal_file = opts.reveal_file,
    })
    if remembered_git_base then
        -- the panel is open: this explicit choice is what it should leave behind when it closes
        for _, entry in ipairs(tab_states()) do
            remembered_git_base[entry.state] = base or false
        end
    end
    review.set_active_base(vim.uv.cwd(), base)
    if base then
        review.sync_visible_signs(base)
    else
        -- files opened from the explorer in ref mode got gitsigns' base changed, see on_file_opened()
        review.reset_signs_bases()
    end
    vim.notify("Neo-tree: " .. view_label(source, base))
end

--- Show the Git explorer comparing against base (nil = uncommitted changes), with the file buffers on screen
--- getting gitsigns' base aligned right away. `:NeotreeGitBase [ref]`.
---@param base string|nil an existing git ref
function M.show_git_base(base)
    require("neo-tree")
    local review = require("utils.git-review-util")
    if base and not review.ref_exists(vim.uv.cwd(), base) then
        vim.notify("Neo-tree: unknown git ref " .. base, vim.log.levels.WARN)
        return
    end
    choose_view("git_status", base, { focus = true })
end

--- Flip the trees between uncommitted changes and changes against ref (the repository's default branch when
--- nil, see git-review-util.default_branch), see show_git_base(). No key since `C` / `M` in the tree replaced
--- <leader>gE.
---@param ref? string
function M.toggle_git_base(ref)
    ref = ref or require("utils.git-review-util").default_branch(vim.uv.cwd())
    if not ref then
        vim.notify("Neo-tree: no default branch found (origin/HEAD, main, master, develop, trunk)", vim.log.levels.WARN)
        return
    end
    M.show_git_base(M.git_base() ~= ref and ref or nil)
end

--- Neo-tree command behind the mode keys: switch the tree to a mode where it is (a float stays a float, focus stays
--- in the tree), keeping the node under the cursor when the new view has it. "files" is the file tree, its git
--- markers back on Neo-tree's default (uncommitted); "changes" the Git explorer of the uncommitted changes;
--- "branch" the Git explorer against the repository's default branch (from its fork point).
---@param state table Neo-tree state of the tree the key was pressed in
---@param mode "files"|"changes"|"branch"
function M.switch_mode(state, mode)
    cancel_explorer_guard()
    local review = require("utils.git-review-util")
    local cwd = vim.uv.cwd()
    local base = nil
    if mode ~= "files" then
        if not review.toplevel(cwd) then
            vim.notify("Neo-tree: not a git repository", vim.log.levels.WARN)
            return
        end
        if mode == "branch" then
            base = review.default_branch(cwd)
            if not base then
                vim.notify(
                    "Neo-tree: no default branch found (origin/HEAD, main, master, develop, trunk)",
                    vim.log.levels.WARN
                )
                return
            end
        end
    end
    choose_view(mode == "files" and "filesystem" or "git_status", base, {
        focus = true,
        position = state.current_position,
        reveal_file = node_reveal_path(state),
    })
end

--- Neo-tree command (`E` in the tree): files mode, see switch_mode().
---@param state table
function M.show_files(state)
    M.switch_mode(state, "files")
end

--- Neo-tree command (`C` in the tree): uncommitted changes mode, see switch_mode().
---@param state table
function M.show_changes(state)
    M.switch_mode(state, "changes")
end

--- Neo-tree command (`M` in the tree): changes against the default branch, see switch_mode().
---@param state table
function M.show_branch_changes(state)
    M.switch_mode(state, "branch")
end

--- Neo-tree `file_opened` handler: a file opened from the Git explorer lands on its first change and gets
--- gitsigns' base aligned with what the explorer compares against (utils/git-review-util). Files opened from
--- any other source are left alone.
---@param path string
function M.on_file_opened(path)
    if tab_explorer_source() ~= "git_status" then
        return
    end
    local buf = vim.api.nvim_get_current_buf()
    if vim.api.nvim_buf_get_name(buf) ~= path then
        buf = vim.fn.bufnr(path)
        if buf == -1 then
            return
        end
    end
    local review = require("utils.git-review-util")
    local ref = M.git_base()
    local win = vim.fn.bufwinid(buf)
    if win ~= -1 then
        review.jump_to_first_change(win, buf, ref)
    end
    review.sync_signs_base(buf, ref)
end

--- Copy files or directories to the shared clipboard.
function M.copy_to_shared_clipboard(paths)
    clear_clipboard_dir()
    local copied = {}
    for _, path in ipairs(paths) do
        local name = vim.fn.fnamemodify(path, ":t")
        local dest = clipboard_dir .. "/" .. name
        if vim.fn.isdirectory(path) == 1 then
            vim.fn.system({ "cp", "-r", path, dest })
        else
            vim.fn.system({ "cp", path, dest })
        end
        table.insert(copied, name)
    end
    vim.notify("Copied to shared clipboard:\n" .. table.concat(copied, "\n"), vim.log.levels.INFO)
end

--- Paste shared clipboard contents into the target directory.
function M.paste_from_shared_clipboard(dest_dir)
    if vim.fn.isdirectory(clipboard_dir) == 0 then
        vim.notify("Shared clipboard is empty", vim.log.levels.WARN)
        return
    end
    local items = vim.fn.readdir(clipboard_dir)
    if #items == 0 then
        vim.notify("Shared clipboard is empty", vim.log.levels.WARN)
        return
    end
    local pasted = {}
    for _, name in ipairs(items) do
        local src = clipboard_dir .. "/" .. name
        local dest = dest_dir .. "/" .. name
        if vim.fn.filereadable(dest) == 1 or vim.fn.isdirectory(dest) == 1 then
            local base = vim.fn.fnamemodify(name, ":r")
            local ext = vim.fn.fnamemodify(name, ":e")
            local counter = 1
            repeat
                local new_name = base .. "_" .. counter .. (ext ~= "" and ("." .. ext) or "")
                dest = dest_dir .. "/" .. new_name
                counter = counter + 1
            until vim.fn.filereadable(dest) == 0 and vim.fn.isdirectory(dest) == 0
            name = vim.fn.fnamemodify(dest, ":t")
        end
        if vim.fn.isdirectory(src) == 1 then
            vim.fn.system({ "cp", "-r", src, dest })
        else
            vim.fn.system({ "cp", src, dest })
        end
        table.insert(pasted, name)
    end
    clear_clipboard_dir()
    vim.notify("Pasted from shared clipboard:\n" .. table.concat(pasted, "\n"), vim.log.levels.INFO)
end

--- Copy the current neo-tree node to the shared clipboard.
function M.shared_copy(state)
    local node = state.tree:get_node()
    if node and node.type ~= "message" then
        ensure_clipboard_dir()
        M.copy_to_shared_clipboard({ node:get_id() })
    end
end

--- Copy the selected neo-tree nodes to the shared clipboard.
function M.shared_copy_visual(state, selected_nodes)
    local paths = {}
    for _, node in ipairs(selected_nodes) do
        if node.type ~= "message" then
            table.insert(paths, node:get_id())
        end
    end
    if #paths > 0 then
        ensure_clipboard_dir()
        M.copy_to_shared_clipboard(paths)
    end
end

--- Paste shared clipboard contents into the current neo-tree target.
function M.shared_paste(state)
    local node = state.tree:get_node()
    if not node then
        return
    end
    local dest = get_folder_for_node(node)
    M.paste_from_shared_clipboard(dest)
    require("neo-tree.sources.manager").refresh("filesystem")
end

--- `container.width` for neo-tree rows: wide enough for the whole row, never narrower than the window.
--- neo-tree's default ("100%") clips the row text to the window width, so a deep tree can only be read by
--- resizing the window; with this the row overflows instead and `zl` / `<S-ScrollWheelDown>` scroll it.
--- The row width is estimated (indent + expander + icon + name + room for git status / diagnostics /
--- last-modified); an under-estimate would clip the row end again, so keep the slack generous.
---@param node table neo-tree node
---@param state table neo-tree state
---@return integer
function M.container_width(node, state)
    local window_width = state.win_width
    if not window_width and state.winid and vim.api.nvim_win_is_valid(state.winid) then
        window_width = vim.api.nvim_win_get_width(state.winid)
    end
    window_width = window_width or 40

    local depth = 0
    if type(node.get_depth) == "function" then
        depth = node:get_depth() or 0
    elseif node.level then
        depth = node.level
    end
    local name_width = vim.api.nvim_strwidth(node.name or "")
    local wanted = depth * 2 + 4 + name_width + 30
    return math.max(window_width, wanted)
end

return M