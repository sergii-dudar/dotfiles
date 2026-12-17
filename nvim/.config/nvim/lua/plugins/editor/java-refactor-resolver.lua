return {
    {
        -- Own plugin: fixes packages, imports and usages after Java files or packages are moved or renamed in
        -- a file manager (neo-tree, oil.nvim, fyler.nvim) or with <leader>cR (Snacks.rename, java-config.lua).
        -- The config calls it only in Java projects: config/autocmds.lua (fyler autocmd),
        -- plugins/navigation/fyler-nvim.lua (on_rename hook), plugins/editor/java/jdtls-config.lua (setup()).
        -- Not in plugins/editor/java: autocmds.lua and the fyler hook use java-common's is_java_project(), which
        -- can differ from the lang-project check that imports plugins/editor/java. No options: lazy loads it at
        -- the first require("java-refactor-resolver...").
        "sergii-dudar/java-refactor-resolver.nvim",
        dev = true,
        lazy = true,
        dependencies = { "sergii-dudar/reef.nvim" },
    },
}
