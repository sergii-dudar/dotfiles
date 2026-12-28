return {
    -- A purr-fectly simple way to visualize LSP hierarchies in Neovim.
    -- quite interestings, but looks quite raw and not enough robust at this time
    "retran/meow.yarn.nvim",
    dependencies = { "MunifTanjim/nui.nvim" },
    config = function()
        ---@diagnostic disable-next-line: unresolved-require
        require("meow.yarn").setup({
            -- Your custom configuration goes here
        })
        vim.keymap.set("n", "<leader>yt", function()
            ---@diagnostic disable-next-line: unresolved-require
            require("meow.yarn").open_tree("type_hierarchy", "supertypes")
        end, { desc = "Yarn: Type Hierarchy (Super)" })
        vim.keymap.set("n", "<leader>yT", function()
            ---@diagnostic disable-next-line: unresolved-require
            require("meow.yarn").open_tree("type_hierarchy", "subtypes")
        end, { desc = "Yarn: Type Hierarchy (Sub)" })
        vim.keymap.set("n", "<leader>yc", function()
            ---@diagnostic disable-next-line: unresolved-require
            require("meow.yarn").open_tree("call_hierarchy", "callers")
        end, { desc = "Yarn: Call Hierarchy (Callers)" })
        vim.keymap.set("n", "<leader>yC", function()
            ---@diagnostic disable-next-line: unresolved-require
            require("meow.yarn").open_tree("call_hierarchy", "callees")
        end, { desc = "Yarn: Call Hierarchy (Callees)" })
    end,
}

