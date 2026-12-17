-- Persistent key/value state shared by the whole config: one flat JSON object in
-- `persistant.state.json` at the config root (`~/.config/nvim` is the stow symlink to
-- `~/dotfiles/nvim/.config/nvim`). The store itself moved to reef.nvim (`reef.state`), the
-- shared library of this config and the own plugins; this module is the config's store.
--
-- Usage:
--   local state = require("utils.persistent-state-util")
--   state.get("java.references.show_tests", false)
--   state.set("java.references.show_tests", true)
--   state.toggle("java.references.show_tests", false)

return require("reef.state").new({
    path = vim.fn.stdpath("config") .. "/persistant.state.json",
})
