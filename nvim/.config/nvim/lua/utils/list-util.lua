-- List/table searching and filtering utilities.
--
-- • findAll — collect all elements matching predicate
-- • any_match — check if target string contains any substring from list
-- • find_by — find element by key-value match
--
-- findFirst and to_unique_list moved to reef.nvim (`reef.list`), the shared library of this
-- config and the own plugins.

local M = {}

--- Find all by filter function
---@param tbl [table]
---@param predicate function(table)
---@return [table]
function M.findAll(tbl, predicate)
    local result = {}
    for _, v in ipairs(tbl) do
        if predicate(v) then
            table.insert(result, v)
        end
    end
    return result
end

--- Check whether the target string matches any value in the list.
function M.any_match(target_string, match_table)
    for _, current_match in ipairs(match_table) do
        if string.match(target_string, current_match) then
            return true
        end
    end
    return false
end

--- Find the first element whose key matches the value.
function M.find_by(tbl, key, value)
    for _, subtable in ipairs(tbl) do
        if subtable[key] == value then
            return subtable
        end
    end
end

return M
