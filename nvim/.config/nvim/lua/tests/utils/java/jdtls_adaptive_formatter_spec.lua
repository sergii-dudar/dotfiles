local helper = require("reef.spec_helper")

describe("utils.java.jdtls-adaptive-formatter", function()
    local formatter
    ---@type table<string, any>
    local state
    local client
    ---@type any[]
    local requests

    --- Build the minimal Tree-sitter node interface used by the formatter.
    local function fake_node(node_type, range, first_child, parent, prev_sibling)
        return {
            type = function()
                return node_type
            end,
            range = function()
                return unpack(range)
            end,
            named_child = function(_, index)
                return index == 0 and first_child or nil
            end,
            parent = function()
                return parent
            end,
            prev_sibling = function()
                return prev_sibling
            end,
            iter_children = function()
                return function() end
            end,
        }
    end

    --- Install a deterministic Java parser and query result for a test.
    local function stub_tree(parameters, lambda_bodies, modifiers)
        vim.treesitter = {
            get_parser = function()
                return {
                    parse = function()
                        return {
                            {
                                root = function()
                                    -- The call re-indentation needs a real tree; a tree with errors skips it.
                                    return {
                                        has_error = function()
                                            return true
                                        end,
                                    }
                                end,
                            },
                        }
                    end,
                }
            end,
            query = {
                parse = function(_, source)
                    local captures = source:find("lambda_expression", 1, true) and (lambda_bodies or {})
                        or source:find("(modifiers)", 1, true) and (modifiers or {})
                        or parameters
                    return {
                        iter_captures = function()
                            local index = 0
                            return function()
                                index = index + 1
                                if captures[index] then
                                    return 1, captures[index]
                                end
                            end
                        end,
                    }
                end,
            },
        }
    end

    before_each(function()
        _, state = helper.reset_vim()
        state.current_buf = 7
        requests = {}
        vim.bo[7].expandtab = true

        vim.api.nvim_get_mode = function()
            return { mode = "n" }
        end
        vim.fn.getpos = function()
            return { 0, 1, 1, 0 }
        end
        vim.str_utfindex = function(_, _, index)
            return index
        end
        vim.lsp.util.get_effective_tabstop = function()
            return 4
        end
        vim.lsp.util.make_formatting_params = function(options)
            return { options = options }
        end
        vim.lsp.util.make_text_document_params = function(bufnr)
            return { uri = "buffer://" .. bufnr }
        end
        vim.lsp.util.apply_text_edits = function(edits, bufnr, encoding)
            state.applied_edits = state.applied_edits or {}
            state.applied_edits[#state.applied_edits + 1] = {
                edits = edits,
                bufnr = bufnr,
                encoding = encoding,
            }
        end

        client = {
            name = "jdtls",
            offset_encoding = "utf-16",
            supports_method = function(_, method)
                return method == "textDocument/rangeFormatting"
            end,
            request_sync = function(_, method, params, timeout, bufnr)
                requests[#requests + 1] = {
                    method = method,
                    params = params,
                    timeout = timeout,
                    bufnr = bufnr,
                }
                if method == "textDocument/formatting" then
                    return {
                        result = {
                            {
                                range = { start = { line = 4, character = 0 }, ["end"] = { line = 4, character = 1 } },
                                newText = "base-kept",
                            },
                            {
                                range = {
                                    start = { line = 11, character = 0 },
                                    ["end"] = { line = 11, character = 1 },
                                },
                                newText = "base-method-overlap",
                            },
                            {
                                range = {
                                    start = { line = 21, character = 0 },
                                    ["end"] = { line = 21, character = 1 },
                                },
                                newText = "base-constructor-overlap",
                            },
                            {
                                range = {
                                    start = { line = 31, character = 0 },
                                    ["end"] = { line = 31, character = 1 },
                                },
                                newText = "base-record-overlap",
                            },
                        },
                    }
                end
                return {
                    result = {
                        {
                            range = params.range,
                            newText = "adaptive-" .. params.range.start.line,
                        },
                    },
                }
            end,
        }
        vim.lsp.get_clients = function()
            return { client }
        end

        formatter = helper.reload("utils.java.jdtls-adaptive-formatter")
    end)

    after_each(function()
        helper.clear_stub_modules("utils.java.jdtls-adaptive-formatter")
        ---@diagnostic disable-next-line: global-in-non-module
        _G.LazyVim = nil
    end)

    it("registers ahead of the generic Conform formatter", function()
        local registered
        ---@diagnostic disable-next-line: global-in-non-module
        _G.LazyVim = {
            format = {
                register = function(candidate)
                    registered = candidate
                end,
            },
        }

        formatter.setup()

        assert.are.equal("JDTLS adaptive Java", registered.name)
        assert.are.equal(110, registered.priority)
        assert.is_true(registered.primary)
        assert.are.same({ "jdtls" }, registered.sources(7))
    end)

    it("merges default edits with continuation-indented declaration ranges", function()
        local method_parent = fake_node("method_declaration", { 0, 0, 0, 0 })
        local constructor_parent = fake_node("constructor_declaration", { 0, 0, 0, 0 })
        local record_parent = fake_node("record_declaration", { 0, 0, 0, 0 })
        local same_line_first = fake_node("formal_parameter", { 3, 20, 3, 30 })
        local next_line_first = fake_node("formal_parameter", { 11, 12, 11, 20 })
        local constructor_first = fake_node("formal_parameter", { 21, 12, 21, 20 })
        local record_first = fake_node("formal_parameter", { 31, 12, 31, 20 })
        stub_tree({
            fake_node("formal_parameters", { 3, 19, 5, 40 }, same_line_first, method_parent),
            fake_node("formal_parameters", { 10, 80, 15, 45 }, next_line_first, method_parent),
            fake_node("formal_parameters", { 20, 24, 23, 30 }, constructor_first, constructor_parent),
            fake_node("formal_parameters", { 30, 32, 33, 30 }, record_first, record_parent),
        })

        formatter.format(0)

        assert.are.equal(4, #requests)
        assert.are.equal(7, requests[1].bufnr)
        assert.are.equal("textDocument/formatting", requests[1].method)
        -- The base request carries the global binary-expression preserve overrides.
        assert.are.equal(
            "16",
            requests[1].params.options["org.eclipse.jdt.core.formatter.alignment_for_additive_operator"]
        )
        assert.are.equal(
            "true",
            requests[1].params.options["org.eclipse.jdt.core.formatter.wrap_before_additive_operator"]
        )
        assert.are.equal("false", requests[1].params.options["org.eclipse.jdt.core.formatter.join_wrapped_lines"])
        -- ... and the overrides that keep switch-arrow breaks and stop hard-wrapping of long lines.
        assert.are.equal(
            "16",
            requests[1].params.options["org.eclipse.jdt.core.formatter.alignment_for_switch_case_with_arrow"]
        )
        assert.are.equal("9999", requests[1].params.options["org.eclipse.jdt.core.formatter.lineSplit"])
        assert.are.equal("textDocument/rangeFormatting", requests[2].method)
        assert.are.equal(10, requests[2].params.range.start.line)
        assert.are.equal(
            "16",
            requests[2].params.options["org.eclipse.jdt.core.formatter.alignment_for_additive_operator"]
        )
        assert.are.equal("false", requests[2].params.options["org.eclipse.jdt.core.formatter.join_wrapped_lines"])
        assert.are.equal(
            "16",
            requests[2].params.options["org.eclipse.jdt.core.formatter.alignment_for_parameters_in_method_declaration"]
        )
        assert.are.equal("textDocument/rangeFormatting", requests[3].method)
        assert.are.equal(20, requests[3].params.range.start.line)
        assert.are.equal(
            "16",
            requests[3].params.options["org.eclipse.jdt.core.formatter.alignment_for_parameters_in_constructor_declaration"]
        )
        assert.are.equal("textDocument/rangeFormatting", requests[4].method)
        assert.are.equal(30, requests[4].params.range.start.line)
        assert.are.equal(
            "16",
            requests[4].params.options["org.eclipse.jdt.core.formatter.alignment_for_record_components"]
        )
        assert.are.equal(1, #state.applied_edits)
        assert.are.equal(7, state.applied_edits[1].bufnr)
        assert.are.equal(4, #state.applied_edits[1].edits)
        assert.are.equal("base-kept", state.applied_edits[1].edits[1].newText)
        assert.are.equal("adaptive-10", state.applied_edits[1].edits[2].newText)
        assert.are.equal("adaptive-20", state.applied_edits[1].edits[3].newText)
        assert.are.equal("adaptive-30", state.applied_edits[1].edits[4].newText)
    end)

    it("keeps adaptive range formatting inside a visual selection", function()
        vim.api.nvim_get_mode = function()
            return { mode = "V" }
        end
        vim.fn.getpos = function(mark)
            return mark == "v" and { 0, 9, 1, 0 } or { 0, 17, 1, 0 }
        end

        local method_parent = fake_node("method_declaration", { 0, 0, 0, 0 })
        stub_tree({
            fake_node(
                "formal_parameters",
                { 10, 40, 15, 20 },
                fake_node("formal_parameter", { 11, 12, 11, 20 }),
                method_parent
            ),
            fake_node(
                "formal_parameters",
                { 20, 40, 25, 20 },
                fake_node("formal_parameter", { 21, 12, 21, 20 }),
                method_parent
            ),
        })

        -- The selection is tracked through the edits with two extmarks.
        local marks = {}
        vim.api.nvim_create_namespace = function()
            return 42
        end
        vim.api.nvim_buf_set_extmark = function(_, _, row, col)
            marks[#marks + 1] = { row, col }
            return #marks
        end
        vim.api.nvim_buf_get_extmark_by_id = function(_, _, id)
            return marks[id]
        end
        vim.api.nvim_buf_clear_namespace = function(_, namespace)
            state.cleared_namespace = namespace
        end

        formatter.format(7)

        assert.are.equal(8, marks[1][1])
        assert.are.equal(16, marks[2][1])
        assert.are.equal(42, state.cleared_namespace)
        assert.are.equal(2, #requests)
        assert.are.equal("textDocument/rangeFormatting", requests[1].method)
        assert.are.equal(8, requests[1].params.range.start.line)
        assert.are.equal("textDocument/rangeFormatting", requests[2].method)
        assert.are.equal(10, requests[2].params.range.start.line)
    end)

    it("restores the break after a lambda arrow that the formatter joined", function()
        local lambda = fake_node("lambda_expression", { 1, 20, 3, 30 })
        local arrow = fake_node("->", { 1, 29, 1, 31 })
        local joined_body = fake_node("method_invocation", { 2, 16, 3, 30 }, nil, lambda, arrow)
        local same_line_lambda = fake_node("lambda_expression", { 5, 20, 5, 40 })
        local same_line_body =
            fake_node("identifier", { 5, 30, 5, 40 }, nil, same_line_lambda, fake_node("->", { 5, 27, 5, 29 }))
        local block_body = fake_node("block", { 8, 0, 9, 1 }, nil, lambda, fake_node("->", { 7, 26, 7, 28 }))
        stub_tree({}, { joined_body, same_line_body, block_body })

        local original = {
            "class Demo {",
            "    Supplier<Foo> s = bar(() -> ",
            "                new Foo()",
            "                        .baz());",
            "}",
        }
        -- Buffer as the formatter leaves it: the body joined behind the arrow on row 1.
        local formatted = {
            "class Demo {",
            "    Supplier<Foo> s = bar(() -> new Foo()",
            "            .baz());",
            "}",
        }
        local marks = {}
        local set_text = {}
        vim.api.nvim_create_namespace = function()
            return 42
        end
        vim.api.nvim_buf_set_extmark = function(_, namespace, row, col, opts)
            marks[#marks + 1] = { namespace = namespace, row = row, col = col, opts = opts }
            return #marks
        end
        vim.api.nvim_buf_get_extmark_by_id = function(_, _, id)
            -- Mark 1 = body start, now behind the arrow; mark 2 = body end on the next row.
            return id == 1 and { 1, 32 } or { 2, 18 }
        end
        vim.api.nvim_buf_get_lines = function(_, first, last)
            local source = state.applied_edits and formatted or original
            local lines = {}
            for row = first + 1, last do
                lines[#lines + 1] = source[row]
            end
            return lines
        end
        vim.api.nvim_buf_set_text = function(_, start_row, start_col, end_row, end_col, lines)
            set_text[#set_text + 1] = { start_row, start_col, end_row, end_col, lines }
            if #lines == 2 then
                local line = formatted[start_row + 1]
                formatted[start_row + 1] = line:sub(1, start_col)
                table.insert(formatted, start_row + 2, lines[2] .. line:sub(end_col + 1))
            end
        end
        vim.api.nvim_buf_clear_namespace = function(_, namespace)
            state.cleared_namespace = namespace
        end

        formatter.format(7)

        -- Only the expression body that started on the line after its arrow is tracked.
        assert.are.equal(2, #marks)
        assert.are.same({ 2, 16 }, { marks[1].row, marks[1].col })
        assert.is_true(marks[1].opts.right_gravity)
        assert.are.same({ 3, 30 }, { marks[2].row, marks[2].col })
        assert.is_false(marks[2].opts.right_gravity)
        -- The trailing space after the arrow goes, the body gets the continuation indent.
        assert.are.same({ 1, 31, 1, 32, { "", "            " } }, set_text[1])
        -- The remaining body line follows by the same indent, inserted in place to keep nested extmarks.
        assert.are.same({ 3, 0, 3, 0, { "        " } }, set_text[2])
        assert.are.equal(2, #set_text)
        assert.are.equal(42, state.cleared_namespace)
    end)

    it("restores the break between a parameter annotation and its type", function()
        local parameter = fake_node("formal_parameter", { 2, 8, 3, 15 })
        local annotation = fake_node("marker_annotation", { 2, 8, 2, 14 })
        local parameter_type = fake_node("type_identifier", { 3, 8, 3, 11 })
        local modifiers = fake_node("modifiers", { 2, 8, 2, 14 }, nil, parameter)
        modifiers.iter_children = function()
            local done = false
            return function()
                if not done then
                    done = true
                    return annotation
                end
            end
        end
        modifiers.next_sibling = function()
            return parameter_type
        end
        stub_tree({}, {}, { modifiers })

        -- Buffer as the formatter leaves it: the type joined behind its annotation.
        local formatted = {
            "class Demo {",
            "    void run(",
            "        @Valid Foo foo,",
            "        Bar bar) {",
        }
        local marks = {}
        local set_text = {}
        vim.api.nvim_create_namespace = function()
            return 42
        end
        vim.api.nvim_buf_set_extmark = function(_, _, row, col)
            marks[#marks + 1] = { row, col }
            return #marks
        end
        vim.api.nvim_buf_get_extmark_by_id = function(_, _, id)
            -- Mark 1 = the type, now behind the annotation; mark 2 = the start of the parameter.
            return id == 1 and { 2, 15 } or { 2, 8 }
        end
        vim.api.nvim_buf_get_lines = function(_, first, last)
            local lines = {}
            for row = first + 1, last do
                lines[#lines + 1] = formatted[row]
            end
            return lines
        end
        vim.api.nvim_buf_set_text = function(_, start_row, start_col, end_row, end_col, lines)
            set_text[#set_text + 1] = { start_row, start_col, end_row, end_col, lines }
        end
        vim.api.nvim_buf_clear_namespace = function() end

        formatter.format(7)

        assert.are.same({ { 3, 8 }, { 2, 8 } }, marks)
        -- The type goes back on its own line, on the column of the parameter.
        assert.are.same({ { 2, 14, 2, 15, { "", "        " } } }, set_text)
    end)
end)
