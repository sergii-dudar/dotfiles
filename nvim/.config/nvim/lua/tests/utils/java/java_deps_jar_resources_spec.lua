local helper = require("tests.utils.spec_helper")

describe("utils.java.java-deps-jar-resources", function()
    local M
    local stats, listing, unzip_code, unzip_calls

    local JAR = "/m2/api/4.0.8/api-4.0.8.jar"
    local QUERY = "=svc/%5C/m2%5C/api%5C/4.0.8%5C/api-4.0.8.jar"
    local ENTRIES = {
        "META-INF/",
        "META-INF/MANIFEST.MF",
        "META-INF/JAXB/",
        "META-INF/JAXB/episode_ack.xjb",
        "META-INF/maven/ua.demo/api/pom.xml",
        "META-INF/empty/",
        "META-INF/versions/9/module-info.class",
        "META-INF/versions/9/notes.txt",
        "META-INF2/other.txt",
        "schema.xsd/ack/Ack.xsd",
        "schema.xsd/read me.xsd",
        "ua/demo/Api.class",
    }

    --- Reduce nodes to `kind name path` lines, in the order they were returned.
    ---@param nodes table[]
    ---@return string[]
    local function summary(nodes)
        local lines = {}
        for _, node in ipairs(nodes) do
            table.insert(lines, ("%d %s %s"):format(node.kind, node.name, node.path))
        end
        return lines
    end

    before_each(function()
        helper.reset_vim()
        stats = { [JAR] = { type = "file", size = 100, mtime = { sec = 1 } } }
        listing = table.concat(ENTRIES, "\n") .. "\n"
        unzip_code = 0
        unzip_calls = {}
        vim.uv = {
            fs_stat = function(path)
                return stats[path]
            end,
        }
        vim.system = function(command)
            table.insert(unzip_calls, command)
            return {
                wait = function()
                    return { code = unzip_code, stdout = listing, stderr = "" }
                end,
            }
        end
        M = helper.reload("utils.java.java-deps-jar-resources")
    end)

    after_each(function()
        helper.clear_stub_modules({
            "utils.java.java-deps-jar-resources",
            "java-deps.views.data_node",
            "java-deps.java.node_data_factory",
        })
    end)

    describe("children", function()
        it("returns the direct children, folders first, with the path and uri jdtls would send", function()
            local nodes = M.children(ENTRIES, "/META-INF", QUERY)
            assert.are.same({
                "9 JAXB /META-INF/JAXB",
                "9 maven /META-INF/maven",
                "9 versions /META-INF/versions",
                "10 MANIFEST.MF /META-INF/MANIFEST.MF",
            }, summary(nodes))
            assert.are.equal("jdt://jarentry/META-INF/JAXB?" .. QUERY, nodes[1].uri)
            assert.are.equal("jdt://jarentry/META-INF/MANIFEST.MF?" .. QUERY, nodes[4].uri)
        end)

        it("builds a folder from the files below it, so a folder entry without files is not listed", function()
            for _, line in ipairs(summary(M.children(ENTRIES, "/META-INF", QUERY))) do
                assert.is_nil(line:find("empty", 1, true))
            end
            assert.are.same(
                { "9 ua.demo /META-INF/maven/ua.demo" },
                summary(M.children(ENTRIES, "/META-INF/maven", QUERY))
            )
        end)

        it("leaves the classes of a multi-release jar out, other files of a version stay", function()
            assert.are.same(
                { "10 notes.txt /META-INF/versions/9/notes.txt" },
                summary(M.children(ENTRIES, "/META-INF/versions/9", QUERY))
            )
        end)

        it("does not mix a folder with a sibling that starts with the same name", function()
            for _, line in ipairs(summary(M.children(ENTRIES, "/META-INF", QUERY))) do
                assert.is_nil(line:find("other.txt", 1, true))
            end
        end)

        it("quotes the path like java.net.URI and accepts a trailing slash", function()
            local nodes = M.children(ENTRIES, "/schema.xsd/", QUERY)
            assert.are.same({ "9 ack /schema.xsd/ack", "10 read me.xsd /schema.xsd/read me.xsd" }, summary(nodes))
            assert.are.equal("jdt://jarentry/schema.xsd/read%20me.xsd?" .. QUERY, nodes[2].uri)
        end)
    end)

    describe("list_folder", function()
        it("lists a jar folder and reads the jar only once until the file changes", function()
            local uri = "jdt://jarentry/schema.xsd?" .. QUERY
            assert.are.same(
                { "9 ack /schema.xsd/ack", "10 read me.xsd /schema.xsd/read me.xsd" },
                summary(M.list_folder(JAR, "/schema.xsd", uri))
            )
            assert.are.same(
                { "10 Ack.xsd /schema.xsd/ack/Ack.xsd" },
                summary(M.list_folder(JAR, "/schema.xsd/ack", uri))
            )
            assert.are.same({ { "unzip", "-Z1", JAR } }, unzip_calls)

            stats[JAR] = { type = "file", size = 100, mtime = { sec = 2 } }
            M.list_folder(JAR, "/schema.xsd", uri)
            assert.are.equal(2, #unzip_calls)
        end)

        it("ignores a workspace folder, a JDK module and a root that is not a file on disk", function()
            assert.is_nil(M.list_folder(JAR, "/svc/src/main/resources", "file:///repo/svc/src/main/resources"))
            assert.is_nil(M.list_folder("/jdk/lib/jrt-fs.jar", "/META-INF", "jdt://jarentry/META-INF?" .. QUERY))
            assert.is_nil(M.list_folder("/svc/lib/internal.jar", "/META-INF", "jdt://jarentry/META-INF?" .. QUERY))
            assert.is_nil(M.list_folder(nil, "/META-INF", "jdt://jarentry/META-INF?" .. QUERY))
            assert.are.same({}, unzip_calls)
        end)

        it("returns nil when the jar cannot be listed", function()
            unzip_code = 9
            assert.is_nil(M.list_folder(JAR, "/META-INF", "jdt://jarentry/META-INF?" .. QUERY))

            vim.system = function()
                error("ENOENT: no such file or directory: unzip")
            end
            assert.is_nil(M.list_folder(JAR, "/META-INF", "jdt://jarentry/META-INF?" .. QUERY))
        end)
    end)

    describe("setup", function()
        local DataNode, answers, loads

        --- Fake java-deps DataNode with the fields the wrapper reads.
        ---@param data table jdtls node
        ---@param root_path string? path of the package root
        local function node(data, root_path)
            return { _nodeData = data, _rootNode = root_path and { _nodeData = { kind = 3, path = root_path } } or nil }
        end

        before_each(function()
            answers, loads = {}, 0
            DataNode = {
                load_data = function(self)
                    loads = loads + 1
                    return answers[self]
                end,
            }
            helper.stub_module("java-deps.views.data_node", DataNode)
            helper.stub_module("java-deps.java.node_data_factory", {
                create_list = function(list)
                    return { wrapped = list }
                end,
            })
        end)

        it("keeps a non-empty answer of jdtls and does not read the jar", function()
            M.setup()
            local folder = node({ kind = 9, path = "/META-INF", uri = "jdt://jarentry/META-INF?" .. QUERY }, JAR)
            answers[folder] = { { kind = 10, name = "MANIFEST.MF" } }
            assert.are.equal(answers[folder], DataNode.load_data(folder))
            assert.are.same({}, unzip_calls)
        end)

        it("fills an empty answer for a jar folder from the jar listing", function()
            M.setup()
            local folder =
                node({ kind = 9, path = "/schema.xsd/ack", uri = "jdt://jarentry/schema.xsd/ack?" .. QUERY }, JAR)
            answers[folder] = {}
            local result = DataNode.load_data(folder)
            assert.are.same({ "10 Ack.xsd /schema.xsd/ack/Ack.xsd" }, summary(result.wrapped))
            assert.are.equal("jdt://jarentry/schema.xsd/ack/Ack.xsd?" .. QUERY, result.wrapped[1].uri)
        end)

        it("passes the answer through for other nodes and for folders outside a jar", function()
            M.setup()
            local package = node({ kind = 4, path = JAR, uri = "file:" .. JAR }, JAR)
            local source_folder =
                node({ kind = 9, path = "/svc/src/main/resources/db", uri = "file:///repo/db" }, "/svc/src")
            local rootless = node({ kind = 9, path = "/META-INF", uri = "jdt://jarentry/META-INF?" .. QUERY })
            answers[package], answers[source_folder], answers[rootless] = {}, {}, {}

            assert.are.equal(answers[package], DataNode.load_data(package))
            assert.are.equal(answers[source_folder], DataNode.load_data(source_folder))
            assert.are.equal(answers[rootless], DataNode.load_data(rootless))
            assert.is_nil(DataNode.load_data(node({ kind = 5 })))
            assert.are.same({}, unzip_calls)
        end)

        it("wraps only once", function()
            M.setup()
            local wrapped = DataNode.load_data
            M.setup()
            assert.are.equal(wrapped, DataNode.load_data)

            local folder = node({ kind = 9, path = "/META-INF", uri = "jdt://jarentry/META-INF?" .. QUERY }, JAR)
            answers[folder] = {}
            DataNode.load_data(folder)
            assert.are.equal(1, loads)
        end)

        it("warns and changes nothing when java-deps.nvim has no DataNode.load_data", function()
            helper.stub_module("java-deps.views.data_node", { create = function() end })
            M.setup()
            assert.are.equal(1, #vim._test_state.notifications)
            assert.truthy(vim._test_state.notifications[1].message:find("DataNode.load_data", 1, true))
        end)
    end)
end)