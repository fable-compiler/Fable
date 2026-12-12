import assert from "node:assert/strict"
import fs from "node:fs"
import path from "node:path"
import { before, describe, test } from "node:test"
import { answerKinds, assertIncludes, errorMessages, extraRefs, loadFields, nextId, useWorker } from "./helpers.mjs"

describe("protocol", () => {
    const worker = useWorker()
    const checkedKinds = new Set()
    const ask = async (request, fields, expected) => {
        const found = await worker.ask(request, fields, expected)
        checkedKinds.add(expected)
        return found
    }
    before(async () => {
        await worker.load()
        checkedKinds.add("Loaded")
    })

    describe("a request that cannot be decoded gets one InvalidRequest", () => {
        const huge = "x".repeat(5000)
        const cases = [
            ["a Line that is not an integer", ["GetTooltip", { Id: 1, Line: 3.5, Column: 13, LineText: "" }], 1, "Line"],
            ["a Column that is not a number", ["GetTooltip", { Id: 2, Line: 3, Column: "x", LineText: "" }], 2, "Column"],
            ["a Line that is a string", ["GetTooltip", { Id: 14, Line: "3", Column: 13, LineText: "" }], 14, "Line"],
            ["ChangeOptions without options", ["ChangeOptions", { Id: 3, Language: "python" }], 3, "OtherFSharpOptions"],
            ["a field that is absent", ["GetTooltip", { Id: 4, Line: 3, Column: 13 }], 4, "LineText"],
            ["positional fields", ["CompileCode", "module Test"], null, "an object"],
            ["an unknown request", ["GetTooltipForFile", { Id: 5 }], 5, "GetTooltipForFile"],
            ["no Id", ["CompileCode", { Code: "module Test" }], null, "Id"],
            ["an Id that is null", ["CompileCode", { Id: null, Code: "module Test" }], null, "Id"],
            ["an Id that is a GUID", ["Tokenize", { Id: "00000000-0000-0000-0000-000000000001", Source: "" }], null, "Id"],
            ["an Id that is a string", ["Tokenize", { Id: "5", Source: "" }], null, "Id"],
            ["an Id that is not an integer", ["Tokenize", { Id: 1.5, Source: "" }], null, "Id"],
            ["an Id that is not an int32", ["Tokenize", { Id: 2 ** 31, Source: "" }], null, "Id"],
            ["a name without fields", ["CompileCode"], null, "length 2"],
            ["more than two items", ["CompileCode", { Id: 6, Code: "module Test" }, 1], 6, "length 2"],
            ["a name that is not a string", [1, { Id: 7 }], 7, "a string"],
            ["an empty array", [], null, ""],
            ["an object", { Id: 8, Code: "module Test" }, null, "a string or array"],
            ["a JSON string", "CompileCode", null, "length 2"],
            ["a JSON null", null, null, "a string or array"],
            ["a JSON number", 9, null, "a string or array"],
            ["a large value", ["CompileCode", { Id: 10, Code: [huge] }], 10, "Code"],
            ["a completion index", ["GetCompletionDescription", { Id: 13, Index: 0 }], 13, "Name"],
            ["a Classify that is a string", ["ParseCode", { Id: 15, Code: "module Test", Classify: "yes" }], 15, "Classify"],
        ]
        const rawCases = [
            ["a text that is not JSON", "CompileCode", "invalid JSON"],
            ["an empty text", "", "invalid JSON"],
            ["a JSON that is cut", `["CompileCode", {"Id": 11, "Code": "mod`, "invalid JSON"],
            ["a value that is not a string", ["CompileCode", { Id: 12, Code: "module Test" }], "not a string"],
            ["undefined", undefined, "not a string"],
        ]
        const check = async (send, id, expected) => {
            const errorsBefore = worker.consoleErrors.length
            send()
            const found = await worker.answer("InvalidRequest")
            const extra = await worker.extraAnswers(200)
            assert.equal(found.Id ?? null, id)
            checkedKinds.add("InvalidRequest")
            assert.match(found.Message, /^Cannot decode the request: /)
            assertIncludes(found.Message, expected)
            assert.ok(found.Message.length <= 600, `the message has ${found.Message.length} characters`)
            const consoleErrors = worker.consoleErrors.slice(errorsBefore).join("\n")
            assertIncludes(consoleErrors, "Cannot decode")
            assertIncludes(consoleErrors, expected)
            assert.deepEqual(extra, [], "more than one answer")
        }
        for (const [label, request, id, expected] of cases) test(label, () => check(() => worker.post(request), id, expected))
        for (const [label, data, expected] of rawCases) test(`raw: ${label}`, () => check(() => worker.postRaw(data), null, expected))
    })

    test("a request with an unknown key is decoded", async () => {
        const { Diagnostics } = await ask("CompileCode", { Code: "module Test\nlet a = 1", NotAField: 1 }, "CodeCompiled")
        assert.deepEqual(Diagnostics, [])
    })

    test("LoadFailed has the Id of its request", async () => {
        await ask("CreateChecker", { ...loadFields, ExtraRefs: extraRefs("Ghost.Lib") }, "LoadFailed")
    })

    test("a burst of correct, failing and incorrect requests gets the answers in order", async () => {
        const id = nextId(21)
        const good = "module Test\nlet a = 1"
        const requests = [
            [["CompileCode", { Id: id, Code: good }], `CodeCompiled#${id}`],
            [["ChangeOptions", { Id: id + 1, Language: "cobol", OtherFSharpOptions: [] }], `CompilerCrashed#${id + 1}`],
            [["GetTooltip", { Id: id + 2, Line: 3.5, Column: 13, LineText: "" }], `InvalidRequest#${id + 2}`],
            [["ParseFile", { Id: id + 3, File: "Missing.fs", Files: [{ Name: "Test.fs", Content: good }] }], `CompilerCrashed#${id + 3}`],
            [["Tokenize", { Id: id + 4, Source: good }], `Tokenized#${id + 4}`],
            [[], "InvalidRequest#null"],
            [["ParseCode", { Id: id + 5, Code: good }], `ParsedCode#${id + 5}`],
            [["GetTooltipForFile", { Id: id + 6 }], `InvalidRequest#${id + 6}`],
            [["ChangeOptions", { Id: id + 7, Language: "python", OtherFSharpOptions: [] }], `OptionsChanged#${id + 7}`],
            [["CompileFiles", { Id: id + 8, Files: [{ Name: "Test.fs", Content: good }] }], `FilesCompiled#${id + 8}`],
            [["GetCompletions", { Id: id + 9, Line: 2, Column: 50, LineText: "let a = 1" }], `CompilerCrashed#${id + 9}`],
            [["CreateChecker", { Id: id + 10, ...loadFields }], `Loaded#${id + 10}`],
            [["GetSemanticClassification", { Id: id + 19 }], `FileNotParsed#${id + 19}`],
            [["ParseCode", { Id: id + 20, Code: good }], `ParsedCode#${id + 20}`],
            [["GetSemanticClassification", { Id: id + 11 }], `FoundSemanticClassification#${id + 11}`],
            [["GetTooltip", { Id: id + 12, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundTooltip#${id + 12}`],
            [["GetDeclarationLocation", { Id: id + 13, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundDeclarationLocation#${id + 13}`],
            [["GetSymbolUses", { Id: id + 14, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundSymbolUses#${id + 14}`],
            [["GetCompletions", { Id: id + 15, Line: 2, Column: 0, LineText: "let a = 1" }], `FoundCompletions#${id + 15}`],
            [["GetCompletionDescription", { Id: id + 16, Name: "a" }], `FoundCompletionDescription#${id + 16}`],
            [["ChangeOptions", { Id: id + 17, Language: "javascript", OtherFSharpOptions: [] }], `OptionsChanged#${id + 17}`],
            [["CompileCode", { Id: id + 18, Code: good }], `CodeCompiled#${id + 18}`],
        ]
        const received = await worker.burst(() => {
            for (const [request] of requests) worker.post(request)
            worker.postRaw("not JSON")
        }, requests.length + 1)
        assert.deepEqual(received, [...requests.map(([, expected]) => expected), "InvalidRequest#null"])
        for (const answer of received) checkedKinds.add(answer.split("#")[0])
    })

    test("each kind of answer had its Id checked", () => {
        assert.deepEqual(answerKinds.filter((kind) => !checkedKinds.has(kind)), [])
    })
})

describe("protocol: the F# types of the client", () => {
    const worker = useWorker({ load: {} })
    const messages = { Name: "Messages.fs", Content: fs.readFileSync(path.join(import.meta.dirname, "../../src/Messages.fs"), "utf8") }
    const client = {
        Name: "Client.fs",
        Content: [
            "module Client",
            "open Fable.WebWorker",
            "let ids: int option list =",
            "    [ Loaded { Id = 1; Version = \"\" }; InvalidRequest { Id = None; Message = \"\" } ] |> List.map _.Id",
        ].join("\n"),
    }

    test("WorkerAnswer.Id gives the Id of an answer", async () => {
        const { Diagnostics } = await worker.ask("ParseFile", { File: "Client.fs", Files: [messages, client] }, "ParsedCode")
        const incompleteMatches = Diagnostics.filter((e) => e.Code === "FS0025").map((e) => e.Message)
        assert.deepEqual({ errors: errorMessages(Diagnostics), incompleteMatches }, { errors: [], incompleteMatches: [] })
    })
})
