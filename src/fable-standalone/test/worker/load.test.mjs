import assert from "node:assert/strict"
import fs from "node:fs"
import path from "node:path"
import { before, describe, test } from "node:test"
import {
    assertIncludes, errorsOf, extraRefs, libDir, loadFields, missingParts, nextId, pythonDefinesSource, signatureOf, startWorker, typescriptLoad, useWorker,
} from "./helpers.mjs"

const domUrl = "https://cdn.example/packages/dom.bin?v=1"
const truncatedUrl = "https://cdn.example/packages/truncated.bin"
const coreUrl = "https://cdn.example/core/fsharp-core"
const offlineChunk = "file:///Offline.Lib/inline_exprs/inline_exprs_0.browser.json"
const htmlChunk = "file:///precompiled/inline_exprs/inline_exprs_html.browser.json"
const truncatedChunk = "file:///precompiled/inline_exprs/inline_exprs_truncated.browser.json"
const objectChunk = "file:///precompiled/inline_exprs/inline_exprs_object.browser.json"
const routes = new Map([
    [domUrl, path.join(libDir, "Browser.Dom.dll")],
    [truncatedUrl, fs.readFileSync(path.join(libDir, "Browser.Dom.dll")).subarray(0, 3000)],
    [coreUrl, path.join(libDir, "FSharp.Core.dll")],
    ["file:///assemblies/Offline.Lib.dll", new TypeError("fetch failed")],
    [offlineChunk, new TypeError("fetch failed")],
    ["file:///assemblies/Html.Lib.dll", { ok: true, arrayBuffer: async () => new TextEncoder().encode("<!DOCTYPE html>").buffer }],
    [htmlChunk, Buffer.from("<!DOCTYPE html><title>App</title>")],
    [truncatedChunk, Buffer.from('[["Library_twice",{"Args":[{"Name":"value","Type":"Int32"')],
    [objectChunk, Buffer.from('{"Library_twice":{"Args":[]}}')],
])

const unimportableLoads = [
    ["a truncated assembly", { ExtraRefs: [{ Name: "Browser.Dom", Url: truncatedUrl }] }, "Cannot import the assemblies"],
    ["another assembly at the Url of FSharp.Core", { ExtraRefs: [{ Name: "FSharp.Core", Url: domUrl }] }, "Cannot import the assemblies"],
    ["a Name with .dll", { ExtraRefs: [{ Name: "Browser.Dom.dll", Url: domUrl }] }, "Browser.Dom.dll"],
    ["a reference in the options", { OtherFSharpOptions: ["-r:nope.dll"] }, "nope.dll"],
]

describe("load", () => {
    const worker = useWorker({ routes })

    test("a request before CreateChecker gets InvalidRequest", async () => {
        const id = nextId()
        const received = await worker.burst(() => {
            worker.post(["ParseCode", { Id: id, Code: "module Test" }])
            worker.post(["ParseCode", { Code: "module Test" }])
        }, 2)
        assert.deepEqual(received, [`InvalidRequest#${id}`, "InvalidRequest#null"])
    })

    describe("a load that fails names the cause", () => {
        let fableVersion
        before(() => { fableVersion = worker.init().Version })
        const precompiledBy = (version) => ({ CompilerVersion: version, Files: [], InlineExprHeaders: [], InlineExprChunkUrls: [] })
        const withChunk = (url) => ({ ...precompiledBy(fableVersion), InlineExprHeaders: ["a"], InlineExprChunkUrls: [url] })
        const missingChunk = "file:///precompiled/inline_exprs/inline_exprs_404.browser.json"
        // precompiled_info.json has an object here, the worker takes an array
        const rawFiles = Object.fromEntries(Array.from({ length: 40 }, (_, i) => [`/lib/File${i}.fs`, { RootModule: `File${i}` }]))
        const cases = [
            { label: "version mismatch", info: () => precompiledBy("0.0.1"), expected: () => ["v0.0.1", `v${fableVersion}`] },
            { label: "HTTP error", refs: ["Ghost.Lib"], expected: ["Ghost.Lib.dll", "file:///assemblies/Ghost.Lib.dll", "404 Not Found"] },
            { label: "network error", refs: ["Offline.Lib"], expected: ["Offline.Lib.dll", "file:///assemblies/Offline.Lib.dll", "fetch failed"] },
            { label: "not an assembly", refs: ["Html.Lib"], expected: ["Html.Lib.dll", "file:///assemblies/Html.Lib.dll", "not an assembly"] },
            { label: "unsupported language", expected: ["cobol"], fields: { Language: "cobol" } },
            { label: "URL suffix", expected: [".dll.gone: 404 Not Found"], fields: { RefsExtraSuffix: ".gone" } },
            { label: "URL with slashes at the end", refs: ["Ghost.Lib"], expected: ["file:///assemblies/Ghost.Lib.dll: 404 Not Found"], fields: { RefsDirUrl: "file:///assemblies//" } },
            { label: "inline expressions, HTTP error", info: () => withChunk(missingChunk), expected: ["inline expressions", missingChunk, "404 Not Found"] },
            { label: "inline expressions, network error", info: () => withChunk(offlineChunk), expected: ["inline expressions", offlineChunk, "fetch failed"] },
            { label: "inline expressions, HTML response", info: () => withChunk(htmlChunk), expected: ["inline expressions", htmlChunk, "not a file of inline expressions"] },
            { label: "inline expressions, truncated file", info: () => withChunk(truncatedChunk), expected: ["inline expressions", truncatedChunk, "not a file of inline expressions", "JSON"] },
            { label: "inline expressions, JSON that is not an array", info: () => withChunk(objectChunk), expected: ["inline expressions", objectChunk, "not an array"] },
            { label: "inline expressions, fewer URLs than headers", info: () => ({ ...withChunk(missingChunk), InlineExprHeaders: ["a", "b"] }), expected: ["1 InlineExprChunkUrls", "2 InlineExprHeaders"] },
            { label: "inline expressions, URLs without headers", info: () => ({ ...withChunk(missingChunk), InlineExprHeaders: [] }), expected: ["1 InlineExprChunkUrls", "0 InlineExprHeaders"] },
            ...unimportableLoads.map(([label, fields, expected]) => ({ label, expected: ["Cannot import the assemblies", expected], fields })),
            {
                label: "contents of the inline expressions",
                kind: "InvalidRequest",
                info: () => ({ CompilerVersion: fableVersion, Files: [], InlineExprHeaders: [], InlineExprChunks: [] }),
                expected: ["Cannot decode the request", "InlineExprChunkUrls"],
            },
            { label: "malformed PrecompiledInfo", kind: "InvalidRequest", info: () => ({ ...precompiledBy(fableVersion), Files: rawFiles }), expected: ["Cannot decode the request", "PrecompiledInfo", "Files"] },
        ]

        for (const { label, kind = "LoadFailed", refs = [], info = () => null, expected, fields = {} } of cases) {
            test(`${label} gives ${kind}`, async () => {
                const parts = typeof expected === "function" ? expected() : expected
                const errorsBefore = worker.consoleErrors.length
                const { Message: message } = await worker.load({
                    ExtraRefs: extraRefs(...refs),
                    RefsExtraSuffix: null,
                    PrecompiledInfo: info(),
                    ...fields,
                }, kind)
                assert.deepEqual(missingParts(message, parts), [], message)
                assert.ok(message.length <= 1000, `the message has ${message.length} characters`)
                if (kind === "LoadFailed") {
                    const consoleErrors = worker.consoleErrors.slice(errorsBefore).join("\n")
                    assert.deepEqual(missingParts(consoleErrors, ["Cannot create F# checker", parts[0]]), [], consoleErrors)
                }
            })
        }
    })

    describe("a CreateChecker that cannot be decoded gets InvalidRequest", () => {
        const undecodable = (Id) => ["CreateChecker", { Id, RefsDirUrl: "file:///assemblies" }]

        test("during a load that fails", async () => {
            const id = nextId(2)
            const received = await worker.burst(() => {
                worker.post(["CreateChecker", { Id: id, ...loadFields, ExtraRefs: extraRefs("Ghost.Lib") }])
                worker.post(undecodable(id + 1))
            }, 2)
            assert.deepEqual(received, [`LoadFailed#${id}`, `InvalidRequest#${id + 1}`])
        })

        test("during a load that succeeds", async () => {
            const id = nextId(2)
            const received = await worker.burst(() => {
                worker.post(["CreateChecker", { Id: id, ...loadFields, ...typescriptLoad }])
                worker.post(undecodable(id + 1))
            }, 2)
            assert.deepEqual(received, [`Loaded#${id}`, `InvalidRequest#${id + 1}`])
        })

        test("after Loaded", async () => {
            const id = nextId()
            assert.deepEqual(await worker.burst(() => worker.post(undecodable(id)), 1), [`InvalidRequest#${id}`])
        })
    })
})

describe("load: after Loaded", () => {
    const loaded = useWorker()

    test("Loaded has the version of the compiler", async () => {
        const { Version } = await loaded.load()
        assert.equal(Version, loaded.init().Version)
    })

    test("GetTooltip before ParseCode gets FileNotParsed for test.fs", async () => {
        const notParsed = await loaded.ask("GetTooltip", { Line: 1, Column: 0, LineText: "" }, "FileNotParsed")
        assert.equal(notParsed.File, "test.fs")
    })
})

describe("load: requests during the load", () => {
    test("each request gets its answer after Loaded", async () => {
        const worker = startWorker()
        const id = nextId(7)
        const received = await worker.burst(() => {
            worker.post(["CreateChecker", { Id: id, ...loadFields }])
            worker.post(["ParseCode", { Id: id + 1, Code: pythonDefinesSource }])
            worker.post(["GetTooltip", { Id: id + 2 }])
            worker.post(["ChangeOptions", { Id: id + 3, Language: "python", OtherFSharpOptions: [] }])
            worker.post(["CompileCode", { Id: id + 4, Code: pythonDefinesSource }])
            worker.post(["CreateChecker", { Id: id + 5, ...loadFields }])
            worker.post(["Tokenize", { Id: id + 6, Source: pythonDefinesSource }])
        }, 7)
        assert.deepEqual(received, [
            `Loaded#${id}`, `ParsedCode#${id + 1}`, `InvalidRequest#${id + 2}`, `OptionsChanged#${id + 3}`,
            `CodeCompiled#${id + 4}`, `Loaded#${id + 5}`, `Tokenized#${id + 6}`,
        ])
    })
})

describe("load: ExtraRefs", () => {
    const base = { RefsDirUrl: "file:///assemblies/", RefsExtraSuffix: ".txt" }
    const refs = [
        { Name: "Browser.Dom", Url: domUrl },
        { Name: "Browser.Blob" },
        { Name: "Browser.Event", Url: null },
        { Name: "Browser.WebStorage" },
        { Name: "FSharp.Core", Url: coreUrl },
        { Name: "System.Runtime" },
    ]
    const worker = useWorker({ routes, load: base })
    let coreCount, fetched
    before(async () => {
        coreCount = worker.fetched.length
        await worker.load({ ...base, ExtraRefs: refs })
        fetched = worker.fetched.slice(coreCount).sort()
    })

    test("each Url and each core assembly is fetched one time", () => {
        const expected = [domUrl, coreUrl, "file:///assemblies/Browser.Blob.dll.txt", "file:///assemblies/Browser.Event.dll.txt", "file:///assemblies/System.Runtime.dll.txt"]
        const count = (url) => fetched.filter((found) => found === url).length
        assert.deepEqual(expected.map((url) => [url, count(url)]), expected.map((url) => [url, 1]))
    })

    test("an assembly that has a Url is not fetched from RefsDirUrl", () => {
        assert.deepEqual(fetched.filter((url) => /Browser\.Dom\.dll|FSharp\.Core\.dll/.test(url)), [])
    })

    test("ExtraRefs add 4 fetches to the core assemblies", () => {
        assert.equal(fetched.length, coreCount + 4)
    })

    test("no assembly is fetched two times", () => {
        assert.equal(new Set(fetched).size, fetched.length)
    })

    test("the assembly of a Url is usable", async () => {
        const { diagnostics } = await worker.compile("module Dom\nlet title = Browser.Dom.document.title")
        assert.deepEqual(diagnostics, [])
    })

    test("a Url that fails is in the LoadFailed message", async () => {
        const missingUrl = "https://cdn.example/missing/dom.bin"
        const { Message } = await worker.load({ ...base, ExtraRefs: [{ Name: "Browser.Dom", Url: missingUrl }] }, "LoadFailed")
        assertIncludes(Message, `Cannot load Browser.Dom.dll from ${missingUrl}: 404 Not Found`)
    })

    test("ExtraRefs with a name only gets InvalidRequest", async () => {
        const { Message } = await worker.load({ ...base, ExtraRefs: ["Browser.Dom"] }, "InvalidRequest")
        assertIncludes(Message, "ExtraRefs")
    })
})

describe("load: CreateChecker after Loaded", () => {
    const browser = { ExtraRefs: extraRefs("Browser.Dom", "Browser.Blob", "Browser.Event", "Browser.WebStorage") }
    const ghost = { ExtraRefs: extraRefs("Ghost.Lib") }
    const domLine = "let title = Browser.Dom.document.title"
    const domSource = ["module Dom", domLine].join("\n")
    const worker = useWorker({ routes })

    const compileErrors = async () => errorsOf((await worker.compile(domSource)).diagnostics).length
    const descriptionCount = async () => (await worker.ask("GetCompletionDescription", { Name: "title" }, "FoundCompletionDescription")).Tooltips.length
    const tooltip = async () => signatureOf((await worker.ask("GetTooltip", { Line: 2, Column: 4, LineText: domLine }, "FoundTooltip")).Tooltips)
    const queuedBehindLoad = async (fields, expected) => {
        const id = nextId(3)
        worker.post(["CreateChecker", { Id: id, ...loadFields, ...fields }])
        worker.post(["ParseCode", { Id: id + 1, Code: domSource }])
        worker.post(["CompileCode", { Id: id + 2, Code: domSource }])
        const first = await worker.answer(expected)
        const parsed = await worker.answer("ParsedCode")
        const compiled = await worker.answer("CodeCompiled")
        assert.deepEqual([first.Id, parsed.Id, compiled.Id], [id, id + 1, id + 2])
        return [errorsOf(parsed.Diagnostics).length > 0, errorsOf(compiled.Diagnostics).length > 0]
    }

    test("a first load gives the assemblies and the completions", async () => {
        await worker.load(browser)
        const errors = await compileErrors()
        await worker.ask("ParseCode", { Code: domSource }, "ParsedCode")
        await worker.ask("GetCompletions", { Line: 2, Column: 0, LineText: domLine }, "FoundCompletions")
        assert.deepEqual({ errors, descriptions: await descriptionCount() }, { errors: 0, descriptions: 1 })
    })

    test("a load that fails keeps the assemblies, the parse results and the completions", async () => {
        const { Message } = await worker.load(ghost, "LoadFailed")
        assertIncludes(Message, "Ghost.Lib.dll")
        assert.deepEqual({
            errors: await compileErrors(),
            tooltip: (await tooltip()).slice(0, "val title:".length),
            descriptions: await descriptionCount(),
            queuedErrors: await queuedBehindLoad(ghost, "LoadFailed"),
        }, { errors: 0, tooltip: "val title:", descriptions: 1, queuedErrors: [false, false] })
    })

    test("a load that succeeds replaces the assemblies, the parse results and the completions", async () => {
        const { Version } = await worker.load({})
        assert.equal(Version, worker.init().Version)
        const notParsed = await worker.ask("GetTooltip", { Line: 2, Column: 4, LineText: domLine }, "FileNotParsed")
        assert.deepEqual({
            notParsed: notParsed.File,
            descriptions: await descriptionCount(),
            errors: await compileErrors() > 0,
        }, { notParsed: "test.fs", descriptions: 0, errors: true })
    })

    test("requests behind CreateChecker use the new state after Loaded and the old state after LoadFailed", async () => {
        assert.deepEqual({
            failsWithOtherAssemblies: await queuedBehindLoad(ghost, "LoadFailed"),
            switchBack: await queuedBehindLoad(browser, "Loaded"),
            otherAssemblies: await queuedBehindLoad({}, "Loaded"),
        }, { failsWithOtherAssemblies: [true, true], switchBack: [false, false], otherAssemblies: [true, true] })
        await worker.load(browser)
        assert.equal(await compileErrors(), 0)
    })

    for (const [label, fields] of unimportableLoads) {
        test(`a load that cannot import (${label}) keeps the assemblies`, async () => {
            await worker.load({ ...browser, ...fields }, "LoadFailed")
            assert.equal(await compileErrors(), 0)
        })
    }

    test("a ChangeOptions that cannot import keeps the options", async () => {
        const { Message } = await worker.ask("ChangeOptions", { Language: "python", OtherFSharpOptions: ["-r:nope.dll"] }, "CompilerCrashed")
        assertIncludes(Message, "nope.dll")
        const { language, diagnostics } = await worker.compile(domSource)
        assert.deepEqual([language, errorsOf(diagnostics).length], ["javascript", 0])
    })
})
