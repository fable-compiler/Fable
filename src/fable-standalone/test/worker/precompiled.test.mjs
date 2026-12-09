import assert from "node:assert/strict"
import fs from "node:fs"
import path from "node:path"
import { before, describe, test } from "node:test"
import {
    errorMessages, errorsOf, extraRefs, importsOf, precompiledDir, precompiledInfo, precompiledModules, references, startLoadedWorker, useWorker,
} from "./helpers.mjs"

const skip = !precompiledInfo && "set FABLE_WORKER_PRECOMPILED to the output directory of 'fable precompile'"
const precompiled = { ExtraRefs: extraRefs("Fable.Precompiled"), PrecompiledInfo: precompiledInfo }
const app = [
    "module App",
    `let parsed = Library.parse "1"`,
    "let length = List.length [ 1 ]",
    "let next = Library.next 1",
    "let nested = Nested.viaLibrary 1 + Deep.viaNested 1",
    "let other = Other.viaDeep 1",
    "let user = Inline.viaLibrary 1",
].join("\n")
const inline = ["module Inline", "let inline viaLibrary (value: int) = Library.next value + Nested.own value"].join("\n")
const libraryImports = ["fable-library-js/Int32.js", "fable-library-js/List.js", "fable-library-js/Types.js"]
const libraryOutputs = ["Library", "sub/Nested", "sub/deep/Deep"]
const userFiles = ["App.fs", "/App.fs", "src/app/test.fs", "/src/app/test.fs", "/./App.fs", "/../App.fs", "/a/../App.fs"]
const inlineFile = (name) => {
    const dirs = name.split("/").slice(0, -1)
    return [...(dirs.at(-1) ? dirs.slice(0, -1) : dirs), "u", "Inline.fs"].join("/")
}
const unique = (items) => [...new Set(items)].sort()
const readChunk = (i) => fs.readFileSync(path.join(precompiledModules, "inline_exprs", path.basename(precompiledInfo.InlineExprChunkUrls[i])), "utf8")
const rootModules = new Map(precompiledInfo?.Files.map((f) => [f.Path, f.RootModule]))

const hostLibrary = ({ read = readChunk, headers = precompiledInfo.InlineExprHeaders, tryGetOutPath = () => undefined } = {}) => {
    const info = {
        reads: 0,
        DllPath: "Fable.Precompiled.dll",
        TryGetRootModule: (file) => rootModules.get(file),
        TryGetOutPath: tryGetOutPath,
        InlineExprHeaders: headers,
        ReadInlineExprsChunk: (index) => { info.reads++; return read(index) },
    }
    return info
}

// An F# Async is a function of a context, see AsyncBuilder.ts in fable-library-ts
const runAsync = (computation) => new Promise((resolve, reject) => {
    let calls = 0
    computation({
        onSuccess: resolve,
        onError: reject,
        onCancel: reject,
        cancelToken: { isCancelled: false },
        trampoline: { incrementAndCheck: () => calls++ > 2000, hijack: (f) => { calls = 0; setTimeout(f, 0) } },
    })
})

describe("precompiled: imports", { skip }, () => {
    const worker = useWorker({ load: precompiled })

    for (const name of userFiles) {
        test(`the imports of ${name}`, async () => {
            const files = [{ Name: inlineFile(name), Content: inline }, { Name: name, Content: app }]
            const { Code, Diagnostics } = await worker.compileFiles(files)
            assert.deepEqual(errorMessages(Diagnostics), [])
            assert.deepEqual(unique(importsOf(Code.join("\n"))), [...libraryOutputs.map((file) => path.resolve(precompiledDir, `${file}.js`)), ...libraryImports].sort())
        })
    }

    test("the worker fetches each URL of InlineExprChunkUrls", () => {
        assert.deepEqual(precompiledInfo.InlineExprChunkUrls.filter((url) => !worker.fetched.includes(url)), [])
    })
})

// MakeImportPath gets the result of TryGetOutPath, or the source path when there is no output.
describe("precompiled: a manager with its own IPrecompiledInfo and IWriter", { skip }, () => {
    const worker = useWorker()
    const librarySources = libraryOutputs.map((file) => precompiledInfo?.Files.find((f) => f.Path.endsWith(`/${file}.fs`)).Path)
    const hosts = [
        ["a file with output", (file) => `https://host.test/lib/${path.basename(file.OutPath)}`, libraryOutputs.map((file) => `https://host.test/lib/${path.basename(file)}.js`)],
        ["a file with no output", () => undefined, librarySources],
    ]
    const api = ["module Api", "open Fable.Core", `[<Import("useState", "react")>]`, "let useState: obj = jsNative", "let twice (x: int) = x * 2"].join("\n")
    const program = [app, "let four = Api.twice 2", "let hook = Api.useState", `Fable.Core.JsInterop.importSideEffects "./x.css"`].join("\n")

    for (const [label, toOutPath, expected] of hosts) {
        for (const name of userFiles) {
            test(`${name}, ${label}`, async () => {
                const asked = []
                const hostInfo = hostLibrary({
                    tryGetOutPath: (file) => {
                        asked.push(file)
                        const found = precompiledInfo.Files.find((f) => f.Path === file && f.OutPath)
                        return found && toOutPath(found)
                    },
                })
                const apiName = name.slice(0, name.lastIndexOf("/") + 1) + "Api.fs"
                const { manager, checker } = worker.newChecker([], { refs: references.concat("Fable.Precompiled") })
                const results = manager.ParseAndCheckProject(checker, "test.fsproj", [apiName, inlineFile(name), name], [api, inline, program], hostInfo)
                const received = []
                for (const file of [apiName, name]) {
                    const result = manager.CompileToTargetAst("fable-library-js", results, file, false, "javascript")
                    await runAsync(manager.PrintTargetAst(result, {
                        Write: () => (asyncCtx) => asyncCtx.onSuccess(),
                        MakeImportPath: (importPath) => { received.push(importPath); return importPath },
                        AddSourceMapping: () => { },
                        Dispose: () => { },
                    }))
                }
                assert.deepEqual(unique(received), [...expected, ...libraryImports, "react", "./Api.fs", "./x.css"].sort())
                // The argument of TryGetOutPath must be a key of Files, also for an import of a package, a css file or fable-library
                assert.deepEqual(asked.filter((file) => !precompiledInfo.Files.some((f) => f.Path === file)), [])
            })
        }
    }
})

describe("precompiled: inline expressions", { skip }, () => {
    const routes = new Map()
    const delays = new Map()
    const worker = useWorker({ routes, delays })
    // Nested.viaLibrary is inline and calls Library.next, of a file in another directory
    const nestedApp = ["module App", "let three = Nested.viaLibrary 2", "let next = Library.next 1"].join("\n")

    describe("with no InlineExprChunkUrls", () => {
        before(() => worker.load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, InlineExprChunkUrls: [] } }))

        test("with no InlineExprChunkUrls, a call to an inline member gives an error", async () => {
            const { diagnostics } = await worker.compile(nestedApp)
            assert.ok(diagnostics.some((e) => e.Severity === "error" && e.Message.includes("Cannot find the body of inline member")), JSON.stringify(diagnostics))
        })

        test("with no InlineExprChunkUrls, a call to a member that is not inline compiles", async () => {
            const { diagnostics } = await worker.compile("module App\nlet next = Library.next 1")
            assert.deepEqual(diagnostics, [])
        })
    })

    test("one chunk for each inline expression, answered in the reverse order", async () => {
        const exprs = JSON.parse(readChunk(0))
        const urls = exprs.map((_, i) => `https://cdn.example/inline_exprs/${i}.json`)
        exprs.forEach((expr, i) => routes.set(urls[i], Buffer.from(JSON.stringify([expr]))))
        urls.forEach((url, i) => delays.set(url, 100 * (urls.length - i)))
        await worker.load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, InlineExprHeaders: exprs.map(([name]) => name), InlineExprChunkUrls: urls } })
        assert.ok(exprs.length >= 2, `${exprs.length} inline expressions`)
        assert.deepEqual(worker.served.filter((url) => urls.includes(url)), urls.slice().reverse())
        const { code, diagnostics } = await worker.compile(["module App", `let parsed = Library.parse "1"`, "let three = Nested.viaLibrary 2"].join("\n"))
        assert.deepEqual({ diagnostics, tryParse: code.includes("tryParse("), next: code.includes("next(2)") }, { diagnostics: [], tryParse: true, next: true })
    })
})

describe("precompiled: CreateChecker after Loaded", { skip }, () => {
    const worker = useWorker()
    const smallApp = ["module App", `let parsed = Library.parse "1"`, "let next = Library.next 1"].join("\n")
    const errors = async () => errorsOf((await worker.compile(smallApp)).diagnostics).length

    test("the library compiles when it is present and not when it is absent", async () => {
        await worker.load(precompiled)
        const present = await errors()
        await worker.load({})
        assert.deepEqual({ present, absent: await errors() > 0 }, { present: 0, absent: true })
    })

    test("a library that fails to load is not used", async () => {
        await worker.load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, CompilerVersion: "0.0.1" } }, "LoadFailed")
        assert.equal(await errors() > 0, true)
    })

    test("two loads that fail keep the library", async () => {
        await worker.load(precompiled)
        await worker.load({ ExtraRefs: extraRefs("Ghost.Lib") }, "LoadFailed")
        const missingChunk = "file:///precompiled/inline_exprs/inline_exprs_404.browser.json"
        const { Message } = await worker.load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, InlineExprChunkUrls: [missingChunk] } }, "LoadFailed")
        assert.ok(Message.includes(missingChunk), Message)
        assert.equal(await errors(), 0)
    })
})

describe("precompiled: FableLibraryUrl", { skip }, () => {
    test("an inline member imports fable-library from the URL", async () => {
        const worker = await startLoadedWorker({ ...precompiled, FableLibraryUrl: "/lib/" })
        const { code, diagnostics } = await worker.compile(["module App", `let parsed = Library.parse "1"`, "let length = List.length [ 1 ]", "let next = Library.next 1"].join("\n"))
        assert.deepEqual(diagnostics, [])
        assert.deepEqual(importsOf(code), [path.resolve(precompiledDir, "Library.js"), "/lib/Int32.js", "/lib/List.js", "/lib/Types.js"].sort())
    })
})

describe("precompiled: the worker parses a chunk of inline expressions once", { skip }, () => {
    const parsedOnce = ["module App", `let parsed = Library.parse "1"`].join("\n")
    const parsedTwice = ["module Other", `let total = Library.parse "2" + Library.parse "3"`].join("\n")
    const errors = []
    const worker = useWorker({ load: precompiled })
    let chunk, parsesAtLoad, appCode, otherCode, typescriptCode, againCode
    const compile = async (name, content, language) => {
        await worker.changeOptions(language)
        const { Code: [code], Diagnostics } = await worker.compileFiles([{ Name: name, Content: content }])
        errors.push(...errorMessages(Diagnostics).map((message) => `${name} (${language}): ${message}`))
        return code ?? ""
    }

    before(async () => {
        chunk = readChunk(0)
        // CreateChecker parses each chunk once to check it
        parsesAtLoad = worker.jsonParses.get(chunk) ?? 0
        appCode = await compile("App.fs", parsedOnce, "javascript")
        otherCode = await compile("Other.fs", parsedTwice, "javascript")
        typescriptCode = await compile("App.fs", parsedOnce, "typescript")
        againCode = await compile("App.fs", parsedOnce, "javascript")
    })

    test("the 4 compilations give no error", () => assert.deepEqual(errors, []))

    test("compiling the example again gives the same code", () => assert.equal(againCode, appCode))

    test("App.fs has one inlined call", () => assert.equal((appCode.match(/tryParse\(/g) ?? []).length, 1, appCode))

    test("Other.fs has two inlined calls", () => assert.equal((otherCode.match(/tryParse\(/g) ?? []).length, 2, otherCode))

    test("the TypeScript code has the type of the inlined call", () => assert.ok(typescriptCode.includes("parsed: int32"), typescriptCode))

    test("the worker parses the chunk once in 4 compilations", () => {
        const workerParses = (worker.jsonParses.get(chunk) ?? 0) - parsesAtLoad
        assert.equal(workerParses, 1, `the worker parsed the chunk ${workerParses} times in 4 compilations`)
    })
})

describe("precompiled: the manager keeps the decoded inline expressions of a library", { skip }, () => {
    const worker = useWorker()
    let manager, checker, chunk
    let texts = 0
    let edits = 0
    const original = () => chunk + " ".repeat(++texts)
    const changed = () => original().replaceAll('["Int32",0]', '["Int32",7]')
    const parses = (text) => worker.jsonParses.get(text) ?? 0
    const readError = "Cannot read the precompiled library's inline expressions (chunk 0): "
    const missing = "error: Cannot find the body of inline member 'Library_parse' while compiling App.fs."

    const library = (chunks, headers = precompiledInfo.InlineExprHeaders) => hostLibrary({ read: (index) => chunks[index], headers })
    const compile = (info, language = "javascript", body = `let parsed = Library.parse "1"`) => {
        const source = ["module App", body, `let edit${String(edits++).padStart(4, "0")} = 0`].join("\n")
        const results = manager.ParseAndCheckFileInProject(checker, "App.fs", "app.fsproj", ["App.fs"], [source], info)
        const hardErrors = errorsOf(results.Errors)
        if (hardErrors.length) return `check error: ${hardErrors[0].Message}`
        const result = manager.CompileToTargetAst("fable-library", results, "App.fs", undefined, language)
        if (result.FableErrors.length) return `error: ${result.FableErrors[0].Message.split("\n    at ")[0]}`
        return JSON.stringify(result.ast).replaceAll(/edit\d+/g, "edit")
    }
    const missingOf = (info) => {
        const message = compile(info)
        return message.startsWith(missing) ? "" : message
    }

    let firstText, first, expected, secondText, second, expectedChanged
    before(() => {
        chunk = readChunk(0);
        ({ manager, checker } = worker.newChecker([], { refs: references.concat("Fable.Precompiled") }))
        firstText = original()
        first = library([firstText])
        expected = compile(first)
        secondText = changed()
        second = library([secondText])
        expectedChanged = compile(second)
    })

    test("the example compiles", () => assert.ok(expected.includes("tryParse"), expected.slice(0, 300)))

    test("a compilation after a new check gives the same code", () => assert.equal(compile(first), expected))

    test("a chunk is parsed once for an IPrecompiledInfo object", () => assert.equal(parses(firstText), 1))

    test("a compilation reads a chunk once", () => assert.equal(first.reads, 2, `${first.reads} reads in 2 compilations`))

    test("another language and another file compile and use the parsed chunk", () => {
        const typescript = compile(first, "typescript")
        const readsBefore = first.reads
        const twice = compile(first, "javascript", `let total = Library.parse "2" + Library.parse "3"`)
        assert.equal(first.reads - readsBefore, 1, "a compilation with two inlined calls must read a chunk once")
        assert.ok(!typescript.includes("error") && !twice.includes("error"), `${typescript.slice(0, 200)} ${twice.slice(0, 200)}`)
        assert.equal(parses(firstText), 1)
    })

    test("a decoded inline expression stays the same", () => {
        assert.equal(compile(first), expected)
        assert.equal(compile(library([original()])), expected)
        assert.equal(parses(firstText), 1, "another language and another file must use the parsed chunk")
    })

    test("a new library gives new code", () => {
        assert.ok(expectedChanged.includes("tryParse") && expectedChanged !== expected, expectedChanged.slice(0, 300))
    })

    test("two libraries do not mix", () => {
        assert.equal(compile(first), expected)
        assert.equal(compile(second), expectedChanged)
        assert.equal(compile(first), expected)
    })

    test("each library is parsed once", () => assert.deepEqual([parses(firstText), parses(secondText)], [1, 1]))

    test("a library changed in the same IPrecompiledInfo object gives new code", () => {
        const chunks = [original()]
        const replaced = library(chunks)
        const beforeChange = compile(replaced)
        assert.equal(beforeChange, expected, "a library before its change")
        chunks[0] = changed()
        assert.equal(compile(replaced), expectedChanged)
        chunks[0] = original()
        assert.equal(compile(replaced), expected, "a library changed back must give the first code")
    })

    test("a chunk that cannot be read gives an error and is not kept", () => {
        const unstable = ["[[\"Library_parse\","]
        const recovered = library(unstable)
        const syntaxError = compile(recovered)
        assert.ok(syntaxError.startsWith(`error: ${readError}Given an invalid JSON: `), syntaxError)
        assert.equal(compile(recovered), syntaxError, "a chunk that is not JSON must give the error again")
        unstable[0] = original()
        assert.equal(compile(recovered), expected, "a chunk that the host can read later must compile")
        unstable[0] = "{}"
        const shapeError = compile(recovered)
        assert.ok(shapeError.startsWith(`error: ${readError}Error at: \`$\``), shapeError)
        unstable[0] = `[["Library_parse",{"Args":5}],["Library_zzz",5]]`
        const memberError = compile(recovered)
        assert.ok(memberError.startsWith(`error: ${readError}Error at: \`$.[0].[1]`), memberError)
        assert.equal(compile(recovered), memberError, "an inline expression that cannot be decoded must give the error again")
        unstable[0] = original()
        assert.equal(compile(recovered), expected, "a chunk that the host can read again must compile")
    })

    test("a library with no headers", () => assert.equal(missingOf(library([original()], [])), ""))

    test("a chunk without the member", () => assert.equal(missingOf(library(["[]"])), ""))

    test("a header after the member", () => assert.equal(missingOf(library([original()], ["Library_zzz"])), ""))
})
