import assert from "node:assert/strict"
import { before, describe, test } from "node:test"
import {
    assertIncludes, definesSource, errorMessages, hostDefines, importsOf, marks, marksOf, startLoadedWorker, typescriptLoad, useWorker,
} from "./helpers.mjs"

describe("options", () => {
    test("the options of CreateChecker are used, and ChangeOptions replaces them", async () => {
        const worker = await startLoadedWorker(typescriptLoad)
        const source = ["module Test", "#if FABLE_COMPILER_TYPESCRIPT && FROM_CREATE_CHECKER", `let mark = "mark"`, "#endif"].join("\n")
        const marked = async () => {
            const { code, language } = await worker.compile(source)
            return { mark: code.includes("mark"), language }
        }
        const created = await marked()
        await worker.changeOptions("ts")
        assert.deepEqual({ created, changed: await marked() }, { created: { mark: true, language: "TypeScript" }, changed: { mark: false, language: "ts" } })
    })
})

describe("options: defines", () => {
    const worker = useWorker({ load: {} })
    const compile = async () => {
        const found = await worker.compile(definesSource)
        assert.deepEqual(errorMessages(found.diagnostics), [], `the ${found.language} compile has errors`)
        return found
    }
    let python
    before(async () => {
        await worker.changeOptions("python")
        python = await compile()
    })
    const parseErrors = async () => (await worker.ask("ParseCode", {
        Code: ["module Test", "#if FABLE_COMPILER_JAVASCRIPT", "let a: int = 1", "#else", "let a: int = notJavaScript", "#endif"].join("\n"),
    }, "ParsedCode")).Diagnostics.length

    test("python has the standard defines and FABLE_COMPILER_PYTHON", () => {
        assert.deepEqual({ marks: marksOf(python.code), language: python.language }, { marks: marks("FABLE_COMPILER_PYTHON"), language: "python" })
    })

    test("ParseCode has the define of the language", async () => {
        await worker.changeOptions("python")
        const inPython = await parseErrors()
        await worker.changeOptions("javascript")
        assert.deepEqual({ inPython: inPython > 0, inJavaScript: await parseErrors() }, { inPython: true, inJavaScript: 0 })
    })

    test("CompileFiles in javascript has FABLE_COMPILER_JAVASCRIPT", async () => {
        await worker.changeOptions("javascript")
        const { Code, Language } = await worker.compileFiles([{ Name: "Test.fs", Content: definesSource }])
        assert.deepEqual({ marks: marksOf(Code.join("\n")), language: Language }, { marks: marks("FABLE_COMPILER_JAVASCRIPT"), language: "javascript" })
    })

    test("the defines of the host are used and make a new checker", async () => {
        await worker.changeOptions("python", [...hostDefines])
        const host = await compile()
        assert.deepEqual(marksOf(host.code), marks("FABLE_COMPILER_PYTHON", "CUSTOM", "debug"))
        assert.notEqual(host.checker, python.checker, "the worker did not make a new checker for new options")
    })

    describe("the same options", () => {
        let hostChecker
        before(async () => {
            await worker.changeOptions("python", [...hostDefines])
            hostChecker = (await compile()).checker
        })

        for (const [language, options, typedArrays] of [["python", [...hostDefines]], ["Python", [...hostDefines]], ["py", [...hostDefines]], ["python", hostDefines, false]]) {
            test(`ChangeOptions ${language} with the same options${typedArrays === undefined ? "" : " and typed arrays off"} keeps the checker`, async () => {
                await worker.changeOptions(language, options, { TypedArrays: typedArrays })
                assert.equal((await compile()).checker, hostChecker)
            })
        }
    })

    for (const language of ["python", "javascript"]) {
        test(`an unsupported language gives CompilerCrashed and keeps ${language}`, async () => {
            await worker.changeOptions(language)
            const errorsBefore = worker.consoleErrors.length
            const { Message } = await worker.ask("ChangeOptions", { Language: "cobol", OtherFSharpOptions: [] }, "CompilerCrashed")
            assertIncludes(Message, "Unsupported language: cobol")
            assertIncludes(worker.consoleErrors.slice(errorsBefore).join("\n"), "Unsupported language: cobol")
            assert.equal((await compile()).language, language)
        })
    }

    test("a request that fails keeps the language", async () => {
        await worker.ask("ParseFile", { File: "Test.fs", Files: [{ Name: "Test.fs", Content: "module Test\nlet a = 1" }] }, "ParsedCode")
        await worker.changeOptions("python")
        await worker.ask("GetCompletions", { File: "Test.fs", Line: 2, Column: 50, LineText: "let a = 1" }, "CompilerCrashed")
        await worker.ask("ParseFile", { File: "Missing.fs", Files: [{ Name: "Test.fs", Content: "module Test" }] }, "CompilerCrashed")
        assert.equal((await compile()).language, "python")
    })
})

describe("options: FableLibraryUrl", () => {
    const source = ["module Test", "let length = List.length [ 1 ]", `let text = sprintf "%i" length`].join("\n")
    const libraries = { python: "fable_library_py", beam: "fable_string", dart: "fable-library-dart", rust: "fable_library_rust" }
    const urlImports = ["https://example.com/lib/List.js", "https://example.com/lib/String.js"]
    const worker = useWorker()
    let typescript
    const others = {}

    const codeOf = async (language) => {
        const { code, diagnostics } = await worker.compile(source, language)
        assert.deepEqual(diagnostics, [])
        return code
    }
    const imports = async (language) => importsOf(await codeOf(language))

    before(async () => {
        await worker.load()
        typescript = (await imports("typescript")).map((i) => i.replaceAll("fable-library-ts/", "https://example.com/lib/"))
        for (const language of Object.keys(libraries)) others[language] = await codeOf(language)
    })

    for (const [label, fields] of [["absent", {}], ["null", { FableLibraryUrl: null }]]) {
        test(`${label}: javascript imports from fable-library-js`, async () => {
            await worker.load(fields)
            assert.deepEqual(await imports(), ["fable-library-js/List.js", "fable-library-js/String.js"])
        })
    }

    test("absent: each other language imports from its library", () => {
        const uses = Object.fromEntries(Object.entries(libraries).map(([language, library]) => [language, others[language].includes(library)]))
        assert.deepEqual(uses, { python: true, beam: true, dart: true, rust: true })
    })

    for (const [label, url] of [["no final slash", "https://example.com/lib"], ["final slash", "https://example.com/lib/"]]) {
        describe(label, () => {
            before(() => worker.load({ FableLibraryUrl: url }))

            test(`${label}: javascript and typescript import from the URL`, async () => {
                assert.deepEqual({ javascript: await imports(), typescript: await imports("typescript") }, { javascript: urlImports, typescript })
            })

            test(`${label}: the other languages do not change`, async () => {
                const changed = []
                for (const language of Object.keys(others)) {
                    if (await codeOf(language) !== others[language]) changed.push(language)
                }
                assert.deepEqual(changed, [])
            })

            test(`${label}: javascript imports from the URL after the other languages`, async () => {
                assert.deepEqual(await imports("js"), urlImports)
            })
        })
    }
})

describe("options: TypedArrays", () => {
    const cases = [["absent", {}, true], ["null", { TypedArrays: null }, true], ["true", { TypedArrays: true }, true], ["false", { TypedArrays: false }, false]]
    const worker = useWorker({ load: {} })
    let checker

    const arrays = async () => {
        const { code, diagnostics, checker } = await worker.compile("module Test\nlet numbers = [| 1; 2 |]")
        assert.deepEqual(diagnostics, [])
        return { typed: code.includes("new Int32Array([1, 2])"), plain: code.includes("numbers = [1, 2]"), checker }
    }
    const kind = (expected) => ({ typed: expected, plain: !expected })

    for (const [label, fields, expected] of cases) {
        test(`${label} in CreateChecker`, async () => {
            await worker.load(fields)
            const { typed, plain } = await arrays()
            assert.deepEqual({ typed, plain }, kind(expected))
        })
    }

    // ChangeOptions replaces the TypedArrays false of CreateChecker, also when it is absent
    describe("ChangeOptions", () => {
        before(async () => {
            await worker.load({ TypedArrays: false })
            checker = (await arrays()).checker
        })
        const sequence = [...cases, ...cases.slice().reverse()]
        sequence.forEach(([label, fields, expected], i) => {
            test(`${label} in ChangeOptions ${i < cases.length ? "" : "again "}keeps the checker`, async () => {
                await worker.changeOptions("javascript", [], fields)
                const found = await arrays()
                assert.deepEqual(found, { ...kind(expected), checker })
            })
        })
    })

    // The worker gives all of OtherFSharpOptions to the F# compiler, which ignores these
    for (const option of ["--typedArrays", "--clampByteArrays", "--sourceMaps"]) {
        test(`false with ${option} in OtherFSharpOptions`, async () => {
            await worker.changeOptions("javascript", [option], { TypedArrays: false })
            const { typed, plain } = await arrays()
            assert.deepEqual({ typed, plain }, kind(false))
        })
    }
})
