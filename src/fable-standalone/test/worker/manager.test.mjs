import assert from "node:assert/strict"
import { before, describe, test } from "node:test"
import { assemblies, assertIncludes, definesSource, hostDefines, marks, marksOf, missingParts, readAllBytes, references, useWorker } from "./helpers.mjs"

const worker = useWorker()

describe("manager: a reference that readAllBytes cannot read is named in the error", () => {
    const cases = [
        ["undefined", undefined, "returned nothing"],
        ["null", null, "returned nothing"],
        ["empty array", new Uint8Array(0), "returned nothing"],
        ["one byte", new Uint8Array([0x4d]), "not an assembly"],
        ["not an assembly", new TextEncoder().encode("<!DOCTYPE html><title>404 Not Found</title>"), "not an assembly"],
    ]
    for (const [label, ghost, expected] of cases) {
        test(label, () => {
            const read = (name) => assemblies.includes(name) ? readAllBytes(name) : ghost
            assert.throws(() => {
                const { manager, checker } = worker.newChecker([], { refs: references.concat("Ghost.Lib"), read })
                manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], ["module Test\nlet x = 1"])
            }, (e) => {
                assert.deepEqual(missingParts(e.message, ["Ghost.Lib.dll", "readAllBytes", expected]), [], e.message)
                return true
            })
        })
    }
})

describe("manager: F# options", () => {
    const source = ["module Test", "let sum (xs: int list) =", "    let mutable s = 0", "    for x in xs do s <- s + x", "    s"].join("\n")
    let manager, checker
    before(() => {
        manager = worker.init()
        checker = worker.newChecker([], { manager }).checker
    })

    test("--optimize+ in the options of the checker does not change the code", () => {
        const astOf = (options) => {
            const { checker } = worker.newChecker(options, { manager })
            const results = manager.ParseAndCheckProject(checker, "test.fsproj", ["test.fs"], [source])
            return JSON.stringify(manager.CompileToTargetAst("fable-library", results, "test.fs", undefined, "javascript").ast)
        }
        assert.ok(astOf(["--optimize+"]) === astOf([]), "--optimize+ in the options of the checker changed the code")
    })

    const calls = [
        ["ParseAndCheckProject", (options) => manager.ParseAndCheckProject(checker, "test.fsproj", ["test.fs"], [source], options)],
        ["ParseAndCheckFileInProject", (options) => manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], [source], options)],
    ]
    for (const [name, call] of calls) {
        for (const options of [[], ["--define:DEBUG"]]) {
            test(`${name} rejects the options ${JSON.stringify(options)}`, () => {
                assert.throws(() => call(options), { message: `${name} does not take F# options. Give them to CreateChecker.` })
            })
        }
    }
})

describe("manager: defines", () => {
    const compile = (options, checkerLanguage, language) => {
        const { manager, checker } = worker.newChecker(options, { language: checkerLanguage })
        const results = manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], [definesSource])
        // 'ast' is the field that Fable makes for the constructor argument of the result classes
        const { ast } = manager.CompileToTargetAst("fable-library", results, "test.fs", undefined, language)
        return { marks: marksOf(JSON.stringify(ast)), options: results.OtherFSharpOptions }
    }

    test("a javascript checker has FABLE_COMPILER_JAVASCRIPT", () => {
        assert.deepEqual(compile([], "javascript", "javascript").marks, marks("FABLE_COMPILER_JAVASCRIPT"))
    })

    test("a checker with no language has the standard defines only", () => {
        assert.deepEqual(compile([], undefined, "javascript").marks, marks())
    })

    test("the defines of the host are used, with no duplicate option", () => {
        const { marks: found, options } = compile(hostDefines, "python", "python")
        assert.deepEqual(found, marks("FABLE_COMPILER_PYTHON", "CUSTOM", "debug"))
        assert.deepEqual([...new Set(options)], [...options])
    })

    test("a checker for python does not compile to javascript", () => {
        assert.throws(() => compile([], "python", "javascript"), (e) => {
            assertIncludes(e.message.toLowerCase(), "python")
            assertIncludes(e.message.toLowerCase(), "javascript")
            return true
        })
    })
})
