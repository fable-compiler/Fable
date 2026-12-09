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

describe("manager: ParseAndCheckFileInProject reuses the last check for the same call", () => {
    const sourceA = "module A\nlet value = 1\nlet text = \"\"\"a\nb\"\"\"\n"
    const sourceB = "module B\nlet next = A.value + 1\n"
    const broken = sourceA + "let bad = undefinedThing\n"
    const twin = "namespace Twin\nmodule M =\n    let bad = undefinedThing\n"
    // Copies make strings that are equal but not the same object
    const fresh = (text) => Buffer.from(text).toString()
    // Fields of the ParseAndCheckResults class of Main.fs
    const fcsResults = (r) => [r.parseFileResultsOpt, r.checkFileResultsOpt, r.checkProjectResults]
    const reused = (a, b) => fcsResults(a).every((value, i) => value === fcsResults(b)[i])
    const codes = (r) => r.Errors.map((e) => `${e.FileName}:${e.StartLine}:${e.Code}`).join(",")
    let manager, checker, other, debugChecker, optimizeChecker
    const check = (c, file, project, names, sources) =>
        manager.ParseAndCheckFileInProject(c, fresh(file), fresh(project), names.map(fresh), sources.map(fresh))
    const one = (source, c = checker, project = "p.fsproj") => check(c, "A.fs", project, ["A.fs"], [source])
    before(() => {
        manager = worker.init()
        checker = worker.newChecker([], { manager }).checker
        other = worker.newChecker([], { manager }).checker
        debugChecker = worker.newChecker(["--define:DEBUG"], { manager }).checker
        optimizeChecker = worker.newChecker(["--optimize+"], { manager }).checker
    })

    test("the results have the FCS results", () => {
        assert.deepEqual(fcsResults(one(sourceA)).map((value) => value != null), [true, true, true])
    })

    test("the same call gives the same FCS results in new results", () => {
        const first = one(sourceA)
        const second = one(sourceA)
        assert.deepEqual({ reused: reused(first, second), sameObject: first === second }, { reused: true, sameObject: false })
    })

    test("the same call gives the same diagnostics", () => {
        assert.deepEqual([codes(one(sourceA)), codes(one(sourceA))], ["", ""])
    })

    test("a changed source is checked", () => {
        const unchanged = one(sourceA)
        const edited = one(broken)
        assert.deepEqual({ reused: reused(unchanged, edited), codes: codes(edited) }, { reused: false, codes: "A.fs:5:FS0039" })
    })

    test("a reverted source is checked", () => {
        const edited = one(broken)
        const reverted = one(sourceA)
        assert.deepEqual({ reused: reused(edited, reverted), codes: codes(reverted) }, { reused: false, codes: "" })
    })

    test("the same call after a new check reuses the new check", () => {
        one(broken)
        const reverted = one(sourceA)
        assert.ok(reused(reverted, one(sourceA)))
    })

    test("CRLF line ends are checked", () => {
        const lf = one(sourceA)
        assert.ok(!reused(lf, one(sourceA.replaceAll("\n", "\r\n"))))
    })

    test("another project file name is checked", () => {
        const inProject = one(sourceA)
        assert.ok(!reused(inProject, one(sourceA, checker, "q.fsproj")))
    })

    test("a renamed file is checked", () => {
        const renamedFrom = one(broken)
        const renamedTo = check(checker, "A2.fs", "p.fsproj", ["A2.fs"], [broken])
        assert.deepEqual({ reused: reused(renamedFrom, renamedTo), codes: codes(renamedTo) }, { reused: false, codes: "A2.fs:5:FS0039" })
    })

    test("an added file is checked", () => {
        const alone = one(sourceA)
        const withNext = check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        assert.ok(!reused(alone, withNext))
    })

    test("the source of a later file is not used", () => {
        const withNext = check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        const laterEdited = check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB + "let more = 2\n"])
        assert.ok(reused(withNext, laterEdited))
    })

    test("a removed file is checked", () => {
        const withNext = check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB + "let more = 2\n"])
        const removed = one(sourceA)
        assert.ok(!reused(withNext, removed))
    })

    test("a file that uses the file before it has no error", () => {
        assert.equal(codes(check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])), "")
    })

    test("the same call in a project with two files reuses the check", () => {
        const fileB = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        const fileBAgain = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        assert.ok(reused(fileB, fileBAgain))
    })

    test("a new file order is checked", () => {
        const fileB = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        const reordered = check(checker, "B.fs", "p.fsproj", ["B.fs", "A.fs"], [sourceB, sourceA])
        assert.equal(reused(fileB, reordered), false)
        assertIncludes(codes(reordered), "B.fs:2:FS0039")
    })

    test("a changed file before the file is checked", () => {
        check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        const editedBefore = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA.replace("value = 1", "value = \"1\""), sourceB])
        assertIncludes(codes(editedBefore), "B.fs:2:FS0001")
    })

    test("the same source in two files is checked for each file", () => {
        const twinA = check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [twin, twin])
        const twinB = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [twin, twin])
        assert.deepEqual({ reused: reused(twinA, twinB), codesA: codes(twinA) }, { reused: false, codesA: "A.fs:3:FS0039" })
        assertIncludes(codes(twinB), "B.fs:3:FS0039")
    })

    test("a source changed in the array of the host is checked", () => {
        const names = ["A.fs"]
        const sources = [sourceA]
        const beforeChange = manager.ParseAndCheckFileInProject(checker, "A.fs", "p.fsproj", names, sources)
        sources[0] = broken
        const afterChange = manager.ParseAndCheckFileInProject(checker, "A.fs", "p.fsproj", names, sources)
        assert.deepEqual({ reused: reused(beforeChange, afterChange), codes: codes(afterChange) }, { reused: false, codes: "A.fs:5:FS0039" })
    })

    test("a name changed in the array of the host is checked", () => {
        const names = ["A.fs", "B.fs"]
        const sources = [broken, sourceB]
        const beforeChange = manager.ParseAndCheckFileInProject(checker, "A.fs", "p.fsproj", names, sources)
        names[1] = "C.fs"
        const afterChange = manager.ParseAndCheckFileInProject(checker, "A.fs", "p.fsproj", names, sources)
        assert.ok(!reused(beforeChange, afterChange))
    })

    test("a call for a file that has no source fails", () => {
        check(checker, "A.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA])
        assert.throws(() => check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA]))
    })

    test("two projects in turn are each checked", () => {
        const p1 = one(sourceA, checker, "p1.fsproj")
        const p2 = one(broken, checker, "p2.fsproj")
        const p1Again = one(sourceA, checker, "p1.fsproj")
        assert.deepEqual({ codes: [codes(p1), codes(p2), codes(p1Again)], reused: reused(p2, p1Again) },
            { codes: ["", "A.fs:5:FS0039", ""], reused: false })
    })

    test("another checker does its own check", () => {
        const onChecker = one(sourceA, checker, "p1.fsproj")
        assert.ok(!reused(onChecker, one(sourceA, other, "p1.fsproj")))
    })

    test("a check on another checker does not change the last check of this checker", () => {
        const onChecker = one(sourceA, checker, "p1.fsproj")
        const onOther = one(sourceA, other, "p1.fsproj")
        assert.deepEqual([reused(onChecker, one(sourceA, checker, "p1.fsproj")), reused(onOther, one(sourceA, other, "p1.fsproj"))], [true, true])
    })

    test("a call after ParseAndCheckProject is checked", () => {
        const beforeProject = one(sourceA)
        manager.ParseAndCheckProject(checker, "p.fsproj", ["A.fs"], [sourceA])
        const afterProject = one(sourceA)
        assert.deepEqual({ reused: reused(beforeProject, afterProject), codes: codes(afterProject) }, { reused: false, codes: "" })
    })

    test("a call after ClearCache is checked", () => {
        const beforeClear = one(sourceA)
        manager.ClearCache(checker)
        assert.ok(!reused(beforeClear, one(sourceA)))
    })

    test("each checker uses its own options", () => {
        const plain = one(sourceA)
        const withOptions = one(sourceA, debugChecker)
        assert.deepEqual({
            reused: reused(plain, withOptions),
            reusedOnDebugChecker: reused(withOptions, one(sourceA, debugChecker)),
            plainHasDebug: plain.OtherFSharpOptions.includes("--define:DEBUG"),
            withOptionsHasDebug: withOptions.OtherFSharpOptions.includes("--define:DEBUG"),
        }, { reused: false, reusedOnDebugChecker: true, plainHasDebug: false, withOptionsHasDebug: true })
    })

    test("a call after a call that fails is checked", () => {
        const beforeFailure = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        assert.throws(() => check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA + "let more = 2\n"]))
        const afterFailure = check(checker, "B.fs", "p.fsproj", ["A.fs", "B.fs"], [sourceA, sourceB])
        assert.deepEqual({ reused: reused(beforeFailure, afterFailure), codes: codes(afterFailure) }, { reused: false, codes: "" })
    })

    test("each call on a checker with --optimize+ is checked", () => {
        const beforeOptimize = one(sourceA)
        const optimized = one(sourceA, optimizeChecker)
        const optimizedAgain = one(sourceA, optimizeChecker)
        assert.deepEqual([reused(beforeOptimize, optimized), reused(optimized, optimizedAgain)], [false, false])
    })

    test("a checker reuses its last check after calls on a checker with --optimize+", () => {
        const beforeOptimize = one(sourceA)
        one(sourceA, optimizeChecker)
        const optimizedAgain = one(sourceA, optimizeChecker)
        const afterOptimize = one(sourceA)
        assert.deepEqual([reused(optimizedAgain, afterOptimize), reused(beforeOptimize, afterOptimize)], [false, true])
    })

    describe("the code of reused results", () => {
        const ast = (r, language) => {
            const result = manager.CompileToTargetAst("fable-library", r, "A.fs", undefined, language)
            assert.deepEqual(Array.from(result.FableErrors, (e) => e.Message), [], `compile to ${language}`)
            assert.ok(result.ast, `compile to ${language}: no AST`)
            return JSON.stringify(result.ast)
        }
        let compiled, javascript, python
        before(() => {
            compiled = one(sourceA)
            javascript = ast(compiled, "javascript")
            python = ast(compiled, "python")
        })

        test("the same results give the same Python code", () => {
            const compiledAgain = one(sourceA)
            assert.deepEqual({ reused: reused(compiled, compiledAgain), same: ast(compiledAgain, "python") === python }, { reused: true, same: true })
        })

        test("the same results give the same JavaScript code", () => {
            assert.ok(ast(one(sourceA), "javascript") === javascript)
        })

        test("a new check gives the same code", () => {
            manager.ClearCache(checker)
            assert.deepEqual([ast(one(sourceA), "javascript") === javascript, ast(one(sourceA), "python") === python], [true, true])
        })
    })
})
