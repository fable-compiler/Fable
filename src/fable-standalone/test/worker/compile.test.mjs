import assert from "node:assert/strict"
import { before, describe, test } from "node:test"
import { assertIncludes, errorMessages, fileCount, fixture, nextId, useWorker } from "./helpers.mjs"

// V8 caps the stack in bytes, so a frame count is only comparable against another count from this
// same probe - hence a share of the best or first measure rather than of any absolute capacity
const keptShare = (frames, reference) => Math.round((Math.min(...frames) / reference) * 100)

describe("compile", () => {
    const worker = useWorker({ load: {} })
    let all, subset
    before(async () => {
        all = await worker.compileFiles(fixture)
        subset = await worker.compileFiles(fixture, [fixture.at(-1).Name])
    })

    test("each file of the fixture gives a module", () => {
        assert.equal(all.Code.length, fileCount)
    })

    test("the fixture compiles with no error", () => {
        assert.deepEqual(errorMessages(all.Diagnostics), [])
    })

    test("each file gets the stack headroom of the first file", { skip: fileCount < 2 }, () => {
        const fileHeadroom = worker.headroom.slice(0, fileCount)
        const kept = keptShare(fileHeadroom, fileHeadroom[0])
        assert.ok(kept >= 95, `the worst file was handed ${kept}% of the stack the first one got ` +
            `(${fileHeadroom.join(", ")}) - a compile is running on a stack the one before it used up`)
    })

    test("FilesToEmit with one file gives the same module as a compile of all the files", () => {
        assert.deepEqual(subset.Code, [all.Code.at(-1)])
    })

    test("FilesToEmit with one file gives no error", () => {
        assert.deepEqual(errorMessages(subset.Diagnostics), [])
    })

    test("FilesToEmit with one file transforms faster than all the files", () => {
        assert.ok(subset.Stats.Fable_transform < all.Stats.Fable_transform,
            `emitting 1 of ${fileCount} files took ${subset.Stats.Fable_transform} ms, all of them ${all.Stats.Fable_transform} ms`)
    })

    test("200 queued requests get their answers in order, each with the stack headroom of the best one", async () => {
        const queued = 200
        const id = nextId(queued + 1)
        const expected = [`CodeCompiled#${id}`, ...Array.from({ length: queued }, (_, i) => `Tokenized#${id + 1 + i}`)]
        const ranBefore = worker.requestHeadroom.length
        const received = await worker.burst(() => {
            worker.post(["CompileCode", { Id: id, Code: "module Test\nlet a = 1" }])
            for (let i = 1; i <= queued; i++) worker.post(["Tokenize", { Id: id + i, Source: "a" }])
        }, expected.length)
        assert.deepEqual(received, expected)
        const requestHeadroom = worker.requestHeadroom.slice(ranBefore)
        const most = Math.max(...requestHeadroom)
        const kept = keptShare(requestHeadroom, most)
        assert.deepEqual({ ran: requestHeadroom.length, keptAtLeast95: kept >= 95 }, { ran: queued, keptAtLeast95: true },
            `the worst request was handed ${kept}% of the stack of the best one (${most} frames)`)
    })
})

describe("compile: FilesToEmit", () => {
    const files = [{ Name: "A.fs", Content: "module A\nlet a = 1" }, { Name: "B.fs", Content: "module B\nlet b = A.a" }]
    const worker = useWorker({ load: {} })
    let all
    before(async () => {
        all = await worker.ask("CompileFiles", { Files: files }, "FilesCompiled")
    })

    test("absent gives all the files", () => {
        assert.deepEqual({ modules: all.Code.length, language: all.Language, diagnostics: all.Diagnostics }, { modules: 2, language: "javascript", diagnostics: [] })
    })

    for (const [label, filesToEmit] of [["null", null], ["empty", []]]) {
        test(`${label} gives all the files`, async () => {
            const same = await worker.compileFiles(files, filesToEmit)
            assert.deepEqual(same.Code, all.Code)
        })
    }

    test("B.fs gives B.fs only", async () => {
        const one = await worker.compileFiles(files, ["B.fs"])
        assert.deepEqual(one.Code, [all.Code[1]])
    })
})

describe("compile: CompileCode after ParseCode", () => {
    const source = ["module Test", "let add a b = a + b", "let text = sprintf \"%i\" (add 1 2)", "let items = [ 1; 2 ] |> List.map (add 1)"].join("\n")
    const worker = useWorker({ load: {} })
    const compileFile = async () => (await worker.compileFiles([{ Name: "test.fs", Content: source }])).Code[0]
    let afterParse, again
    before(async () => {
        await worker.ask("ParseCode", { Code: source }, "ParsedCode")
        afterParse = await worker.compile(source)
        again = await worker.compile(source)
    })

    test("CompileCode gives the JavaScript code with no error", () => {
        assert.deepEqual(errorMessages(afterParse.diagnostics), [])
        assertIncludes(afterParse.code, "export function add(a, b)")
    })

    test("CompileCode gives the same code for the same source", () => {
        assert.equal(again.code, afterParse.code)
    })

    test("CompileCode and CompileFiles give the same JavaScript code", async () => {
        assert.equal(await compileFile(), afterParse.code)
    })

    test("CompileCode and CompileFiles give the same Python code", async () => {
        await worker.changeOptions("python")
        await worker.ask("ParseCode", { Code: source }, "ParsedCode")
        const python = await worker.compile(source)
        assert.deepEqual(errorMessages(python.diagnostics), [])
        assert.equal(await compileFile(), python.code)
    })
})
