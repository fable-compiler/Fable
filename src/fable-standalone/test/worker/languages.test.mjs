import assert from "node:assert/strict"
import { describe, test } from "node:test"
import { errorMessages, errorsOf, pythonDefinesSource, useWorker } from "./helpers.mjs"

describe("languages", () => {
    const worker = useWorker({ load: {} })

    const compileFile = (content) => worker.compileFiles([{ Name: "Program.fs", Content: content }], null)

    // BEAM names in the web compiler use its existing hash, with no cryptography metadata.
    test("BEAM: a long function name uses the 32-bit hash", async () => {
        const longFunction = "long" + "x".repeat(230)
        await worker.changeOptions("beam")
        const { Code, Diagnostics } = await compileFile(`module Demo\nlet ${longFunction} () = 42`)
        assert.deepEqual(errorMessages(Diagnostics), [])
        assert.match(Code.join("\n"), /longx+_[0-9a-f]{8}\(/)
    })

    // A collision in a state key must be diagnosed even if the unprefixed names remain distinct.
    test("BEAM: mutable values that share a state key give an error", async () => {
        const prefix = "a".repeat(220)
        await worker.changeOptions("beam")
        const { Diagnostics } = await compileFile([
            "module Demo",
            `let mutable ${prefix}a2 = 1`,
            `let mutable ${prefix}cp = 2`,
            `let read () = ${prefix}a2, ${prefix}cp`,
        ].join("\n"))
        assert.ok(errorsOf(Diagnostics).some((e) => e.Message.includes("share Erlang state key")), JSON.stringify(Diagnostics))
    })

    for (const language of ["Python", "python", "py"]) {
        test(`${language}: the imports are Python module names`, async () => {
            const { code } = await worker.compile("module Test\nlet total = List.sum [ 1; 2 ]", language)
            const modules = [...code.matchAll(/^from (\S+) import/gm)].map((m) => m[1])
            assert.deepEqual({ list: modules.includes("fable_library_py.list"), invalid: modules.filter((m) => /[^\w.]/.test(m)) }, { list: true, invalid: [] }, modules.join(", "))
        })
    }

    test("Python: ChangeOptions with empty OtherFSharpOptions removes the defines of the previous options", async () => {
        await worker.changeOptions("python", ["--define:FOO"])
        await worker.changeOptions("python", [])
        const { code, language } = await worker.compile(pythonDefinesSource)
        assert.deepEqual({ language, mark: code.includes("mark-python"), hidden: code.includes("hidden") }, { language: "python", mark: true, hidden: false })
    })
})
