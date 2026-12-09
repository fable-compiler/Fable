import assert from "node:assert/strict"
import { before, describe, test } from "node:test"
import v8 from "node:v8"
import vm from "node:vm"
import { sleep, useWorker } from "./helpers.mjs"

const source = ["module Module0", "", "let value0 = 0", "let value1 = value0 + 1"].join("\n")

// A request must not keep the state that was before it: a state with a checker is about 40 MB.
describe("memory", () => {
    v8.setFlagsFromString("--expose-gc")
    const gc = vm.runInNewContext("gc")
    const worker = useWorker()
    const heap = async () => {
        for (let i = 0; i < 4; i++) {
            gc()
            await sleep(20)
        }
        return process.memoryUsage().heapUsed / 1e6
    }
    const load = async () => {
        await worker.load()
        await worker.compile(source)
    }
    // ChangeOptions makes a new checker, and the requests after it replace all the results of the old one
    const edit = async (i) => {
        await worker.changeOptions(i % 2 ? "python" : "javascript")
        const file = { Name: "Program.fs", Content: `${source}\nlet edit${i} = ${i}` }
        await worker.ask("ParseCode", { Code: file.Content }, "ParsedCode")
        await worker.ask("CompileCode", { Code: file.Content }, "CodeCompiled")
        await worker.ask("ParseFile", { File: file.Name, Files: [file] }, "ParsedCode")
        await worker.compileFiles([file])
        await worker.ask("GetTooltip", { File: file.Name, Line: 3, Column: 5, LineText: "let value0 = 0" }, "FoundTooltip")
    }
    // No parse request replaces the results of the compile. A state that stays alive adds about 40 MB for each request.
    const compile = async (i) => {
        await worker.changeOptions(i % 2 ? "python" : "javascript")
        await worker.compile(`${source}\nlet edit${i} = ${i}`)
    }
    const added = async (count, run) => {
        await run(0)
        const start = await heap()
        for (let i = 1; i <= count; i++) await run(i)
        return await heap() - start
    }
    const atMost = (megabytes, limit) => assert.ok(megabytes <= limit, `added ${megabytes.toFixed(0)} MB to the heap, more than ${limit} MB`)

    before(load)

    test("4 CreateChecker requests after Loaded add at most 60 MB", async () => {
        atMost(await added(4, load), 60)
    })

    test("4 ChangeOptions requests, each with one CompileCode request, add at most 30 MB", async () => {
        atMost(await added(4, compile), 30)
    })

    test("4 ChangeOptions requests, each with parse, compile and tooltip requests, add at most 60 MB", async () => {
        atMost(await added(4, edit), 60)
    })
})
