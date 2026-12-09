import assert from "node:assert/strict"
import { before, describe, test } from "node:test"
import { assertIncludes, errorsOf, pythonDefinesSource, signatureOf, useWorker } from "./helpers.mjs"

const greetLine = `let greet (name: string) = sprintf "Hello %s" name`
const runLine = `let run () = greet "world"`
const absLine = `let abs = System.Math.Abs(-1)`
const greLine = `let g = gre`
const genericLine = `let addOne (x: 'a) = x + 1`
const undefinedLine = `let bad = undefinedThing`
const program = { Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine, absLine, greLine, genericLine, undefinedLine].join("\n") }

const rangeText = ({ Range: r }) => `${r.StartLine}:${r.StartColumn}-${r.EndColumn}`
const editorAnswers = async (worker, at, completionsAt, file = {}) => {
    const { Tooltips } = await worker.ask("GetTooltip", { ...at, ...file }, "FoundTooltip")
    const { Location } = await worker.ask("GetDeclarationLocation", { ...at, ...file }, "FoundDeclarationLocation")
    const { Uses } = await worker.ask("GetSymbolUses", { ...at, ...file }, "FoundSymbolUses")
    const { Items: completions } = await worker.ask("GetCompletions", { ...completionsAt, ...file }, "FoundCompletions")
    const { Items: classified } = await worker.ask("GetSemanticClassification", { ...file }, "FoundSemanticClassification")
    return { signature: signatureOf(Tooltips), location: Location, uses: Uses, completions, classified }
}

describe("editor", () => {
    const worker = useWorker({ load: {} })
    let parsed
    before(async () => {
        parsed = await worker.ask("ParseFile", { File: "Program.fs", Files: [program] }, "ParsedCode")
    })

    test("diagnostics keep the FCS code and the severity", () => {
        const diagnostics = parsed.Diagnostics.map((e) => `${e.Code}:${e.Severity}@${e.StartLine}`)
        assertIncludes(diagnostics, "FS0064:warning@7")
        assertIncludes(diagnostics, "FS0039:error@8")
    })

    // Columns are 0-based: the first character of an identifier and the position just after its last
    // character must both resolve it.
    test("the tooltip of a library function has no stray spaces", async () => {
        const { Tooltips } = await worker.ask("GetTooltip", { File: "Program.fs", Line: 3, Column: 34, LineText: greetLine }, "FoundTooltip")
        assertIncludes(signatureOf(Tooltips), "Printf.StringFormat<")
    })

    test("the tooltip of a documented function keeps the tags and the XML doc", async () => {
        const { Tooltips } = await worker.ask("GetTooltip", { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }, "FoundTooltip")
        const signature = Tooltips[0]?.Signature ?? []
        assert.deepEqual({
            start: signatureOf(Tooltips).slice(0, "val greet:".length),
            keyword: signature.some((t) => t.Tag === "keyword"),
            punctuation: signature.some((t) => t.Tag === "punctuation"),
            summary: Tooltips[0]?.XmlDoc?.includes("<summary>"),
        }, { start: "val greet:", keyword: true, punctuation: true, summary: true })
    })

    const declarations = [
        ["greet is in Program.fs", 4, 13, runLine, (l) => [l[0], l[1]?.FileName, l[1]?.StartLine], ["Found", "Program.fs", 3]],
        ["sprintf is in an FSharp.Core source", 3, 34, greetLine, (l) => [l[0], l[1]?.FileName === "Program.fs"], ["Found", false]],
        ["Math.Abs is an external .NET symbol", 5, 22, absLine, (l) => [l[0], l[2]], ["External", "System.Math.Abs(System.Int32)"]],
    ]
    for (const [label, line, column, lineText, summary, expected] of declarations) {
        test(`declaration: ${label}`, async () => {
            const { Location } = await worker.ask("GetDeclarationLocation", { File: "Program.fs", Line: line, Column: column, LineText: lineText }, "FoundDeclarationLocation")
            assert.deepEqual(summary(Location), expected)
        })
    }

    test("the symbol uses of greet are its definition and one use", async () => {
        const { Uses } = await worker.ask("GetSymbolUses", { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }, "FoundSymbolUses")
        assert.deepEqual({
            count: Uses.length,
            definitionLines: Uses.filter((u) => u.IsDefinition).map((u) => u.Range.StartLine),
            files: [...new Set(Uses.map((u) => u.Range.FileName))],
        }, { count: 2, definitionLines: [3], files: ["Program.fs"] })
    })

    test("completions have the project function and no repeated name", async () => {
        const { Items } = await worker.ask("GetCompletions", { File: "Program.fs", Line: 6, Column: 11, LineText: greLine }, "FoundCompletions")
        const greet = Items.find((c) => c.NameInList === "greet")
        assert.deepEqual({ NameInCode: greet?.NameInCode, FullName: greet?.FullName }, { NameInCode: "greet", FullName: "Demo.greet" })
        assert.equal(Items.length - new Set(Items.map((c) => c.NameInList)).size, 0, "completions with a NameInList that another completion has")
    })

    test("the completion description keeps the XML doc", async () => {
        const { Tooltips } = await worker.ask("GetCompletionDescription", { Name: "greet" }, "FoundCompletionDescription")
        assertIncludes(Tooltips[0]?.XmlDoc ?? [], " Says hello.")
    })

    test("a name that is not in the completions gives no tooltip", async () => {
        const { Tooltips } = await worker.ask("GetCompletionDescription", { Name: "notACompletion" }, "FoundCompletionDescription")
        assert.deepEqual(Tooltips, [])
    })

    test("the lexer carries the state across lines", async () => {
        const source = ["let s = \"\"\"multi", "line\"\"\" // done", "#if FOO", "let hidden = 1", "#endif"].join("\n")
        const { Lines } = await worker.ask("Tokenize", { Source: source, Defines: [] }, "Tokenized")
        assert.deepEqual({
            first: [Lines[0]?.[0]?.Color, Lines[0]?.[0]?.EndColumn],
            secondHasString: Lines[1]?.some((t) => t.Color === "string"),
            secondHasComment: Lines[1]?.some((t) => t.Color === "comment"),
            fourthInactive: Lines[3]?.every((t) => t.Color === "inactiveCode"),
        }, { first: ["keyword", 3], secondHasString: true, secondHasComment: true, fourthInactive: true })
    })

    test("the semantic classification has greet as a function and string as a reference type", async () => {
        const { Items } = await worker.ask("GetSemanticClassification", { File: "Program.fs" }, "FoundSemanticClassification")
        const classified = Items.map((c) => `${c.Type}@${rangeText(c)}`)
        assertIncludes(classified, "function@3:4-9")
        assertIncludes(classified, "referenceType@3:17-23")
    })
})

describe("editor: the optional File field", () => {
    const useLine = "let two = single 1"
    const sinLine = "let s = sin"
    const at = { Line: 3, Column: 13, LineText: useLine }
    const inProgram = { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }
    const worker = useWorker({ load: {} })
    before(async () => {
        await worker.ask("ParseFile", { File: "Program.fs", Files: [{ Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine].join("\n") }] }, "ParsedCode")
        await worker.ask("ParseCode", { Code: ["module Single", "let single (n: int) = n + 1", useLine, sinLine].join("\n") }, "ParsedCode")
    })
    const signature = async (request, fields, expected) => signatureOf((await worker.ask(request, fields, expected)).Tooltips)

    for (const [label, file] of [["absent", {}], ["null", { File: null }]]) {
        test(`${label}: the answers are for the source of ParseCode`, async () => {
            const { signature: tooltip, location: Location, uses: Uses, completions, classified: Items } =
                await editorAnswers(worker, at, { Line: 4, Column: 11, LineText: sinLine }, file)
            const single = completions.find((c) => c.FullName === "Single.single")
            const description = await signature("GetCompletionDescription", { Name: single?.NameInList ?? "" }, "FoundCompletionDescription")
            assert.deepEqual({
                tooltip: tooltip.slice(0, "val single:".length),
                declaration: [Location[0], Location[1]?.FileName, Location[1]?.StartLine],
                uses: [Uses.length, [...new Set(Uses.map((u) => u.Range.FileName))]],
                completion: single?.FullName,
                description: description.slice(0, "val single:".length),
                classifiedFunction: Items.some((c) => c.Type === "function" && rangeText(c) === "2:4-10"),
            }, {
                tooltip: "val single:",
                declaration: ["Found", "test.fs", 2],
                uses: [2, ["test.fs"]],
                completion: "Single.single",
                description: "val single:",
                classifiedFunction: true,
            })
        })
    }

    test("Program.fs: the answers are for the file of ParseFile", async () => {
        const { signature: tooltip, location: Location, uses: Uses, completions, classified: Items } =
            await editorAnswers(worker, inProgram, { Line: 4, Column: 16, LineText: runLine }, { File: "Program.fs" })
        assert.deepEqual({
            tooltip: tooltip.slice(0, "val greet:".length),
            declaration: [Location[0], Location[1]?.FileName],
            uses: [Uses.length, [...new Set(Uses.map((u) => u.Range.FileName))]],
            completion: completions.some((c) => c.FullName === "Demo.greet"),
            classifiedFunction: Items.some((c) => c.Type === "function" && c.Range.StartLine === 3 && c.Range.EndColumn === 9),
        }, {
            tooltip: "val greet:",
            declaration: ["Found", "Program.fs"],
            uses: [2, ["Program.fs"]],
            completion: true,
            classifiedFunction: true,
        })
    })

    for (const request of ["GetTooltip", "GetCompletions", "GetDeclarationLocation", "GetSymbolUses", "GetSemanticClassification"]) {
        test(`Unknown.fs: ${request} gets FileNotParsed`, async () => {
            const notParsed = await worker.ask(request, { ...at, File: "Unknown.fs" }, "FileNotParsed")
            assert.equal(notParsed.File, "Unknown.fs")
        })
    }

    test("Unknown.fs: GetCompletions keeps the completions of Program.fs", async () => {
        assert.equal((await signature("GetCompletionDescription", { Name: "greet" }, "FoundCompletionDescription")).slice(0, "val greet:".length), "val greet:")
    })

    test("a completion that needs backticks has them in NameInCode only", async () => {
        const ticksLine = "let t = two"
        await worker.ask("ParseCode", { Code: ["module Ticks", "let ``two words`` = 1", ticksLine].join("\n") }, "ParsedCode")
        const { Items } = await worker.ask("GetCompletions", { Line: 3, Column: 11, LineText: ticksLine }, "FoundCompletions")
        assert.equal(Items.find((c) => c.NameInList === "two words")?.NameInCode, "``two words``")
        const description = await signature("GetCompletionDescription", { Name: "two words" }, "FoundCompletionDescription")
        assert.equal(description.slice(0, "val ``two words``".length), "val ``two words``")
    })

    test("completions after a value from open type and a partial member name", async () => {
        const stringLine = "let a = Empty.Len"
        const localLine = "let b = Name.Len"
        const code = ["module OpenType", "type Exports =", "    static member Name = \"name\"", "open type System.String", "open type Exports", stringLine, localLine]
        await worker.ask("ParseCode", { Code: code.join("\n") }, "ParsedCode")
        for (const [line, lineText] of [[6, stringLine], [7, localLine]]) {
            const { Items } = await worker.ask("GetCompletions", { Line: line, Column: lineText.length, LineText: lineText }, "FoundCompletions")
            assertIncludes(Items.map((c) => c.NameInList), "Length")
        }
    })
})

describe("editor: the File of ParseCode and CompileCode", () => {
    const singleLine = "let single (n: int) = n + 1"
    const useLine = "let two = single 1"
    const source = ["module Single", singleLine, useLine, "let bad = undefinedThing"].join("\n")
    const at = { Line: 3, Column: 13, LineText: useLine }
    const worker = useWorker({ load: {} })
    const fileNames = (diagnostics) => [...new Set(diagnostics.map((e) => e.FileName))]
    const answersFor = async (file) => {
        const { location, uses, completions } = await editorAnswers(worker, at, { ...at, Column: 16 }, file)
        return {
            declaration: [location[0], location[1]?.FileName],
            uses: [...new Set(uses.map((u) => u.Range.FileName))],
            completion: completions.some((c) => c.NameInList === "single"),
        }
    }
    const expectedAnswers = (fileName) => ({ declaration: ["Found", fileName], uses: [fileName], completion: true })

    for (const [request, expected] of [["ParseCode", "ParsedCode"], ["CompileCode", "CodeCompiled"]]) {
        test(`${request}: the diagnostics and the editor answers use the File`, async () => {
            const fileName = `${request}.fs`
            const { Diagnostics } = await worker.ask(request, { Code: source, File: fileName }, expected)
            assert.deepEqual({
                diagnostics: fileNames(Diagnostics),
                withFile: await answersFor({ File: fileName }),
                withoutFile: await answersFor({}),
                emptyFile: await answersFor({ File: "" }),
                testFs: (await worker.ask("GetTooltip", { ...at, File: "test.fs" }, "FileNotParsed")).File,
            }, {
                diagnostics: [fileName],
                withFile: expectedAnswers(fileName),
                withoutFile: expectedAnswers(fileName),
                emptyFile: expectedAnswers(fileName),
                testFs: "test.fs",
            })
        })
    }

    test("ParseCode without File uses test.fs and keeps the results of the other files", async () => {
        const { Diagnostics } = await worker.ask("ParseCode", { Code: source }, "ParsedCode")
        assert.deepEqual({
            diagnostics: fileNames(Diagnostics),
            withoutFile: await answersFor({}),
            otherFile: await answersFor({ File: "ParseCode.fs" }),
        }, {
            diagnostics: ["test.fs"],
            withoutFile: expectedAnswers("test.fs"),
            otherFile: expectedAnswers("ParseCode.fs"),
        })
    })

    test("Loaded resets the default File to test.fs", async () => {
        await worker.ask("ParseCode", { Code: source, File: "Reset.fs" }, "ParsedCode")
        await worker.load({})
        assert.equal((await worker.ask("GetTooltip", at, "FileNotParsed")).File, "test.fs")
    })
})

describe("editor: Classify", () => {
    const source = ["module Single", "let single (n: int) = n + 1", "let two = single 1"].join("\n")
    const worker = useWorker({ load: {} })
    const classified = async () => (await worker.ask("GetSemanticClassification", {}, "FoundSemanticClassification")).Items

    for (const [request, expected] of [["ParseCode", "ParsedCode"], ["CompileCode", "CodeCompiled"]]) {
        test(`${request}: the classification is empty unless Classify is true`, async () => {
            const answers = {}
            for (const [label, classify] of [["true", { Classify: true }], ["false", { Classify: false }], ["absent", {}], ["null", { Classify: null }]]) {
                answers[label] = (await worker.ask(request, { Code: source, ...classify }, expected)).Classification.length > 0
            }
            const { Classification } = await worker.ask(request, { Code: source, Classify: true }, expected)
            assert.deepEqual({ answers, hasFunction: Classification.some((c) => c.Type === "function"), sameAsRequest: Classification },
                { answers: { true: true, false: false, absent: false, null: false }, hasFunction: true, sameAsRequest: await classified() })
        })
    }

    test("ParseFile: the classification is empty", async () => {
        const { Classification } = await worker.ask("ParseFile", { File: "Single.fs", Files: [{ Name: "Single.fs", Content: source }] }, "ParsedCode")
        assert.deepEqual(Classification, [])
    })
})

describe("editor: after a compile", () => {
    const singleLine = "let single (n: int) = n + 1"
    const useLine = "let two = single 1"
    const source = ["module Single", singleLine, useLine].join("\n")
    const files = [{ Name: "A.fs", Content: `module A\n${singleLine}` }, { Name: "B.fs", Content: `module B\nopen A\n${useLine}` }]
    const at = { Line: 3, Column: 13, LineText: useLine }
    const helper = { Name: "Helper.fs", Content: "module Helper\nlet helper = 1" }
    const added = { Name: "Added.fs", Content: "module Added\nlet added = 1" }
    const programOf = (value) => ({ Name: "Program.fs", Content: `module Program\nlet total = Added.added + Helper.helper + ${value}` })
    const inProgram = { File: "Program.fs", Line: 2, Column: 4, LineText: "let total = Added.added + Helper.helper + 1" }
    const worker = useWorker({ load: {} })

    const tooltip = async (fields, expected) => signatureOf((await worker.ask("GetTooltip", fields, "FoundTooltip")).Tooltips).slice(0, expected.length)
    const notParsed = async (fields) => (await worker.ask("GetTooltip", fields, "FileNotParsed")).File
    const messages = ({ Diagnostics }) => Diagnostics.map((e) => e.Message)
    const answersFor = async (file) => {
        const { signature, location, uses, completions, classified } = await editorAnswers(worker, at, { ...at, Column: 16 }, file)
        return {
            tooltip: signature.slice(0, "val single:".length),
            declaration: [location[0], location[1]?.FileName],
            useAt3_10: uses.some((u) => u.Range.StartLine === 3 && u.Range.StartColumn === 10),
            completion: completions.some((c) => c.NameInList === "single"),
            classifiedFunction: classified.some((c) => c.Type === "function" && c.Range.StartLine === 3),
        }
    }
    const expectedAnswers = (fileName) => ({ tooltip: "val single:", declaration: ["Found", fileName], useAt3_10: true, completion: true, classifiedFunction: true })

    test("a file of CompileFiles gets FileNotParsed", async () => {
        await worker.compileFiles(files)
        assert.deepEqual({ withFile: await notParsed({ ...at, File: "B.fs" }), withoutFile: await notParsed(at) }, { withFile: "B.fs", withoutFile: "test.fs" })
    })

    // No editor request checks an old list of files
    test("CompileFiles keeps the results of ParseFile", async () => {
        await worker.compileFiles([helper])
        assert.deepEqual(messages(await worker.ask("ParseFile", { File: "Program.fs", Files: [added, helper, programOf(1)] }, "ParsedCode")), [])
        assert.equal(await tooltip(inProgram, "val total: int"), "val total: int")
        assert.equal(await notParsed({ File: "Helper.fs", Line: 2, Column: 4, LineText: "let helper = 1" }), "Helper.fs")
        assert.deepEqual({
            parseFile: messages(await worker.ask("ParseFile", { File: "Program.fs", Files: [added, helper, programOf(2)] }, "ParsedCode")),
            compileFiles: messages(await worker.compileFiles([added, helper, programOf(3)], ["Program.fs"])),
            changedFile: messages(await worker.compileFiles([{ Name: "Program.fs", Content: 'module Program\nlet total = "text"' }])),
        }, { parseFile: [], compileFiles: [], changedFile: [] })
        assert.equal(await tooltip(inProgram, "val total: int"), "val total: int")
    })

    test("the editor requests answer for the source of CompileCode", async () => {
        await worker.compile(source)
        assert.deepEqual(await answersFor({}), expectedAnswers("test.fs"))
    })

    test("a CompileCode with an F# error gives no code and keeps its check", async () => {
        const otherLine = useLine.replace("single", "other")
        const { code, diagnostics } = await worker.compile([source.replaceAll("single", "other"), "let bad = undefinedThing"].join("\n"))
        assert.deepEqual({ code, hasError: errorsOf(diagnostics).length > 0 }, { code: "", hasError: true })
        assert.equal(await tooltip({ ...at, LineText: otherLine }, "val other:"), "val other:")
    })

    test("the editor requests answer from the results of the previous options", async () => {
        await worker.compile(source)
        await worker.ask("ParseFile", { File: "B.fs", Files: files }, "ParsedCode")
        await worker.changeOptions("python", ["--define:OTHER"])
        assert.deepEqual({ withoutFile: await answersFor({}), withFile: await answersFor({ File: "B.fs" }) },
            { withoutFile: expectedAnswers("test.fs"), withFile: expectedAnswers("A.fs") })
    })
})

describe("editor: Tokenize Defines", () => {
    const source = pythonDefinesSource
    const worker = useWorker({ load: {} })

    test("without Defines the code under #if FOO is inactive", async () => {
        const { Lines } = await worker.ask("Tokenize", { Source: source }, "Tokenized")
        assert.equal(Lines[5]?.every((t) => t.Color === "inactiveCode"), true)
    })

    test("with Defines FOO the code under #if FOO is active", async () => {
        const { Lines } = await worker.ask("Tokenize", { Source: source, Defines: ["FOO"] }, "Tokenized")
        assert.equal(Lines[5]?.[0]?.Color, "keyword")
    })
})
