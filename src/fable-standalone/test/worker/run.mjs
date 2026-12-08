// Drives dist/worker.min.js from Node, over the same Thoth-encoded messages a browser sends.
//
//   node run.mjs                      compile the fixture, check stack headroom
//   node run.mjs --files 12           more files
//   node run.mjs --dist <path>        a different build (e.g. an unpacked npm tarball)
//   node run.mjs --precompiled <dir>  also reference the 'fable precompile' output in <dir>
//   node --stack-size=300 run.mjs     a browser worker gets roughly 700-810 of these

import fs from "node:fs"
import path from "node:path"
import vm from "node:vm"

const HERE = path.dirname(new URL(import.meta.url).pathname)

const arg = (name, fallback) => {
    const i = process.argv.indexOf(`--${name}`)
    return i >= 0 ? process.argv[i + 1] : fallback
}

const dist = path.resolve(arg("dist", path.join(HERE, "../../dist")))
const libDir = path.resolve(arg("metadata", path.join(HERE, "../../../fable-metadata/lib")))
const fileCount = Number(arg("files", "6"))
const precompiledDir = arg("precompiled", null)
const precompiledModules = precompiledDir && path.join(path.resolve(precompiledDir), "fable_modules")

const precompiledInfo = (() => {
    if (!precompiledModules) return null
    const info = JSON.parse(fs.readFileSync(path.join(precompiledModules, "precompiled_info.json"), "utf8"))
    return {
        CompilerVersion: info.CompilerVersion,
        Files: Object.entries(info.Files).map(([file, { RootModule, OutPath }]) => ({
            Path: file,
            RootModule,
            OutPath: OutPath ? path.resolve(precompiledDir, OutPath[1]) : null,
        })),
        InlineExprHeaders: info.InlineExprHeaders,
        InlineExprChunks: info.InlineExprHeaders.map((_, i) =>
            fs.readFileSync(path.join(precompiledModules, "inline_exprs", `inline_exprs_${i}.browser.json`), "utf8")),
    }
})()

for (const [what, where] of [["worker", path.join(dist, "worker.min.js")], ["assemblies", libDir]]) {
    if (!fs.existsSync(where)) {
        console.error(`No ${what} at ${where}. Run './build.sh standalone' first, or pass --dist.`)
        process.exit(1)
    }
}

const headroom = []
const consoleErrors = []

const startWorker = () => {
    let onMessage = null
    const answers = []
    const ctx = {
        console: { ...console, error: (...args) => { consoleErrors.push(args.map(String).join(" ")); console.error(...args) } },
        setTimeout, clearTimeout, setInterval, clearInterval, queueMicrotask,
        performance, crypto, TextDecoder, TextEncoder,
        addEventListener: (kind, fn) => { if (kind === "message") onMessage = fn },
        postMessage: (msg) => answers.push(msg),
        importScripts: (p) => vm.runInContext(fs.readFileSync(path.join(dist, p), "utf8"), ctx, { filename: p }),
        fetch: async (url) => {
            const file = [libDir, precompiledModules]
                .filter(Boolean)
                .map((dir) => path.join(dir, path.basename(url)))
                .find((candidate) => fs.existsSync(candidate))
            if (url.includes("Offline.Lib")) throw new TypeError("fetch failed")
            if (url.includes("Html.Lib")) return { ok: true, arrayBuffer: async () => new TextEncoder().encode("<!DOCTYPE html>").buffer }
            if (!file) return { ok: false, status: 404, statusText: "Not Found" }
            const b = fs.readFileSync(file)
            return { ok: true, arrayBuffer: async () => b.buffer.slice(b.byteOffset, b.byteOffset + b.byteLength) }
        },
        reportHeadroom: (frames) => headroom.push(frames),
    }
    ctx.self = ctx
    ctx.globalThis = ctx
    vm.createContext(ctx)
    vm.runInContext(fs.readFileSync(path.join(dist, "worker.min.js"), "utf8"), ctx, { filename: "worker.min.js" })
    return { ctx, answers, post: (request) => onMessage({ data: JSON.stringify(request) }) }
}

const { ctx, answers, post } = startWorker()

// init() is called lazily on CreateChecker, so wrapping it here catches every compile
vm.runInContext(`
    __FABLE_STANDALONE__.init = ((init) => () => {
        const manager = init()
        const compile = manager.CompileToTargetAst.bind(manager)
        manager.CompileToTargetAst = function (...args) {
            let frames = 0
            const down = () => { frames++; down() }
            try { down() } catch { }
            reportHeadroom(frames)
            return compile(...args)
        }
        return manager
    })(__FABLE_STANDALONE__.init)
`, ctx)

async function answer(expected, from = answers) {
    for (;;) {
        while (from.length) {
            const [kind, fields] = JSON.parse(from.shift())
            if (kind === expected) return fields
            if (kind === "CompilerCrashed") throw new Error(`CompilerCrashed: ${fields.Message}`)
            if (kind === "LoadFailed") throw new Error(`LoadFailed: ${fields.Message}`)
        }
        await new Promise((r) => setTimeout(r, 0))
    }
}

const fixture = Array.from({ length: fileCount }, (_, i) => ({
    Name: `Module${i}.fs`,
    Content: [
        `module Module${i}`,
        "",
        ...Array.from({ length: 60 }, (_, j) => [
            `let value${j} (input: int) =`,
            `    let doubled = input * 2`,
            `    let name = sprintf "%s-%i" "item" doubled`,
            `    let items = [ for k in 1..doubled -> k, name ]`,
            `    items |> List.filter (fun (k, _) -> k % 2 = 0) |> List.map fst |> List.sum`,
        ].join("\n")),
    ].join("\n"),
}))

const sizeKb = Math.round(fixture.reduce((n, f) => n + f.Content.length, 0) / 1024)
console.log(`worker: ${path.relative(process.cwd(), dist)}`)

const failures = []

// A checker that cannot load must answer LoadFailed with a message that names the cause.
{
    const loadFailure = async (request) => {
        post(request)
        const deadline = Date.now() + 30000
        while (Date.now() < deadline) {
            if (answers.length) {
                const [kind, fields] = [].concat(JSON.parse(answers.shift()))
                return kind === "LoadFailed" ? fields?.Message ?? "LoadFailed without a message" : `unexpected ${kind}`
            }
            await new Promise((r) => setTimeout(r, 10))
        }
        return "no answer"
    }
    const fableVersion = ctx.__FABLE_STANDALONE__.init().Version
    const precompiledBy = (version) => ({ CompilerVersion: version, Files: [], InlineExprHeaders: [], InlineExprChunks: [] })
    // precompiled_info.json has an object here, the worker takes an array
    const rawFiles = Object.fromEntries(Array.from({ length: 40 }, (_, i) => [`/lib/File${i}.fs`, { RootModule: `File${i}` }]))
    const cases = [
        ["version mismatch", [], precompiledBy("0.0.1"), ["v0.0.1", `v${fableVersion}`]],
        ["HTTP error", ["Ghost.Lib"], null, ["Ghost.Lib.dll", "file:///assemblies/Ghost.Lib.dll", "404 Not Found"]],
        ["network error", ["Offline.Lib"], null, ["Offline.Lib.dll", "file:///assemblies/Offline.Lib.dll", "fetch failed"]],
        ["not an assembly", ["Html.Lib"], null, ["Html.Lib.dll", "file:///assemblies/Html.Lib.dll", "not an assembly"]],
        ["malformed PrecompiledInfo", [], { ...precompiledBy(fableVersion), Files: rawFiles }, ["CreateChecker", "PrecompiledInfo", "Files"]],
    ]
    for (const [label, extraRefs, info, expected] of cases) {
        const message = await loadFailure(["CreateChecker", {
            RefsDirUrl: "file:///assemblies",
            Language: "javascript",
            ExtraRefs: extraRefs,
            RefsExtraSuffix: null,
            OtherFSharpOptions: [],
            PrecompiledInfo: info,
        }])
        if (!expected.every((part) => message.includes(part)) || message.length > 1000) {
            failures.push(`a load failure (${label}) should give a message with ${expected.join(", ")}: ${message}`)
        }
        console.log(`load failure (${label}): ${message.split("\n")[0]}`)
    }
    // The worker ignores CreateChecker once it is loaded, so the load below would get no answer
    if (failures.some((f) => f.endsWith("unexpected Loaded"))) {
        console.error("\nFAILED")
        for (const f of failures) console.error(`  - ${f}`)
        process.exit(1)
    }
}

// A CreateChecker request that the worker cannot decode gets LoadFailed only when the worker is not loaded.
{
    const undecodable = ["CreateChecker", { RefsDirUrl: "file:///assemblies" }]
    const collect = async (isComplete) => {
        const received = []
        const deadline = Date.now() + 30000
        while (Date.now() < deadline && !isComplete(received)) {
            while (answers.length) received.push([].concat(JSON.parse(answers.shift()))[0])
            await new Promise((r) => setTimeout(r, 10))
        }
        // An answer that must not come has the time to come
        await new Promise((r) => setTimeout(r, 1000))
        while (answers.length) received.push([].concat(JSON.parse(answers.shift()))[0])
        return received.join(", ")
    }
    const expect = (label, actual, expected) => {
        if (actual !== expected) failures.push(`undecodable CreateChecker ${label}: expected ${expected || "no answer"}, got ${actual || "no answer"}`)
        console.log(`undecodable CreateChecker ${label}: ${actual || "no answer"}`)
    }

    post(["CreateChecker", { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [], ExtraRefs: ["Ghost.Lib"] }])
    post(undecodable)
    expect("during a load that fails", await collect((received) => received.length >= 2), "LoadFailed, LoadFailed")

    post(["CreateChecker", {
        RefsDirUrl: "file:///assemblies",
        Language: "TypeScript",
        ExtraRefs: precompiledInfo ? ["Fable.Precompiled"] : [],
        OtherFSharpOptions: ["--define:FROM_CREATE_CHECKER"],
        PrecompiledInfo: precompiledInfo,
    }])
    post(undecodable)
    const loaded = await collect((received) => received.includes("Loaded"))
    expect("during a load that succeeds", loaded, "Loaded")
    if (!loaded.includes("Loaded")) {
        console.error("\nFAILED")
        for (const f of failures) console.error(`  - ${f}`)
        process.exit(1)
    }

    post(undecodable)
    expect("after Loaded", await collect(() => true), "")
}
console.log(`checker ready (${fs.readdirSync(libDir).filter((f) => f.endsWith(".dll")).length} assemblies)`)

{
    const source = ["module Test", "#if FABLE_COMPILER_TYPESCRIPT && FROM_CREATE_CHECKER", `let mark = "mark"`, "#endif"].join("\n")
    const marked = async () => {
        post(["CompileCode", { Code: source }])
        const { Code, Language } = await answer("CompilationFinished")
        return [Code.includes("mark"), Language].join(" ")
    }
    const created = await marked()
    if (created !== "true TypeScript") failures.push(`the options of CreateChecker are not used: ${created}`)
    post(["ChangeOptions", { Language: "ts", OtherFSharpOptions: [] }])
    const changed = await marked()
    if (changed !== "false ts") failures.push(`new options with the same language are not used: ${changed}`)
    post(["ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }])
}

console.log(`CompileFiles: ${fixture.length} files, ${sizeKb} KB`)
const started = Date.now()
post(["CompileFiles", { Files: fixture, FilesToEmit: [] }])
const { Code: modules, Errors: errors, Stats: stats } = await answer("CompilationsFinished")
console.log(`  ${modules.length} modules in ${((Date.now() - started) / 1000).toFixed(1)}s ` +
    `(type-check ${stats.FCS_parsing.toFixed(0)}ms, transform ${stats.Fable_transform.toFixed(0)}ms)`)

if (modules.length !== fixture.length) failures.push(`expected ${fixture.length} modules, got ${modules.length}`)

const hard = (errors ?? []).filter((e) => e.Severity === "error")
if (hard.length) failures.push(`${hard.length} compile error(s), first: ${hard[0].Message}`)

// V8 caps the stack in bytes, so a frame count is only comparable against another count from this
// same probe - hence a share of the first file rather than of any absolute capacity
const [first, ...rest] = headroom
const worst = Math.min(...headroom)
const kept = Math.round((worst / first) * 100)
console.log(`  stack headroom: ${first} frames on the first file, worst file kept ${kept}%`)
if (rest.length && kept < 95) {
    failures.push(`the worst file was handed ${kept}% of the stack the first one got ` +
        `(${headroom.join(", ")}) - a compile is running on a stack the one before it used up`)
}

const last = fixture[fixture.length - 1].Name
post(["CompileFiles", { Files: fixture, FilesToEmit: [last] }])
const { Code: subset, Errors: subsetErrors, Stats: subsetStats } = await answer("CompilationsFinished")
console.log(`re-emit ${last} only: ${subset.length} module ` +
    `(type-check ${subsetStats.FCS_parsing.toFixed(0)}ms, transform ${subsetStats.Fable_transform.toFixed(0)}ms ` +
    `vs ${stats.Fable_transform.toFixed(0)}ms for all)`)

if (subset.length !== 1) failures.push(`expected 1 module for a single-file emit, got ${subset.length}`)
if (subset[0] !== modules[modules.length - 1]) failures.push(`re-emitting ${last} produced different output`)
if ((subsetErrors ?? []).filter((e) => e.Severity === "error").length) failures.push("subset emit reported errors")
if (subsetStats.Fable_transform >= stats.Fable_transform) {
    failures.push(`emitting 1 of ${fixture.length} files took as long as emitting all of them`)
}

// BEAM names in the web compiler use its existing hash, with no cryptography metadata.
const longFunction = "long" + "x".repeat(230)
post(["ChangeOptions", { Language: "beam", OtherFSharpOptions: [] }])
post(["CompileFiles", { Files: [{ Name: "Program.fs", Content: `module Demo\nlet ${longFunction} () = 42` }], FilesToEmit: null }])
const { Code: beamModules, Errors: beamErrors } = await answer("CompilationsFinished")
const beamHard = (beamErrors ?? []).filter((e) => e.Severity === "error")
if (beamHard.length) failures.push(`BEAM example failed: ${beamHard[0].Message}`)
const beamCode = beamModules.join("\n")
if (!/longx+_[0-9a-f]{8}\(/.test(beamCode)) {
    failures.push("standalone BEAM example did not use the existing 32-bit hash")
}

// A collision in a state key must be diagnosed even if the unprefixed names remain distinct.
const mutablePrefix = "a".repeat(220)
post(["CompileFiles", { Files: [{ Name: "Program.fs", Content: [
    "module Demo",
    `let mutable ${mutablePrefix}a2 = 1`,
    `let mutable ${mutablePrefix}cp = 2`,
    `let read () = ${mutablePrefix}a2, ${mutablePrefix}cp`,
].join("\n") }], FilesToEmit: null }])
const { Errors: collisionErrors } = await answer("CompilationsFinished")
if (!(collisionErrors ?? []).some((e) => e.Severity === "error" && e.Message.includes("share Erlang state key"))) {
    failures.push("standalone BEAM did not diagnose colliding mutable state keys")
}
console.log("  BEAM example hashing and state-key diagnostics checked")

for (const language of ["Python", "python", "py"]) {
    post(["ChangeOptions", { Language: language, OtherFSharpOptions: [] }])
    post(["CompileCode", { Code: "module Test\nlet total = List.sum [ 1; 2 ]" }])
    const { Code: code } = await answer("CompilationFinished")
    const modules = [...code.matchAll(/^from (\S+) import/gm)].map((m) => m[1])
    if (!modules.includes("fable_library_py.list") || modules.some((m) => /[^\w.]/.test(m))) {
        failures.push(`incorrect imports for the language ${language}: ${modules.join(", ")}`)
    }
    console.log(`  ${language} imports: ${modules.join(", ")}`)
}

// Tooltips: FCS tagged text already carries its own spaces and punctuation, so the joined text must
// not gain any, and the tags and the XML doc must come through separately.
const greetLine = `let greet (name: string) = sprintf "Hello %s" name`
const runLine = `let run () = greet "world"`
const absLine = `let abs = System.Math.Abs(-1)`
const greLine = `let g = gre`
const genericLine = `let addOne (x: 'a) = x + 1`
const undefinedLine = `let bad = undefinedThing`
post(["ParseFile", { File: "Program.fs", Files: [{ Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine, absLine, greLine, genericLine, undefinedLine].join("\n") }] }])
const { Errors: parsedErrors } = await answer("ParsedCode")

// Diagnostics: the FCS error number and the real severity must come through.
const diagnostics = parsedErrors.map((e) => `${e.Code}:${e.Severity}@${e.StartLine}`)
const fixtureLines = 6
if (!parsedErrors.some((e) => e.Code === "FS0064" && e.Severity === "warning" && e.StartLine === fixtureLines + 1)) {
    failures.push(`expected the FS0064 warning: ${diagnostics.join(", ")}`)
}
if (!parsedErrors.some((e) => e.Code === "FS0039" && e.Severity === "error" && e.StartLine === fixtureLines + 2)) {
    failures.push(`expected the FS0039 error: ${diagnostics.join(", ")}`)
}
console.log(`  diagnostics: ${diagnostics.join(", ")}`)

const signatureOf = (tooltips) => (tooltips[0]?.Signature ?? []).map((t) => t.Text).join("")

// Columns are 0-based: the first character of an identifier and the position just after its last
// character must both resolve it.
post(["GetTooltip", { Id: "00000000-0000-0000-0000-000000000001", File: "Program.fs", Line: 3, Column: 34, LineText: greetLine }])
const { Tooltips: sprintfTooltip } = await answer("FoundTooltip")
const sprintfSignature = signatureOf(sprintfTooltip)
if (!sprintfSignature.includes("Printf.StringFormat<")) failures.push(`tooltip has stray spaces: ${sprintfSignature}`)
console.log(`  tooltip: ${sprintfSignature}`)

post(["GetTooltip", { Id: "00000000-0000-0000-0000-000000000002", File: "Program.fs", Line: 4, Column: 13, LineText: runLine }])
const { Tooltips: greetTooltip } = await answer("FoundTooltip")
const signature = greetTooltip[0]?.Signature ?? []
const greetSignature = signatureOf(greetTooltip)
if (!greetSignature.startsWith("val greet:")) failures.push(`unexpected tooltip signature: ${greetSignature}`)
if (!signature.some((t) => t.Tag === "keyword") || !signature.some((t) => t.Tag === "punctuation")) {
    failures.push(`tooltip lost its tags: ${JSON.stringify(signature.slice(0, 4))}`)
}
if (!greetTooltip[0]?.XmlDoc?.includes("<summary>")) failures.push(`tooltip lost the XML doc: ${JSON.stringify(greetTooltip[0]?.XmlDoc)}`)
console.log(`  tooltip: ${greetSignature} (${signature.length} tagged parts, ${greetTooltip[0]?.XmlDoc?.length ?? 0} doc lines)`)

// Declaration locations: a project symbol, an FSharp.Core symbol (whose recorded file is not in the
// project) and a .NET symbol must stay distinguishable.
const declarationOf = async (id, line, col, lineText) => {
    post(["GetDeclarationLocation", { Id: id, File: "Program.fs", Line: line, Column: col, LineText: lineText }])
    const { Id, Location } = await answer("FoundDeclarationLocation")
    if (Id !== id) failures.push(`the answer of the request ${id} has the Id ${Id}`)
    return Location
}
const greetDecl = await declarationOf("00000000-0000-0000-0000-000000000003", 4, 13, runLine)
const sprintfDecl = await declarationOf("00000000-0000-0000-0000-000000000004", 3, 34, greetLine)
const absDecl = await declarationOf("00000000-0000-0000-0000-000000000005", 5, 22, absLine)
if (greetDecl[0] !== "Found" || greetDecl[1].FileName !== "Program.fs" || greetDecl[1].StartLine !== 3) {
    failures.push(`greet should be found in Program.fs: ${JSON.stringify(greetDecl)}`)
}
if (sprintfDecl[0] !== "Found" || sprintfDecl[1].FileName === "Program.fs") {
    failures.push(`sprintf should be found in an FSharp.Core source: ${JSON.stringify(sprintfDecl)}`)
}
if (absDecl[0] !== "External" || absDecl[2] !== "System.Math.Abs(System.Int32)") {
    failures.push(`Math.Abs should be an external .NET symbol: ${JSON.stringify(absDecl)}`)
}
console.log(`  declarations: greet in ${greetDecl[1]?.FileName}, sprintf in ${sprintfDecl[1]?.FileName}, Math.Abs in ${absDecl[1]}`)

// Symbol uses: the definition of greet and its use must both come back, and nothing else.
post(["GetSymbolUses", { Id: "00000000-0000-0000-0000-000000000006", File: "Program.fs", Line: 4, Column: 13, LineText: runLine }])
const { Uses: greetUses } = await answer("FoundSymbolUses")
const usesText = greetUses.map((u) => `${u.Range.FileName}:${u.Range.StartLine}:${u.Range.StartColumn}-${u.Range.EndColumn}${u.IsDefinition ? " (definition)" : ""}`)
const definitions = greetUses.filter((u) => u.IsDefinition)
if (greetUses.length !== 2 || definitions.length !== 1 || definitions[0].Range.StartLine !== 3 || greetUses.some((u) => u.Range.FileName !== "Program.fs")) {
    failures.push(`expected the definition and one use of greet: ${JSON.stringify(greetUses)}`)
}
console.log(`  symbol uses of greet: ${usesText.join(", ")}`)

// Completions: the full item must come back, and the description of an item must be fetchable
// afterwards by index.
const completionsStarted = Date.now()
post(["GetCompletions", { Id: "00000000-0000-0000-0000-000000000007", File: "Program.fs", Line: 6, Column: 11, LineText: greLine }])
const { Items: greCompletions } = await answer("FoundCompletions")
const completionsMs = Date.now() - completionsStarted
const greetIndex = greCompletions.findIndex((c) => c.NameInList === "greet")
const greet = greCompletions[greetIndex]
if (!greet || greet.NameInCode !== "greet" || greet.FullName !== "Demo.greet") {
    failures.push(`greet should be a completion of the project: ${JSON.stringify(greet)}`)
}
console.log(`  completions for "${greLine}": ${greCompletions.length} items in ${completionsMs}ms`)

post(["GetCompletionDescription", { Id: "00000000-0000-0000-0000-000000000008", Index: greetIndex }])
const { Tooltips: greetDescription } = await answer("FoundCompletionDescription")
if (!greetDescription[0]?.XmlDoc?.includes(" Says hello.")) {
    failures.push(`completion description lost the XML doc: ${JSON.stringify(greetDescription)}`)
}
console.log(`  completion description of greet: ${signatureOf(greetDescription)} (${greetDescription[0]?.XmlDoc?.length ?? 0} doc lines)`)

// Tokens and semantic classification: the lexer must carry state across lines, and the checker
// must classify identifiers by what they are.
const tokenSource = ["let s = \"\"\"multi", "line\"\"\" // done", "#if FOO", "let hidden = 1", "#endif"].join("\n")
post(["Tokenize", { Id: "00000000-0000-0000-0000-000000000010", Source: tokenSource, Defines: [] }])
const { Lines: tokenLines } = await answer("Tokenized")
const tokenText = tokenLines.map((line) => line.map((t) => `${t.Color}:${t.StartColumn}-${t.EndColumn}`).join(" "))
if (tokenLines[0]?.[0]?.Color !== "keyword" || tokenLines[0][0].EndColumn !== 3) failures.push(`first token should be the keyword let: ${tokenText[0]}`)
if (!tokenLines[1]?.some((t) => t.Color === "string") || !tokenLines[1]?.some((t) => t.Color === "comment")) {
    failures.push(`second line should continue the string and end with a comment: ${tokenText[1]}`)
}
if (!tokenLines[3]?.every((t) => t.Color === "inactiveCode")) failures.push(`code under #if FOO should be inactive: ${tokenText[3]}`)
console.log(`  tokens: ${tokenText.join(" | ")}`)

post(["GetSemanticClassification", { Id: "00000000-0000-0000-0000-000000000011", File: "Program.fs" }])
const { Items: classified } = await answer("FoundSemanticClassification")
const classifiedText = classified.map((c) => `${c.Type}@${c.Range.StartLine}:${c.Range.StartColumn}-${c.Range.EndColumn}`)
if (!classified.some((c) => c.Type === "function" && c.Range.StartLine === 3 && c.Range.StartColumn === 4 && c.Range.EndColumn === 9)) {
    failures.push(`greet should be classified as a function: ${classifiedText.join(", ")}`)
}
if (!classified.some((c) => c.Type === "referenceType" && c.Range.StartLine === 3 && c.Range.StartColumn === 17 && c.Range.EndColumn === 23)) {
    failures.push(`the string annotation should be classified as a reference type: ${classifiedText.join(", ")}`)
}
console.log(`  classification: ${classifiedText.join(", ")}`)

// An inlined member of a precompiled library imports fable-library from this compilation's library directory.
// A member that is not inlined is imported from the output file of the precompiled library.
// An inline member of a file in a different directory gives an import path with `..` after its first segment.
// The name of the user file must not change these imports.
if (precompiledInfo) {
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
    // The file with the inline member of the user is in a directory next to the directory of the user file
    const inlineFile = (name) => {
        const dirs = name.split("/").slice(0, -1)
        return [...(dirs.at(-1) ? dirs.slice(0, -1) : dirs), "u", "Inline.fs"].join("/")
    }
    const check = (label, imports, expected) => {
        const actual = [...new Set(imports)].sort()
        if (JSON.stringify(actual) !== JSON.stringify([...expected].sort())) {
            failures.push(`${label}: expected the imports ${[...expected].sort().join(", ")}, got ${actual.join(", ")}`)
        }
        console.log(`  ${label}: ${actual.join(", ")}`)
    }

    post(["ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }])
    for (const name of userFiles) {
        post(["CompileFiles", { Files: [{ Name: inlineFile(name), Content: inline }, { Name: name, Content: app }], FilesToEmit: [] }])
        const { Code: inlined, Errors: inlinedErrors } = await answer("CompilationsFinished")
        const inlinedHard = (inlinedErrors ?? []).filter((e) => e.Severity === "error")
        if (inlinedHard.length) failures.push(`precompiled inline example failed for ${name}: ${inlinedHard[0].Message}`)
        const imports = [...inlined.join("\n").matchAll(/from "([^"]+)"/g)].map((m) => m[1]).sort()
        check(`precompiled imports of ${name}`, imports, [...libraryOutputs.map((file) => path.resolve(precompiledDir, `${file}.js`)), ...libraryImports])
    }

    // The same library through the manager, with a host that has its own IPrecompiledInfo and IWriter.
    // MakeImportPath must get the result of TryGetOutPath, or the source path when there is no output.
    const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
    const references = assemblies.map((f) => f.slice(0, -4)).concat("Fable.Precompiled")
    const readAllBytes = (name) =>
        new Uint8Array(fs.readFileSync(path.join(assemblies.includes(name) ? libDir : precompiledModules, name)))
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
    const librarySources = libraryOutputs.map((file) => precompiledInfo.Files.find((f) => f.Path.endsWith(`/${file}.fs`)).Path)
    const asked = []
    const hosts = [
        ["a file with output", (file) => `https://host.test/lib/${path.basename(file.OutPath)}`, libraryOutputs.map((file) => `https://host.test/lib/${path.basename(file)}.js`)],
        ["a file with no output", () => undefined, librarySources],
    ]
    const api = ["module Api", "open Fable.Core", `[<Import("useState", "react")>]`, "let useState: obj = jsNative", "let twice (x: int) = x * 2"].join("\n")
    const main = [app, "let four = Api.twice 2", "let hook = Api.useState", `Fable.Core.JsInterop.importSideEffects "./x.css"`].join("\n")

    for (const [label, toOutPath, expected] of hosts) {
        const hostInfo = {
            DllPath: "Fable.Precompiled.dll",
            TryGetRootModule: (file) => precompiledInfo.Files.find((f) => f.Path === file)?.RootModule,
            TryGetOutPath: (file) => {
                asked.push(file)
                const found = precompiledInfo.Files.find((f) => f.Path === file && f.OutPath)
                return found && toOutPath(found)
            },
            InlineExprHeaders: precompiledInfo.InlineExprHeaders,
            ReadInlineExprsChunk: (index) => precompiledInfo.InlineExprChunks[index],
        }
        for (const name of userFiles) {
            asked.length = 0
            const apiName = name.slice(0, name.lastIndexOf("/") + 1) + "Api.fs"
            const manager = ctx.__FABLE_STANDALONE__.init()
            const checker = manager.CreateChecker(references, readAllBytes, [])
            const results = manager.ParseAndCheckProject(checker, "test.fsproj", [apiName, inlineFile(name), name], [api, inline, main], hostInfo)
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
            check(`MakeImportPath for ${name}, ${label}`, received.sort(), [...expected, ...libraryImports, "react", "./Api.fs", "./x.css"])
            // The argument of TryGetOutPath must be a key of Files, also for an import of a package, a css file or fable-library
            const notKeys = asked.filter((file) => !precompiledInfo.Files.some((f) => f.Path === file))
            if (notKeys.length) failures.push(`TryGetOutPath for ${name}, ${label}: got ${notKeys.join(", ")}, which are not keys of Files`)
            console.log(`  TryGetOutPath for ${name}, ${label}: ${[...new Set(asked)].join(", ")}`)
        }
    }
}

// A reference that the host cannot read must be named in the error.
{
    const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
    const references = assemblies.map((f) => f.slice(0, -4)).concat("Ghost.Lib")
    const cases = [
        ["undefined", undefined, "returned nothing"],
        ["null", null, "returned nothing"],
        ["empty array", new Uint8Array(0), "returned nothing"],
        ["one byte", new Uint8Array([0x4d]), "not an assembly"],
        ["not an assembly", new TextEncoder().encode("<!DOCTYPE html><title>404 Not Found</title>"), "not an assembly"],
    ]
    for (const [label, ghost, expected] of cases) {
        const manager = ctx.__FABLE_STANDALONE__.init()
        const readAllBytes = (name) =>
            assemblies.includes(name) ? new Uint8Array(fs.readFileSync(path.join(libDir, name))) : ghost
        let message = "no error"
        try {
            const checker = manager.CreateChecker(references, readAllBytes, [])
            manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], ["module Test\nlet x = 1"])
        } catch (e) {
            message = e?.message ?? String(e)
        }
        if (!message.includes("Ghost.Lib.dll") || !message.includes("readAllBytes") || !message.includes(expected)) {
            failures.push(`an unreadable reference (${label}) should be named in the error: ${message}`)
        }
        console.log(`  unreadable reference (${label}): ${message}`)
    }
}

// The F# options go to CreateChecker only, and --optimize+ does not change the code.
{
    const source = ["module Test", "let sum (xs: int list) =", "    let mutable s = 0", "    for x in xs do s <- s + x", "    s"].join("\n")
    const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
    const references = assemblies.map((f) => f.slice(0, -4))
    const readAllBytes = (name) => new Uint8Array(fs.readFileSync(path.join(libDir, name)))
    const manager = ctx.__FABLE_STANDALONE__.init()
    const astOf = (otherOptions) => {
        const checker = manager.CreateChecker(references, readAllBytes, otherOptions)
        const results = manager.ParseAndCheckProject(checker, "test.fsproj", ["test.fs"], [source])
        return JSON.stringify(manager.CompileToTargetAst("fable-library", results, "test.fs", undefined, "javascript").ast)
    }
    const sameAst = astOf(["--optimize+"]) === astOf([])
    if (!sameAst) failures.push("--optimize+ in the options of the checker changed the code")
    console.log(`  checker options: --optimize+ gives the same code: ${sameAst}`)

    const checker = manager.CreateChecker(references, readAllBytes, [])
    const oldCalls = [
        ["ParseAndCheckProject", (options) => manager.ParseAndCheckProject(checker, "test.fsproj", ["test.fs"], [source], options)],
        ["ParseAndCheckFileInProject", (options) => manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], [source], options)],
    ]
    for (const [name, call] of oldCalls) {
        for (const options of [[], ["--define:DEBUG"]]) {
            let message = "no error"
            try {
                call(options)
            } catch (e) {
                message = e?.message ?? String(e)
            }
            if (message !== `${name} does not take F# options. Give them to CreateChecker.`) {
                failures.push(`${name} must reject an options array (${JSON.stringify(options)}): ${message}`)
            }
            console.log(`  ${name} with ${JSON.stringify(options)}: ${message}`)
        }
    }
}

// Defines: the standard Fable defines come from the compiler, and the options of the checker
// are the options that Fable reads.
{
    const defineNames = ["FABLE_STANDALONE", "FABLE_COMPILER", "FABLE_COMPILER_6", "FABLE_COMPILER_JAVASCRIPT", "FABLE_COMPILER_PYTHON", "CUSTOM"]
    const source = [
        "module Test",
        ...defineNames.flatMap((name) => [`#if ${name}`, `let mark${name} = "mark-${name}"`, "#endif"]),
        `let debug = if Fable.Core.Compiler.debugMode then "mark-debug" else "no-debug"`,
    ].join("\n")
    const marksOf = (text) => [...new Set([...text.matchAll(/mark-([A-Za-z0-9_]+)/g)].map((m) => m[1]))].sort().join(" ")
    const standard = "FABLE_COMPILER FABLE_COMPILER_6 FABLE_STANDALONE"
    const hostDefines = ["--define:FABLE_COMPILER", "--define:FABLE_COMPILER_6", "--define:FABLE_COMPILER_PYTHON", "--define:CUSTOM", "--define:DEBUG"]
    const expectMarks = (label, actual, expected) => {
        const wanted = expected.split(" ").sort().join(" ")
        if (actual !== wanted) failures.push(`defines (${label}): expected ${wanted}, got ${actual}`)
        console.log(`  defines (${label}): ${actual}`)
    }

    const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
    const references = assemblies.map((f) => f.slice(0, -4))
    const readAllBytes = (name) => new Uint8Array(fs.readFileSync(path.join(libDir, name)))
    const direct = (otherOptions, checkerLanguage, language) => {
        const manager = ctx.__FABLE_STANDALONE__.init()
        const checker = manager.CreateChecker(references, readAllBytes, otherOptions, checkerLanguage)
        const results = manager.ParseAndCheckFileInProject(checker, "test.fs", "test.fsproj", ["test.fs"], [source])
        // 'ast' is the field that Fable makes for the constructor argument of the result classes
        const { ast } = manager.CompileToTargetAst("fable-library", results, "test.fs", undefined, language)
        return { marks: marksOf(JSON.stringify(ast)), options: results.OtherFSharpOptions }
    }
    const attempt = (label, run) => {
        try {
            run()
        } catch (e) {
            failures.push(`defines (${label}): ${e?.message ?? e}`)
        }
    }

    attempt("direct, javascript", () =>
        expectMarks("direct, javascript", direct([], "javascript", "javascript").marks, `${standard} FABLE_COMPILER_JAVASCRIPT`))
    attempt("direct, no language", () =>
        expectMarks("direct, no language", direct([], undefined, "javascript").marks, standard))
    attempt("direct, host passes the defines", () => {
        const { marks, options } = direct(hostDefines, "python", "python")
        expectMarks("direct, host passes the defines", marks, `${standard} FABLE_COMPILER_PYTHON CUSTOM debug`)
        if (new Set(options).size !== options.length) failures.push(`defines: the options have duplicates: ${options.join(" ")}`)
    })

    let mismatch = "no error"
    try {
        direct([], "python", "javascript")
    } catch (e) {
        mismatch = e?.message ?? String(e)
    }
    if (!/python/i.test(mismatch) || !/javascript/i.test(mismatch)) {
        failures.push(`a checker for python must not compile to javascript: ${mismatch}`)
    }
    console.log(`  defines (direct, python checker to javascript): ${mismatch}`)

    const compile = async () => {
        post(["CompileCode", { Code: source }])
        const { Code: code, Language: language, Errors: errors, Stats: stats } = await answer("CompilationFinished")
        const hard = errors.filter((e) => e.Severity === "error")
        if (hard.length) failures.push(`defines (worker, ${language}): ${hard[0].Message}`)
        return { code, language, checker: stats.FCS_checker }
    }
    const changeOptions = (language, options) => post(["ChangeOptions", { Language: language, OtherFSharpOptions: options }])

    changeOptions("python", [])
    const python = await compile()
    expectMarks("worker, python", marksOf(python.code), `${standard} FABLE_COMPILER_PYTHON`)
    if (python.language !== "python") failures.push(`the answer should have the language python: ${python.language}`)

    const parse = async () => {
        post(["ParseCode", { Code: ["module Test", "#if FABLE_COMPILER_JAVASCRIPT", "let a: int = 1", "#else", "let a: int = notJavaScript", "#endif"].join("\n") }])
        const { Errors: errors } = await answer("ParsedCode")
        return errors.length
    }
    if (await parse() === 0) failures.push("ParseCode has the JavaScript define in Python")
    changeOptions("javascript", [])
    if (await parse() !== 0) failures.push("ParseCode does not have the JavaScript define after ChangeOptions")

    post(["CompileFiles", { Files: [{ Name: "Test.fs", Content: source }], FilesToEmit: [] }])
    const { Code: javascriptCode, Language: javascriptLanguage } = await answer("CompilationsFinished")
    expectMarks("worker, javascript", marksOf(javascriptCode.join("\n")), `${standard} FABLE_COMPILER_JAVASCRIPT`)
    if (javascriptLanguage !== "javascript") failures.push(`the answer should have the language javascript: ${javascriptLanguage}`)

    const workerOptions = ["--typedArrays", ...hostDefines]
    changeOptions("python", workerOptions)
    const host = await compile()
    expectMarks("worker, host passes the defines", marksOf(host.code), `${standard} FABLE_COMPILER_PYTHON CUSTOM debug`)
    if (host.checker === python.checker) failures.push("the worker did not make a new checker for new options")

    // The worker must keep its checker when the F# options and the language do not change.
    for (const [language, options] of [["python", workerOptions], ["Python", workerOptions], ["py", workerOptions], ["python", hostDefines]]) {
        changeOptions(language, options)
        const same = await compile()
        if (same.checker !== host.checker) failures.push(`the worker made a new checker for ${language} ${options.join(" ")}`)
    }

    for (const language of ["python", "javascript"]) {
        changeOptions(language, [])
        changeOptions("cobol", [])
        const { Message: unsupported } = await answer("CompilerCrashed")
        if (!unsupported.includes("Unsupported language: cobol")) failures.push(`unexpected error for an unsupported language: ${unsupported}`)
        const after = await compile()
        if (after.language !== language) failures.push(`an unsupported language changed ${language} to ${after.language}`)
    }

    post(["ParseFile", { File: "Test.fs", Files: [{ Name: "Test.fs", Content: "module Test\nlet a = 1" }] }])
    await answer("ParsedCode")
    changeOptions("python", [])
    post(["GetCompletions", { Id: "00000000-0000-0000-0000-000000000012", File: "Test.fs", Line: 2, Column: 50, LineText: "let a = 1" }])
    await answer("CompilerCrashed")
    post(["ParseFile", { File: "Missing.fs", Files: [{ Name: "Test.fs", Content: "module Test" }] }])
    await answer("CompilerCrashed")
    const afterFailure = await compile()
    if (afterFailure.language !== "python") failures.push(`a request that failed changed the language to ${afterFailure.language}`)
}

// The requests with an optional File use the file of ParseCode when File is absent or null.
{
    const useLine = "let two = single 1"
    const sinLine = "let s = sin"
    const id = "00000000-0000-0000-0000-000000000020"
    const at = { Id: id, Line: 3, Column: 13, LineText: useLine }
    const ask = async (request, fields, expected) => {
        post([request, fields])
        const found = await answer(expected)
        if (found.Id !== id) failures.push(`${request}: the answer has the Id ${found.Id}`)
        return found
    }
    post(["ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }])
    post(["ParseFile", { File: "Program.fs", Files: [{ Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine].join("\n") }] }])
    await answer("ParsedCode")
    post(["ParseCode", { Code: ["module Single", "let single (n: int) = n + 1", useLine, sinLine].join("\n") }])
    await answer("ParsedCode")

    for (const [label, file] of [["absent", {}], ["null", { File: null }]]) {
        const tooltip = signatureOf((await ask("GetTooltip", { ...at, ...file }, "FoundTooltip")).Tooltips)
        if (!tooltip.startsWith("val single:")) failures.push(`GetTooltip with File ${label}: ${tooltip}`)

        const { Location } = await ask("GetDeclarationLocation", { ...at, ...file }, "FoundDeclarationLocation")
        if (Location[0] !== "Found" || Location[1].FileName !== "test.fs" || Location[1].StartLine !== 2) {
            failures.push(`GetDeclarationLocation with File ${label}: ${JSON.stringify(Location)}`)
        }

        const { Uses } = await ask("GetSymbolUses", { ...at, ...file }, "FoundSymbolUses")
        if (Uses.length !== 2 || Uses.some((u) => u.Range.FileName !== "test.fs")) {
            failures.push(`GetSymbolUses with File ${label}: ${JSON.stringify(Uses)}`)
        }

        const completions = await ask("GetCompletions", { Id: id, Line: 4, Column: 11, LineText: sinLine, ...file }, "FoundCompletions")
        const single = completions.Items.findIndex((c) => c.FullName === "Single.single")
        if (single < 0) failures.push(`GetCompletions with File ${label}: no Single.single in ${completions.Items.length} items`)
        const description = await ask("GetCompletionDescription", { Id: id, Index: single }, "FoundCompletionDescription")
        if (!signatureOf(description.Tooltips).startsWith("val single:")) {
            failures.push(`GetCompletionDescription after GetCompletions with File ${label}: ${signatureOf(description.Tooltips)}`)
        }

        const { Items } = await ask("GetSemanticClassification", { Id: id, ...file }, "FoundSemanticClassification")
        if (!Items.some((c) => c.Type === "function" && c.Range.StartLine === 2 && c.Range.StartColumn === 4 && c.Range.EndColumn === 10)) {
            failures.push(`GetSemanticClassification with File ${label}: ${JSON.stringify(Items)}`)
        }
    }

    const inFile = { Id: id, File: "Program.fs", Line: 4, Column: 13, LineText: runLine }
    const tooltip = signatureOf((await ask("GetTooltip", inFile, "FoundTooltip")).Tooltips)
    if (!tooltip.startsWith("val greet:")) failures.push(`GetTooltip with File after ParseCode: ${tooltip}`)
    const { Location } = await ask("GetDeclarationLocation", inFile, "FoundDeclarationLocation")
    if (Location[0] !== "Found" || Location[1].FileName !== "Program.fs") failures.push(`GetDeclarationLocation with File after ParseCode: ${JSON.stringify(Location)}`)
    const { Uses } = await ask("GetSymbolUses", inFile, "FoundSymbolUses")
    if (Uses.length !== 2 || Uses.some((u) => u.Range.FileName !== "Program.fs")) failures.push(`GetSymbolUses with File after ParseCode: ${JSON.stringify(Uses)}`)
    const completions = await ask("GetCompletions", { Id: id, File: "Program.fs", Line: 4, Column: 16, LineText: runLine }, "FoundCompletions")
    if (!completions.Items.some((c) => c.FullName === "Demo.greet")) failures.push("GetCompletions with File after ParseCode: no Demo.greet")
    const { Items } = await ask("GetSemanticClassification", { Id: id, File: "Program.fs" }, "FoundSemanticClassification")
    if (!Items.some((c) => c.Type === "function" && c.Range.StartLine === 3 && c.Range.EndColumn === 9)) failures.push(`GetSemanticClassification with File after ParseCode: ${JSON.stringify(Items)}`)
    const unknown = await ask("GetTooltip", { ...at, File: "Unknown.fs" }, "FoundTooltip")
    if (unknown.Tooltips.length !== 0) failures.push(`GetTooltip with a File that is not parsed: ${JSON.stringify(unknown.Tooltips)}`)
    console.log("  requests with and without File checked")
}

// A request that the worker cannot decode gets no answer, and the console has the name of the incorrect field.
{
    const id = "00000000-0000-0000-0000-000000000030"
    const cases = [
        ["a Line that is not an integer", ["GetTooltip", { Id: id, Line: 3.5, Column: 13, LineText: "" }], "Line"],
        ["a Column that is not a number", ["GetTooltip", { Id: id, Line: 3, Column: "x", LineText: "" }], "Column"],
        ["ChangeOptions without options", ["ChangeOptions", { Language: "python" }], "OtherFSharpOptions"],
        ["a field that is absent", ["GetTooltip", { Id: id, Line: 3, Column: 13 }], "LineText"],
        ["positional fields", ["CompileCode", "module Test"], "an object"],
        ["an unknown request", ["GetTooltipForFile", { Id: id }], "GetTooltipForFile"],
    ]
    for (const [label, request, expected] of cases) {
        consoleErrors.length = 0
        post(request)
        await new Promise((r) => setTimeout(r, 200))
        const logged = consoleErrors.join("\n")
        if (!logged.includes("Cannot decode") || !logged.includes(expected)) failures.push(`${label} should be logged with ${expected}: ${logged}`)
        if (answers.length) failures.push(`${label} should get no answer: ${answers.splice(0).join(", ")}`)
        console.log(`  undecodable request (${label}): ${logged.split("\n").slice(0, 2).join(" ").slice(0, 160)}`)
    }
    post(["CompileCode", { Code: "module Test\nlet a = 1", NotAField: 1 }])
    const { Errors } = await answer("CompilationFinished")
    if (Errors.length) failures.push(`a request with an unknown key failed: ${Errors[0].Message}`)
}

// A second worker gets only the required fields of each request.
{
    const minimal = startWorker()
    const next = (expected) => answer(expected, minimal.answers)
    const source = ["module Test", "#if FABLE_COMPILER_PYTHON", `let mark = "mark-python"`, "#endif", "#if FOO", "let hidden = 1", "#endif"].join("\n")
    const files = [{ Name: "A.fs", Content: "module A\nlet a = 1" }, { Name: "B.fs", Content: "module B\nlet b = A.a" }]
    try {
        minimal.post(["CreateChecker", { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }])
        const { Version } = await next("Loaded")
        if (Version !== ctx.__FABLE_STANDALONE__.init().Version) failures.push(`Loaded has the version ${Version}`)

        minimal.post(["CompileFiles", { Files: files }])
        const all = await next("CompilationsFinished")
        if (all.Code.length !== 2 || all.Language !== "javascript" || all.Errors.length) {
            failures.push(`CompileFiles without FilesToEmit: ${all.Code.length} modules, ${all.Language}, ${all.Errors.length} errors`)
        }
        for (const [label, filesToEmit] of [["null", null], ["empty", []]]) {
            minimal.post(["CompileFiles", { Files: files, FilesToEmit: filesToEmit }])
            const same = await next("CompilationsFinished")
            if (JSON.stringify(same.Code) !== JSON.stringify(all.Code)) failures.push(`CompileFiles with FilesToEmit ${label} did not give all the files`)
        }
        minimal.post(["CompileFiles", { Files: files, FilesToEmit: ["B.fs"] }])
        const one = await next("CompilationsFinished")
        if (one.Code.length !== 1 || one.Code[0] !== all.Code[1]) failures.push("CompileFiles with FilesToEmit B.fs did not give B.fs only")

        minimal.post(["ChangeOptions", { Language: "python", OtherFSharpOptions: ["--define:FOO"] }])
        minimal.post(["ChangeOptions", { Language: "python", OtherFSharpOptions: [] }])
        minimal.post(["CompileCode", { Code: source }])
        const python = await next("CompilationFinished")
        if (python.Language !== "python" || !python.Code.includes("mark-python") || python.Code.includes("hidden")) {
            failures.push(`ChangeOptions with empty OtherFSharpOptions: ${python.Language}, ${python.Code}`)
        }

        minimal.post(["Tokenize", { Id: "00000000-0000-0000-0000-000000000040", Source: source }])
        const withoutDefines = await next("Tokenized")
        minimal.post(["Tokenize", { Id: "00000000-0000-0000-0000-000000000041", Source: source, Defines: ["FOO"] }])
        const withDefines = await next("Tokenized")
        if (!withoutDefines.Lines[5]?.every((t) => t.Color === "inactiveCode")) failures.push("Tokenize without Defines: the code under #if FOO should be inactive")
        if (withDefines.Lines[5]?.[0]?.Color !== "keyword") failures.push("Tokenize with Defines: the code under #if FOO should be active")
        if (withDefines.Id !== "00000000-0000-0000-0000-000000000041") failures.push(`Tokenized has the Id ${withDefines.Id}`)
        console.log("  requests with only the required fields checked")
    } catch (e) {
        failures.push(`requests with only the required fields: ${e?.message ?? e}`)
    }
}

if (failures.length) {
    console.error("\nFAILED")
    for (const f of failures) console.error(`  - ${f}`)
    process.exit(1)
}
console.log("\nOK")
