// Drives dist/worker.min.js from Node, over the same Thoth-encoded messages a browser sends.
//
//   node run.mjs                      compile the fixture, check stack headroom
//   node run.mjs --files 12           more files
//   node run.mjs --dist <path>        a different build (e.g. an unpacked npm tarball)
//   node run.mjs --precompiled <dir>  also reference the 'fable precompile' output in <dir>
//   node run.mjs --answer-limit 5000  fail when an answer does not come in 5 seconds
//   node --stack-size=300 run.mjs     a browser worker gets roughly 700-810 of these

import fs from "node:fs"
import path from "node:path"
import v8 from "node:v8"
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
        InlineExprChunkUrls: info.InlineExprHeaders.map((_, i) => `file:///precompiled/inline_exprs/inline_exprs_${i}.browser.json`),
    }
})()

for (const [what, where] of [["worker", path.join(dist, "worker.min.js")], ["assemblies", libDir]]) {
    if (!fs.existsSync(where)) {
        console.error(`No ${what} at ${where}. Run './build.sh standalone' first, or pass --dist.`)
        process.exit(1)
    }
}

const headroom = []
const requestHeadroom = []
const consoleErrors = []

// URLs that the name of the file does not resolve, with the path of a file or the bytes of the response
const routes = new Map()
// Milliseconds before the response of a URL
const delays = new Map()

const startWorker = () => {
    let onMessage = null
    const answers = []
    const fetched = []
    const served = []
    const jsonParses = new Map()
    const ctx = {
        console: { ...console, error: (...args) => { consoleErrors.push(args.map(String).join(" ")); console.error(...args) } },
        setTimeout, clearTimeout, setInterval, clearInterval, queueMicrotask,
        performance, crypto, TextDecoder, TextEncoder,
        addEventListener: (kind, fn) => { if (kind === "message") onMessage = fn },
        postMessage: (msg) => answers.push(msg),
        importScripts: (p) => vm.runInContext(fs.readFileSync(path.join(dist, p), "utf8"), ctx, { filename: p }),
        fetch: async (url) => {
            fetched.push(url)
            const file = routes.get(url) ?? [libDir, precompiledModules, precompiledModules && path.join(precompiledModules, "inline_exprs")]
                .filter(Boolean)
                .map((dir) => path.join(dir, path.basename(url).replace(/\.txt$/, "")))
                .find((candidate) => fs.existsSync(candidate))
            if (url.includes("Offline.Lib")) throw new TypeError("fetch failed")
            if (url.includes("Html.Lib")) return { ok: true, arrayBuffer: async () => new TextEncoder().encode("<!DOCTYPE html>").buffer }
            if (!file) return { ok: false, status: 404, statusText: "Not Found" }
            if (delays.has(url)) await new Promise((r) => setTimeout(r, delays.get(url)))
            served.push(url)
            const b = Buffer.isBuffer(file) ? file : fs.readFileSync(file)
            return { ok: true, arrayBuffer: async () => b.buffer.slice(b.byteOffset, b.byteOffset + b.byteLength), text: async () => b.toString("utf8") }
        },
        reportHeadroom: (frames) => headroom.push(frames),
        reportRequestHeadroom: (frames) => requestHeadroom.push(frames),
        reportJsonParse: (text) => jsonParses.set(text, (jsonParses.get(text) ?? 0) + 1),
    }
    ctx.self = ctx
    ctx.globalThis = ctx
    vm.createContext(ctx)
    vm.runInContext(`
        JSON.parse = ((parse) => function (text, ...rest) {
            reportJsonParse(text)
            return parse.call(this, text, ...rest)
        })(JSON.parse)
    `, ctx)
    vm.runInContext(fs.readFileSync(path.join(dist, "worker.min.js"), "utf8"), ctx, { filename: "worker.min.js" })
    const postRaw = (data) => onMessage({ data })
    return { ctx, answers, fetched, served, jsonParses, postRaw, post: (request) => postRaw(JSON.stringify(request)) }
}

const main = startWorker()
const { ctx, answers, post, jsonParses } = main

// init() is called lazily on CreateChecker, so wrapping it here catches every compile
vm.runInContext(`
    __FABLE_STANDALONE__.init = ((init) => () => {
        const manager = init()
        const probed = (name, report) => {
            const original = manager[name].bind(manager)
            manager[name] = function (...args) {
                let frames = 0
                const down = () => { frames++; down() }
                try { down() } catch { }
                report(frames)
                return original(...args)
            }
        }
        probed("CompileToTargetAst", reportHeadroom)
        probed("Tokenize", reportRequestHeadroom)
        return manager
    })(__FABLE_STANDALONE__.init)
`, ctx)

const answerLimit = Number(arg("answer-limit", "120000"))
const failures = []
const checkedKinds = new Set()
let lastId = 0

async function answer(expected, from = answers) {
    const deadline = Date.now() + answerLimit
    while (!from.length) {
        if (Date.now() > deadline) throw new Error(`no ${expected} answer after ${answerLimit} ms`)
        await new Promise((r) => setTimeout(r, 0))
    }
    const [kind, fields] = [].concat(JSON.parse(from.shift()))
    if (kind !== expected) throw new Error(`expected ${expected}, got ${kind}: ${JSON.stringify(fields).slice(0, 600)}`)
    return fields
}

async function ask(request, fields, expected, worker = main) {
    const Id = ++lastId
    worker.post([request, { Id, ...fields }])
    const found = await answer(expected, worker.answers)
    if (found.Id !== Id) failures.push(`${request} ${Id}: the ${expected} answer has the Id ${found.Id}`)
    checkedKinds.add(expected)
    return found
}

async function burst(send, count, worker = main) {
    const received = []
    const take = () => {
        while (worker.answers.length) {
            const [kind, fields] = [].concat(JSON.parse(worker.answers.shift()))
            received.push(`${kind}#${fields?.Id ?? null}`)
        }
    }
    send()
    const deadline = Date.now() + answerLimit
    while (Date.now() < deadline && received.length < count) {
        take()
        await new Promise((r) => setTimeout(r, 10))
    }
    // An answer that must not come has the time to come
    await new Promise((r) => setTimeout(r, 1000))
    take()
    return received.join(", ")
}

const expectAnswers = (label, actual, expected) => {
    if (actual !== expected.join(", ")) failures.push(`${label}: expected ${expected.join(", ")}, got ${actual || "no answer"}`)
    console.log(`${label}: ${actual || "no answer"}`)
}

const extraRefs = (...names) => names.map((Name) => ({ Name }))

// Loads that fetch all the assemblies, but the checker cannot import them
const domUrl = "https://cdn.example/packages/dom.bin?v=1"
const truncatedUrl = "https://cdn.example/packages/truncated.bin"
routes.set(domUrl, path.join(libDir, "Browser.Dom.dll"))
routes.set(truncatedUrl, fs.readFileSync(path.join(libDir, "Browser.Dom.dll")).subarray(0, 3000))
const badLoads = [
    ["a truncated assembly", { ExtraRefs: [{ Name: "Browser.Dom", Url: truncatedUrl }] }, "Cannot import the assemblies"],
    ["another assembly at the Url of FSharp.Core", { ExtraRefs: [{ Name: "FSharp.Core", Url: domUrl }] }, "Cannot import the assemblies"],
    ["a Name with .dll", { ExtraRefs: [{ Name: "Browser.Dom.dll", Url: domUrl }] }, "Browser.Dom.dll"],
    ["a reference in the options", { OtherFSharpOptions: ["-r:nope.dll"] }, "nope.dll"],
]

const exitOnFailure = () => {
    if (!failures.length) return
    console.error("\nFAILED")
    for (const f of failures) console.error(`  - ${f}`)
    process.exit(1)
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

{
    const Id = ++lastId
    expectAnswers("request before CreateChecker", await burst(() => {
        post(["ParseCode", { Id, Code: "module Test" }])
        post(["ParseCode", { Code: "module Test" }])
    }, 2), [`InvalidRequest#${Id}`, "InvalidRequest#null"])
}

// A checker that cannot load must answer LoadFailed with a message that names the cause.
{
    const fableVersion = ctx.__FABLE_STANDALONE__.init().Version
    const precompiledBy = (version) => ({ CompilerVersion: version, Files: [], InlineExprHeaders: [], InlineExprChunkUrls: [] })
    const withChunk = (url) => ({ ...precompiledBy(fableVersion), InlineExprHeaders: ["a"], InlineExprChunkUrls: [url] })
    const missingChunk = "file:///precompiled/inline_exprs/inline_exprs_404.browser.json"
    const offlineChunk = "file:///Offline.Lib/inline_exprs/inline_exprs_0.browser.json"
    const htmlChunk = "file:///precompiled/inline_exprs/inline_exprs_html.browser.json"
    routes.set(htmlChunk, Buffer.from("<!DOCTYPE html><title>App</title>"))
    const truncatedChunk = "file:///precompiled/inline_exprs/inline_exprs_truncated.browser.json"
    routes.set(truncatedChunk, Buffer.from('[["Library_twice",{"Args":[{"Name":"value","Type":"Int32"'))
    const objectChunk = "file:///precompiled/inline_exprs/inline_exprs_object.browser.json"
    routes.set(objectChunk, Buffer.from('{"Library_twice":{"Args":[]}}'))
    // precompiled_info.json has an object here, the worker takes an array
    const rawFiles = Object.fromEntries(Array.from({ length: 40 }, (_, i) => [`/lib/File${i}.fs`, { RootModule: `File${i}` }]))
    const cases = [
        ["version mismatch", "LoadFailed", [], precompiledBy("0.0.1"), ["v0.0.1", `v${fableVersion}`]],
        ["HTTP error", "LoadFailed", ["Ghost.Lib"], null, ["Ghost.Lib.dll", "file:///assemblies/Ghost.Lib.dll", "404 Not Found"]],
        ["network error", "LoadFailed", ["Offline.Lib"], null, ["Offline.Lib.dll", "file:///assemblies/Offline.Lib.dll", "fetch failed"]],
        ["not an assembly", "LoadFailed", ["Html.Lib"], null, ["Html.Lib.dll", "file:///assemblies/Html.Lib.dll", "not an assembly"]],
        ["unsupported language", "LoadFailed", [], null, ["cobol"], "cobol"],
        ["URL suffix", "LoadFailed", [], null, [".dll.gone: 404 Not Found"], "javascript", { RefsExtraSuffix: ".gone" }],
        ["URL with slashes at the end", "LoadFailed", ["Ghost.Lib"], null, ["file:///assemblies/Ghost.Lib.dll: 404 Not Found"], "javascript", { RefsDirUrl: "file:///assemblies//" }],
        ["inline expressions, HTTP error", "LoadFailed", [], withChunk(missingChunk), ["inline expressions", missingChunk, "404 Not Found"]],
        ["inline expressions, network error", "LoadFailed", [], withChunk(offlineChunk), ["inline expressions", offlineChunk, "fetch failed"]],
        ["inline expressions, HTML response", "LoadFailed", [], withChunk(htmlChunk), ["inline expressions", htmlChunk, "not a file of inline expressions"]],
        ["inline expressions, truncated file", "LoadFailed", [], withChunk(truncatedChunk), ["inline expressions", truncatedChunk, "not a file of inline expressions", "JSON"]],
        ["inline expressions, JSON that is not an array", "LoadFailed", [], withChunk(objectChunk), ["inline expressions", objectChunk, "not an array"]],
        ["inline expressions, fewer URLs than headers", "LoadFailed", [], { ...withChunk(missingChunk), InlineExprHeaders: ["a", "b"] }, ["1 InlineExprChunkUrls", "2 InlineExprHeaders"]],
        ["inline expressions, URLs without headers", "LoadFailed", [], { ...withChunk(missingChunk), InlineExprHeaders: [] }, ["1 InlineExprChunkUrls", "0 InlineExprHeaders"]],
        ...badLoads.map(([label, fields, expected]) => [label, "LoadFailed", [], null, ["Cannot import the assemblies", expected], "javascript", fields]),
        ["contents of the inline expressions", "InvalidRequest", [], { CompilerVersion: fableVersion, Files: [], InlineExprHeaders: [], InlineExprChunks: [] }, ["Cannot decode the request", "InlineExprChunkUrls"]],
        ["malformed PrecompiledInfo", "InvalidRequest", [], { ...precompiledBy(fableVersion), Files: rawFiles }, ["Cannot decode the request", "PrecompiledInfo", "Files"]],
    ]
    for (const [label, kind, refs, info, expected, language = "javascript", urls = {}] of cases) {
        consoleErrors.length = 0
        const { Message: message } = await ask("CreateChecker", {
            RefsDirUrl: "file:///assemblies",
            Language: language,
            ExtraRefs: extraRefs(...refs),
            RefsExtraSuffix: null,
            OtherFSharpOptions: [],
            PrecompiledInfo: info,
            ...urls,
        }, kind)
        const logged = consoleErrors.join("\n")
        if (kind === "LoadFailed" && (!logged.includes("Cannot create F# checker") || !logged.includes(expected[0]))) {
            failures.push(`a load failure (${label}) should be logged with ${expected[0]}: ${logged}`)
        }
        if (!expected.every((part) => message.includes(part)) || message.length > 1000) {
            failures.push(`a load failure (${label}) should give a message with ${expected.join(", ")}: ${message}`)
        }
        console.log(`load failure (${label}): ${message.split("\n")[0]}`)
    }
}

// A CreateChecker request that the worker cannot decode gets InvalidRequest, also during a load.
{
    const undecodable = (Id) => ["CreateChecker", { Id, RefsDirUrl: "file:///assemblies" }]
    const id = ++lastId
    lastId += 10

    expectAnswers("undecodable CreateChecker during a load that fails", await burst(() => {
        post(["CreateChecker", { Id: id, RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [], ExtraRefs: extraRefs("Ghost.Lib") }])
        post(undecodable(id + 1))
    }, 2), [`LoadFailed#${id}`, `InvalidRequest#${id + 1}`])

    expectAnswers("undecodable CreateChecker during a load that succeeds", await burst(() => {
        post(["CreateChecker", {
            Id: id + 2,
            RefsDirUrl: "file:///assemblies",
            Language: "TypeScript",
            ExtraRefs: precompiledInfo ? extraRefs("Fable.Precompiled") : [],
            OtherFSharpOptions: ["--define:FROM_CREATE_CHECKER"],
            PrecompiledInfo: precompiledInfo,
        }])
        post(undecodable(id + 3))
    }, 2), [`Loaded#${id + 2}`, `InvalidRequest#${id + 3}`])
    // The checks below need the loaded worker
    exitOnFailure()

    expectAnswers("undecodable CreateChecker after Loaded", await burst(() => post(undecodable(id + 4)), 1), [`InvalidRequest#${id + 4}`])
}
console.log(`checker ready (${fs.readdirSync(libDir).filter((f) => f.endsWith(".dll")).length} assemblies)`)

{
    const source = ["module Test", "#if FABLE_COMPILER_TYPESCRIPT && FROM_CREATE_CHECKER", `let mark = "mark"`, "#endif"].join("\n")
    const marked = async () => {
        const { Code, Language } = await ask("CompileCode", { Code: source }, "CodeCompiled")
        return [Code.includes("mark"), Language].join(" ")
    }
    const created = await marked()
    if (created !== "true TypeScript") failures.push(`the options of CreateChecker are not used: ${created}`)
    await ask("ChangeOptions", { Language: "ts", OtherFSharpOptions: [] }, "OptionsChanged")
    const changed = await marked()
    if (changed !== "false ts") failures.push(`new options with the same language are not used: ${changed}`)
    await ask("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }, "OptionsChanged")
}

console.log(`CompileFiles: ${fixture.length} files, ${sizeKb} KB`)
const started = Date.now()
const { Code: modules, Diagnostics: errors, Stats: stats } = await ask("CompileFiles", { Files: fixture, FilesToEmit: [] }, "FilesCompiled")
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
const { Code: subset, Diagnostics: subsetErrors, Stats: subsetStats } = await ask("CompileFiles", { Files: fixture, FilesToEmit: [last] }, "FilesCompiled")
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
await ask("ChangeOptions", { Language: "beam", OtherFSharpOptions: [] }, "OptionsChanged")
const { Code: beamModules, Diagnostics: beamErrors } = await ask("CompileFiles", { Files: [{ Name: "Program.fs", Content: `module Demo\nlet ${longFunction} () = 42` }], FilesToEmit: null }, "FilesCompiled")
const beamHard = (beamErrors ?? []).filter((e) => e.Severity === "error")
if (beamHard.length) failures.push(`BEAM example failed: ${beamHard[0].Message}`)
const beamCode = beamModules.join("\n")
if (!/longx+_[0-9a-f]{8}\(/.test(beamCode)) {
    failures.push("standalone BEAM example did not use the existing 32-bit hash")
}

// A collision in a state key must be diagnosed even if the unprefixed names remain distinct.
const mutablePrefix = "a".repeat(220)
const { Diagnostics: collisionErrors } = await ask("CompileFiles", { Files: [{ Name: "Program.fs", Content: [
    "module Demo",
    `let mutable ${mutablePrefix}a2 = 1`,
    `let mutable ${mutablePrefix}cp = 2`,
    `let read () = ${mutablePrefix}a2, ${mutablePrefix}cp`,
].join("\n") }], FilesToEmit: null }, "FilesCompiled")
if (!(collisionErrors ?? []).some((e) => e.Severity === "error" && e.Message.includes("share Erlang state key"))) {
    failures.push("standalone BEAM did not diagnose colliding mutable state keys")
}
console.log("  BEAM example hashing and state-key diagnostics checked")

for (const language of ["Python", "python", "py"]) {
    await ask("ChangeOptions", { Language: language, OtherFSharpOptions: [] }, "OptionsChanged")
    const { Code: code } = await ask("CompileCode", { Code: "module Test\nlet total = List.sum [ 1; 2 ]" }, "CodeCompiled")
    const modules = [...code.matchAll(/^from (\S+) import/gm)].map((m) => m[1])
    if (!modules.includes("fable_library_py.list") || modules.some((m) => /[^\w.]/.test(m))) {
        failures.push(`incorrect imports for the language ${language}: ${modules.join(", ")}`)
    }
    console.log(`  ${language} imports: ${modules.join(", ")}`)
}

if (precompiledInfo) {
    const chunk = fs.readFileSync(path.join(precompiledModules, "inline_exprs", path.basename(precompiledInfo.InlineExprChunkUrls[0])), "utf8")
    const compileWithWorker = async (name, content, language) => {
        await ask("ChangeOptions", { Language: language, OtherFSharpOptions: [] }, "OptionsChanged")
        const { Code: [code], Diagnostics: compileErrors } = await ask("CompileFiles", { Files: [{ Name: name, Content: content }], FilesToEmit: [] }, "FilesCompiled")
        const hardErrors = (compileErrors ?? []).filter((e) => e.Severity === "error")
        if (hardErrors.length) failures.push(`precompiled example ${name} (${language}) failed: ${hardErrors[0].Message}`)
        return code ?? ""
    }
    // CreateChecker parses each chunk once to check it
    const parsesAtLoad = jsonParses.get(chunk) ?? 0
    const parsedOnce = ["module App", `let parsed = Library.parse "1"`].join("\n")
    const parsedTwice = ["module Other", `let total = Library.parse "2" + Library.parse "3"`].join("\n")
    const appCode = await compileWithWorker("App.fs", parsedOnce, "javascript")
    const otherCode = await compileWithWorker("Other.fs", parsedTwice, "javascript")
    const typescriptCode = await compileWithWorker("App.fs", parsedOnce, "typescript")
    if (await compileWithWorker("App.fs", parsedOnce, "javascript") !== appCode) failures.push("compiling the precompiled example again gave different code")
    if ((appCode.match(/tryParse\(/g) ?? []).length !== 1) failures.push(`expected one inlined call in App.fs: ${appCode}`)
    if ((otherCode.match(/tryParse\(/g) ?? []).length !== 2) failures.push(`expected two inlined calls in Other.fs: ${otherCode}`)
    if (!typescriptCode.includes("parsed: int32")) failures.push(`expected TypeScript code for the precompiled example: ${typescriptCode}`)
    const workerParses = (jsonParses.get(chunk) ?? 0) - parsesAtLoad
    if (workerParses !== 1) {
        failures.push(`the worker should parse a chunk of inline expressions once, it parsed it ${workerParses} times in 4 compilations`)
    }
    console.log(`  precompiled inline expressions: the worker parsed the chunk ${workerParses} time(s) in 4 compilations`)

    const manager = ctx.__FABLE_STANDALONE__.init()
    const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
    const references = assemblies.map((f) => f.slice(0, -4)).concat("Fable.Precompiled")
    const readAllBytes = (name) =>
        new Uint8Array(fs.readFileSync(path.join(assemblies.includes(name) ? libDir : precompiledModules, name)))
    const checker = manager.CreateChecker(references, readAllBytes, [])
    const rootModules = new Map(precompiledInfo.Files.map((f) => [f.Path, f.RootModule]))
    let texts = 0
    const original = () => chunk + " ".repeat(++texts)
    const changed = () => original().replaceAll('["Int32",0]', '["Int32",7]')
    const library = (chunks, headers = precompiledInfo.InlineExprHeaders) => {
        const info = {
            reads: 0,
            DllPath: "Fable.Precompiled.dll",
            TryGetRootModule: (file) => rootModules.get(file),
            TryGetOutPath: () => undefined,
            InlineExprHeaders: headers,
            ReadInlineExprsChunk: (index) => { info.reads++; return chunks[index] },
        }
        return info
    }
    let edits = 0
    const compile = (info, language = "javascript", body = `let parsed = Library.parse "1"`) => {
        const source = ["module App", body, `let edit${String(edits++).padStart(4, "0")} = 0`].join("\n")
        const results = manager.ParseAndCheckFileInProject(checker, "App.fs", "app.fsproj", ["App.fs"], [source], info)
        const hardErrors = results.Errors.filter((e) => e.Severity === "error")
        if (hardErrors.length) return `check error: ${hardErrors[0].Message}`
        const result = manager.CompileToTargetAst("fable-library", results, "App.fs", undefined, language)
        if (result.FableErrors.length) return `error: ${result.FableErrors[0].Message.split("\n    at ")[0]}`
        return JSON.stringify(result.ast).replaceAll(/edit\d+/g, "edit")
    }
    const expect = (label, ok, detail = "") => {
        if (!ok) failures.push(`precompiled inline expressions, ${label}${detail && ": " + detail}`)
    }
    const parses = (text) => jsonParses.get(text) ?? 0
    const readError = "Cannot read the precompiled library's inline expressions (chunk 0): "

    const firstText = original()
    const first = library([firstText])
    const expected = compile(first)
    expect("the example must compile", expected.includes("tryParse"), expected.slice(0, 300))
    expect("a compilation after a new check must give the same code", compile(first) === expected)
    expect("a chunk must be parsed once for an IPrecompiledInfo object", parses(firstText) === 1, `${parses(firstText)} times`)
    expect("a compilation must read a chunk once", first.reads === 2, `${first.reads} reads in 2 compilations`)

    const typescript = compile(first, "typescript")
    const readsBefore = first.reads
    const twice = compile(first, "javascript", `let total = Library.parse "2" + Library.parse "3"`)
    expect("a compilation with two inlined calls must read a chunk once", first.reads === readsBefore + 1, `${first.reads - readsBefore} reads`)
    expect("another language and another file must compile", !typescript.includes("error") && !twice.includes("error"), `${typescript.slice(0, 200)} ${twice.slice(0, 200)}`)
    expect("a decoded inline expression must stay the same", compile(first) === expected && compile(library([original()])) === expected)
    expect("another language and another file must use the parsed chunk", parses(firstText) === 1, `${parses(firstText)} times`)

    const secondText = changed()
    const second = library([secondText])
    const expectedChanged = compile(second)
    expect("a new library must give new code", expectedChanged.includes("tryParse") && expectedChanged !== expected, expectedChanged.slice(0, 300))
    expect("two libraries must not mix", compile(first) === expected && compile(second) === expectedChanged && compile(first) === expected)
    expect("each library must be parsed once", parses(firstText) === 1 && parses(secondText) === 1, `${parses(firstText)} and ${parses(secondText)} times`)

    const chunks = [original()]
    const replaced = library(chunks)
    const beforeChange = compile(replaced)
    expect("a library before its change", beforeChange === expected, beforeChange.slice(0, 600))
    chunks[0] = changed()
    expect("a library changed in the same IPrecompiledInfo object must give new code", compile(replaced) === expectedChanged)
    chunks[0] = original()
    expect("a library changed back must give the first code", compile(replaced) === expected)

    const unstable = ["[[\"Library_parse\","]
    const recovered = library(unstable)
    const syntaxError = compile(recovered)
    expect("a chunk that is not JSON must give an error", syntaxError.startsWith(`error: ${readError}Given an invalid JSON: `), syntaxError)
    expect("a chunk that is not JSON must give the error again", compile(recovered) === syntaxError)
    unstable[0] = original()
    expect("a chunk that the host can read later must compile", compile(recovered) === expected)
    unstable[0] = "{}"
    const shapeError = compile(recovered)
    expect("a chunk that is not an array must give an error", shapeError.startsWith(`error: ${readError}Error at: \`$\``), shapeError)
    unstable[0] = `[["Library_parse",{"Args":5}],["Library_zzz",5]]`
    const memberError = compile(recovered)
    expect("an inline expression that cannot be decoded must give an error", memberError.startsWith(`error: ${readError}Error at: \`$.[0].[1]`), memberError)
    expect("an inline expression that cannot be decoded must give the error again", compile(recovered) === memberError)
    unstable[0] = original()
    expect("a chunk that the host can read again must compile", compile(recovered) === expected)

    const missing = "error: Cannot find the body of inline member 'Library_parse' while compiling App.fs."
    const missingOf = (info) => { const message = compile(info); return message.startsWith(missing) ? "" : message }
    expect("a library with no headers", !missingOf(library([original()], [])), missingOf(library([original()], [])))
    expect("a chunk without the member", !missingOf(library(["[]"])), missingOf(library(["[]"])))
    expect("a header after the member", !missingOf(library([original()], ["Library_zzz"])), missingOf(library([original()], ["Library_zzz"])))
    console.log(`  precompiled inline expressions: the manager parsed the chunk of one library ${parses(firstText)} time(s)`)
}

// Tooltips: FCS tagged text already carries its own spaces and punctuation, so the joined text must
// not gain any, and the tags and the XML doc must come through separately.
const greetLine = `let greet (name: string) = sprintf "Hello %s" name`
const runLine = `let run () = greet "world"`
const absLine = `let abs = System.Math.Abs(-1)`
const greLine = `let g = gre`
const genericLine = `let addOne (x: 'a) = x + 1`
const undefinedLine = `let bad = undefinedThing`
const { Diagnostics: parsedErrors } = await ask("ParseFile", { File: "Program.fs", Files: [{ Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine, absLine, greLine, genericLine, undefinedLine].join("\n") }] }, "ParsedCode")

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
const { Tooltips: sprintfTooltip } = await ask("GetTooltip", { File: "Program.fs", Line: 3, Column: 34, LineText: greetLine }, "FoundTooltip")
const sprintfSignature = signatureOf(sprintfTooltip)
if (!sprintfSignature.includes("Printf.StringFormat<")) failures.push(`tooltip has stray spaces: ${sprintfSignature}`)
console.log(`  tooltip: ${sprintfSignature}`)

const { Tooltips: greetTooltip } = await ask("GetTooltip", { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }, "FoundTooltip")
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
const declarationOf = async (line, col, lineText) => {
    const { Location } = await ask("GetDeclarationLocation", { File: "Program.fs", Line: line, Column: col, LineText: lineText }, "FoundDeclarationLocation")
    return Location
}
const greetDecl = await declarationOf(4, 13, runLine)
const sprintfDecl = await declarationOf(3, 34, greetLine)
const absDecl = await declarationOf(5, 22, absLine)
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
const { Uses: greetUses } = await ask("GetSymbolUses", { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }, "FoundSymbolUses")
const usesText = greetUses.map((u) => `${u.Range.FileName}:${u.Range.StartLine}:${u.Range.StartColumn}-${u.Range.EndColumn}${u.IsDefinition ? " (definition)" : ""}`)
const definitions = greetUses.filter((u) => u.IsDefinition)
if (greetUses.length !== 2 || definitions.length !== 1 || definitions[0].Range.StartLine !== 3 || greetUses.some((u) => u.Range.FileName !== "Program.fs")) {
    failures.push(`expected the definition and one use of greet: ${JSON.stringify(greetUses)}`)
}
console.log(`  symbol uses of greet: ${usesText.join(", ")}`)

// Completions: the full item must come back, and the description of an item must be fetchable
// afterwards by name.
const completionsStarted = Date.now()
const { Items: greCompletions } = await ask("GetCompletions", { File: "Program.fs", Line: 6, Column: 11, LineText: greLine }, "FoundCompletions")
const completionsMs = Date.now() - completionsStarted
const greet = greCompletions.find((c) => c.NameInList === "greet")
if (!greet || greet.NameInCode !== "greet" || greet.FullName !== "Demo.greet") {
    failures.push(`greet should be a completion of the project: ${JSON.stringify(greet)}`)
}
const repeatedNames = greCompletions.length - new Set(greCompletions.map((c) => c.NameInList)).size
if (repeatedNames) failures.push(`${repeatedNames} completions have a NameInList that another completion has`)
console.log(`  completions for "${greLine}": ${greCompletions.length} items in ${completionsMs}ms`)

const { Tooltips: greetDescription } = await ask("GetCompletionDescription", { Name: "greet" }, "FoundCompletionDescription")
if (!greetDescription[0]?.XmlDoc?.includes(" Says hello.")) {
    failures.push(`completion description lost the XML doc: ${JSON.stringify(greetDescription)}`)
}
console.log(`  completion description of greet: ${signatureOf(greetDescription)} (${greetDescription[0]?.XmlDoc?.length ?? 0} doc lines)`)
const { Tooltips: unknownDescription } = await ask("GetCompletionDescription", { Name: "notACompletion" }, "FoundCompletionDescription")
if (unknownDescription.length !== 0) failures.push(`a name that is not in the completions should give no tooltip: ${JSON.stringify(unknownDescription)}`)

// Tokens and semantic classification: the lexer must carry state across lines, and the checker
// must classify identifiers by what they are.
const tokenSource = ["let s = \"\"\"multi", "line\"\"\" // done", "#if FOO", "let hidden = 1", "#endif"].join("\n")
const { Lines: tokenLines } = await ask("Tokenize", { Source: tokenSource, Defines: [] }, "Tokenized")
const tokenText = tokenLines.map((line) => line.map((t) => `${t.Color}:${t.StartColumn}-${t.EndColumn}`).join(" "))
if (tokenLines[0]?.[0]?.Color !== "keyword" || tokenLines[0][0].EndColumn !== 3) failures.push(`first token should be the keyword let: ${tokenText[0]}`)
if (!tokenLines[1]?.some((t) => t.Color === "string") || !tokenLines[1]?.some((t) => t.Color === "comment")) {
    failures.push(`second line should continue the string and end with a comment: ${tokenText[1]}`)
}
if (!tokenLines[3]?.every((t) => t.Color === "inactiveCode")) failures.push(`code under #if FOO should be inactive: ${tokenText[3]}`)
console.log(`  tokens: ${tokenText.join(" | ")}`)

const { Items: classified } = await ask("GetSemanticClassification", { File: "Program.fs" }, "FoundSemanticClassification")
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

    await ask("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }, "OptionsChanged")
    for (const name of userFiles) {
        const files = [{ Name: inlineFile(name), Content: inline }, { Name: name, Content: app }]
        const { Code: inlined, Diagnostics: inlinedErrors } = await ask("CompileFiles", { Files: files, FilesToEmit: [] }, "FilesCompiled")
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
    const program = [app, "let four = Api.twice 2", "let hook = Api.useState", `Fable.Core.JsInterop.importSideEffects "./x.css"`].join("\n")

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
            ReadInlineExprsChunk: (index) =>
                fs.readFileSync(path.join(precompiledModules, "inline_exprs", path.basename(precompiledInfo.InlineExprChunkUrls[index])), "utf8"),
        }
        for (const name of userFiles) {
            asked.length = 0
            const apiName = name.slice(0, name.lastIndexOf("/") + 1) + "Api.fs"
            const manager = ctx.__FABLE_STANDALONE__.init()
            const checker = manager.CreateChecker(references, readAllBytes, [])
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
            check(`MakeImportPath for ${name}, ${label}`, received.sort(), [...expected, ...libraryImports, "react", "./Api.fs", "./x.css"])
            // The argument of TryGetOutPath must be a key of Files, also for an import of a package, a css file or fable-library
            const notKeys = asked.filter((file) => !precompiledInfo.Files.some((f) => f.Path === file))
            if (notKeys.length) failures.push(`TryGetOutPath for ${name}, ${label}: got ${notKeys.join(", ")}, which are not keys of Files`)
            console.log(`  TryGetOutPath for ${name}, ${label}: ${[...new Set(asked)].join(", ")}`)
        }
    }
    const notFetched = precompiledInfo.InlineExprChunkUrls.filter((url) => !main.fetched.includes(url))
    if (notFetched.length) failures.push(`the worker did not fetch ${notFetched.join(", ")}`)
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
        const { Code: code, Language: language, Diagnostics: errors, Stats: stats } = await ask("CompileCode", { Code: source }, "CodeCompiled")
        const hard = errors.filter((e) => e.Severity === "error")
        if (hard.length) failures.push(`defines (worker, ${language}): ${hard[0].Message}`)
        return { code, language, checker: stats.FCS_checker }
    }
    const changeOptions = (language, options) => ask("ChangeOptions", { Language: language, OtherFSharpOptions: options }, "OptionsChanged")

    await changeOptions("python", [])
    const python = await compile()
    expectMarks("worker, python", marksOf(python.code), `${standard} FABLE_COMPILER_PYTHON`)
    if (python.language !== "python") failures.push(`the answer should have the language python: ${python.language}`)

    const parse = async () => {
        const { Diagnostics: errors } = await ask("ParseCode", { Code: ["module Test", "#if FABLE_COMPILER_JAVASCRIPT", "let a: int = 1", "#else", "let a: int = notJavaScript", "#endif"].join("\n") }, "ParsedCode")
        return errors.length
    }
    if (await parse() === 0) failures.push("ParseCode has the JavaScript define in Python")
    await changeOptions("javascript", [])
    if (await parse() !== 0) failures.push("ParseCode does not have the JavaScript define after ChangeOptions")

    const { Code: javascriptCode, Language: javascriptLanguage } = await ask("CompileFiles", { Files: [{ Name: "Test.fs", Content: source }], FilesToEmit: [] }, "FilesCompiled")
    expectMarks("worker, javascript", marksOf(javascriptCode.join("\n")), `${standard} FABLE_COMPILER_JAVASCRIPT`)
    if (javascriptLanguage !== "javascript") failures.push(`the answer should have the language javascript: ${javascriptLanguage}`)

    const workerOptions = [...hostDefines]
    await changeOptions("python", workerOptions)
    const host = await compile()
    expectMarks("worker, host passes the defines", marksOf(host.code), `${standard} FABLE_COMPILER_PYTHON CUSTOM debug`)
    if (host.checker === python.checker) failures.push("the worker did not make a new checker for new options")

    // The worker must keep its checker when the F# options and the language do not change.
    for (const [language, options, typedArrays] of [["python", workerOptions], ["Python", workerOptions], ["py", workerOptions], ["python", hostDefines, false]]) {
        await ask("ChangeOptions", { Language: language, OtherFSharpOptions: options, TypedArrays: typedArrays }, "OptionsChanged")
        const same = await compile()
        if (same.checker !== host.checker) failures.push(`the worker made a new checker for ${language} ${options.join(" ")}`)
    }

    for (const language of ["python", "javascript"]) {
        await changeOptions(language, [])
        consoleErrors.length = 0
        const { Message: unsupported } = await ask("ChangeOptions", { Language: "cobol", OtherFSharpOptions: [] }, "CompilerCrashed")
        if (!unsupported.includes("Unsupported language: cobol")) failures.push(`unexpected error for an unsupported language: ${unsupported}`)
        if (!consoleErrors.join("\n").includes("Unsupported language: cobol")) failures.push(`a crash should be logged: ${consoleErrors.join("\n")}`)
        const after = await compile()
        if (after.language !== language) failures.push(`an unsupported language changed ${language} to ${after.language}`)
    }

    await ask("ParseFile", { File: "Test.fs", Files: [{ Name: "Test.fs", Content: "module Test\nlet a = 1" }] }, "ParsedCode")
    await changeOptions("python", [])
    await ask("GetCompletions", { File: "Test.fs", Line: 2, Column: 50, LineText: "let a = 1" }, "CompilerCrashed")
    await ask("ParseFile", { File: "Missing.fs", Files: [{ Name: "Test.fs", Content: "module Test" }] }, "CompilerCrashed")
    const afterFailure = await compile()
    if (afterFailure.language !== "python") failures.push(`a request that failed changed the language to ${afterFailure.language}`)
}

{
    const useLine = "let two = single 1"
    const sinLine = "let s = sin"
    const at = { Line: 3, Column: 13, LineText: useLine }
    await ask("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }, "OptionsChanged")
    await ask("ParseFile", { File: "Program.fs", Files: [{ Name: "Program.fs", Content: ["module Demo", "/// Says hello.", greetLine, runLine].join("\n") }] }, "ParsedCode")
    await ask("ParseCode", { Code: ["module Single", "let single (n: int) = n + 1", useLine, sinLine].join("\n") }, "ParsedCode")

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

        const completions = await ask("GetCompletions", { Line: 4, Column: 11, LineText: sinLine, ...file }, "FoundCompletions")
        const single = completions.Items.find((c) => c.FullName === "Single.single")
        if (!single) failures.push(`GetCompletions with File ${label}: no Single.single in ${completions.Items.length} items`)
        const description = await ask("GetCompletionDescription", { Name: single?.NameInList ?? "" }, "FoundCompletionDescription")
        if (!signatureOf(description.Tooltips).startsWith("val single:")) {
            failures.push(`GetCompletionDescription after GetCompletions with File ${label}: ${signatureOf(description.Tooltips)}`)
        }

        const { Items } = await ask("GetSemanticClassification", { ...file }, "FoundSemanticClassification")
        if (!Items.some((c) => c.Type === "function" && c.Range.StartLine === 2 && c.Range.StartColumn === 4 && c.Range.EndColumn === 10)) {
            failures.push(`GetSemanticClassification with File ${label}: ${JSON.stringify(Items)}`)
        }
    }

    const inFile = { File: "Program.fs", Line: 4, Column: 13, LineText: runLine }
    const tooltip = signatureOf((await ask("GetTooltip", inFile, "FoundTooltip")).Tooltips)
    if (!tooltip.startsWith("val greet:")) failures.push(`GetTooltip with File after ParseCode: ${tooltip}`)
    const { Location } = await ask("GetDeclarationLocation", inFile, "FoundDeclarationLocation")
    if (Location[0] !== "Found" || Location[1].FileName !== "Program.fs") failures.push(`GetDeclarationLocation with File after ParseCode: ${JSON.stringify(Location)}`)
    const { Uses } = await ask("GetSymbolUses", inFile, "FoundSymbolUses")
    if (Uses.length !== 2 || Uses.some((u) => u.Range.FileName !== "Program.fs")) failures.push(`GetSymbolUses with File after ParseCode: ${JSON.stringify(Uses)}`)
    const completions = await ask("GetCompletions", { File: "Program.fs", Line: 4, Column: 16, LineText: runLine }, "FoundCompletions")
    if (!completions.Items.some((c) => c.FullName === "Demo.greet")) failures.push("GetCompletions with File after ParseCode: no Demo.greet")
    const { Items } = await ask("GetSemanticClassification", { File: "Program.fs" }, "FoundSemanticClassification")
    if (!Items.some((c) => c.Type === "function" && c.Range.StartLine === 3 && c.Range.EndColumn === 9)) failures.push(`GetSemanticClassification with File after ParseCode: ${JSON.stringify(Items)}`)
    for (const request of ["GetTooltip", "GetCompletions", "GetDeclarationLocation", "GetSymbolUses", "GetSemanticClassification"]) {
        const notParsed = await ask(request, { ...at, File: "Unknown.fs" }, "FileNotParsed")
        if (notParsed.File !== "Unknown.fs") failures.push(`${request} with a File that is not parsed: ${JSON.stringify(notParsed)}`)
    }
    const kept = await ask("GetCompletionDescription", { Name: "greet" }, "FoundCompletionDescription")
    if (!signatureOf(kept.Tooltips).startsWith("val greet:")) failures.push(`GetCompletions with a File that is not parsed changed the completions: ${signatureOf(kept.Tooltips)}`)

    // NameInList has no backticks, NameInCode has them
    const ticksLine = "let t = two"
    await ask("ParseCode", { Code: ["module Ticks", "let ``two words`` = 1", ticksLine].join("\n") }, "ParsedCode")
    const ticks = await ask("GetCompletions", { Line: 3, Column: 11, LineText: ticksLine }, "FoundCompletions")
    const twoWords = ticks.Items.find((c) => c.NameInList === "two words")
    if (twoWords?.NameInCode !== "``two words``") failures.push(`a completion that needs backticks: ${JSON.stringify(twoWords)}`)
    const ticksDescription = await ask("GetCompletionDescription", { Name: "two words" }, "FoundCompletionDescription")
    if (!signatureOf(ticksDescription.Tooltips).startsWith("val ``two words``")) {
        failures.push(`GetCompletionDescription for a name that needs backticks: ${signatureOf(ticksDescription.Tooltips)}`)
    }
    console.log("  requests with and without File checked")
}

{
    const huge = "x".repeat(5000)
    const cases = [
        ["a Line that is not an integer", ["GetTooltip", { Id: 1, Line: 3.5, Column: 13, LineText: "" }], 1, "Line"],
        ["a Column that is not a number", ["GetTooltip", { Id: 2, Line: 3, Column: "x", LineText: "" }], 2, "Column"],
        ["a Line that is a string", ["GetTooltip", { Id: 14, Line: "3", Column: 13, LineText: "" }], 14, "Line"],
        ["ChangeOptions without options", ["ChangeOptions", { Id: 3, Language: "python" }], 3, "OtherFSharpOptions"],
        ["a field that is absent", ["GetTooltip", { Id: 4, Line: 3, Column: 13 }], 4, "LineText"],
        ["positional fields", ["CompileCode", "module Test"], null, "an object"],
        ["an unknown request", ["GetTooltipForFile", { Id: 5 }], 5, "GetTooltipForFile"],
        ["no Id", ["CompileCode", { Code: "module Test" }], null, "Id"],
        ["an Id that is null", ["CompileCode", { Id: null, Code: "module Test" }], null, "Id"],
        ["an Id that is a GUID", ["Tokenize", { Id: "00000000-0000-0000-0000-000000000001", Source: "" }], null, "Id"],
        ["an Id that is a string", ["Tokenize", { Id: "5", Source: "" }], null, "Id"],
        ["an Id that is not an integer", ["Tokenize", { Id: 1.5, Source: "" }], null, "Id"],
        ["an Id that is not an int32", ["Tokenize", { Id: 2 ** 31, Source: "" }], null, "Id"],
        ["a name without fields", ["CompileCode"], null, "length 2"],
        ["more than two items", ["CompileCode", { Id: 6, Code: "module Test" }, 1], 6, "length 2"],
        ["a name that is not a string", [1, { Id: 7 }], 7, "a string"],
        ["an empty array", [], null, ""],
        ["an object", { Id: 8, Code: "module Test" }, null, "a string or array"],
        ["a JSON string", "CompileCode", null, "length 2"],
        ["a JSON null", null, null, "a string or array"],
        ["a JSON number", 9, null, "a string or array"],
        ["a large value", ["CompileCode", { Id: 10, Code: [huge] }], 10, "Code"],
        ["a completion index", ["GetCompletionDescription", { Id: 13, Index: 0 }], 13, "Name"],
    ]
    const rawCases = [
        ["a text that is not JSON", "CompileCode", "invalid JSON"],
        ["an empty text", "", "invalid JSON"],
        ["a JSON that is cut", `["CompileCode", {"Id": 11, "Code": "mod`, "invalid JSON"],
        ["a value that is not a string", ["CompileCode", { Id: 12, Code: "module Test" }], "not a string"],
        ["undefined", undefined, "not a string"],
    ]
    const check = async (label, send, id, expected) => {
        consoleErrors.length = 0
        send()
        const found = await answer("InvalidRequest")
        checkedKinds.add("InvalidRequest")
        await new Promise((r) => setTimeout(r, 200))
        const logged = consoleErrors.join("\n")
        if ((found.Id ?? null) !== id) failures.push(`${label}: the InvalidRequest answer should have the Id ${id}: ${found.Id}`)
        if (!found.Message.startsWith("Cannot decode the request: ") || !found.Message.includes(expected)) failures.push(`${label} should give a message with ${expected}: ${found.Message}`)
        if (found.Message.length > 600) failures.push(`${label} should give a short message: ${found.Message.length} characters`)
        if (!logged.includes("Cannot decode") || !logged.includes(expected)) failures.push(`${label} should be logged with ${expected}: ${logged}`)
        if (answers.length) failures.push(`${label} should get one answer: ${answers.splice(0).join(", ")}`)
        console.log(`  invalid request (${label}): Id ${found.Id ?? null}, ${found.Message.replace(/\s+/g, " ").slice(0, 130)}`)
    }
    for (const [label, request, id, expected] of cases) await check(label, () => post(request), id, expected)
    for (const [label, data, expected] of rawCases) await check(label, () => main.postRaw(data), null, expected)

    const { Diagnostics } = await ask("CompileCode", { Code: "module Test\nlet a = 1", NotAField: 1 }, "CodeCompiled")
    if (Diagnostics.length) failures.push(`a request with an unknown key failed: ${Diagnostics[0].Message}`)
}

{
    const id = lastId + 1
    lastId += 30
    const good = "module Test\nlet a = 1"
    const requests = [
        [["CompileCode", { Id: id, Code: good }], `CodeCompiled#${id}`],
        [["ChangeOptions", { Id: id + 1, Language: "cobol", OtherFSharpOptions: [] }], `CompilerCrashed#${id + 1}`],
        [["GetTooltip", { Id: id + 2, Line: 3.5, Column: 13, LineText: "" }], `InvalidRequest#${id + 2}`],
        [["ParseFile", { Id: id + 3, File: "Missing.fs", Files: [{ Name: "Test.fs", Content: good }] }], `CompilerCrashed#${id + 3}`],
        [["Tokenize", { Id: id + 4, Source: good }], `Tokenized#${id + 4}`],
        [[], "InvalidRequest#null"],
        [["ParseCode", { Id: id + 5, Code: good }], `ParsedCode#${id + 5}`],
        [["GetTooltipForFile", { Id: id + 6 }], `InvalidRequest#${id + 6}`],
        [["ChangeOptions", { Id: id + 7, Language: "python", OtherFSharpOptions: [] }], `OptionsChanged#${id + 7}`],
        [["CompileFiles", { Id: id + 8, Files: [{ Name: "Test.fs", Content: good }] }], `FilesCompiled#${id + 8}`],
        [["GetCompletions", { Id: id + 9, Line: 2, Column: 50, LineText: "let a = 1" }], `CompilerCrashed#${id + 9}`],
        [["CreateChecker", { Id: id + 10, RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }], `Loaded#${id + 10}`],
        [["GetSemanticClassification", { Id: id + 19 }], `FileNotParsed#${id + 19}`],
        [["ParseCode", { Id: id + 20, Code: good }], `ParsedCode#${id + 20}`],
        [["GetSemanticClassification", { Id: id + 11 }], `FoundSemanticClassification#${id + 11}`],
        [["GetTooltip", { Id: id + 12, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundTooltip#${id + 12}`],
        [["GetDeclarationLocation", { Id: id + 13, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundDeclarationLocation#${id + 13}`],
        [["GetSymbolUses", { Id: id + 14, Line: 2, Column: 4, LineText: "let a = 1" }], `FoundSymbolUses#${id + 14}`],
        [["GetCompletions", { Id: id + 15, Line: 2, Column: 0, LineText: "let a = 1" }], `FoundCompletions#${id + 15}`],
        [["GetCompletionDescription", { Id: id + 16, Name: "a" }], `FoundCompletionDescription#${id + 16}`],
        [["ChangeOptions", { Id: id + 17, Language: "javascript", OtherFSharpOptions: [] }], `OptionsChanged#${id + 17}`],
        [["CompileCode", { Id: id + 18, Code: good }], `CodeCompiled#${id + 18}`],
    ]
    const received = await burst(() => {
        for (const [request] of requests) post(request)
        main.postRaw("not JSON")
    }, requests.length + 1)
    expectAnswers("  a burst of requests", received, [...requests.map(([, expected]) => expected), "InvalidRequest#null"])
}

// Requests that wait for the answer of a request before them must each start on an empty stack.
{
    const queued = 200
    const id = lastId + 1
    lastId += queued + 1
    const expected = [`CodeCompiled#${id}`, ...Array.from({ length: queued }, (_, i) => `Tokenized#${id + 1 + i}`)]
    requestHeadroom.length = 0
    const received = await burst(() => {
        post(["CompileCode", { Id: id, Code: "module Test\nlet a = 1" }])
        for (let i = 1; i <= queued; i++) post(["Tokenize", { Id: id + i, Source: "a" }])
    }, expected.length)
    if (received !== expected.join(", ")) failures.push(`${queued} queued requests: expected ${expected.length} answers in the order of the requests, got ${received}`)
    const most = Math.max(...requestHeadroom)
    const kept = Math.round((Math.min(...requestHeadroom) / most) * 100)
    if (requestHeadroom.length !== queued || kept < 95) {
        failures.push(`${requestHeadroom.length} of ${queued} queued requests ran, and the worst one was handed ${kept}% of the stack ` +
            `of the best one (${most} frames) - a request is running on the stack of the requests before it`)
    }
    console.log(`  ${queued} queued requests: stack headroom ${most} frames, worst request kept ${kept}%`)
}

{
    const minimal = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, minimal)
    const source = ["module Test", "#if FABLE_COMPILER_PYTHON", `let mark = "mark-python"`, "#endif", "#if FOO", "let hidden = 1", "#endif"].join("\n")
    const files = [{ Name: "A.fs", Content: "module A\nlet a = 1" }, { Name: "B.fs", Content: "module B\nlet b = A.a" }]
    try {
        const id = lastId + 1
        lastId += 10
        const duringLoad = await burst(() => {
            minimal.post(["CreateChecker", { Id: id, RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }])
            minimal.post(["ParseCode", { Id: id + 1, Code: source }])
            minimal.post(["GetTooltip", { Id: id + 2 }])
            minimal.post(["ChangeOptions", { Id: id + 3, Language: "python", OtherFSharpOptions: [] }])
            minimal.post(["CompileCode", { Id: id + 4, Code: source }])
            minimal.post(["CreateChecker", { Id: id + 5, RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }])
            minimal.post(["Tokenize", { Id: id + 6, Source: source }])
        }, 7, minimal)
        expectAnswers("  requests during the load", duringLoad, [
            `Loaded#${id}`, `ParsedCode#${id + 1}`, `InvalidRequest#${id + 2}`, `OptionsChanged#${id + 3}`,
            `CodeCompiled#${id + 4}`, `Loaded#${id + 5}`, `Tokenized#${id + 6}`,
        ])
        await request("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [] }, "OptionsChanged")

        const all = await request("CompileFiles", { Files: files }, "FilesCompiled")
        if (all.Code.length !== 2 || all.Language !== "javascript" || all.Diagnostics.length) {
            failures.push(`CompileFiles without FilesToEmit: ${all.Code.length} modules, ${all.Language}, ${all.Diagnostics.length} errors`)
        }
        for (const [label, filesToEmit] of [["null", null], ["empty", []]]) {
            const same = await request("CompileFiles", { Files: files, FilesToEmit: filesToEmit }, "FilesCompiled")
            if (JSON.stringify(same.Code) !== JSON.stringify(all.Code)) failures.push(`CompileFiles with FilesToEmit ${label} did not give all the files`)
        }
        const one = await request("CompileFiles", { Files: files, FilesToEmit: ["B.fs"] }, "FilesCompiled")
        if (one.Code.length !== 1 || one.Code[0] !== all.Code[1]) failures.push("CompileFiles with FilesToEmit B.fs did not give B.fs only")

        await request("ChangeOptions", { Language: "python", OtherFSharpOptions: ["--define:FOO"] }, "OptionsChanged")
        await request("ChangeOptions", { Language: "python", OtherFSharpOptions: [] }, "OptionsChanged")
        const python = await request("CompileCode", { Code: source }, "CodeCompiled")
        if (python.Language !== "python" || !python.Code.includes("mark-python") || python.Code.includes("hidden")) {
            failures.push(`ChangeOptions with empty OtherFSharpOptions: ${python.Language}, ${python.Code}`)
        }

        const withoutDefines = await request("Tokenize", { Source: source }, "Tokenized")
        const withDefines = await request("Tokenize", { Source: source, Defines: ["FOO"] }, "Tokenized")
        if (!withoutDefines.Lines[5]?.every((t) => t.Color === "inactiveCode")) failures.push("Tokenize without Defines: the code under #if FOO should be inactive")
        if (withDefines.Lines[5]?.[0]?.Color !== "keyword") failures.push("Tokenize with Defines: the code under #if FOO should be active")
        console.log("  requests without the optional fields checked")
    } catch (e) {
        failures.push(`requests without the optional fields: ${e?.message ?? e}`)
    }
}

{
    const loaded = startWorker()
    const { Version } = await ask("CreateChecker", { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }, "Loaded", loaded)
    if (Version !== ctx.__FABLE_STANDALONE__.init().Version) failures.push(`Loaded has the version ${Version}`)
    const notParsed = await ask("GetTooltip", { Line: 1, Column: 0, LineText: "" }, "FileNotParsed", loaded)
    if (notParsed.File !== "test.fs") failures.push(`GetTooltip before ParseCode: ${JSON.stringify(notParsed)}`)
}

// CreateChecker after Loaded replaces the libraries. A load that fails keeps the previous ones.
{
    const switching = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, switching)
    const base = { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }
    const load = (fields, expected = "Loaded") => request("CreateChecker", { ...base, ...fields }, expected)
    const browser = { ExtraRefs: extraRefs("Browser.Dom", "Browser.Blob", "Browser.Event", "Browser.WebStorage") }
    const ghost = { ExtraRefs: extraRefs("Ghost.Lib") }
    const domLine = "let title = Browser.Dom.document.title"
    const domSource = ["module Dom", domLine].join("\n")
    const hardCount = (diagnostics) => diagnostics.filter((e) => e.Severity === "error").length
    const expectState = (label, actual, expected) => {
        if (JSON.stringify(actual) !== JSON.stringify(expected)) failures.push(`${label}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`)
        console.log(`  ${label}: ${JSON.stringify(actual)}`)
    }
    const compileErrors = async (source = domSource) => hardCount((await request("CompileCode", { Code: source }, "CodeCompiled")).Diagnostics)
    const descriptionCount = async () => (await request("GetCompletionDescription", { Name: "title" }, "FoundCompletionDescription")).Tooltips.length
    // The requests are in the queue of the worker before CreateChecker has its answer
    const queued = async (fields, expected) => {
        const id = lastId + 1
        lastId += 3
        switching.post(["CreateChecker", { Id: id, ...base, ...fields }])
        switching.post(["ParseCode", { Id: id + 1, Code: domSource }])
        switching.post(["CompileCode", { Id: id + 2, Code: domSource }])
        const first = await answer(expected, switching.answers)
        const parsed = await answer("ParsedCode", switching.answers)
        const compiled = await answer("CodeCompiled", switching.answers)
        const ids = [first.Id, parsed.Id, compiled.Id].join(" ")
        if (ids !== [id, id + 1, id + 2].join(" ")) failures.push(`requests behind CreateChecker: the answers have the Ids ${ids}`)
        return [hardCount(parsed.Diagnostics) > 0, hardCount(compiled.Diagnostics) > 0]
    }

    try {
        await load(browser)
        expectState("switch: first load, errors", await compileErrors(), 0)
        await request("ParseCode", { Code: domSource }, "ParsedCode")
        await request("GetCompletions", { Line: 2, Column: 0, LineText: domLine }, "FoundCompletions")
        expectState("switch: first load, descriptions", await descriptionCount(), 1)

        const { Message } = await load(ghost, "LoadFailed")
        if (!Message.includes("Ghost.Lib.dll")) failures.push(`switch that fails: ${Message}`)
        expectState("switch that fails: errors with the old libraries", await compileErrors(), 0)
        const kept = await request("GetTooltip", { Line: 2, Column: 4, LineText: domLine }, "FoundTooltip")
        if (!signatureOf(kept.Tooltips).startsWith("val title:")) failures.push(`switch that fails: the parse results changed: ${signatureOf(kept.Tooltips)}`)
        expectState("switch that fails: descriptions", await descriptionCount(), 1)
        expectState("switch that fails: errors of the requests behind it", await queued(ghost, "LoadFailed"), [false, false])

        const { Version } = await load({})
        if (Version !== ctx.__FABLE_STANDALONE__.init().Version) failures.push(`the second Loaded has the version ${Version}`)
        const notParsed = await request("GetTooltip", { Line: 2, Column: 4, LineText: domLine }, "FileNotParsed")
        if (notParsed.File !== "test.fs") failures.push(`switch: the parse results were kept: ${JSON.stringify(notParsed)}`)
        expectState("switch to other assemblies: descriptions", await descriptionCount(), 0)
        expectState("switch to other assemblies: errors", await compileErrors() > 0, true)
        expectState("switch that fails: errors of the requests behind it, other assemblies", await queued(ghost, "LoadFailed"), [true, true])
        expectState("switch back: errors of the requests behind it", await queued(browser, "Loaded"), [false, false])
        expectState("switch to other assemblies: errors of the requests behind it", await queued({}, "Loaded"), [true, true])
        await load(browser)
        expectState("switch back: errors", await compileErrors(), 0)

        for (const [label, fields] of badLoads) {
            await load({ ...browser, ...fields }, "LoadFailed")
            expectState(`switch that fails (${label}): errors with the old libraries`, await compileErrors(), 0)
        }
        const badOptions = await request("ChangeOptions", { Language: "python", OtherFSharpOptions: ["-r:nope.dll"] }, "CompilerCrashed")
        if (!badOptions.Message.includes("nope.dll")) failures.push(`ChangeOptions that fails: ${badOptions.Message}`)
        const afterBadOptions = await request("CompileCode", { Code: domSource }, "CodeCompiled")
        expectState("ChangeOptions that fails: language and errors with the old options", [afterBadOptions.Language, hardCount(afterBadOptions.Diagnostics)], ["javascript", 0])

        if (precompiledInfo) {
            const app = ["module App", `let parsed = Library.parse "1"`, "let next = Library.next 1"].join("\n")
            const precompiled = { ExtraRefs: extraRefs("Fable.Precompiled"), PrecompiledInfo: precompiledInfo }
            await load(precompiled)
            expectState("precompiled library present: errors", await compileErrors(app), 0)
            await load({})
            expectState("precompiled library absent: errors", await compileErrors(app) > 0, true)
            await load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, CompilerVersion: "0.0.1" } }, "LoadFailed")
            expectState("precompiled library that fails to load: errors", await compileErrors(app) > 0, true)
            await load(precompiled)
            await load(ghost, "LoadFailed")
            const missingChunk = "file:///precompiled/inline_exprs/inline_exprs_404.browser.json"
            const chunk = await load({ ...precompiled, PrecompiledInfo: { ...precompiledInfo, InlineExprChunkUrls: [missingChunk] } }, "LoadFailed")
            if (!chunk.Message.includes(missingChunk)) failures.push(`a chunk URL that fails: ${chunk.Message}`)
            expectState("precompiled library present again, then two switches that fail: errors", await compileErrors(app), 0)
        }
    } catch (e) {
        failures.push(`switch of libraries: ${e?.message ?? e}`)
    }
}

// ExtraRefs: an item with Url uses that URL exactly, an item without Url uses RefsDirUrl and RefsExtraSuffix.
{
    const perUrl = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, perUrl)
    const coreUrl = "https://cdn.example/core/fsharp-core"
    routes.set(coreUrl, path.join(libDir, "FSharp.Core.dll"))
    const base = { RefsDirUrl: "file:///assemblies/", RefsExtraSuffix: ".txt", Language: "javascript", OtherFSharpOptions: [] }
    const refs = [
        { Name: "Browser.Dom", Url: domUrl },
        { Name: "Browser.Blob" },
        { Name: "Browser.Event", Url: null },
        { Name: "Browser.WebStorage" },
        { Name: "FSharp.Core", Url: coreUrl },
        { Name: "System.Runtime" },
    ]
    try {
        await request("CreateChecker", base, "Loaded")
        const coreCount = perUrl.fetched.length
        perUrl.fetched.length = 0
        await request("CreateChecker", { ...base, ExtraRefs: refs }, "Loaded")
        const fetched = perUrl.fetched.slice().sort()
        const count = (url) => fetched.filter((found) => found === url).length
        const expected = [domUrl, coreUrl, "file:///assemblies/Browser.Blob.dll.txt", "file:///assemblies/Browser.Event.dll.txt", "file:///assemblies/System.Runtime.dll.txt"]
        for (const url of expected) {
            if (count(url) !== 1) failures.push(`ExtraRefs: ${url} was fetched ${count(url)} times`)
        }
        const other = fetched.filter((url) => /Browser\.Dom\.dll|FSharp\.Core\.dll/.test(url))
        if (other.length) failures.push(`ExtraRefs: an assembly that has a Url was also fetched from ${other.join(", ")}`)
        if (fetched.length !== coreCount + 4) failures.push(`ExtraRefs: expected ${coreCount + 4} fetches, got ${fetched.length}`)
        if (new Set(fetched).size !== fetched.length) failures.push("ExtraRefs: an assembly was fetched two times")
        const { Diagnostics } = await request("CompileCode", { Code: "module Dom\nlet title = Browser.Dom.document.title" }, "CodeCompiled")
        if (Diagnostics.length) failures.push(`ExtraRefs: the assembly of a Url is not usable: ${Diagnostics[0].Message}`)
        console.log(`  ExtraRefs: ${fetched.length} fetches, ${coreCount} for the core assemblies only, ${[domUrl, coreUrl].join(", ")}`)

        const missingUrl = "https://cdn.example/missing/dom.bin"
        const { Message } = await request("CreateChecker", { ...base, ExtraRefs: [{ Name: "Browser.Dom", Url: missingUrl }] }, "LoadFailed")
        if (!Message.includes(`Cannot load Browser.Dom.dll from ${missingUrl}: 404 Not Found`)) failures.push(`ExtraRefs with a Url that fails: ${Message}`)
        const names = await request("CreateChecker", { ...base, ExtraRefs: ["Browser.Dom"] }, "InvalidRequest")
        if (!names.Message.includes("ExtraRefs")) failures.push(`ExtraRefs with a name only: ${names.Message}`)
        console.log(`  ExtraRefs with a name only: ${names.Message.replace(/\s+/g, " ").slice(0, 130)}`)
    } catch (e) {
        failures.push(`ExtraRefs: ${e?.message ?? e}`)
    }
}

// FableLibraryUrl is the base of the fable-library imports, for JavaScript and TypeScript only.
{
    const library = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, library)
    const base = { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }
    const source = ["module Test", "let length = List.length [ 1 ]", `let text = sprintf "%i" length`].join("\n")
    const codeOf = async (code = source) => {
        const { Code, Diagnostics } = await request("CompileCode", { Code: code }, "CodeCompiled")
        if (Diagnostics.length) failures.push(`FableLibraryUrl: ${Diagnostics[0].Message}`)
        return Code
    }
    const importsOf = async (code) => [...(await codeOf(code)).matchAll(/from "([^"]+)"/g)].map((m) => m[1]).sort().join(" ")
    const expectImports = (label, actual, expected) => {
        if (actual !== expected) failures.push(`FableLibraryUrl (${label}): expected the imports ${expected}, got ${actual}`)
        console.log(`  FableLibraryUrl (${label}): ${actual}`)
    }
    const changeLanguage = (language) => request("ChangeOptions", { Language: language, OtherFSharpOptions: [] }, "OptionsChanged")
    try {
        for (const [label, fields] of [["absent", {}], ["null", { FableLibraryUrl: null }]]) {
            await request("CreateChecker", { ...base, ...fields }, "Loaded")
            expectImports(label, await importsOf(), "fable-library-js/List.js fable-library-js/String.js")
        }
        await changeLanguage("typescript")
        const typescript = (await importsOf()).replaceAll("fable-library-ts/", "https://example.com/lib/")
        const others = {}
        for (const [language, library] of [["python", "fable_library_py"], ["beam", "fable_string"], ["dart", "fable-library-dart"], ["rust", "fable_library_rust"]]) {
            await changeLanguage(language)
            others[language] = await codeOf()
            if (!others[language].includes(library)) failures.push(`the ${language} code does not use ${library}: ${others[language]}`)
        }

        for (const [label, url] of [["no final slash", "https://example.com/lib"], ["final slash", "https://example.com/lib/"]]) {
            await request("CreateChecker", { ...base, FableLibraryUrl: url }, "Loaded")
            expectImports(`${label}, javascript`, await importsOf(), "https://example.com/lib/List.js https://example.com/lib/String.js")
            await changeLanguage("typescript")
            expectImports(`${label}, typescript`, await importsOf(), typescript)
            for (const language of Object.keys(others)) {
                await changeLanguage(language)
                if (await codeOf() !== others[language]) failures.push(`FableLibraryUrl (${label}) changed the ${language} code`)
            }
            await changeLanguage("js")
            expectImports(`${label}, javascript after other languages`, await importsOf(), "https://example.com/lib/List.js https://example.com/lib/String.js")
        }

        if (precompiledInfo) {
            await request("CreateChecker", { ...base, FableLibraryUrl: "/lib/", ExtraRefs: extraRefs("Fable.Precompiled"), PrecompiledInfo: precompiledInfo }, "Loaded")
            const app = ["module App", `let parsed = Library.parse "1"`, "let length = List.length [ 1 ]", "let next = Library.next 1"].join("\n")
            expectImports("inline member of a precompiled library", await importsOf(app), [path.resolve(precompiledDir, "Library.js"), "/lib/Int32.js", "/lib/List.js", "/lib/Types.js"].sort().join(" "))
        }
    } catch (e) {
        failures.push(`FableLibraryUrl: ${e?.message ?? e}`)
    }
}

// TypedArrays: absent means true. A change of TypedArrays keeps the checker.
{
    const typed = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, typed)
    const base = { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }
    const source = "module Test\nlet numbers = [| 1; 2 |]"
    const compile = async () => {
        const { Code, Diagnostics, Stats } = await request("CompileCode", { Code: source }, "CodeCompiled")
        if (Diagnostics.length) failures.push(`TypedArrays: ${Diagnostics[0].Message}`)
        return { typedArray: Code.includes("new Int32Array([1, 2])"), plainArray: Code.includes("numbers = [1, 2]"), checker: Stats.FCS_checker }
    }
    const cases = [["absent", {}, true], ["null", { TypedArrays: null }, true], ["true", { TypedArrays: true }, true], ["false", { TypedArrays: false }, false]]
    const expectArray = (label, found, expected) => {
        if (found.typedArray !== expected || found.plainArray === expected) failures.push(`TypedArrays ${label}: expected ${expected ? "a typed array" : "an array"}`)
    }
    try {
        for (const [label, fields, expected] of cases) {
            await request("CreateChecker", { ...base, ...fields }, "Loaded")
            expectArray(`${label} in CreateChecker`, await compile(), expected)
        }
        // The last CreateChecker has TypedArrays false: ChangeOptions replaces it, also when it is absent
        const { checker } = await compile()
        for (const [label, fields, expected] of [...cases, ...cases.slice().reverse()]) {
            await request("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [], ...fields }, "OptionsChanged")
            const found = await compile()
            expectArray(`${label} in ChangeOptions`, found, expected)
            if (found.checker !== checker) failures.push(`TypedArrays ${label} in ChangeOptions made a new checker`)
        }
        console.log("  TypedArrays absent, null, true and false checked")

        // The worker gives all of OtherFSharpOptions to the F# compiler, which ignores these
        for (const option of ["--typedArrays", "--clampByteArrays", "--sourceMaps"]) {
            await request("ChangeOptions", { Language: "javascript", OtherFSharpOptions: [option], TypedArrays: false }, "OptionsChanged")
            expectArray(`false with ${option} in OtherFSharpOptions`, await compile(), false)
        }
    } catch (e) {
        failures.push(`TypedArrays: ${e?.message ?? e}`)
    }
}

// A precompiled library with files in two directories.
if (precompiledInfo) {
    const library = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, library)
    const load = (info) => request("CreateChecker", {
        RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [], ExtraRefs: extraRefs("Fable.Precompiled"), PrecompiledInfo: info,
    }, "Loaded")
    // Nested.viaLibrary is inline and calls Library.next, of a file in another directory
    const app = ["module App", "let three = Nested.viaLibrary 2", "let next = Library.next 1"].join("\n")
    try {
        await load({ ...precompiledInfo, InlineExprChunkUrls: [] })
        const noInline = await request("CompileCode", { Code: app }, "CodeCompiled")
        if (!noInline.Diagnostics.some((e) => e.Severity === "error" && e.Message.includes("Cannot find the body of inline member"))) {
            failures.push(`no InlineExprChunkUrls: a call to an inline member should give an error: ${JSON.stringify(noInline.Diagnostics)}`)
        }
        const notInline = await request("CompileCode", { Code: "module App\nlet next = Library.next 1" }, "CodeCompiled")
        if (notInline.Diagnostics.length) failures.push(`no InlineExprChunkUrls: a call to a member that is not inline: ${notInline.Diagnostics[0].Message}`)

        // One inline expression in each chunk. The responses come in the reverse order.
        const exprs = JSON.parse(fs.readFileSync(path.join(precompiledModules, "inline_exprs", "inline_exprs_0.browser.json"), "utf8"))
        const urls = exprs.map((_, i) => `https://cdn.example/inline_exprs/${i}.json`)
        exprs.forEach((expr, i) => routes.set(urls[i], Buffer.from(JSON.stringify([expr]))))
        urls.forEach((url, i) => delays.set(url, 100 * (urls.length - i)))
        await load({ ...precompiledInfo, InlineExprHeaders: exprs.map(([name]) => name), InlineExprChunkUrls: urls })
        const order = library.served.filter((url) => urls.includes(url))
        if (exprs.length < 2 || order.join(" ") !== urls.slice().reverse().join(" ")) failures.push(`the chunks should be served in the reverse order: ${order.join(" ")}`)
        const both = await request("CompileCode", { Code: ["module App", `let parsed = Library.parse "1"`, "let three = Nested.viaLibrary 2"].join("\n") }, "CodeCompiled")
        if (both.Diagnostics.length || !both.Code.includes("tryParse(") || !both.Code.includes("next(2)")) {
            failures.push(`chunks served in the reverse order: ${JSON.stringify(both).slice(0, 600)}`)
        }
        console.log("  inline expressions: no URLs, and chunks served in the reverse order, checked")
    } catch (e) {
        failures.push(`precompiled library: ${e?.message ?? e}`)
    }
}

// CompileCode gives its check to the editor requests, as ParseCode does. CompileFiles does not change the results.
{
    const editor = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, editor)
    const singleLine = "let single (n: int) = n + 1"
    const useLine = "let two = single 1"
    const source = ["module Single", singleLine, useLine].join("\n")
    const files = [{ Name: "A.fs", Content: `module A\n${singleLine}` }, { Name: "B.fs", Content: `module B\nopen A\n${useLine}` }]
    const at = { Line: 3, Column: 13, LineText: useLine }
    const tooltipOf = async (fields) => signatureOf((await request("GetTooltip", fields, "FoundTooltip")).Tooltips)
    const expectTooltip = async (label, fields, expected) => {
        const tooltip = await tooltipOf(fields)
        if (!tooltip.startsWith(expected)) failures.push(`${label}: expected the tooltip ${expected}, got ${tooltip}`)
    }
    const expectEditorAnswers = async (label, file, fileName) => {
        await expectTooltip(`GetTooltip ${label}`, { ...at, ...file }, "val single:")
        const { Location } = await request("GetDeclarationLocation", { ...at, ...file }, "FoundDeclarationLocation")
        if (Location[0] !== "Found" || Location[1].FileName !== fileName) failures.push(`GetDeclarationLocation ${label}: ${JSON.stringify(Location)}`)
        const { Uses } = await request("GetSymbolUses", { ...at, ...file }, "FoundSymbolUses")
        if (!Uses.some((u) => u.Range.StartLine === 3 && u.Range.StartColumn === 10)) failures.push(`GetSymbolUses ${label}: ${JSON.stringify(Uses)}`)
        const { Items: completions } = await request("GetCompletions", { ...at, Column: 16, ...file }, "FoundCompletions")
        if (!completions.some((c) => c.NameInList === "single")) failures.push(`GetCompletions ${label}: no single in ${completions.length} items`)
        const { Items } = await request("GetSemanticClassification", { ...file }, "FoundSemanticClassification")
        if (!Items.some((c) => c.Type === "function" && c.Range.StartLine === 3)) failures.push(`GetSemanticClassification ${label}: ${JSON.stringify(Items)}`)
    }
    try {
        await request("CreateChecker", { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }, "Loaded")

        const expectNotParsed = async (label, fields, file) => {
            try {
                const notParsed = await request("GetTooltip", fields, "FileNotParsed")
                if (notParsed.File !== file) failures.push(`GetTooltip ${label}: ${JSON.stringify(notParsed)}`)
            } catch (e) {
                failures.push(`GetTooltip ${label}: ${e?.message ?? e}`)
            }
        }
        await request("CompileFiles", { Files: files }, "FilesCompiled")
        await expectNotParsed("for a file of CompileFiles", { ...at, File: "B.fs" }, "B.fs")
        await expectNotParsed("without File after CompileFiles", at, "test.fs")

        // CompileFiles keeps the results of ParseFile, and no editor request checks an old list of files
        const helper = { Name: "Helper.fs", Content: "module Helper\nlet helper = 1" }
        const added = { Name: "Added.fs", Content: "module Added\nlet added = 1" }
        const program = (value) => ({ Name: "Program.fs", Content: `module Program\nlet total = Added.added + Helper.helper + ${value}` })
        const inProgram = { File: "Program.fs", Line: 2, Column: 4, LineText: "let total = Added.added + Helper.helper + 1" }
        const expectNoError = (label, { Diagnostics }) => {
            if (Diagnostics.length) failures.push(`${label}: ${JSON.stringify(Diagnostics.map((e) => e.Message))}`)
        }
        await request("CompileFiles", { Files: [helper] }, "FilesCompiled")
        expectNoError("ParseFile with an added file", await request("ParseFile", { File: "Program.fs", Files: [added, helper, program(1)] }, "ParsedCode"))
        await expectTooltip("GetTooltip after ParseFile with an added file", inProgram, "val total: int")
        await expectNotParsed("for a file of an older CompileFiles", { File: "Helper.fs", Line: 2, Column: 4, LineText: "let helper = 1" }, "Helper.fs")
        expectNoError("ParseFile after a tooltip request", await request("ParseFile", { File: "Program.fs", Files: [added, helper, program(2)] }, "ParsedCode"))
        expectNoError("CompileFiles after a tooltip request", await request("CompileFiles", { Files: [added, helper, program(3)], FilesToEmit: ["Program.fs"] }, "FilesCompiled"))
        const changed = { Name: "Program.fs", Content: 'module Program\nlet total = "text"' }
        expectNoError("CompileFiles with a changed file", await request("CompileFiles", { Files: [changed] }, "FilesCompiled"))
        await expectTooltip("GetTooltip after CompileFiles with a changed file", inProgram, "val total: int")

        await request("CompileCode", { Code: source }, "CodeCompiled")
        await expectEditorAnswers("after CompileCode", {}, "test.fs")

        // A compile with an F# error
        const otherLine = useLine.replace("single", "other")
        const withError = await request("CompileCode", { Code: [source.replaceAll("single", "other"), "let bad = undefinedThing"].join("\n") }, "CodeCompiled")
        if (withError.Code !== "" || !withError.Diagnostics.some((e) => e.Severity === "error")) failures.push("CompileCode with an F# error gave code")
        await expectTooltip("GetTooltip after CompileCode with an F# error", { ...at, LineText: otherLine }, "val other:")

        // The checks of the checker that ChangeOptions replaced stay usable
        await request("CompileCode", { Code: source }, "CodeCompiled")
        await request("ParseFile", { File: "B.fs", Files: files }, "ParsedCode")
        await request("ChangeOptions", { Language: "python", OtherFSharpOptions: ["--define:OTHER"] }, "OptionsChanged")
        await expectEditorAnswers("after ChangeOptions", {}, "test.fs")
        await expectEditorAnswers("with File after ChangeOptions", { File: "B.fs" }, "A.fs")
        console.log("  editor requests after CompileCode, CompileFiles and ChangeOptions checked")
    } catch (e) {
        failures.push(`editor requests after a compile: ${e?.message ?? e}`)
    }
}

// A request must not keep the state that was before it: a state with a checker is about 40 MB.
{
    v8.setFlagsFromString("--expose-gc")
    const gc = vm.runInNewContext("gc")
    const memory = startWorker()
    const request = (name, fields, expected) => ask(name, fields, expected, memory)
    const heap = async () => {
        for (let i = 0; i < 4; i++) {
            gc()
            await new Promise((r) => setTimeout(r, 20))
        }
        return process.memoryUsage().heapUsed / 1e6
    }
    const load = async () => {
        await request("CreateChecker", { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }, "Loaded")
        await request("CompileCode", { Code: fixture[0].Content }, "CodeCompiled")
    }
    // ChangeOptions makes a new checker, and the requests after it replace all the results of the old one
    const edit = async (i) => {
        await request("ChangeOptions", { Language: i % 2 ? "python" : "javascript", OtherFSharpOptions: [] }, "OptionsChanged")
        const file = { Name: "Program.fs", Content: `${fixture[0].Content}\nlet edit${i} = ${i}` }
        await request("ParseCode", { Code: file.Content }, "ParsedCode")
        await request("CompileCode", { Code: file.Content }, "CodeCompiled")
        await request("ParseFile", { File: file.Name, Files: [file] }, "ParsedCode")
        await request("CompileFiles", { Files: [file] }, "FilesCompiled")
        await request("GetTooltip", { File: file.Name, Line: 3, Column: 5, LineText: "let value0 (input: int) =" }, "FoundTooltip")
    }
    // No parse request replaces the results of the compile. A state that stays alive adds about 40 MB for each request.
    const compile = async (i) => {
        await request("ChangeOptions", { Language: i % 2 ? "python" : "javascript", OtherFSharpOptions: [] }, "OptionsChanged")
        await request("CompileCode", { Code: `${fixture[0].Content}\nlet edit${i} = ${i}` }, "CodeCompiled")
    }
    const expectStable = async (label, count, limit, run) => {
        await run(0)
        const before = await heap()
        for (let i = 1; i <= count; i++) await run(i)
        const added = await heap() - before
        if (added > limit) failures.push(`${count} ${label} added ${added.toFixed(0)} MB to the heap`)
        console.log(`  heap: ${count} ${label} added ${added.toFixed(0)} MB`)
    }
    try {
        await load()
        await expectStable("CreateChecker requests after Loaded", 4, 60, load)
        await expectStable("ChangeOptions requests, each with one CompileCode request", 4, 30, compile)
        await expectStable("ChangeOptions requests, each with parse, compile and tooltip requests", 4, 60, edit)
    } catch (e) {
        failures.push(`memory: ${e?.message ?? e}`)
    }
}

const kinds = [
    "Loaded", "LoadFailed", "OptionsChanged", "InvalidRequest", "ParsedCode", "CodeCompiled", "FilesCompiled", "CompilerCrashed",
    "Tokenized", "FileNotParsed", "FoundSemanticClassification", "FoundTooltip", "FoundCompletions", "FoundCompletionDescription", "FoundDeclarationLocation", "FoundSymbolUses",
]
const unchecked = kinds.filter((kind) => !checkedKinds.has(kind))
if (unchecked.length) failures.push(`the Id of these answers was not checked: ${unchecked.join(", ")}`)

if (failures.length) {
    console.error("\nFAILED")
    for (const f of failures) console.error(`  - ${f}`)
    process.exit(1)
}
console.log("\nOK")
