import assert from "node:assert/strict"
import fs from "node:fs"
import path from "node:path"
import { after, before } from "node:test"
import vm from "node:vm"

const setting = (name, fallback) => process.env[`FABLE_WORKER_${name}`] || fallback
const defaultPrecompiledDir = path.resolve(import.meta.dirname, "../../../../temp/tests/StandalonePrecompiled")

const dist = path.resolve(setting("DIST", path.join(import.meta.dirname, "../../dist")))
export const libDir = path.resolve(setting("METADATA", path.join(import.meta.dirname, "../../../fable-metadata/lib")))
export const fileCount = Number(setting("FILES", "6"))
const answerLimit = Number(setting("ANSWER_LIMIT", "120000"))
const precompiledSetting = setting("PRECOMPILED", fs.existsSync(defaultPrecompiledDir) ? defaultPrecompiledDir : null)
export const precompiledDir = precompiledSetting && path.resolve(precompiledSetting)
export const precompiledModules = precompiledDir && path.join(precompiledDir, "fable_modules")

for (const [what, where] of [["worker", path.join(dist, "worker.min.js")], ["assemblies", libDir]]) {
    if (!fs.existsSync(where)) throw new Error(`No ${what} at ${where}. Run './build.sh standalone' first, or set FABLE_WORKER_DIST.`)
}
if (precompiledModules && !fs.existsSync(path.join(precompiledModules, "precompiled_info.json"))) {
    throw new Error(`FABLE_WORKER_PRECOMPILED must be the --outDir of fable precompile, it contains fable_modules/ (${precompiledDir})`)
}

export const precompiledInfo = (() => {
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

export const assemblies = fs.readdirSync(libDir).filter((f) => f.endsWith(".dll"))
export const references = assemblies.map((f) => f.slice(0, -4))
export const readAllBytes = (name) =>
    new Uint8Array(fs.readFileSync(path.join(assemblies.includes(name) ? libDir : precompiledModules, name)))

export const fixture = Array.from({ length: fileCount }, (_, i) => ({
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

const defineNames = ["FABLE_STANDALONE", "FABLE_COMPILER", "FABLE_COMPILER_6", "FABLE_COMPILER_JAVASCRIPT", "FABLE_COMPILER_PYTHON", "CUSTOM"]
export const definesSource = [
    "module Test",
    ...defineNames.flatMap((name) => [`#if ${name}`, `let mark${name} = "mark-${name}"`, "#endif"]),
    `let debug = if Fable.Core.Compiler.debugMode then "mark-debug" else "no-debug"`,
].join("\n")
export const pythonDefinesSource = ["module Test", "#if FABLE_COMPILER_PYTHON", `let mark = "mark-python"`, "#endif", "#if FOO", "let hidden = 1", "#endif"].join("\n")
export const marksOf = (text) => [...new Set([...text.matchAll(/mark-([A-Za-z0-9_]+)/g)].map((m) => m[1]))].sort()
const standardDefines = ["FABLE_COMPILER", "FABLE_COMPILER_6", "FABLE_STANDALONE"]
export const hostDefines = ["--define:FABLE_COMPILER", "--define:FABLE_COMPILER_6", "--define:FABLE_COMPILER_PYTHON", "--define:CUSTOM", "--define:DEBUG"]
export const marks = (...extra) => [...standardDefines, ...extra].sort()

export const answerKinds = [
    "Loaded", "LoadFailed", "OptionsChanged", "InvalidRequest", "ParsedCode", "CodeCompiled", "FilesCompiled", "CompilerCrashed",
    "Tokenized", "FileNotParsed", "FoundSemanticClassification", "FoundTooltip", "FoundCompletions", "FoundCompletionDescription", "FoundDeclarationLocation", "FoundSymbolUses", "Cancelled",
]

export const sleep = (ms) => new Promise((r) => setTimeout(r, ms))
export const extraRefs = (...names) => names.map((Name) => ({ Name }))
export const errorsOf = (diagnostics) => (diagnostics ?? []).filter((e) => e.Severity === "error")
export const errorMessages = (diagnostics) => errorsOf(diagnostics).map((e) => e.Message)
export const signatureOf = (tooltips) => (tooltips[0]?.Signature ?? []).map((t) => t.Text).join("")
export const importsOf = (code) => [...code.matchAll(/from "([^"]+)"/g)].map((m) => m[1]).sort()
export const missingParts = (found, parts) => parts.filter((part) => !found.includes(part))
export const assertIncludes = (found, part) =>
    assert.deepEqual(missingParts(found, [part]), [], `"${part}" is not in: ${Array.isArray(found) ? found.join(", ") : found}`)

let lastId = 1000
export const nextId = (count = 1) => {
    const id = lastId + 1
    lastId += count
    return id
}

export const loadFields = { RefsDirUrl: "file:///assemblies", Language: "javascript", OtherFSharpOptions: [] }
export const typescriptLoad = {
    Language: "TypeScript",
    ExtraRefs: precompiledInfo ? extraRefs("Fable.Precompiled") : [],
    OtherFSharpOptions: ["--define:FROM_CREATE_CHECKER"],
    PrecompiledInfo: precompiledInfo,
}

const searchDirs = [libDir, precompiledModules, precompiledModules && path.join(precompiledModules, "inline_exprs")].filter(Boolean)

const fetchFile = async (url, { routes, delays, fetched, served }) => {
    fetched.push(url)
    const route = routes.get(url)
    if (route instanceof Error) throw route
    if (route && typeof route === "object" && !Buffer.isBuffer(route)) return route
    const file = route ?? searchDirs
        .map((dir) => path.join(dir, path.basename(url).replace(/\.txt$/, "")))
        .find((candidate) => fs.existsSync(candidate))
    if (!file) return { ok: false, status: 404, statusText: "Not Found" }
    if (delays.has(url)) await sleep(delays.get(url))
    served.push(url)
    const b = Buffer.isBuffer(file) ? file : fs.readFileSync(file)
    return { ok: true, arrayBuffer: async () => b.buffer.slice(b.byteOffset, b.byteOffset + b.byteLength), text: async () => b.toString("utf8") }
}

// The worker needs only the browser globals self, importScripts, postMessage and fetch
export function startWorker({ routes = new Map(), delays = new Map() } = {}) {
    let onMessage = null
    let outOfSync = null
    const answers = []
    const fetched = []
    const served = []
    const consoleErrors = []
    const headroom = []
    const requestHeadroom = []
    const jsonParses = new Map()
    const ctx = {
        console: { ...console, error: (...args) => consoleErrors.push(args.map(String).join(" ")) },
        setTimeout, clearTimeout, setInterval, clearInterval, queueMicrotask,
        performance, crypto, TextDecoder, TextEncoder,
        addEventListener: (kind, fn) => { if (kind === "message") onMessage = fn },
        postMessage: (msg) => answers.push(msg),
        importScripts: (p) => vm.runInContext(fs.readFileSync(path.join(dist, p), "utf8"), ctx, { filename: p }),
        fetch: (url) => fetchFile(url, { routes, delays, fetched, served }),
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

    const desync = (waitingFor, message) => {
        outOfSync ??= waitingFor
        return new Error(message)
    }
    const assertInSync = () => {
        if (outOfSync) throw new Error(`worker out of sync since "${outOfSync}"`)
    }
    const takeAnswer = async (waitingFor) => {
        assertInSync()
        const deadline = Date.now() + answerLimit
        while (!answers.length) {
            if (Date.now() > deadline) throw desync(waitingFor, `no answer to ${waitingFor} after ${answerLimit} ms, see FABLE_WORKER_ANSWER_LIMIT`)
            await sleep(0)
        }
        const [kind, fields] = [].concat(JSON.parse(answers.shift()))
        return { kind, fields, label: `${kind}#${fields?.Id ?? null}` }
    }
    const nextAnswer = async (expected, waitingFor = `the ${expected} answer`) => {
        const { kind, fields } = await takeAnswer(waitingFor)
        if (kind !== expected) throw desync(waitingFor, `${waitingFor}: expected ${expected}, got ${kind}: ${JSON.stringify(fields).slice(0, 600)}`)
        return fields
    }

    const postRaw = (data) => onMessage({ data })
    const post = (request) => postRaw(JSON.stringify(request))
    const worker = {
        ctx, answers, fetched, served, jsonParses, consoleErrors, headroom, requestHeadroom, postRaw, post,
        init: () => ctx.__FABLE_STANDALONE__.init(),
        answer: (expected) => nextAnswer(expected),

        async ask(request, fields, expected) {
            assertInSync()
            const Id = nextId()
            const waitingFor = `${request} (Id ${Id})`
            post([request, { Id, ...fields }])
            const found = await nextAnswer(expected, waitingFor)
            if (found.Id !== Id) desync(waitingFor, "")
            assert.equal(found.Id, Id, `${request}: the ${expected} answer has Id ${found.Id}, the request has Id ${Id}`)
            return found
        },

        // An extra answer can come later, from a timer or a fetch
        async extraAnswers(waitMs) {
            await sleep(waitMs)
            const extra = []
            while (answers.length) extra.push((await takeAnswer("an extra answer")).label)
            return extra
        },

        async burst(send, count) {
            const received = []
            send()
            while (received.length < count) {
                received.push((await takeAnswer(`a burst of ${count} requests (received: ${received.join(", ")})`)).label)
            }
            received.push(...await worker.extraAnswers(1000))
            return received
        },

        load: (fields = {}, expected = "Loaded") => worker.ask("CreateChecker", { ...loadFields, ...fields }, expected),

        changeOptions: (language, options = [], fields = {}) =>
            worker.ask("ChangeOptions", { Language: language, OtherFSharpOptions: options, ...fields }, "OptionsChanged"),

        compileFiles: (files, filesToEmit = []) => worker.ask("CompileFiles", { Files: files, FilesToEmit: filesToEmit }, "FilesCompiled"),

        async compile(code, language) {
            if (language) await worker.changeOptions(language)
            const { Code, Diagnostics, Language, Stats } = await worker.ask("CompileCode", { Code: code }, "CodeCompiled")
            return { code: Code, diagnostics: Diagnostics, language: Language, checker: Stats.FCS_checker }
        },

        newChecker(options = [], { language, refs = references, read = readAllBytes, manager = worker.init() } = {}) {
            return { manager, checker: manager.CreateChecker(refs, read, options, language) }
        },
    }
    return worker
}

export async function startLoadedWorker(fields = {}, options = {}) {
    const worker = startWorker(options)
    await worker.load(fields)
    return worker
}

export function useWorker({ load, ...options } = {}) {
    let current = null
    before(async () => {
        current = startWorker(options)
        if (load) await current.load(load)
    })
    after(() => { current = null })
    return new Proxy({}, {
        get(_, key) {
            if (!current) throw new Error("the worker of a describe is used outside its hooks and tests")
            return current[key]
        },
    })
}
