module Fable.WebWorker.Main

open Fable.Core
open Fable.Core.JsInterop
open Thoth.Json
open Fable.Standalone
open Fable.WebWorker

let FILE_NAME = "test.fs"
let PROJECT_NAME = "project.fsproj"

type IFableInit =
    abstract member init: unit -> IFableManager

[<Global>]
let self: obj = jsNative

[<Global>]
let importScripts (_path: string) : unit = jsNative

// Load FCS+Fable bundle
importScripts "bundle.min.js"

[<Global("__FABLE_STANDALONE__")>]
let FableInit: IFableInit = jsNative

let getAssemblyReader (_getBlobUrl: string -> string, _refs: string[]) : JS.Promise<string -> byte[]> =
    importMember "./util.js"

let escapeJsStringLiteral (str: string) : string = importMember "./util.js"

let measureTime f arg =
    let before: float = self?performance?now()
    let res = f arg
    let after: float = self?performance?now()
    res, after - before

type PrecompiledState =
    {
        Files: Map<string, PrecompiledFile>
        InlineExprHeaders: string[]
        InlineExprChunks: string[]
    }

type FableState =
    {
        Manager: IFableManager
        Checker: IChecker
        LoadTime: float
        References: string[]
        Reader: string -> byte[]
        OtherFSharpOptions: string[]
        Language: string option
        PrecompiledInfo: PrecompiledState option
    }

type FableStateConfig =
    | Init of
        refsDirUrl: string *
        extraRefs: string[] *
        refsExtraSuffix: string option *
        precompiledInfo: PrecompiledInfo option
    | Initialized of FableState

type State =
    {
        Fable: FableState option
        Worker: ObservableWorker<Result<WorkerRequest, string>>
        CurrentResults: Map<string, IParseAndCheckResults>
        CurrentCompletions: CompletionItem[]
    }

/// Map a REPL language string to its fable-library directory name (used as the
/// base path for generated library imports).
let private fableLibraryDir (language: string) =
    match language.ToLowerInvariant() with
    | "ts"
    | "typescript" -> "fable-library-ts"
    | "py"
    | "python" -> "fable-library-py"
    | "php" -> "fable-library-php"
    | "dart" -> "fable-library-dart"
    | "rs"
    | "rust" -> "fable-library-rust"
    | "beam"
    | "erlang" -> "fable-library-beam"
    | _ -> "fable-library-js"

type SourceWriter(sourceMaps: bool, language: string, precompiledInfo: PrecompiledState option) =
    let sb = System.Text.StringBuilder()

    interface Fable.Standalone.IWriter with
        member _.Write(str) =
            async { return sb.Append(str) |> ignore }

        member _.MakeImportPath(path) =
            // An import into a precompiled library points at the .fs it came from
            let path =
                precompiledInfo
                |> Option.bind (fun info -> Map.tryFind path info.Files)
                |> Option.bind (fun file -> file.OutPath)
                |> Option.defaultValue path

            match language with
            | "Python" -> path.Replace("/", ".").Replace("-", "_").Replace(".py", "").ToLowerInvariant()
            | _ -> path

        member _.AddSourceMapping(mapping) = ()
        member _.Dispose() = ()

    member _.Result = sb.ToString()

let makeFableState (config: FableStateConfig) otherFSharpOptions (language: string option) =
    async {
        match config with
        | Init(refsDirUrl, extraRefs, refsExtraSuffix, precompiledInfo) ->
            let getBlobUrl name =
                refsDirUrl.TrimEnd('/') + "/" + name + ".dll" + (defaultArg refsExtraSuffix "")

            let manager = FableInit.init ()

            // A precompiled library is only readable by the Fable that wrote it
            let precompiledFiles =
                precompiledInfo
                |> Option.map (fun info ->
                    if info.CompilerVersion <> manager.Version then
                        failwith
                            $"Library was precompiled using Fable v%s{info.CompilerVersion} but you're using v%s{manager.Version}. Please use same version."

                    {
                        Files = info.Files |> Array.map (fun f -> f.Path, f) |> Map
                        InlineExprHeaders = info.InlineExprHeaders
                        InlineExprChunks = info.InlineExprChunks
                    }
                )

            let references = Array.append Fable.Metadata.coreAssemblies extraRefs

            let! reader = getAssemblyReader (getBlobUrl, references) |> Async.AwaitPromise

            let (checker, checkerTime) =
                measureTime
                    (fun () -> manager.CreateChecker(references, reader, otherFSharpOptions, ?language = language))
                    ()

            return
                {
                    Manager = manager
                    Checker = checker
                    LoadTime = checkerTime
                    References = references
                    Reader = reader
                    OtherFSharpOptions = otherFSharpOptions
                    Language = language
                    PrecompiledInfo = precompiledFiles
                }

        | Initialized fable ->
            // We don't need to recreate the checker
            let sameLanguage =
                Option.map fableLibraryDir fable.Language = Option.map fableLibraryDir language

            if fable.OtherFSharpOptions = otherFSharpOptions && sameLanguage then
                return fable
            else
                let (checker, checkerTime) =
                    measureTime
                        (fun () ->
                            fable.Manager.CreateChecker(
                                fable.References,
                                fable.Reader,
                                otherFSharpOptions,
                                ?language = language
                            )
                        )
                        ()

                return
                    { fable with
                        Checker = checker
                        LoadTime = checkerTime
                        OtherFSharpOptions = otherFSharpOptions
                        Language = language
                    }
    }

// detect (and remove) the non-F# compiler options to avoid changing msg contract
let private nonFSharpOptions =
    set [ "--typedArrays"; "--clampByteArrays"; "--sourceMaps" ]

let private splitOptions (otherFSharpOptions: string[]) =
    otherFSharpOptions |> Array.partition (fun x -> Set.contains x nonFSharpOptions)

let private emitFile fable (parseResults: IParseAndCheckResults) fileName language (fableOptions: string[]) =
    async {
        let typedArrays =
            if Array.contains "--typedArrays" fableOptions then
                Some true
            else
                None

        // Fable's JS Async runs each bind's continuation inside the caller's frame and only
        // unwinds every 2000 of them, so printing the previous file leaves this one partway up a
        // sawtooth. Sleep resumes from a timer callback, i.e. an empty stack, which
        // CompileToTargetAst needs because it recurses over the whole AST.
        do! Async.Sleep 0

        let (res, fableTransformTime) =
            measureTime
                (fun () ->
                    fable.Manager.CompileToTargetAst(
                        fableLibraryDir language,
                        parseResults,
                        fileName,
                        typedArrays,
                        language
                    )
                )
                ()

        // Print target language AST
        let writer =
            new SourceWriter(Array.contains "--sourceMaps" fableOptions, language, fable.PrecompiledInfo)

        do! fable.Manager.PrintTargetAst(res, writer)

        return writer.Result, res.FableErrors, fableTransformTime
    }

let private toManagerPrecompiledInfo (state: PrecompiledState) =
    { new IPrecompiledInfo with
        // Fable.Naming.fablePrecompile; the worker cannot reference Fable.Transforms
        member _.DllPath = "Fable.Precompiled.dll"

        member _.TryGetRootModule(normalizedFullPath) =
            Map.tryFind normalizedFullPath state.Files |> Option.map (fun f -> f.RootModule)

        member _.InlineExprHeaders = state.InlineExprHeaders
        member _.ReadInlineExprsChunk(index) = state.InlineExprChunks[index]
    }

let private compileCode fable fileName fsharpNames fsharpCodes language otherFSharpOptions =
    async {
        let fableOptions, otherFSharpOptions = splitOptions otherFSharpOptions

        let! fable = makeFableState (Initialized fable) otherFSharpOptions (Some language)

        let (parseResults, parsingTime) =
            measureTime
                (fun () ->
                    fable.Manager.ParseAndCheckFileInProject(
                        fable.Checker,
                        fileName,
                        PROJECT_NAME,
                        fsharpNames,
                        fsharpCodes,
                        ?precompiledInfo = (fable.PrecompiledInfo |> Option.map toManagerPrecompiledInfo)
                    )
                )
                ()

        let! compiledCode, errors, fableTransformTime =
            async {
                if
                    parseResults.Errors
                    |> Array.exists (fun e -> e.Severity = DiagnosticSeverity.Error)
                then
                    return "", parseResults.Errors, 0.
                else
                    let! code, fableErrors, fableTransformTime =
                        emitFile fable parseResults fileName language fableOptions

                    return code, Array.append parseResults.Errors fableErrors, fableTransformTime
            }

        let stats: CompileStats =
            {
                FCS_checker = fable.LoadTime
                FCS_parsing = parsingTime
                Fable_transform = fableTransformTime
            }

        return (fable, compiledCode, errors, stats)
    }

let private compileFiles fable fsharpNames fsharpCodes (filesToEmit: string[]) language otherFSharpOptions =
    async {
        let fableOptions, otherFSharpOptions = splitOptions otherFSharpOptions

        let! fable = makeFableState (Initialized fable) otherFSharpOptions (Some language)

        let (parseResults, parsingTime) =
            measureTime
                (fun () ->
                    fable.Manager.ParseAndCheckProject(
                        fable.Checker,
                        PROJECT_NAME,
                        fsharpNames,
                        fsharpCodes,
                        ?precompiledInfo = (fable.PrecompiledInfo |> Option.map toManagerPrecompiledInfo)
                    )
                )
                ()

        let errors = ResizeArray parseResults.Errors
        let mutable fableTransformTime = 0.
        let compiledCode = ResizeArray()

        if
            not (
                parseResults.Errors
                |> Array.exists (fun e -> e.Severity = DiagnosticSeverity.Error)
            )
        then
            for fileName in filesToEmit do
                let! code, fableErrors, transformTime =
                    emitFile fable parseResults fileName language fableOptions

                compiledCode.Add code
                errors.AddRange fableErrors
                fableTransformTime <- fableTransformTime + transformTime

        let stats: CompileStats =
            {
                FCS_checker = fable.LoadTime
                FCS_parsing = parsingTime
                Fable_transform = fableTransformTime
            }

        return (fable, compiledCode.ToArray(), errors.ToArray(), stats)
    }

let private describeError (er: exn) =
    match er?stack with
    | null -> er.Message
    | stack -> er.Message + "\n" + string<obj> stack

let private truncate (s: string) =
    if s.Length > 80 then
        s.Substring(0, 80) + "..."
    else
        s

let private symbolUsesAt (fable: FableState) (results: IParseAndCheckResults option) line col lineText =
    match results with
    | None -> [||]
    | Some res ->
        match fable.Manager.GetSymbolAtLocation(res, line, col, lineText) with
        | None -> [||]
        | Some symbol -> fable.Manager.GetUsesOfSymbolInFile(res, symbol)

let rec loop (box: MailboxProcessor<Result<WorkerRequest, string>>) (state: State) =
    async {

        let! msg = box.Receive()

        match state.Fable, msg with

        | None, Ok(CreateChecker(refsDirUrl, extraRefs, refsExtraSuffix, otherFSharpOptions, precompiledInfo)) ->

            try
                let _, otherFSharpOptions = splitOptions otherFSharpOptions

                let! fable =
                    makeFableState
                        (Init(refsDirUrl, extraRefs, refsExtraSuffix, precompiledInfo))
                        otherFSharpOptions
                        None

                state.Worker.Post(Loaded fable.Manager.Version)
                return! loop box { state with Fable = Some fable }
            with err ->
                JS.console.error ("Cannot create F# checker", err) // Beware, you might be catching an exception from the next recursion of loop
                state.Worker.Post(LoadFailed err.Message)
                return! loop box state

        | None, Error error ->
            JS.console.error ("Cannot decode the CreateChecker request", error)

            // Thoth prints the whole value that it rejects
            let error =
                if error.Length > 500 then
                    error.Substring(0, 500) + "..."
                else
                    error

            state.Worker.Post(LoadFailed $"Cannot decode the CreateChecker request: %s{error}")
            return! loop box state

        // These combination of messages are ignored
        | None, _
        | Some _, Error _
        | Some _, Ok(CreateChecker _) -> return! loop box state

        | Some fable, Ok(ParseCode(fsharpCode, otherFSharpOptions)) ->
            let _, otherFSharpOptions = splitOptions otherFSharpOptions
            let! fable = makeFableState (Initialized fable) otherFSharpOptions fable.Language

            let res =
                fable.Manager.ParseAndCheckFileInProject(
                    fable.Checker,
                    FILE_NAME,
                    PROJECT_NAME,
                    [| FILE_NAME |],
                    [| fsharpCode |]
                )

            ParsedCode res.Errors |> state.Worker.Post

            return!
                loop
                    box
                    { state with
                        Fable = Some fable
                        CurrentResults = state.CurrentResults.Add(FILE_NAME, res)
                    }

        | Some fable, Ok(ParseFile(file, fsharpCode, otherFSharpOptions)) ->
            try
                let _, otherFSharpOptions = splitOptions otherFSharpOptions
                let! fable = makeFableState (Initialized fable) otherFSharpOptions fable.Language

                let names = fsharpCode |> Array.map (fun x -> x.Name)
                let contents = fsharpCode |> Array.map (fun x -> x.Content)

                let res =
                    fable.Manager.ParseAndCheckFileInProject(fable.Checker, file, PROJECT_NAME, names, contents)

                ParsedCode res.Errors |> state.Worker.Post

                let newResults = state.CurrentResults.Add(file, res)

                return!
                    loop
                        box
                        { state with
                            Fable = Some fable
                            CurrentResults = newResults
                        }
            with err ->
                JS.console.error ("ParseNamedCode", err)
                return! loop box state

        | Some fable, Ok(CompileCode(fsharpCode, language, otherFSharpOptions)) ->
            let! fable =
                async {
                    try
                        let! (fable, compiledCode, errors, stats) =
                            compileCode fable FILE_NAME ([| FILE_NAME |]) ([| fsharpCode |]) language otherFSharpOptions

                        CompilationFinished(compiledCode, language, errors, stats) |> state.Worker.Post
                        return fable
                    with er ->
                        JS.console.error er
                        CompilerCrashed(describeError er) |> state.Worker.Post
                        return fable
                }

            return! loop box { state with Fable = Some fable }

        | Some fable, Ok(CompileFiles(fsharpCode, filesToEmit, language, otherFSharpOptions)) ->
            let! fable =
                async {
                    try
                        let codes = fsharpCode |> Array.map (fun c -> c.Content)

                        let names =
                            fsharpCode
                            |> Array.mapi (fun i c ->
                                if c.Name = "" then
                                    $"test{i}.fs"
                                else
                                    c.Name
                            )

                        let filesToEmit =
                            if Array.isEmpty filesToEmit then
                                names
                            else
                                filesToEmit

                        let! (fable, code, errors, stats) =
                            compileFiles fable names codes filesToEmit language otherFSharpOptions

                        CompilationsFinished(code, language, errors, stats) |> state.Worker.Post
                        return fable
                    with er ->
                        JS.console.error er
                        CompilerCrashed(describeError er) |> state.Worker.Post
                        return fable
                }

            return! loop box { state with Fable = Some fable }

        | Some fable, Ok(Tokenize(id, source, defines)) ->
            Tokenized(id, fable.Manager.Tokenize(source, defines)) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetSemanticClassification id) ->
            let items =
                match FILE_NAME |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetSemanticClassification(res)

            FoundSemanticClassification(id, items) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetSemanticClassificationForFile(id, file)) ->
            let items =
                match file |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetSemanticClassification(res)

            FoundSemanticClassification(id, items) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetTooltip(id, line, col, lineText)) ->
            let tooltips =
                match FILE_NAME |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetToolTips(res, int line, int col, lineText)

            FoundTooltip(id, tooltips) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetCompletions(id, line, col, lineText)) ->
            let items =
                match FILE_NAME |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetCompletionsAtLocation(res, int line, int col, lineText)

            FoundCompletions(id, items |> Array.map _.Completion) |> state.Worker.Post

            return! loop box { state with CurrentCompletions = items }

        | Some fable, Ok(GetSymbolUses(id, line, col, lineText)) ->
            let uses =
                symbolUsesAt fable (state.CurrentResults.TryFind FILE_NAME) (int line) (int col) lineText

            FoundSymbolUses(id, uses) |> state.Worker.Post
            return! loop box state

        | Some _, Ok(GetCompletionDescription(id, index)) ->
            let tooltips =
                match Array.tryItem index state.CurrentCompletions with
                | None -> [||]
                | Some item -> item.GetDescription()

            FoundCompletionDescription(id, tooltips) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetDeclarationLocation(id, line, col, lineText)) ->
            let location =
                match FILE_NAME |> state.CurrentResults.TryFind with
                | None -> DeclarationLocation.NotFound "file not parsed"
                | Some res -> fable.Manager.GetDeclarationLocation(res, int line, int col, lineText)

            FoundDeclarationLocation(id, location) |> state.Worker.Post

            return! loop box state

        | Some fable, Ok(GetTooltipForFile(id, file, line, col, lineText)) ->
            let tooltips =
                match file |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetToolTips(res, int line, int col, lineText)

            FoundTooltip(id, tooltips) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetCompletionsForFile(id, file, line, col, lineText)) ->
            let items =
                match file |> state.CurrentResults.TryFind with
                | None -> [||]
                | Some res -> fable.Manager.GetCompletionsAtLocation(res, int line, int col, lineText)

            FoundCompletions(id, items |> Array.map (fun item -> item.Completion))
            |> state.Worker.Post

            return! loop box { state with CurrentCompletions = items }

        | Some fable, Ok(GetSymbolUsesForFile(id, file, line, col, lineText)) ->
            let uses =
                symbolUsesAt fable (state.CurrentResults.TryFind file) (int line) (int col) lineText

            FoundSymbolUses(id, uses) |> state.Worker.Post
            return! loop box state

        | Some fable, Ok(GetDeclarationLocationForFile(id, file, line, col, lineText)) ->
            let location =
                match file |> state.CurrentResults.TryFind with
                | None -> DeclarationLocation.NotFound "file not parsed"
                | Some res -> fable.Manager.GetDeclarationLocation(res, int line, int col, lineText)

            FoundDeclarationLocation(id, location) |> state.Worker.Post

            return! loop box state
    }

let private requestDecoder: Decoder<Result<WorkerRequest, string>> =
    fun path value ->
        match Decode.index 0 Decode.string path value with
        | Ok "CreateChecker" -> Ok(Decode.fromValue path WorkerRequest.Decoder value)
        | _ -> WorkerRequest.Decoder path value |> Result.map Ok

let worker = ObservableWorker(self, requestDecoder)

let box =
    MailboxProcessor.Start(fun box ->
        {
            Fable = None
            Worker = worker
            CurrentResults = Map.empty
            CurrentCompletions = [||]
        }
        |> loop box
    )

worker |> Observable.add box.Post
