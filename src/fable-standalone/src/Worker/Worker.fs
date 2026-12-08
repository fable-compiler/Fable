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
        FableOptions: string[]
        Language: string
        PrecompiledInfo: PrecompiledState option
    }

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
    | "js"
    | "javascript" -> "fable-library-js"
    | "rs"
    | "rust" -> "fable-library-rust"
    | "beam"
    | "erlang" -> "fable-library-beam"
    | _ -> failwith $"Unsupported language: %s{language}"

type SourceWriter(sourceMaps: bool, language: string) =
    let sb = System.Text.StringBuilder()

    interface Fable.Standalone.IWriter with
        member _.Write(str) =
            async { return sb.Append(str) |> ignore }

        member _.MakeImportPath(path) =
            match language.ToLowerInvariant() with
            | "py"
            | "python" -> path.Replace("/", ".").Replace("-", "_").Replace(".py", "").ToLowerInvariant()
            | _ -> path

        member _.AddSourceMapping(mapping) = ()
        member _.Dispose() = ()

    member _.Result = sb.ToString()

// detect (and remove) the non-F# compiler options to avoid changing msg contract
let private nonFSharpOptions =
    set [ "--typedArrays"; "--clampByteArrays"; "--sourceMaps" ]

let private splitOptions (otherFSharpOptions: string[]) =
    otherFSharpOptions |> Array.partition (fun x -> Set.contains x nonFSharpOptions)

let private createFableState (request: Request.CreateChecker) =
    async {
        let fableOptions, otherFSharpOptions = splitOptions request.OtherFSharpOptions

        let getBlobUrl name =
            request.RefsDirUrl.TrimEnd('/')
            + "/"
            + name
            + ".dll"
            + (defaultArg request.RefsExtraSuffix "")

        let manager = FableInit.init ()

        // A precompiled library is only readable by the Fable that wrote it
        let precompiledFiles =
            request.PrecompiledInfo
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

        let references =
            Array.append Fable.Metadata.coreAssemblies (defaultArg request.ExtraRefs [||])

        let! reader = getAssemblyReader (getBlobUrl, references) |> Async.AwaitPromise

        let (checker, checkerTime) =
            measureTime (fun () -> manager.CreateChecker(references, reader, otherFSharpOptions, request.Language)) ()

        return
            {
                Manager = manager
                Checker = checker
                LoadTime = checkerTime
                References = references
                Reader = reader
                OtherFSharpOptions = otherFSharpOptions
                FableOptions = fableOptions
                Language = request.Language
                PrecompiledInfo = precompiledFiles
            }
    }

let private changeOptions (fable: FableState) (request: Request.ChangeOptions) =
    let fableOptions, otherFSharpOptions = splitOptions request.OtherFSharpOptions

    let fable =
        if
            fable.OtherFSharpOptions = otherFSharpOptions
            && fableLibraryDir fable.Language = fableLibraryDir request.Language
        then
            fable
        else
            let (checker, checkerTime) =
                measureTime
                    (fun () ->
                        fable.Manager.CreateChecker(
                            fable.References,
                            fable.Reader,
                            otherFSharpOptions,
                            request.Language
                        )
                    )
                    ()

            { fable with
                Checker = checker
                LoadTime = checkerTime
            }

    { fable with
        OtherFSharpOptions = otherFSharpOptions
        FableOptions = fableOptions
        Language = request.Language
    }

let private emitFile (fable: FableState) (parseResults: IParseAndCheckResults) fileName =
    async {
        let typedArrays =
            if Array.contains "--typedArrays" fable.FableOptions then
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
                        fableLibraryDir fable.Language,
                        parseResults,
                        fileName,
                        typedArrays,
                        fable.Language
                    )
                )
                ()

        // Print target language AST
        let writer =
            new SourceWriter(Array.contains "--sourceMaps" fable.FableOptions, fable.Language)

        do! fable.Manager.PrintTargetAst(res, writer)

        return writer.Result, res.FableErrors, fableTransformTime
    }

let private toManagerPrecompiledInfo (state: PrecompiledState) =
    { new IPrecompiledInfo with
        // Fable.Naming.fablePrecompile; the worker cannot reference Fable.Transforms
        member _.DllPath = "Fable.Precompiled.dll"

        member _.TryGetRootModule(normalizedFullPath) =
            Map.tryFind normalizedFullPath state.Files |> Option.map (fun f -> f.RootModule)

        member _.TryGetOutPath(normalizedFullPath) =
            Map.tryFind normalizedFullPath state.Files |> Option.bind (fun f -> f.OutPath)

        member _.InlineExprHeaders = state.InlineExprHeaders
        member _.ReadInlineExprsChunk(index) = state.InlineExprChunks[index]
    }

let private compileCode (fable: FableState) fileName fsharpNames fsharpCodes =
    async {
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
                    let! code, fableErrors, fableTransformTime = emitFile fable parseResults fileName

                    return code, Array.append parseResults.Errors fableErrors, fableTransformTime
            }

        let stats: CompileStats =
            {
                FCS_checker = fable.LoadTime
                FCS_parsing = parsingTime
                Fable_transform = fableTransformTime
            }

        return (compiledCode, errors, stats)
    }

let private compileFiles (fable: FableState) fsharpNames fsharpCodes (filesToEmit: string[]) =
    async {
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
                let! code, fableErrors, transformTime = emitFile fable parseResults fileName

                compiledCode.Add code
                errors.AddRange fableErrors
                fableTransformTime <- fableTransformTime + transformTime

        let stats: CompileStats =
            {
                FCS_checker = fable.LoadTime
                FCS_parsing = parsingTime
                Fable_transform = fableTransformTime
            }

        return (compiledCode.ToArray(), errors.ToArray(), stats)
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

let private fileOf (file: string option) = defaultArg file FILE_NAME

let private handle (state: State) (msg: Result<WorkerRequest, string>) =
    async {
        match state.Fable, msg with

        | None, Ok(CreateChecker request) ->

            try
                let! fable = createFableState request

                state.Worker.Post(Loaded { Version = fable.Manager.Version })
                return { state with Fable = Some fable }
            with err ->
                JS.console.error ("Cannot create F# checker", err)
                state.Worker.Post(LoadFailed { Message = err.Message })
                return state

        | None, Error error ->
            JS.console.error ("Cannot decode the CreateChecker request", error)

            // Thoth prints the whole value that it rejects
            let error =
                if error.Length > 500 then
                    error.Substring(0, 500) + "..."
                else
                    error

            state.Worker.Post(LoadFailed { Message = $"Cannot decode the CreateChecker request: %s{error}" })
            return state

        // These combination of messages are ignored
        | None, _
        | Some _, Error _
        | Some _, Ok(CreateChecker _) -> return state

        | Some fable, Ok(ChangeOptions request) -> return { state with Fable = Some(changeOptions fable request) }

        | Some fable, Ok(ParseCode request) ->
            let res =
                fable.Manager.ParseAndCheckFileInProject(
                    fable.Checker,
                    FILE_NAME,
                    PROJECT_NAME,
                    [| FILE_NAME |],
                    [| request.Code |]
                )

            ParsedCode { Errors = res.Errors } |> state.Worker.Post

            return { state with CurrentResults = state.CurrentResults.Add(FILE_NAME, res) }

        | Some fable, Ok(ParseFile request) ->
            let names = request.Files |> Array.map (fun x -> x.Name)
            let contents = request.Files |> Array.map (fun x -> x.Content)

            let res =
                fable.Manager.ParseAndCheckFileInProject(fable.Checker, request.File, PROJECT_NAME, names, contents)

            ParsedCode { Errors = res.Errors } |> state.Worker.Post

            return { state with CurrentResults = state.CurrentResults.Add(request.File, res) }

        | Some fable, Ok(CompileCode request) ->
            try
                let! (compiledCode, errors, stats) =
                    compileCode fable FILE_NAME [| FILE_NAME |] [| request.Code |]

                CompilationFinished
                    {
                        Code = compiledCode
                        Language = fable.Language
                        Errors = errors
                        Stats = stats
                    }
                |> state.Worker.Post
            with er ->
                JS.console.error er
                CompilerCrashed { Message = describeError er } |> state.Worker.Post

            return state

        | Some fable, Ok(CompileFiles request) ->
            try
                let codes = request.Files |> Array.map (fun c -> c.Content)

                let names =
                    request.Files
                    |> Array.mapi (fun i c ->
                        if c.Name = "" then
                            $"test{i}.fs"
                        else
                            c.Name
                    )

                let filesToEmit =
                    match request.FilesToEmit with
                    | Some filesToEmit when not (Array.isEmpty filesToEmit) -> filesToEmit
                    | _ -> names

                let! (code, errors, stats) = compileFiles fable names codes filesToEmit

                CompilationsFinished
                    {
                        Code = code
                        Language = fable.Language
                        Errors = errors
                        Stats = stats
                    }
                |> state.Worker.Post
            with er ->
                JS.console.error er
                CompilerCrashed { Message = describeError er } |> state.Worker.Post

            return state

        | Some fable, Ok(Tokenize request) ->
            Tokenized
                {
                    Id = request.Id
                    Lines = fable.Manager.Tokenize(request.Source, defaultArg request.Defines [||])
                }
            |> state.Worker.Post

            return state

        | Some fable, Ok(GetSemanticClassification request) ->
            let items =
                match state.CurrentResults.TryFind(fileOf request.File) with
                | None -> [||]
                | Some res -> fable.Manager.GetSemanticClassification(res)

            FoundSemanticClassification
                {
                    Id = request.Id
                    Items = items
                }
            |> state.Worker.Post

            return state

        | Some fable, Ok(GetTooltip request) ->
            let tooltips =
                match state.CurrentResults.TryFind(fileOf request.File) with
                | None -> [||]
                | Some res -> fable.Manager.GetToolTips(res, request.Line, request.Column, request.LineText)

            FoundTooltip
                {
                    Id = request.Id
                    Tooltips = tooltips
                }
            |> state.Worker.Post

            return state

        | Some fable, Ok(GetCompletions request) ->
            let items =
                match state.CurrentResults.TryFind(fileOf request.File) with
                | None -> [||]
                | Some res ->
                    fable.Manager.GetCompletionsAtLocation(res, request.Line, request.Column, request.LineText)

            FoundCompletions
                {
                    Id = request.Id
                    Items = items |> Array.map _.Completion
                }
            |> state.Worker.Post

            return { state with CurrentCompletions = items }

        | Some _, Ok(GetCompletionDescription request) ->
            let tooltips =
                match Array.tryItem request.Index state.CurrentCompletions with
                | None -> [||]
                | Some item -> item.GetDescription()

            FoundCompletionDescription
                {
                    Id = request.Id
                    Tooltips = tooltips
                }
            |> state.Worker.Post

            return state

        | Some fable, Ok(GetDeclarationLocation request) ->
            let location =
                match state.CurrentResults.TryFind(fileOf request.File) with
                | None -> DeclarationLocation.NotFound "file not parsed"
                | Some res -> fable.Manager.GetDeclarationLocation(res, request.Line, request.Column, request.LineText)

            FoundDeclarationLocation
                {
                    Id = request.Id
                    Location = location
                }
            |> state.Worker.Post

            return state

        | Some fable, Ok(GetSymbolUses request) ->
            let uses =
                symbolUsesAt
                    fable
                    (state.CurrentResults.TryFind(fileOf request.File))
                    request.Line
                    request.Column
                    request.LineText

            FoundSymbolUses
                {
                    Id = request.Id
                    Uses = uses
                }
            |> state.Worker.Post

            return state
    }

let private requestDecoder: Decoder<Result<WorkerRequest, string>> =
    fun path value ->
        match Decode.index 0 Decode.string path value with
        | Ok "CreateChecker" -> Ok(Decode.fromValue path WorkerRequest.Decoder value)
        | _ -> WorkerRequest.Decoder path value |> Result.map Ok

let rec loop (box: MailboxProcessor<Result<WorkerRequest, string>>) (state: State) =
    async {
        let! msg = box.Receive()

        let! state =
            async {
                try
                    return! handle state msg
                with er ->
                    JS.console.error er
                    CompilerCrashed { Message = describeError er } |> state.Worker.Post
                    return state
            }

        return! loop box state
    }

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
