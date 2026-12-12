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

[<Global>]
let queueMicrotask (_callback: unit -> unit) : unit = jsNative

// Load FCS+Fable bundle
importScripts "bundle.min.js"

[<Global("__FABLE_STANDALONE__")>]
let FableInit: IFableInit = jsNative

let getAssemblyReader (_getBlobUrl: string -> string, _refs: string[]) : JS.Promise<string -> byte[]> =
    importMember "./util.js"

let fetchInlineExprChunks (_urls: string[]) : JS.Promise<string[]> = importMember "./util.js"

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
        TypedArrays: bool option
        Language: string
        PrecompiledInfo: PrecompiledState option
        FableLibraryUrl: string option
    }

type State =
    {
        Fable: FableState option
        CurrentResults: Map<string, IParseAndCheckResults>
        CurrentCompletions: CompletionItem[]
        LastCodeFile: string
    }

// A Map.empty made in the request handler has a comparer closure that keeps the previous state alive
let private emptyState =
    {
        Fable = None
        CurrentResults = Map.empty
        CurrentCompletions = [||]
        LastCodeFile = FILE_NAME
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

let private fableLibrary (fable: FableState) =
    match fableLibraryDir fable.Language, fable.FableLibraryUrl with
    | ("fable-library-js" | "fable-library-ts"), Some url -> url
    | dir, _ -> dir

type SourceWriter(language: string) =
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

let private createChecker (manager: IFableManager) references reader otherFSharpOptions language =
    measureTime
        (fun () ->
            let checker =
                manager.CreateChecker(references, reader, otherFSharpOptions, language)

            // The checker imports the assemblies at its first use. ClearCache is a first use.
            try
                manager.ClearCache checker
            with er ->
                failwith $"Cannot import the assemblies: %s{er.Message}"

            checker
        )
        ()

let private createFableState (request: Request.CreateChecker) =
    async {
        let extraRefs = defaultArg request.ExtraRefs [||]

        let urls =
            extraRefs
            |> Array.choose (fun extra -> extra.Url |> Option.map (fun url -> extra.Name, url))
            |> Map

        let getBlobUrl name =
            match Map.tryFind name urls with
            | Some url -> url
            | None ->
                request.RefsDirUrl.TrimEnd('/')
                + "/"
                + name
                + ".dll"
                + (defaultArg request.RefsExtraSuffix "")

        let manager = FableInit.init ()

        // A precompiled library is only readable by the Fable that wrote it
        let! precompiledInfo =
            async {
                match request.PrecompiledInfo with
                | None -> return None
                | Some info ->
                    if info.CompilerVersion <> manager.Version then
                        failwith
                            $"Library was precompiled using Fable v%s{info.CompilerVersion} but you're using v%s{manager.Version}. Please use same version."

                    let headers =
                        if Array.isEmpty info.InlineExprChunkUrls then
                            [||]
                        else
                            info.InlineExprHeaders

                    if info.InlineExprChunkUrls.Length <> headers.Length then
                        failwith
                            $"PrecompiledInfo has %d{info.InlineExprChunkUrls.Length} InlineExprChunkUrls and %d{headers.Length} InlineExprHeaders. Give one URL for each header, or no URL."

                    let! chunks = fetchInlineExprChunks info.InlineExprChunkUrls |> Async.AwaitPromise

                    return
                        Some
                            {
                                Files = info.Files |> Array.map (fun f -> f.Path, f) |> Map
                                InlineExprHeaders = headers
                                InlineExprChunks = chunks
                            }
            }

        let references =
            extraRefs
            |> Array.map _.Name
            |> Array.append Fable.Metadata.coreAssemblies
            |> Array.distinct

        let! reader = getAssemblyReader (getBlobUrl, references) |> Async.AwaitPromise

        let (checker, checkerTime) =
            createChecker manager references reader request.OtherFSharpOptions request.Language

        return
            {
                Manager = manager
                Checker = checker
                LoadTime = checkerTime
                References = references
                Reader = reader
                OtherFSharpOptions = request.OtherFSharpOptions
                TypedArrays = request.TypedArrays
                Language = request.Language
                PrecompiledInfo = precompiledInfo
                FableLibraryUrl = request.FableLibraryUrl
            }
    }

let private changeOptions (fable: FableState) (request: Request.ChangeOptions) =
    let fable =
        if
            fable.OtherFSharpOptions = request.OtherFSharpOptions
            && fableLibraryDir fable.Language = fableLibraryDir request.Language
        then
            fable
        else
            let (checker, checkerTime) =
                createChecker fable.Manager fable.References fable.Reader request.OtherFSharpOptions request.Language

            { fable with
                Checker = checker
                LoadTime = checkerTime
            }

    { fable with
        OtherFSharpOptions = request.OtherFSharpOptions
        TypedArrays = request.TypedArrays
        Language = request.Language
    }

let private emitFile (fable: FableState) (parseResults: IParseAndCheckResults) fileName =
    async {
        // Fable's JS Async runs each bind's continuation inside the caller's frame and only
        // unwinds every 2000 of them, so printing the previous file leaves this one partway up a
        // sawtooth. Sleep resumes from a timer callback, i.e. an empty stack, which
        // CompileToTargetAst needs because it recurses over the whole AST.
        do! Async.Sleep 0

        let (res, fableTransformTime) =
            measureTime
                (fun () ->
                    fable.Manager.CompileToTargetAst(
                        fableLibrary fable,
                        parseResults,
                        fileName,
                        fable.TypedArrays,
                        fable.Language
                    )
                )
                ()

        // Print target language AST
        let writer = new SourceWriter(fable.Language)

        do! fable.Manager.PrintTargetAst(res, writer)

        return writer.Result, res.FableErrors, fableTransformTime
    }

let private makeManagerPrecompiledInfo (state: PrecompiledState) =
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

let private managerPrecompiledInfos =
    JS.Constructors.WeakMap.Create<PrecompiledState, IPrecompiledInfo>()

/// The manager keeps the inline expressions that it decoded for an IPrecompiledInfo object
let private toManagerPrecompiledInfo (state: PrecompiledState) =
    if not (managerPrecompiledInfos.has state) then
        managerPrecompiledInfos.set (state, makeManagerPrecompiledInfo state) |> ignore

    managerPrecompiledInfos.get state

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

        return (parseResults, compiledCode, errors, stats)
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

let private codeFile (file: string option) =
    match file with
    | Some file when file <> "" -> file
    | _ -> FILE_NAME

let private classification (fable: FableState) (classify: bool) res =
    if classify then
        fable.Manager.GetSemanticClassification res
    else
        [||]

let private parsedFile (state: State) (id: int) (file: string option) : Result<IParseAndCheckResults, WorkerAnswer> =
    let file =
        match file with
        | Some file when file <> "" -> file
        | _ -> state.LastCodeFile

    match state.CurrentResults.TryFind file with
    | Some res -> Ok res
    | None ->
        Error(
            FileNotParsed
                {
                    Id = id
                    File = file
                }
        )

let private handle (state: State) (request: WorkerRequest) : Async<State * WorkerAnswer> =
    async {
        match state.Fable, request with

        | _, CreateChecker request ->
            try
                let! fable = createFableState request

                return
                    { emptyState with Fable = Some fable },
                    Loaded
                        {
                            Id = request.Id
                            Version = fable.Manager.Version
                        }
            with err ->
                JS.console.error ("Cannot create F# checker", err)

                return
                    state,
                    LoadFailed
                        {
                            Id = request.Id
                            Message = err.Message
                        }

        | None, request ->
            return
                state,
                InvalidRequest
                    {
                        Id = Some request.Id
                        Message = "The compiler is not loaded. Send CreateChecker first."
                    }

        | Some fable, ChangeOptions request ->
            return { state with Fable = Some(changeOptions fable request) }, OptionsChanged { Id = request.Id }

        | Some fable, ParseCode request ->
            let file = codeFile request.File

            let res =
                fable.Manager.ParseAndCheckFileInProject(
                    fable.Checker,
                    file,
                    PROJECT_NAME,
                    [| file |],
                    [| request.Code |]
                )

            return
                { state with
                    CurrentResults = state.CurrentResults.Add(file, res)
                    LastCodeFile = file
                },
                ParsedCode
                    {
                        Id = request.Id
                        Diagnostics = res.Errors
                        Classification = classification fable request.Classify res
                    }

        | Some fable, ParseFile request ->
            let names = request.Files |> Array.map (fun x -> x.Name)
            let contents = request.Files |> Array.map (fun x -> x.Content)

            let res =
                fable.Manager.ParseAndCheckFileInProject(fable.Checker, request.File, PROJECT_NAME, names, contents)

            return
                { state with CurrentResults = state.CurrentResults.Add(request.File, res) },
                ParsedCode
                    {
                        Id = request.Id
                        Diagnostics = res.Errors
                        Classification = [||]
                    }

        | Some fable, CompileCode request ->
            let file = codeFile request.File

            let! (res, compiledCode, errors, stats) =
                compileCode fable file [| file |] [| request.Code |]

            return
                { state with
                    CurrentResults = state.CurrentResults.Add(file, res)
                    LastCodeFile = file
                },
                CodeCompiled
                    {
                        Id = request.Id
                        Code = compiledCode
                        Language = fable.Language
                        Diagnostics = errors
                        Stats = stats
                        Classification = classification fable request.Classify res
                    }

        | Some fable, CompileFiles request ->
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

            return
                state,
                FilesCompiled
                    {
                        Id = request.Id
                        Code = code
                        Language = fable.Language
                        Diagnostics = errors
                        Stats = stats
                    }

        | Some fable, Tokenize request ->
            return
                state,
                Tokenized
                    {
                        Id = request.Id
                        Lines = fable.Manager.Tokenize(request.Source, defaultArg request.Defines [||])
                    }

        | Some fable, GetSemanticClassification request ->
            match parsedFile state request.Id request.File with
            | Error notParsed -> return state, notParsed
            | Ok res ->
                return
                    state,
                    FoundSemanticClassification
                        {
                            Id = request.Id
                            Items = fable.Manager.GetSemanticClassification(res)
                        }

        | Some fable, GetTooltip request ->
            match parsedFile state request.Id request.File with
            | Error notParsed -> return state, notParsed
            | Ok res ->
                return
                    state,
                    FoundTooltip
                        {
                            Id = request.Id
                            Tooltips = fable.Manager.GetToolTips(res, request.Line, request.Column, request.LineText)
                        }

        | Some fable, GetCompletions request ->
            match parsedFile state request.Id request.File with
            | Error notParsed -> return state, notParsed
            | Ok res ->
                let items =
                    fable.Manager.GetCompletionsAtLocation(res, request.Line, request.Column, request.LineText)

                return
                    { state with CurrentCompletions = items },
                    FoundCompletions
                        {
                            Id = request.Id
                            Items = items |> Array.map _.Completion
                        }

        | Some _, GetCompletionDescription request ->
            let tooltips =
                match
                    state.CurrentCompletions
                    |> Array.tryFind (fun item -> item.Completion.NameInList = request.Name)
                with
                | None -> [||]
                | Some item -> item.GetDescription()

            return
                state,
                FoundCompletionDescription
                    {
                        Id = request.Id
                        Tooltips = tooltips
                    }

        | Some fable, GetDeclarationLocation request ->
            match parsedFile state request.Id request.File with
            | Error notParsed -> return state, notParsed
            | Ok res ->
                return
                    state,
                    FoundDeclarationLocation
                        {
                            Id = request.Id
                            Location =
                                fable.Manager.GetDeclarationLocation(
                                    res,
                                    request.Line,
                                    request.Column,
                                    request.LineText
                                )
                        }

        | Some fable, GetSymbolUses request ->
            match parsedFile state request.Id request.File with
            | Error notParsed -> return state, notParsed
            | Ok res ->
                let uses =
                    match fable.Manager.GetSymbolAtLocation(res, request.Line, request.Column, request.LineText) with
                    | None -> [||]
                    | Some symbol -> fable.Manager.GetUsesOfSymbolInFile(res, symbol)

                return
                    state,
                    FoundSymbolUses
                        {
                            Id = request.Id
                            Uses = uses
                        }
    }

let private post (answer: WorkerAnswer) : unit =
    self?postMessage (Encode.Auto.toString (0, answer))

let private invalidRequest (data: obj) (error: string) : Answer.InvalidRequest =
    let id =
        match data with
        | :? string as json ->
            try
                Decode.fromString (Decode.index 1 (Decode.field "Id" StrictDecode.int)) json
                |> Result.toOption
            with _ ->
                None
        | _ -> None

    // Thoth prints the whole value that it rejects
    let error =
        if error.Length > 500 then
            error.Substring(0, 500) + "..."
        else
            error

    {
        Id = id
        Message = $"Cannot decode the request: %s{error}"
    }

type private Queued(request: WorkerRequest) =
    member _.Request = request
    member val Dropped = false with get, set

let private dropKey (request: WorkerRequest) =
    match request with
    | ParseCode request -> Some(("ParseCode", codeFile request.File), request.DropOlder)
    | CompileCode request -> Some(("CompileCode", codeFile request.File), request.DropOlder)
    | _ -> None

let private droppable = ResizeArray<(string * string) * Queued>()

let mutable private dropOlderSeen = false

let private enqueue (queued: Queued) =
    match queued.Request, dropKey queued.Request with
    | (CreateChecker _ | ChangeOptions _), _ -> droppable.Clear()
    | _, Some(key, dropOlder) ->
        if dropOlder then
            dropOlderSeen <- true

            for olderKey, older in droppable do
                if olderKey = key then
                    older.Dropped <- true

            droppable.RemoveAll(fun (_, older) -> older.Dropped) |> ignore

        droppable.Add((key, queued))
    | _ -> ()

let private isDropped (queued: Queued) =
    droppable.RemoveAll(fun (_, other) -> obj.ReferenceEquals(other, queued))
    |> ignore

    queued.Dropped

let rec private loop (box: MailboxProcessor<Result<Queued, Answer.InvalidRequest>>) (state: State) =
    async {
        let! msg = box.Receive()

        // Receive resumes on the caller's stack when a message is queued; a microtask starts on an empty one
        do! Async.FromContinuations(fun (resume, _, _) -> queueMicrotask resume)

        let! state =
            async {
                match msg with
                | Error invalid ->
                    post (InvalidRequest invalid)
                    return state
                | Ok queued ->
                    let request = queued.Request

                    // A timer runs after the message events that are already queued, so a newer request can drop this one
                    if dropOlderSeen && not queued.Dropped && (dropKey request).IsSome then
                        do! Async.Sleep 0

                    if isDropped queued then
                        post (Cancelled { Id = request.Id })
                        return state
                    else
                        try
                            let! newState, answer = handle state request
                            post answer
                            return newState
                        with er ->
                            JS.console.error er

                            CompilerCrashed
                                {
                                    Id = request.Id
                                    Message = describeError er
                                }
                            |> post

                            return state
            }

        return! loop box state
    }

let private box = MailboxProcessor.Start(fun box -> loop box emptyState)

let worker =
    ObservableWorker(
        self,
        WorkerRequest.Decoder,
        onDecodeError = fun data error -> box.Post(Error(invalidRequest data error))
    )

worker
|> Observable.add (fun request ->
    let queued = Queued request
    enqueue queued
    box.Post(Ok queued)
)
