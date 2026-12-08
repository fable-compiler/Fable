namespace Fable.WebWorker

open System
open System.Collections.Generic
open Fable.Core
open Fable.Core.JsInterop
open Thoth.Json

type FSharpCodeFile =
    {
        Name: string
        Content: string
    }

type PrecompiledFile =
    {
        /// Absolute path of the F# source, as recorded in precompiled_info.json
        Path: string
        RootModule: string
        /// None when the file has no output (only types or inline members)
        OutPath: string option
    }

type PrecompiledInfo =
    {
        CompilerVersion: string
        Files: PrecompiledFile[]
        /// First member name of each inline-expression chunk, from precompiled_info.json
        InlineExprHeaders: string[]
        /// Contents of each inline_exprs_<index>.browser.json, in the same order. Leave empty to
        /// compile without inline support: calling an inline member then reports a missing body.
        InlineExprChunks: string[]
    }

type CompileStats =
    {
        FCS_checker: float
        FCS_parsing: float
        Fable_transform: float
    }

[<RequireQualifiedAccess>]
module Request =

    type CreateChecker =
        {
            /// URL of the directory that has the assemblies
            RefsDirUrl: string
            Language: string
            OtherFSharpOptions: string[]
            /// Assembly names without .dll, in addition to Fable.Metadata.coreAssemblies
            ExtraRefs: string[] option
            /// e.g. add .txt extension to enable gzipping in Github Pages
            RefsExtraSuffix: string option
            /// From `fable precompile`; name its assembly in ExtraRefs as well
            PrecompiledInfo: PrecompiledInfo option
        }

    type ChangeOptions =
        {
            Language: string
            OtherFSharpOptions: string[]
        }

    type ParseCode = { Code: string }

    type ParseFile =
        {
            /// Name of the file to check
            File: string
            /// The files of the project, in compilation order
            Files: FSharpCodeFile[]
        }

    type CompileCode = { Code: string }

    type CompileFiles =
        {
            Files: FSharpCodeFile[]
            /// Names of the files to return output for; None or empty means all, the rest are still type-checked
            FilesToEmit: string[] option
        }

    type Tokenize =
        {
            Id: Guid
            Source: string
            Defines: string[] option
        }

    type GetSemanticClassification =
        {
            Id: Guid
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
        }

    type GetTooltip =
        {
            Id: Guid
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletions =
        {
            Id: Guid
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletionDescription =
        {
            Id: Guid
            /// Index in the Items of the last FoundCompletions answer
            Index: int
        }

    type GetDeclarationLocation =
        {
            Id: Guid
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetSymbolUses =
        {
            Id: Guid
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

[<RequireQualifiedAccess>]
module Answer =

    type Loaded =
        {
            /// Version of Fable
            Version: string
        }

    type LoadFailed = { Message: string }

    type ParsedCode = { Errors: Fable.Standalone.Error[] }

    type CompilationFinished =
        {
            Code: string
            Language: string
            Errors: Fable.Standalone.Error[]
            Stats: CompileStats
        }

    type CompilationsFinished =
        {
            /// Output of each emitted file, in the order of FilesToEmit
            Code: string[]
            Language: string
            Errors: Fable.Standalone.Error[]
            Stats: CompileStats
        }

    type CompilerCrashed = { Message: string }

    type Tokenized =
        {
            Id: Guid
            /// Tokens of each line of the source
            Lines: Fable.Standalone.Token[][]
        }

    type FoundSemanticClassification =
        {
            Id: Guid
            Items: Fable.Standalone.SemanticClassification[]
        }

    type FoundTooltip =
        {
            Id: Guid
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundCompletions =
        {
            Id: Guid
            Items: Fable.Standalone.Completion[]
        }

    type FoundCompletionDescription =
        {
            Id: Guid
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundDeclarationLocation =
        {
            Id: Guid
            Location: Fable.Standalone.DeclarationLocation
        }

    type FoundSymbolUses =
        {
            Id: Guid
            Uses: Fable.Standalone.SymbolUse[]
        }

type WorkerRequest =
    | CreateChecker of Request.CreateChecker
    /// Sets the language and the options of the next messages. There is no answer, except CompilerCrashed
    | ChangeOptions of Request.ChangeOptions
    | ParseCode of Request.ParseCode
    | ParseFile of Request.ParseFile
    | CompileCode of Request.CompileCode
    | CompileFiles of Request.CompileFiles
    | Tokenize of Request.Tokenize
    | GetSemanticClassification of Request.GetSemanticClassification
    | GetTooltip of Request.GetTooltip
    | GetCompletions of Request.GetCompletions
    /// Tooltips of an item of the last FoundCompletions answer
    | GetCompletionDescription of Request.GetCompletionDescription
    | GetDeclarationLocation of Request.GetDeclarationLocation
    | GetSymbolUses of Request.GetSymbolUses

    static member Decoder = Decode.Auto.generateDecoder<WorkerRequest>()

type WorkerAnswer =
    | Loaded of Answer.Loaded
    | LoadFailed of Answer.LoadFailed
    | ParsedCode of Answer.ParsedCode
    | CompilationFinished of Answer.CompilationFinished
    | CompilationsFinished of Answer.CompilationsFinished
    | CompilerCrashed of Answer.CompilerCrashed
    | Tokenized of Answer.Tokenized
    | FoundSemanticClassification of Answer.FoundSemanticClassification
    | FoundTooltip of Answer.FoundTooltip
    | FoundCompletions of Answer.FoundCompletions
    | FoundCompletionDescription of Answer.FoundCompletionDescription
    | FoundDeclarationLocation of Answer.FoundDeclarationLocation
    | FoundSymbolUses of Answer.FoundSymbolUses

    static member Decoder = Decode.Auto.generateDecoder<WorkerAnswer>()

type ObservableWorker<'InMsg>(worker: obj, decoder: Decoder<'InMsg>, ?name: string) =
    let name = defaultArg name "FABLE WORKER"
    let listeners = Dictionary<Guid, IObserver<'InMsg>>()

    do
        worker?addEventListener (
            "message",
            fun ev ->
                match ev?data: obj with
                | :? string as msg when not (String.IsNullOrEmpty(msg)) ->
                    match Decode.fromString decoder msg with
                    | Ok msg ->
                        // JS.console.log("[" + name + "] Received:", msg)
                        for listener in listeners.Values do
                            listener.OnNext(msg)
                    | Error err -> JS.console.error ("[" + name + "] Cannot decode:", err)
                | _ -> ()
        )

    member _.Worker = worker
    member _.HasListeners = listeners.Count > 0

    member inline this.Post(msg: 'OutMsg) : unit =
        this.Worker?postMessage(Encode.Auto.toString (0, msg))

    member inline this.PostAndAwaitResponse(msg: 'OutMsg, picker: 'InMsg -> 'Res option) : Async<'Res> =
        Async.FromContinuations(fun (cont, _err, _cancel) ->
            let mutable disp = Unchecked.defaultof<IDisposable>

            disp <-
                this
                |> Observable.subscribe (fun msg ->
                    match picker msg with
                    | Some res ->
                        disp.Dispose()
                        cont res
                    | None -> ()
                )

            this.Worker?postMessage(Encode.Auto.toString (0, msg))
        )

    member _.Subscribe obs =
        let id = Guid.NewGuid()
        listeners.Add(id, obs)

        { new IDisposable with
            member _.Dispose() = listeners.Remove(id) |> ignore
        }

    interface IObservable<'InMsg> with
        member this.Subscribe obs = this.Subscribe(obs)
