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
        /// URL of each inline_exprs_<index>.browser.json, in the same order. Leave empty to
        /// compile without inline support: calling an inline member then reports a missing body.
        InlineExprChunkUrls: string[]
    }

type ExtraRef =
    {
        /// Assembly name without .dll
        Name: string
        /// None means <RefsDirUrl>/<Name>.dll<RefsExtraSuffix>
        Url: string option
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
            Id: int
            RefsDirUrl: string
            Language: string
            OtherFSharpOptions: string[]
            /// In addition to Fable.Metadata.coreAssemblies. The name of a core assembly sets its URL.
            ExtraRefs: ExtraRef[] option
            /// e.g. add .txt extension to enable gzipping in Github Pages
            RefsExtraSuffix: string option
            /// From `fable precompile`; name its assembly in ExtraRefs as well
            PrecompiledInfo: PrecompiledInfo option
            /// Base of the fable-library imports, for JavaScript and TypeScript only
            FableLibraryUrl: string option
            /// None means true, as in the Fable CLI
            TypedArrays: bool option
        }

    type ChangeOptions =
        {
            Id: int
            Language: string
            OtherFSharpOptions: string[]
            /// None means true, as in the Fable CLI
            TypedArrays: bool option
        }

    type ParseCode =
        {
            Id: int
            Code: string
        }

    type ParseFile =
        {
            Id: int
            File: string
            /// In compilation order
            Files: FSharpCodeFile[]
        }

    type CompileCode =
        {
            Id: int
            Code: string
        }

    type CompileFiles =
        {
            Id: int
            Files: FSharpCodeFile[]
            /// Names of the files to return output for; None or empty means all, the rest are still type-checked
            FilesToEmit: string[] option
        }

    type Tokenize =
        {
            Id: int
            Source: string
            Defines: string[] option
        }

    type GetSemanticClassification =
        {
            Id: int
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
        }

    type GetTooltip =
        {
            Id: int
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletions =
        {
            Id: int
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletionDescription =
        {
            Id: int
            /// NameInList of an item of the last FoundCompletions answer
            Name: string
        }

    type GetDeclarationLocation =
        {
            Id: int
            /// A file of ParseFile; None means the file of ParseCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetSymbolUses =
        {
            Id: int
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
            Id: int
            Version: string
        }

    type LoadFailed =
        {
            Id: int
            Message: string
        }

    type OptionsChanged = { Id: int }

    type InvalidRequest =
        {
            /// None when the request has no readable Id
            Id: int option
            Message: string
        }

    type ParsedCode =
        {
            Id: int
            Diagnostics: Fable.Standalone.Error[]
        }

    type CodeCompiled =
        {
            Id: int
            Code: string
            Language: string
            Diagnostics: Fable.Standalone.Error[]
            Stats: CompileStats
        }

    type FilesCompiled =
        {
            Id: int
            /// Output of each emitted file, in the order of FilesToEmit
            Code: string[]
            Language: string
            Diagnostics: Fable.Standalone.Error[]
            Stats: CompileStats
        }

    type CompilerCrashed =
        {
            Id: int
            Message: string
        }

    type Tokenized =
        {
            Id: int
            Lines: Fable.Standalone.Token[][]
        }

    type FileNotParsed =
        {
            Id: int
            File: string
        }

    type FoundSemanticClassification =
        {
            Id: int
            Items: Fable.Standalone.SemanticClassification[]
        }

    type FoundTooltip =
        {
            Id: int
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundCompletions =
        {
            Id: int
            Items: Fable.Standalone.Completion[]
        }

    type FoundCompletionDescription =
        {
            Id: int
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundDeclarationLocation =
        {
            Id: int
            Location: Fable.Standalone.DeclarationLocation
        }

    type FoundSymbolUses =
        {
            Id: int
            Uses: Fable.Standalone.SymbolUse[]
        }

module StrictDecode =

    // Decode.int also takes a string that has an integer
    let int: Decoder<int> =
        fun path value ->
            match value with
            | :? string -> Error(path, BadPrimitive("an int", value))
            | _ -> Decode.int path value

    let extra = Extra.empty |> Extra.withCustom Encode.int int

type WorkerRequest =
    | CreateChecker of Request.CreateChecker
    /// Sets the language and the options of the next messages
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

    static member Decoder = Decode.Auto.generateDecoder<WorkerRequest>(extra = StrictDecode.extra)

    member this.Id =
        match this with
        | CreateChecker request -> request.Id
        | ChangeOptions request -> request.Id
        | ParseCode request -> request.Id
        | ParseFile request -> request.Id
        | CompileCode request -> request.Id
        | CompileFiles request -> request.Id
        | Tokenize request -> request.Id
        | GetSemanticClassification request -> request.Id
        | GetTooltip request -> request.Id
        | GetCompletions request -> request.Id
        | GetCompletionDescription request -> request.Id
        | GetDeclarationLocation request -> request.Id
        | GetSymbolUses request -> request.Id

/// Each request gets one answer, which has the Id of the request
type WorkerAnswer =
    | Loaded of Answer.Loaded
    | LoadFailed of Answer.LoadFailed
    | OptionsChanged of Answer.OptionsChanged
    | InvalidRequest of Answer.InvalidRequest
    | ParsedCode of Answer.ParsedCode
    | CodeCompiled of Answer.CodeCompiled
    | FilesCompiled of Answer.FilesCompiled
    | CompilerCrashed of Answer.CompilerCrashed
    | Tokenized of Answer.Tokenized
    /// The answer to a Get request for a file that has no ParseCode or ParseFile
    | FileNotParsed of Answer.FileNotParsed
    | FoundSemanticClassification of Answer.FoundSemanticClassification
    | FoundTooltip of Answer.FoundTooltip
    | FoundCompletions of Answer.FoundCompletions
    | FoundCompletionDescription of Answer.FoundCompletionDescription
    | FoundDeclarationLocation of Answer.FoundDeclarationLocation
    | FoundSymbolUses of Answer.FoundSymbolUses

    static member Decoder = Decode.Auto.generateDecoder<WorkerAnswer>()

/// onDecodeError gets the data and the error of each message that the decoder rejects
type ObservableWorker<'InMsg>
    (worker: obj, decoder: Decoder<'InMsg>, ?name: string, ?onDecodeError: obj -> string -> unit)
    =
    let name = defaultArg name "FABLE WORKER"
    let listeners = Dictionary<Guid, IObserver<'InMsg>>()

    let decode (data: obj) =
        match data with
        | :? string as msg ->
            try
                Decode.fromString decoder msg
            with ex ->
                Error ex.Message
        | _ -> Error "The message is not a string"

    do
        worker?addEventListener (
            "message",
            fun ev ->
                let data: obj = ev?data

                match decode data with
                | Ok msg ->
                    for listener in listeners.Values do
                        listener.OnNext(msg)
                | Error err ->
                    JS.console.error ("[" + name + "] Cannot decode:", err)
                    onDecodeError |> Option.iter (fun handler -> handler data err)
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
