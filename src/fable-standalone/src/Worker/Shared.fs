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

type WorkerRequest =
    /// * refsExtraSuffix: e.g. add .txt extension to enable gzipping in Github Pages
    /// * precompiledInfo: from `fable precompile`; name its assembly in extraRefs as well
    | CreateChecker of
        refsDirUrl: string *
        extraRefs: string[] *
        refsExtraSuffix: string option *
        language: string *
        otherFSharpOptions: string[] *
        precompiledInfo: PrecompiledInfo option
    /// Sets the language and the options of the next messages. There is no answer, except CompilerCrashed
    | ChangeOptions of language: string * otherFSharpOptions: string[]
    | ParseCode of fsharpCode: string
    | ParseFile of file: string * fsharpCode: FSharpCodeFile[]
    | CompileCode of fsharpCode: string
    /// filesToEmit: which files to return output for; empty means all, the rest are still type-checked
    | CompileFiles of fsharpCode: FSharpCodeFile[] * filesToEmit: string[]
    | Tokenize of id: Guid * source: string * defines: string[]
    | GetSemanticClassification of id: Guid
    | GetSemanticClassificationForFile of id: Guid * file: string
    | GetTooltip of id: Guid * line: int * column: int * lineText: string
    | GetCompletions of id: Guid * line: int * column: int * lineText: string
    /// Tooltips of an item of the last FoundCompletions answer
    | GetCompletionDescription of id: Guid * index: int
    | GetDeclarationLocation of id: Guid * line: int * column: int * lineText: string
    | GetSymbolUses of id: Guid * line: int * column: int * lineText: string
    | GetTooltipForFile of id: Guid * file: string * line: int * column: int * lineText: string
    | GetCompletionsForFile of id: Guid * file: string * line: int * column: int * lineText: string
    | GetDeclarationLocationForFile of id: Guid * file: string * line: int * column: int * lineText: string
    | GetSymbolUsesForFile of id: Guid * file: string * line: int * column: int * lineText: string

    static member Decoder = Decode.Auto.generateDecoder<WorkerRequest>()

type CompileStats =
    {
        FCS_checker: float
        FCS_parsing: float
        Fable_transform: float
    }

type WorkerAnswer =
    | Loaded of version: string
    | LoadFailed of message: string
    | ParsedCode of errors: Fable.Standalone.Error[]
    | CompilationFinished of code: string * language: string * errors: Fable.Standalone.Error[] * stats: CompileStats
    | CompilationsFinished of code: string[] * language: string * errors: Fable.Standalone.Error[] * stats: CompileStats
    | CompilerCrashed of message: string
    | Tokenized of id: Guid * lines: Fable.Standalone.Token[][]
    | FoundSemanticClassification of id: Guid * items: Fable.Standalone.SemanticClassification[]
    | FoundTooltip of id: Guid * tooltips: Fable.Standalone.ToolTip[]
    | FoundCompletions of id: Guid * Fable.Standalone.Completion[]
    | FoundCompletionDescription of id: Guid * tooltips: Fable.Standalone.ToolTip[]
    | FoundDeclarationLocation of id: Guid * Fable.Standalone.DeclarationLocation
    | FoundSymbolUses of id: Guid * uses: Fable.Standalone.SymbolUse[]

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
