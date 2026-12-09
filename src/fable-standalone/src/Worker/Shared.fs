namespace Fable.WebWorker

open System
open System.Collections.Generic
open Fable.Core
open Fable.Core.JsInterop
open Thoth.Json

module StrictDecode =

    // Decode.int also takes a string that has an integer
    let int: Decoder<int> =
        fun path value ->
            match value with
            | :? string -> Error(path, BadPrimitive("an int", value))
            | _ -> Decode.int path value

    // The auto decoders give undefined to the decoder of a missing record field
    let bool: Decoder<bool> =
        fun path value ->
            if isNull value then
                Ok false
            else
                Decode.bool path value

    let extra =
        Extra.empty
        |> Extra.withCustom Encode.int int
        |> Extra.withCustom Encode.bool bool

[<AutoOpen>]
module Decoders =

    type WorkerRequest with

        static member Decoder = Decode.Auto.generateDecoder<WorkerRequest>(extra = StrictDecode.extra)

    type WorkerAnswer with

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
