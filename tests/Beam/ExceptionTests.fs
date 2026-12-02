module Fable.Tests.Exception

open Fable.Tests.Util
open Util.Testing

exception MyError of string
exception MyError2 of code: int * message: string
exception EmptyError
exception NumericError of int

type ExitReason =
    | Stopped
    | Failed of string

exception ExitError of ExitReason
exception NamedNumericError of message: int

type MyClassError(msg: string) =
    inherit exn(msg)

let failureMessage (error: exn) =
    match error with
    | Failure message -> Some message
    | _ -> None

[<Fact>]
let ``test Failure pattern matches exceptions of type System.Exception`` () =
    (try failwith "plain" with e -> e) |> failureMessage |> equal (Some "plain")
    (try failwithf "format %d" 1 with e -> e) |> failureMessage |> equal (Some "format 1")
    Failure "ctor" |> failureMessage |> equal (Some "ctor")
    System.Exception "direct" |> failureMessage |> equal (Some "direct")

[<Fact>]
let ``test Failure pattern doesn't match other exception types`` () =
    MyError "custom" |> failureMessage |> equal None
    System.ArgumentException "bad" |> failureMessage |> equal None
    System.InvalidOperationException "nope" |> failureMessage |> equal None
    MyClassError "class" |> failureMessage |> equal None
    (try invalidOp "op" with e -> e) |> failureMessage |> equal None

[<Fact>]
let ``test Failure pattern matches failwith in Async.StartWithContinuations error continuation`` () =
    let result = ref None
    let message = ref ""

    Async.StartWithContinuations(
        async { return failwith "a" },
        ignore,
        (fun e ->
            result.Value <- failureMessage e
            message.Value <- e.Message),
        ignore
    )

    equal (Some "a") result.Value
    equal "a" message.Value

    Async.StartWithContinuations(
        async {
            let! () = async.Return()
            return failwith "b"
        },
        ignore,
        (fun e -> result.Value <- failureMessage e),
        ignore
    )

    equal (Some "b") result.Value

    Async.StartWithContinuations(
        async { return invalidOp "op" },
        ignore,
        (fun e -> result.Value <- failureMessage e),
        ignore
    )

    equal None result.Value

[<Fact>]
let ``test custom exception can be raised and caught`` () =
    let result =
        try
            raise (MyError "something went wrong")
            "no error"
        with
        | MyError msg -> msg
        | _ -> "unknown"
    result |> equal "something went wrong"

[<Fact>]
let ``test custom exception with multiple fields`` () =
    let result =
        try
            raise (MyError2 (42, "bad input"))
            "no error"
        with
        | MyError2 (code, msg) -> $"Error {code}: {msg}"
        | _ -> "unknown"
    result |> equal "Error 42: bad input"

[<Fact>]
let ``test custom exception type discrimination works`` () =
    let result =
        try
            raise (MyError "test")
            "no error"
        with
        | MyError2 _ -> "wrong type"
        | MyError msg -> msg
        | _ -> "unknown"
    result |> equal "test"

[<Fact>]
let ``test custom exception falls through to wildcard`` () =
    let result =
        try
            failwith "plain error"
            "no error"
        with
        | MyError _ -> "custom"
        | _ -> "wildcard"
    result |> equal "wildcard"

[<Fact>]
let ``test exception Message property with failwith`` () =
    let msg =
        try
            failwith "test message"
            ""
        with e ->
            e.Message
    msg |> equal "test message"

[<Fact>]
let ``test custom exception Message contains field value`` () =
    let msg =
        try
            raise (MyError "custom msg")
            ""
        with e ->
            e.Message
    // .NET formats as 'MyError "custom msg"', Beam uses the raw field value
    msg.Contains("custom msg") |> equal true

[<Fact>]
let ``test numeric exception Message is printable and preserves its payload`` () =
    let error = NumericError 42
    let message = error.Message
    message.Contains("42") |> equal true
    message.Split([| '\n' |]).Length > 0 |> equal true
    match error with
    | NumericError value -> value |> equal 42
    | _ -> failwith "Expected NumericError"

[<Fact>]
let ``test union exception Message is printable and preserves its payload`` () =
    let reason = Failed "worker stopped"
    let error = ExitError reason
    let message = error.Message
    message.Contains("worker stopped") |> equal true
    message.Split([| '\n' |]).Length > 0 |> equal true
    match error with
    | ExitError value -> value |> equal reason
    | _ -> failwith "Expected ExitError"

[<Fact>]
let ``test named numeric exception field stays numeric when Message is read`` () =
    let error = NamedNumericError 17
    error.Message.Contains("17") |> equal true
    match error with
    | NamedNumericError value -> value |> equal 17
    | _ -> failwith "Expected NamedNumericError"

[<Fact>]
let ``test aggregate exception formats non-string custom exception messages`` () =
    let error = ExitError(Failed "inner worker stopped")
    let aggregate = System.AggregateException("outer failure", [| error |])
    aggregate.Message.Contains("outer failure") |> equal true
    aggregate.Message.Contains("inner worker stopped") |> equal true
    obj.ReferenceEquals(error, aggregate.InnerException) |> equal true
    match aggregate.InnerException with
    | ExitError(Failed message) -> message |> equal "inner worker stopped"
    | _ -> failwith "Expected the original ExitError"

[<Fact>]
let ``test empty custom exception can be caught`` () =
    let result =
        try
            raise EmptyError
            "no error"
        with
        | EmptyError -> "caught"
        | _ -> "unknown"
    result |> equal "caught"

[<Fact>]
let ``test multiple exception types in same try-catch`` () =
    let test (exn: exn) =
        try
            raise exn
            "no error"
        with
        | MyError msg -> $"MyError: {msg}"
        | MyError2 (code, _) -> $"MyError2: {code}"
        | _ -> "other"
    test (MyError "hello") |> equal "MyError: hello"
    test (MyError2 (99, "err")) |> equal "MyError2: 99"

[<Fact>]
let ``test nested try-catch with custom exceptions`` () =
    let result =
        try
            try
                raise (MyError "inner")
                "no error"
            with
            | MyError msg ->
                raise (MyError2 (1, msg))
                "no error"
        with
        | MyError2 (code, msg) -> $"code={code}, msg={msg}"
        | _ -> "unknown"
    result |> equal "code=1, msg=inner"

[<Fact>]
let ``test custom exception in throwsAnyError`` () =
    throwsAnyError (fun () -> raise (MyError "boom"))

[<Fact>]
let ``test invalidArg formats the message like .NET`` () =
    throwsError "This is invalid (Parameter 'arg')" (fun () ->
        invalidArg "arg" "This is invalid"
    )

[<Fact>]
let ``test invalidArg raises ArgumentException`` () =
    let caught =
        try
            invalidArg "arg" "This is invalid"
        with
        | :? System.ArgumentException as e -> e.Message
        | e -> "Unexpected exception: " + e.Message
    caught |> equal "This is invalid (Parameter 'arg')"

[<Fact>]
let ``test invalidOp raises InvalidOperationException`` () =
    let caught =
        try
            invalidOp "This is invalid"
        with
        | :? System.InvalidOperationException as e -> e.Message
        | e -> "Unexpected exception: " + e.Message
    caught |> equal "This is invalid"

[<Fact>]
let ``test nullArg raises ArgumentNullException`` () =
    let caught =
        try
            nullArg "arg"
        with
        | :? System.ArgumentNullException as e -> e.Message
        | e -> "Unexpected exception: " + e.Message
    caught |> equal "Value cannot be null. (Parameter 'arg')"

let private paramName (f: unit -> unit) =
    try
        f ()
        "no exception"
    with :? System.ArgumentException as e -> e.ParamName

[<Fact>]
let ``test ArgumentException.ParamName works`` () =
    paramName (fun () -> invalidArg "x" "m") |> equal "x"
    paramName (fun () -> nullArg "x") |> equal "x"
    System.ArgumentException("m", "x").ParamName |> equal "x"
    System.ArgumentException("m").ParamName |> isNull |> equal true
    System.ArgumentException().ParamName |> isNull |> equal true
    System.ArgumentException("m", exn "i").ParamName |> isNull |> equal true
    System.ArgumentException("m", "x", exn "i").ParamName |> equal "x"
    System.ArgumentNullException("x").ParamName |> equal "x"
    System.ArgumentNullException("x", "m").ParamName |> equal "x"
    System.ArgumentNullException().ParamName |> isNull |> equal true
    System.ArgumentOutOfRangeException("x").ParamName |> equal "x"
    System.ArgumentOutOfRangeException("x", "m").ParamName |> equal "x"
    System.ArgumentOutOfRangeException("x", box 5, "m").ParamName |> equal "x"
    System.ArgumentOutOfRangeException().ParamName |> isNull |> equal true

[<Fact>]
let ``test ArgumentException.ParamName of FSharp.Core errors works`` () =
    paramName (fun () -> List.exactlyOne [ 1; 2 ] |> ignore) |> equal "source"
    paramName (fun () -> Seq.head Seq.empty<int> |> ignore) |> equal "source"
    paramName (fun () -> System.Array.BinarySearch([| 1; 3; 5 |], -1, 2, 5) |> ignore) |> equal "index"
    paramName (fun () -> Array.sub [| 1 |] 0 5 |> ignore) |> equal "count"
    paramName (fun () -> Array.sub [| 1 |] -1 1 |> ignore) |> equal "startIndex"

[<Fact>]
let ``test ArgumentException parameter name is evaluated once`` () =
    let calls = ref 0
    let name () =
        calls.Value <- calls.Value + 1
        "x"
    paramName (fun () -> invalidArg (name ()) "m") |> equal "x"
    paramName (fun () -> nullArg (name ())) |> equal "x"
    System.ArgumentException("m", name ()).ParamName |> equal "x"
    System.ArgumentNullException(name (), "m").ParamName |> equal "x"
    calls.Value |> equal 4
