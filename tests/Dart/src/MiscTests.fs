module Fable.Tests.Dart.Misc

open System
open Fable.Core
open Util

let increase (x: int ref) =
    x.Value <- x.Value + 1

type MaybeBuilder() =
  member _.Bind(x,f) = Option.bind f x
  member _.Return v = Some v
  member _.ReturnFrom o = o
let maybe = MaybeBuilder()

let riskyOp x y =
  if x + y < 100 then Some(x+y) else None

let execMaybe a = maybe {
  let! b = riskyOp a (a+1)
  let! c = riskyOp b (b+1)
  return c
}

let applyUncurried f x y =
    f x y

let getCurrriedFunctionInTuple (tup: int * (int -> int -> int)) y =
    let x, f = tup
    applyUncurried f x y

let getCurrriedFunctionInTuple2 (tup: int * (int -> int -> int)) =
    let x, f = tup
    applyUncurried f x

let getCurrriedGenericFunctionInTuple (tup: int * (int -> 'a)) =
    let x, f = tup
    f x

[<Measure>] type km           // Define the measure units
[<Measure>] type mi           // as simple types decorated
[<Measure>] type h            // with Measure attribute

[<Measure>] type Measure1
[<Measure>] type Measure2 = Measure1

type MeasureTest() =
    member _.Method(x: float<Measure2>) = x

// Can be used in a generic way
type Vector3D<[<Measure>] 'u> =
    { x: float<'u>; y: float<'u>; z: float<'u> }
    static member (+) (v1: Vector3D<'u>, v2: Vector3D<'u>) =
        { x = v1.x + v2.x; y = v1.y + v2.y; z = v1.z + v2.z }

type UncurryUnion =
    | UncurryUnion of add: (int -> int -> int)

let applyUncurryUnion x y = function
    | UncurryUnion f -> f x y

type ElmishWidget<'Model, 'View, 'Msg>(view: 'Model -> ('Msg -> unit) -> 'View) =
    let _view = view
    member _.Render(model, dispatch) = _view model dispatch

let paramName (f: unit -> unit) =
    try
        f ()
        "no exception"
    with :? System.ArgumentException as e -> e.ParamName

type GenericNameRecord<'a> =
    { Value: 'a }

    static member Stringify v = string v

type FailurePatternError(msg: string) =
    inherit exn(msg)

let failureMessage (error: exn) =
    match error with
    | Failure message -> Some message
    | _ -> None

let tests() =
    testCase "Failure pattern matches exceptions of type System.Exception" <| fun () ->
        (try failwith "plain" with e -> e) |> failureMessage |> equal (Some "plain")
        Failure "ctor" |> failureMessage |> equal (Some "ctor")
        Exception "direct" |> failureMessage |> equal (Some "direct")

    testCase "Failure pattern doesn't match other exception types" <| fun () ->
        ArgumentException "bad" |> failureMessage |> equal None
        InvalidOperationException "nope" |> failureMessage |> equal None
        FailurePatternError "class" |> failureMessage |> equal None
        (try invalidOp "op" with e -> e) |> failureMessage |> equal None

    testCase "Compiler-generated generic names do not clash with the type's own" <| fun () ->
        GenericNameRecord<string>.Stringify 456 |> equal "456"
        { Value = "x" }.Value |> equal "x"

    testCase "ref works" <| fun () ->
        let x = ref 5
        increase x
        x.Value |> equal 6

    testCase "for-in descending range with -1 step works" <| fun () ->
        let mutable result = ""
        for i in 5 .. -1 .. 1 do
            result <- result + string i
        result |> equal "54321"

    testCase "for-in ascending range with 1 step works" <| fun () ->
        let mutable sum = 0
        for i in 1 .. 1 .. 5 do
            sum <- sum + i
        sum |> equal 15

    testCase "for-in const-step range with zero iterations works" <| fun () ->
        let mutable count = 0
        for _i in 0 .. -1 .. 5 do
            count <- count + 1
        count |> equal 0

    testCase "for-in step range other than one still works" <| fun () ->
        let mutable result = ""
        for i in 9 .. -2 .. 0 do
            result <- result + string i
        result |> equal "97531"

    testCase "Custom computation expressions work" <| fun () ->
        execMaybe 5 |> equal (Some 23)
        execMaybe 99 |> equal None

    testCase "Can pass a curried function in a tuple to another function as argument" <| fun () ->
        let f = getCurrriedFunctionInTuple (20, (/))
        f 6 |> equal 3

        getCurrriedFunctionInTuple (25, (/)) 6 |> equal 4

        let f = getCurrriedFunctionInTuple2 (4, (+))
        f 6 |> equal 10

        let f2 = getCurrriedGenericFunctionInTuple (4, fun x y z -> x + y * z)
        f2 5 7 |> equal 39

    testCase "Units of measure work" <| fun () ->
        3<km/h> + 2<km/h> |> equal 5<km/h>

        let v1 = { x = 4.3<mi>; y = 5.<mi>; z = 2.8<mi> }
        let v2 = { x = 5.6<mi>; y = 3.8<mi>; z = 0.<mi> }
        let v3 = v1 + v2
        equal 8.8<mi> v3.y

    testCase "Units of measure work with longs" <| fun () ->
        3L<km/h> + 2L<km/h> |> equal 5L<km/h>

    // TODO: decimals
    // testCase "Units of measure work with decimals" <| fun () ->
    //     3M<km/h> + 2M<km/h> |> equal 5M<km/h>

    testCase "Abbreviated measures work" <| fun () -> // #2313
        let x = 5.<Measure1>
        let c = MeasureTest()
        c.Method(5.<Measure2>) |> equal x

    testCase "Can get uncurried functions from unions" <| fun () ->
        UncurryUnion (-) |> applyUncurryUnion 5 2 |> equal 3

    testCase "Class fields are uncurried" <| fun () ->
        let mutable count = 1.2
        let w = ElmishWidget<int, string, float>(fun model dispatch ->
            dispatch 0.5
            (model + 5).ToString())
        w.Render(7, fun f -> count <- count + f) |> equal "12"
        equal 1.7 count

    testCase "nullArgCheck don't throw exception if argument is not null" <| fun () ->
        let expected = "hello"
        let value = nullArgCheck "arg1" expected
        equal expected value

    // testCase "nullArgCheck throws exception if argument is null" <| fun () ->
    //     throwsAnyError (fun () ->
    //         nullArgCheck<string> "str" null
    //     )

    testCase "for bound over a collection is evaluated once" <| fun () ->
        let xs = ResizeArray [ 1; 2; 3; 4 ]
        let mutable n = 0
        for _ in 0 .. xs.Count - 1 do
            xs.RemoveAt 0
            n <- n + 1
        equal 4 n

    testCase "for bound with side effects is evaluated once" <| fun () ->
        let calls = ref 0
        let f x =
            calls.Value <- calls.Value + 1
            x
        let mutable n = 0
        for _ in 0 .. (let x = f 1 in x + f 1) do
            n <- n + 1
        equal 2 calls.Value
        let log = ResizeArray<string>()
        let tick name value =
            log.Add name
            value
        for _ = tick "start" 0 to tick "limit" 1 do
            log.Add "body"
        String.concat "," log |> equal "start,limit,body,body"

    testCase "for bound reading the length of a mutable array minus one is evaluated each iteration" <| fun () ->
        let mutable a = [| 1; 2; 3 |]
        let mutable n = 0
        for _ = 0 to a.Length - 1 do
            a <- [| 1; 2; 3; 4; 5; 6 |]
            n <- n + 1
        equal 6 n

    testCase "for bound reading the length of a mutable array is evaluated once in other shapes" <| fun () ->
        let mutable a = [| 1; 2; 3 |]
        let mutable n = 0
        for _ = 0 to Array.length a - 1 do
            a <- [| 1 |]
            n <- n + 1
        equal 3 n
        a <- [| 1; 2; 3 |]
        let mutable m = 0
        for _ in 0 .. 1 .. a.Length - 1 do
            a <- [| 1 |]
            m <- m + 1
        equal 3 m
        a <- [| 1; 2; 3 |]
        let mutable p = 0
        for _ = (a <- [| 1; 2; 3; 4 |]; 0) to Array.length a - 1 do
            a <- [| 1 |]
            p <- p + 1
        equal 4 p

    testCase "for in over a mutable array reassigned in the body iterates the array held at loop start" <| fun () ->
        let mutable a = [| 1; 2; 3 |]
        let mutable sum = 0
        for x in a do
            a <- [| 100 |]
            sum <- sum + x
        equal 6 sum
        let mutable pairs = [| (1, 2); (3, 4) |]
        let mutable total = 0
        for (x, y) in pairs do
            pairs <- [| (100, 100) |]
            total <- total + x + y
        equal 10 total

    testCase "invalidArg formats the message like .NET" <| fun () ->
        throwsError "This is invalid (Parameter 'arg')" (fun () ->
            invalidArg "arg" "This is invalid"
        )

    testCase "invalidArg raises ArgumentException" <| fun () ->
        let caught =
            try
                invalidArg "arg" "This is invalid"
            with
            | :? System.ArgumentException as e -> e.Message
            | e -> "Unexpected exception: " + e.Message
        equal "This is invalid (Parameter 'arg')" caught

    testCase "ArgumentException.ParamName works" <| fun () ->
        paramName (fun () -> invalidArg "x" "m") |> equal "x"
        paramName (fun () -> nullArg "x") |> equal "x"
        System.ArgumentException("m", "x").ParamName |> equal "x"
        // Dart strings are not nullable, so an absent name reads as an empty string
        System.ArgumentException("m").ParamName |> System.String.IsNullOrEmpty |> equal true
        System.ArgumentException().ParamName |> System.String.IsNullOrEmpty |> equal true
        System.ArgumentException("m", exn "i").ParamName |> System.String.IsNullOrEmpty |> equal true
        System.ArgumentException("m", "x", exn "i").ParamName |> equal "x"
        System.ArgumentNullException("x").ParamName |> equal "x"
        System.ArgumentNullException("x", "m").ParamName |> equal "x"
        System.ArgumentNullException().ParamName |> System.String.IsNullOrEmpty |> equal true
        System.ArgumentOutOfRangeException("x").ParamName |> equal "x"
        System.ArgumentOutOfRangeException("x", "m").ParamName |> equal "x"
        System.ArgumentOutOfRangeException().ParamName |> System.String.IsNullOrEmpty |> equal true

    testCase "ArgumentException.ParamName of FSharp.Core errors works" <| fun () ->
        paramName (fun () -> List.head ([]: int list) |> ignore) |> equal "list"
        paramName (fun () -> List.take -1 [ 1 ] |> ignore) |> equal "count"
        paramName (fun () -> List.reduce (+) ([]: int list) |> ignore) |> equal "list"

    testCase "invalidOp raises InvalidOperationException" <| fun () ->
        let caught =
            try
                invalidOp "This is invalid"
            with
            | :? System.InvalidOperationException as e -> e.Message
            | e -> "Unexpected exception: " + e.Message
        equal "This is invalid" caught

#if FABLE_COMPILER
    testCase "emitExpr can be used with interpolation" <| fun () ->
        let x = 10
        let y = 20
        let two: int = Dart.emitExpr () $"1 + {x}"
        let three: int = Dart.emitExpr () $"({x} + 1)"
        let five: int = Dart.emitExpr () $"({x} + {y})"
        let single: int = Dart.emitExpr () $"{x}"
        let text: string = Dart.emitExpr () $"{string x} + '!'"
        equal 11 two
        equal 11 three
        equal 30 five
        equal 10 single
        equal "10!" text
#endif

    testCase "Compiler target flags have correct value per target" <| fun () ->
        equal false Compiler.isJavaScript
        equal false Compiler.isTypeScript
        equal false Compiler.isPython
#if FABLE_COMPILER_DART
        equal true Compiler.isDart
#else
        equal false Compiler.isDart
#endif
        equal false Compiler.isRust
#if FABLE_COMPILER
        equal false Compiler.isDotnet
#else
        equal true Compiler.isDotnet
#endif
        equal false (Compiler.isJavaScript || Compiler.isTypeScript)

    testCase "Compiler target flags eliminate dead branches" <| fun () ->
        let target =
            if Compiler.isJavaScript then "javascript"
            elif Compiler.isTypeScript then "typescript"
            elif Compiler.isPython then "python"
            elif Compiler.isDart then "dart"
            elif Compiler.isRust then "rust"
            else "dotnet"
#if FABLE_COMPILER_DART
        equal "dart" target
#else
        equal "dotnet" target
#endif

    testCase "Unchecked.withNull works" <| fun () ->
        Unchecked.withNull "a" |> equal "a"
