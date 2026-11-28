module Fable.Tests.InlineIfLambdaTests

open Util.Testing

// ── helpers ────────────────────────────────────────────────────────────────────

let inline iterateTwice ([<InlineIfLambda>] action) (array: 'T[]) =
    for i = 0 to array.Length - 1 do
        action array[i]
    for i = 0 to array.Length - 1 do
        action array[i]

let inline fold ([<InlineIfLambda>] folder: 'State -> 'T -> 'State) (state: 'State) (array: 'T[]) =
    let mutable acc = state
    for i = 0 to array.Length - 1 do
        acc <- folder acc array[i]
    acc

let inline applyToFirst ([<InlineIfLambda>] f: 'T -> 'U) (x: 'T) = f x

let inline applyTwice ([<InlineIfLambda>] f: 'T -> 'T) (x: 'T) =
    f (f x)

let inline applyPairTwice ([<InlineIfLambda>] f: int -> int -> int) a b =
    let first = f a b
    f first b

let inline foldBackUnrolled ([<InlineIfLambda>] folder: 'T -> 'State -> 'State) (list: 'T list) (state: 'State) =
    match list with
    | [] -> state
    | [ h ] -> folder h state
    | [ h1; h2 ] -> folder h1 (folder h2 state)
    | [ h1; h2; h3 ] -> folder h1 (folder h2 (folder h3 state))
    | _ -> List.foldBack folder list state

let inline applyOnce ([<InlineIfLambda>] f: int -> int) x = f x + 1

let inline applyNested ([<InlineIfLambda>] f: int -> int) x = applyTwice f x + f x

let inline iterTwice ([<InlineIfLambda>] f: int -> unit) x =
    f x
    f (x + 1)

let inline iterNested ([<InlineIfLambda>] f: int -> unit) x =
    iterTwice f x
    f (x + 2)

let sumWithFactor (x: int) =
    applyTwice (fun v -> v + ([ 1; 2; 3 ] |> List.sumBy (fun e -> e * x))) 1

let inline concatTwice ([<InlineIfLambda>] f: int -> string) x = f x + "|" + f (x + 10)

let lambdaVarName (q: Microsoft.FSharp.Quotations.Expr) =
    match q with
    | Microsoft.FSharp.Quotations.Patterns.Lambda(v, _) -> v.Name
    | _ -> "?"

let letVarName (q: Microsoft.FSharp.Quotations.Expr) =
    match q with
    | Microsoft.FSharp.Quotations.Patterns.Let(v, _, _) -> v.Name
    | _ -> "?"

type TwiceBuilder() =
    member inline _.Return(x) = x
    member inline _.Delay([<InlineIfLambda>] f: unit -> 'T) =
        let _ = f ()
        f ()
    member inline _.Run(x) = x

let twice = TwiceBuilder()

type DiscardBuilder() =
    member inline _.Yield(_: unit) = ()
    member inline _.Combine(_: unit, _: unit) = ()
    member inline _.Delay([<InlineIfLambda>] f: unit -> unit) = f ()
    member inline _.Zero() = ()
    member inline _.Run(_: unit) = ()

let discard = DiscardBuilder()

// Inlining this at a discarded call site keeps `r` as a real `let` (referenced
// twice), so the discarded value compiles to a Rust block ending in a non-`()`
// tail expression - the shape that needs a forced `;` to stay valid Rust.
let inline makeAndFill () =
    let r = ResizeArray()
    r.Add(1)
    r

// ── tests ──────────────────────────────────────────────────────────────────────

[<Fact>]
let ``Anonymous lambda is inlined across multiple uses`` () =
    let arr = [| 1..10 |]
    let mutable sum = 0
    arr |> iterateTwice (fun x -> sum <- sum + x)
    sum |> equal 110

[<Fact>]
let ``Named module-level lambda is inlined`` () =
    let arr = [| 1..10 |]
    let mutable sum = 0
    let myAction = fun x -> sum <- sum + x
    arr |> iterateTwice myAction
    sum |> equal 110

[<Fact>]
let ``InlineIfLambda works with fold-style accumulator`` () =
    let arr = [| 1..5 |]
    let sum = fold (fun acc x -> acc + x) 0 arr
    sum |> equal 15

[<Fact>]
let ``InlineIfLambda single application works`` () =
    let result = applyToFirst (fun x -> x * 2) 21
    result |> equal 42

[<Fact>]
let ``InlineIfLambda applied twice works`` () =
    let result = applyTwice (fun x -> x + 3) 1
    result |> equal 7

[<Fact>]
let ``InlineIfLambda with two parameters works`` () =
    let result =
        applyPairTwice
            (fun a b ->
                a + b
            )
            10
            32
    result |> equal 74

[<Fact>]
let ``InlineIfLambda captures mutable correctly`` () =
    let mutable count = 0
    let arr = [| 1..5 |]
    arr |> iterateTwice (fun _ -> count <- count + 1)
    count |> equal 10

[<Fact>]
let ``InlineIfLambda with early return via exception-free branching`` () =
    let arr = [| 1..10 |]
    let mutable evens = 0
    arr |> iterateTwice (fun x -> if x % 2 = 0 then evens <- evens + 1)
    evens |> equal 10

[<Fact>]
let ``InlineIfLambda on CE builder Delay inlines body at each call site`` () =
    let mutable callCount = 0
    let result =
        twice {
            callCount <- callCount + 1
            return callCount
        }
    callCount |> equal 2
    result |> equal 2

[<Fact>]
let ``Inline CE builder whose members discard their argument still runs body once, in order`` () =
    let mutable log = []
    let addLog x = log <- x :: log
    discard {
        addLog "a"
        addLog "b"
    }
    log |> List.rev |> equal [ "a"; "b" ]

[<Fact>]
let ``Discarding a value that compiles to a Rust block does not corrupt codegen`` () =
    makeAndFill () |> ignore
    true |> equal true

[<Fact>]
let ``InlineIfLambda applied several times in one expression works`` () =
    let evens (xs: int list) =
        foldBackUnrolled (fun x acc -> if x % 2 = 0 then string x :: acc else acc) xs [ "z" ]

    evens [] |> equal [ "z" ]
    evens [ 2 ] |> equal [ "2"; "z" ]
    evens [ 1; 2 ] |> equal [ "2"; "z" ]
    evens [ 2; 3; 4 ] |> equal [ "2"; "4"; "z" ]
    evens [ 2; 3; 4; 6 ] |> equal [ "2"; "4"; "6"; "z" ]
    foldBackUnrolled (fun x acc -> acc * 10 + x) [ 1; 2; 3 ] 0 |> equal 321

[<Fact>]
let ``InlineIfLambda keeps identifiers that are not bound in the lambda`` () =
    sumWithFactor 2 |> equal 25

[<Fact>]
let ``InlineIfLambda passed to a nested inline function works`` () =
    let mutable log = []

    iterNested
        (fun x ->
            let q = x * 10
            log <- q :: log)
        1

    log |> equal [ 30; 20; 10 ]

    let fs = ResizeArray<unit -> int>()

    let r =
        applyNested
            (fun x ->
                let cap = x * 10
                fs.Add(fun () -> cap)
                cap)
            1

    r |> equal 110
    fs |> Seq.map (fun f -> f ()) |> Seq.toList |> equal [ 10; 100; 10 ]

[<Fact>]
let ``InlineIfLambda with a let bound lambda passed to several calls works`` () =
    let fs = ResizeArray<unit -> int>()

    let g =
        fun (x: int) ->
            let cap = x * 10
            fs.Add(fun () -> cap)
            cap

    let r = applyOnce g 1 + applyOnce g 2
    r |> equal 32
    fs |> Seq.map (fun f -> f ()) |> Seq.toList |> equal [ 10; 20 ]

    let mutable log = []

    let h =
        fun x ->
            let q = x * 10
            log <- q :: log

    iterTwice h 1
    iterTwice h 5
    log |> equal [ 60; 50; 20; 10 ]

[<Fact>]
let ``InlineIfLambda with an in-place array sort applied several times works`` () =
    let r =
        applyTwice
            (fun x ->
                let a = [| x * 3; x; x * 2 |]
                Array.sortInPlace a
                a.[2] + a.[0])
            1

    r |> equal 16

[<Fact>]
let ``InlineIfLambda keeps quotation variable names in every copy`` () =
    concatTwice (fun x -> lambdaVarName <@ fun (qarg: int) -> qarg + x @>) 0
    |> equal "qarg|qarg"

    concatTwice
        (fun x ->
            let k = x + 1
            letVarName <@ let qlet = k in qlet @> + string k)
        0
    |> equal "qlet1|qlet11"
