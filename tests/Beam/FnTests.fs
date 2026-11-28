module Fable.Tests.Fn

open Fable.Tests.Util
open Util.Testing

// Module-level functions (defined outside test bodies)
// These exercise the IdentExpr fix: local vars → Variable, module-level → Call
let moduleAdd a b = a + b
let moduleDouble x = x * 2
let moduleValue = 42
let moduleTriple x = x * 3

// Module-level VALUE bindings that hold functions (0-arity in Erlang).
// Tests the CurriedApply fix: don't merge args into 0-arity calls.
// NOTE: simple lambdas like `fun a b -> a + b` get promoted to N-arity functions
// by Fable's optimizer. Use function calls on RHS to force 0-arity in Erlang.
let moduleFnValue = fun a b -> a + b
let moduleCurriedHandler = fun (x: int) -> fun (y: int) -> x * y
let private fnList = [fun (a: int) (b: int) -> a + b]
let modulePickedFn = fnList |> List.head

let inline foldBackUnrolled ([<InlineIfLambda>] folder: 'T -> 'State -> 'State) (list: 'T list) (state: 'State) =
    match list with
    | [] -> state
    | [ h ] -> folder h state
    | [ h1; h2 ] -> folder h1 (folder h2 state)
    | [ h1; h2; h3 ] -> folder h1 (folder h2 (folder h3 state))
    | _ -> List.foldBack folder list state

let inline applyTwice ([<InlineIfLambda>] f: 'T -> 'T) (x: 'T) = f (f x)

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

[<Fact>]
let ``test Function application works`` () =
    let add a b = a + b
    add 3 4 |> equal 7

[<Fact>]
let ``test Lambda works`` () =
    let double = fun x -> x * 2
    double 5 |> equal 10

[<Fact>]
let ``test Lambda with multiple args works`` () =
    let add = fun a b -> a + b
    add 3 4 |> equal 7

[<Fact>]
let ``test Higher-order function works`` () =
    let apply f x = f x
    apply (fun x -> x + 1) 5 |> equal 6

[<Fact>]
let ``test Function composition works`` () =
    let double x = x * 2
    let addOne x = x + 1
    let doubleThenAddOne = double >> addOne
    doubleThenAddOne 5 |> equal 11

[<Fact>]
let ``test Partially applied function works`` () =
    let add a b = a + b
    let add5 = add 5
    add5 3 |> equal 8

[<Fact>]
let ``test Partially apply 1 of 3 args`` () =
    let add a b c = a + b + c
    let part = add 1
    part 2 3 |> equal 6

[<Fact>]
let ``test Partially apply 2 of 3 args`` () =
    let add a b c = a + b + c
    let part = add 1 2
    part 3 |> equal 6

[<Fact>]
let ``test Closure captures value`` () =
    let mutable x = 10
    let f () = x
    f () |> equal 10

[<Fact>]
let ``test Recursive function works`` () =
    let rec factorial n =
        if n <= 1 then 1
        else n * factorial (n - 1)
    factorial 5 |> equal 120

[<Fact>]
let ``test Mutual recursion works`` () =
    let rec isEven n =
        if n = 0 then true
        else isOdd (n - 1)
    and isOdd n =
        if n = 0 then false
        else isEven (n - 1)
    isEven 4 |> equal true
    isOdd 3 |> equal true

[<Fact>]
let ``test Pipe operator works`` () =
    5 |> (fun x -> x * 2) |> (fun x -> x + 1) |> equal 11

[<Fact>]
let ``test Identity function works`` () =
    id 42 |> equal 42
    id "hello" |> equal "hello"

[<Fact>]
let ``test Ignore works`` () =
    let mutable x = 0
    ignore (x + 1)
    x |> equal 0

[<Fact>]
let ``test Let binding in function body works`` () =
    let f x =
        let y = x + 1
        let z = y * 2
        z
    f 3 |> equal 8

[<Fact>]
let ``test Generic lambda argument with operator`` () =
    let genericLambdaArgument f x = f x x
    genericLambdaArgument (+) 3 |> equal 6

[<Fact>]
let ``test Passing multi-arg function to generic higher-order function`` () =
    let apply2 f a b = f a b
    let add a b = a + b
    apply2 add 3 4 |> equal 7

[<Fact>]
let ``test List.map with curried operator`` () =
    let xs = [1; 2; 3]
    let ys = xs |> List.map (fun x -> (+) 10 x)
    ys |> equal [11; 12; 13]

[<Fact>]
let ``test Function value assigned then called`` () =
    let add a b c = a + b + c
    let f = add
    f 1 2 3 |> equal 6

[<Fact>]
let ``test Calling function parameter works`` () =
    let applyFn (myFunc: int -> int) (x: int) = myFunc x
    applyFn (fun n -> n * 3) 7 |> equal 21

[<Fact>]
let ``test Lambda captured variable called as function`` () =
    let callWith42 (f: int -> string) = f 42
    callWith42 (fun n -> string n) |> equal "42"

[<Fact>]
let ``test Higher-order function with two-arg callback`` () =
    let combine (f: int -> int -> int) a b = f a b
    combine (fun x y -> x + y) 10 20 |> equal 30

[<Fact>]
let ``test Option.map with function parameter works`` () =
    let applyToOption (f: int -> int) (opt: int option) = Option.map f opt
    applyToOption (fun x -> x * 2) (Some 5) |> equal (Some 10)
    applyToOption (fun x -> x * 2) None |> equal None

[<Fact>]
let ``test Let-bound function called inside lambda`` () =
    let doubler x = x * 2
    let results = [1; 2; 3] |> List.map (fun n -> doubler n)
    results |> equal [2; 4; 6]

// --- Module-level function reference tests ---
// These test that IdentExpr correctly distinguishes local variables (Variable)
// from module-level function references (Call with 0-arity).

[<Fact>]
let ``test module-level function reference works`` () =
    let f = moduleAdd
    f 3 4 |> equal 7

[<Fact>]
let ``test module-level function called directly works`` () =
    moduleAdd 10 20 |> equal 30

[<Fact>]
let ``test module-level value reference works`` () =
    moduleValue |> equal 42

[<Fact>]
let ``test module-level function passed to higher-order function works`` () =
    [1; 2; 3] |> List.map moduleDouble |> equal [2; 4; 6]

[<Fact>]
let ``test module-level function partially applied works`` () =
    let add5 = moduleAdd 5
    add5 10 |> equal 15

[<Fact>]
let ``test module-level function used in composition works`` () =
    let doubleAndTriple = moduleDouble >> moduleTriple
    doubleAndTriple 2 |> equal 12

[<Fact>]
let ``test local binding shadows module-level function`` () =
    let moduleAdd a b = a * b  // shadows the module-level moduleAdd
    moduleAdd 3 4 |> equal 12  // should use local, not module-level

[<Fact>]
let ``test recursive function args are local not module-level`` () =
    let rec countdown n acc =
        if n <= 0 then acc
        else countdown (n - 1) (acc + n)
    countdown 5 0 |> equal 15

[<Fact>]
let ``test mutual recursion args are local not module-level`` () =
    let rec ping n =
        if n <= 0 then "done"
        else pong (n - 1)
    and pong n =
        if n <= 0 then "done"
        else ping (n - 1)
    ping 4 |> equal "done"

// --- Module-level function VALUE tests ---
// These test that 0-arity value bindings holding functions are called correctly:
// web_app/0 returns a function, then args are applied to the result.

[<Fact>]
let ``test module-level function value called with two args works`` () =
    moduleFnValue 3 4 |> equal 7

[<Fact>]
let ``test module-level curried handler called with args works`` () =
    moduleCurriedHandler 5 6 |> equal 30

[<Fact>]
let ``test module-level function value passed as argument works`` () =
    let apply f = f 10 20
    apply moduleFnValue |> equal 30

[<Fact>]
let ``test module-level computed function value called with args works`` () =
    // modulePickedFn is a 0-arity Erlang function that returns a function.
    // This tests that CurriedApply doesn't merge args into the 0-arity call.
    modulePickedFn 3 4 |> equal 7

[<Fact>]
let ``test let rec with recursive call inside callback works`` () =
    let processItems () =
        let mutable result = 0
        let rec loop items =
            match items with
            | [] -> ()
            | x :: rest ->
                let callback = {| Run = fun () -> loop rest |}
                result <- result + x
                callback.Run()
        loop [1; 2; 3]
        result
    processItems () |> equal 6

[<Fact>]
let ``test InlineIfLambda applied several times in one expression works`` () =
    let evens (xs: int list) =
        foldBackUnrolled (fun x acc -> if x % 2 = 0 then string x :: acc else acc) xs [ "z" ]

    evens [] |> equal [ "z" ]
    evens [ 2 ] |> equal [ "2"; "z" ]
    evens [ 1; 2 ] |> equal [ "2"; "z" ]
    evens [ 2; 3; 4 ] |> equal [ "2"; "4"; "z" ]
    evens [ 2; 3; 4; 6 ] |> equal [ "2"; "4"; "6"; "z" ]
    foldBackUnrolled (fun x acc -> acc * 10 + x) [ 1; 2; 3 ] 0 |> equal 321

[<Fact>]
let ``test InlineIfLambda keeps identifiers that are not bound in the lambda`` () =
    sumWithFactor 2 |> equal 25

[<Fact>]
let ``test InlineIfLambda passed to a nested inline function works`` () =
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
let ``test InlineIfLambda with a let bound lambda passed to several calls works`` () =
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
let ``test InlineIfLambda with an in-place array sort applied several times works`` () =
    let r =
        applyTwice
            (fun x ->
                let a = [| x * 3; x; x * 2 |]
                Array.sortInPlace a
                a.[2] + a.[0])
            1

    r |> equal 16

[<Fact>]
let ``test InlineIfLambda keeps quotation variable names in every copy`` () =
    concatTwice (fun x -> lambdaVarName <@ fun (qarg: int) -> qarg + x @>) 0
    |> equal "qarg|qarg"

    concatTwice
        (fun x ->
            let k = x + 1
            letVarName <@ let qlet = k in qlet @> + string k)
        0
    |> equal "qlet1|qlet11"
