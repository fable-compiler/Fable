module Fable.Tests.TupleTest

#nowarn "3370" // This method or property is not normally used from F# code

open System
open Fable.Tests.Util
open Util.Testing

[<Fact>]
let ``test Tuple creation works`` () =
    let t = (1, 2)
    fst t |> equal 1
    snd t |> equal 2

[<Fact>]
let ``test Tuple3 creation works`` () =
    let (a, b, c) = (1, "hello", true)
    a |> equal 1
    b |> equal "hello"
    c |> equal true

[<Fact>]
let ``test Tuple destructuring works`` () =
    let swap (a, b) = (b, a)
    let result = swap (1, 2)
    fst result |> equal 2
    snd result |> equal 1

[<Fact>]
let ``test fst works`` () =
    fst (42, "hello") |> equal 42

[<Fact>]
let ``test snd works`` () =
    snd (42, "hello") |> equal "hello"

[<Fact>]
let ``test Tuple equality works`` () =
    (1, 2) = (1, 2) |> equal true
    (1, 2) = (1, 3) |> equal false

[<Fact>]
let ``test Tuple in list works`` () =
    let pairs = [ (1, "a"); (2, "b"); (3, "c") ]
    List.length pairs |> equal 3
    fst (List.head pairs) |> equal 1

[<Fact>]
let ``test Tuple pattern match works`` () =
    let describe t =
        match t with
        | (0, _) -> "zero"
        | (_, 0) -> "second zero"
        | _ -> "other"
    describe (0, 5) |> equal "zero"
    describe (5, 0) |> equal "second zero"
    describe (1, 2) |> equal "other"

[<Fact>]
let ``test Nested tuple works`` () =
    let t = ((1, 2), (3, 4))
    fst (fst t) |> equal 1
    snd (snd t) |> equal 4

[<Fact>]
let ``test Tuple as function return works`` () =
    let divRem a b = (a / b, a % b)
    let (q, r) = divRem 10 3
    q |> equal 3
    r |> equal 1

[<Fact>]
let ``test Tuple dereferencing can be generated`` () =
    let x = 10, true
    let y, z = x
    equal 10 y
    equal true z

[<Fact>]
let ``test Tuple Item1 and Item2 work`` () =
    let t = 1, 2
    t.Item1 |> equal 1
    t.Item2 |> equal 2

[<Fact>]
let ``test struct tuples work`` () =
    let t = struct (1, 2)
    let (struct (a, b)) = t
    a |> equal 1
    b |> equal 2

[<Fact>]
let ``test Tuple map works`` () =
    let f (a, b) = (a * 2, b + 1)
    let (x, y) = f (3, 4)
    x |> equal 6
    y |> equal 5

[<Fact>]
let ``test Tuple comparison works`` () =
    (1, 2) < (1, 3) |> equal true
    (1, 2) < (2, 1) |> equal true
    (1, 2) > (1, 1) |> equal true
    (1, 2) >= (1, 2) |> equal true

[<Fact>]
let ``test Tuple constructor works`` () =
    let t2 = Tuple<_,_>(2, 3)
    let t3 = Tuple.Create("a", 14, "c")
    equal (2, 3) t2
    equal ("a", 14, "c") t3

[<Fact>]
let ``test ValueTuple constructor works`` () =
    let t2 = ValueTuple<_,_>(2, 3)
    let t3 = ValueTuple.Create("a", 14, "c")
    equal (struct (2, 3)) t2
    equal (struct ("a", 14, "c")) t3

[<Fact>]
let ``test Can create tuples of single element`` () =
    let t1 = Tuple<_> 4
    let t1b = Tuple.Create "b"
    t1.Item1 |> equal 4
    t1b.Item1 |> equal "b"

// A struct tuple pattern inside an array pattern reads the element through its address
[<Fact>]
let ``test Struct tuple patterns inside array patterns work`` () =
    let firstOfOnly (pairs: struct (int * string) array) =
        match pairs with
        | [| struct (n, _) |] -> n
        | [| struct (_, s); struct (n, _) |] -> n + s.Length
        | _ -> -1

    firstOfOnly [| struct (4, "a") |] |> equal 4
    firstOfOnly [| struct (4, "abc"); struct (5, "d") |] |> equal 8
    firstOfOnly [||] |> equal -1

[<Fact>]
let ``test Struct tuple patterns with a guard inside array patterns work`` () =
    let sumIfOrdered (pairs: struct (int * int) array) =
        match pairs with
        | [| struct (a, b) |] when a < b -> a + b
        | [| struct (a, _) |] -> a
        | _ -> -1

    sumIfOrdered [| struct (1, 2) |] |> equal 3
    sumIfOrdered [| struct (5, 2) |] |> equal 5
    sumIfOrdered [||] |> equal -1
