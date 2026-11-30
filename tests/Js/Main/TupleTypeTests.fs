module Fable.Tests.TupleTypes

open System
open Util.Testing

let tests =
  testList "Tuples" [
    testCase "Tuple dereferencing can be generated" <| fun () ->
        let x = 10, true
        let y, z = x
        equal 10 y
        equal true z

    testCase "fst function can be generated" <| fun () ->
        let xy = 10., true
        fst xy |> equal 10.

    testCase "snd function can be generated" <| fun () ->
        let xy = 10., true
        snd xy |> equal true

    testCase "Tuple constructor works" <| fun () ->
        let t2 = Tuple<_,_>(2, 3)
        let t3 = Tuple.Create("a", 14, "c")
        equal (2, 3) t2
        equal ("a", 14, "c") t3

    testCase "ValueTuple constructor works" <| fun () ->
        let t2 = ValueTuple<_,_>(2, 3)
        let t3 = ValueTuple.Create("a", 14, "c")
        equal (struct (2, 3)) t2
        equal (struct ("a", 14, "c")) t3

    testCase "Can transform ref tuple to value tuple" <| fun () ->
        let t2 = (2, 3)
        t2.ToValueTuple() |> equal (struct (2, 3))

    testCase "Can transform value tuple to ref tuple" <| fun () ->
        let t3 = (struct (2, 3, "c"))
        t3.ToTuple() |> equal (2, 3, "c")

    testCase "Can create tuples of single element" <| fun () ->
        let t1 = Tuple<_> 4
        let t1b = Tuple.Create "b"
        t1.Item1 |> equal 4
        t1b.Item1 |> equal "b"

    // A struct tuple pattern inside an array pattern reads the element through its address
    testCase "Struct tuple patterns inside array patterns work" <| fun () ->
        let firstOfOnly (pairs: struct (int * string) array) =
            match pairs with
            | [| struct (n, _) |] -> n
            | [| struct (_, s); struct (n, _) |] -> n + s.Length
            | _ -> -1

        firstOfOnly [| struct (4, "a") |] |> equal 4
        firstOfOnly [| struct (4, "abc"); struct (5, "d") |] |> equal 8
        firstOfOnly [||] |> equal -1

    testCase "Struct tuple patterns with a guard inside array patterns work" <| fun () ->
        let sumIfOrdered (pairs: struct (int * int) array) =
            match pairs with
            | [| struct (a, b) |] when a < b -> a + b
            | [| struct (a, _) |] -> a
            | _ -> -1

        sumIfOrdered [| struct (1, 2) |] |> equal 3
        sumIfOrdered [| struct (5, 2) |] |> equal 5
        sumIfOrdered [||] |> equal -1

  ]
