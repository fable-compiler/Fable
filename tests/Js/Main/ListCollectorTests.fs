module Fable.Tests.ListCollector

open Util.Testing
open Microsoft.FSharp.Core.CompilerServices

let cutOffLast list =
    let mutable headList = ListCollector<'a>()

    let rec visit list =
        match list with
        | []
        | [ _ ] -> ()
        | head :: tail ->
            headList.Add(head)
            visit tail

    visit list
    headList.Close()

let tests =
    testList "ListCollector" [
        testCase "ListCollector.Add and .Close" <| fun () ->
            let result = cutOffLast [ 1; 2; 3 ]
            result |> equal [ 1; 2 ]

        testCase "ListCollector.Close works for empty list" <| fun () ->
            let mutable l = ListCollector<_>()
            let result = l.Close()

            result |> equal []

        testCase "ListCollector.AddMany works" <| fun () ->
            let mutable l = ListCollector<_>()
            l.AddMany([ 1; 2; 3 ])

            let result = l.Close()

            result |> equal [ 1; 2; 3 ]

        testCase "ListCollector.AddMany works for empty list" <| fun () ->
            let mutable l = ListCollector<_>()
            l.AddMany([])

            let result = l.Close()

            result |> equal []

        testCase "ListCollector.AddManyAndClose works" <| fun () ->
            let mutable l = ListCollector<_>()
            let result = l.AddManyAndClose([ 1; 2; 3 ])

            result |> equal [ 1; 2; 3 ]

        testCase "ListCollector.Close resets the collector" <| fun () ->
            let mutable l = ListCollector<_>()
            l.Add 1
            l.Add 2
            let first = l.Close()
            l.Add 3
            let second = l.Close()

            first |> equal [ 1; 2 ]
            second |> equal [ 3 ]

        testCase "ListCollector.AddMany works with arrays and sequences" <| fun () ->
            let mutable l = ListCollector<_>()
            l.AddMany([| 1; 2 |])
            l.AddMany(seq { 3; 4 })

            l.Close() |> equal [ 1; 2; 3; 4 ]

        testCase "ListCollector.AddManyAndClose appends a list to the added items" <| fun () ->
            let mutable l = ListCollector<_>()
            let rest = [ 2; 3 ]
            l.Add 1
            let result = l.AddManyAndClose(rest)
            l.Add 4

            result |> equal [ 1; 2; 3 ]
            LanguagePrimitives.PhysicalEquality result.Tail rest |> equal true
            l.Close() |> equal [ 4 ]

        testCase "ListCollector works with many items" <| fun () ->
            let mutable l = ListCollector<_>()
            for i in 0..99 do
                l.Add i
            let first = l.Close()
            for i in 0..99 do
                l.Add i
            let second = l.AddManyAndClose([ 100; 101 ])

            first |> equal [ 0..99 ]
            second |> equal [ 0..101 ]

        testCase "ListCollector.AddManyAndClose works with sequences" <| fun () ->
            let mutable l = ListCollector<_>()
            l.Add 1
            let result = l.AddManyAndClose(seq { 2; 3 })
            l.Add 4

            result |> equal [ 1; 2; 3 ]
            l.Close() |> equal [ 4 ]
    ]
