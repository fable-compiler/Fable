module Fable.Tests.Array2D

open Util.Testing
open Fable.Tests.Util

let makeSome (x: 'T) = Some x

let tests =
  testList "Array2D" [
    testCase "Array2D.zeroCreate and create work" <| fun () ->
        let a = Array2D.zeroCreate<int> 2 3
        Array2D.length1 a |> equal 2
        Array2D.length2 a |> equal 3
        a.[1, 2] |> equal 0
        let b = Array2D.create 2 2 "x"
        b.[1, 1] |> equal "x"

    testCase "Array2D items can be read and written" <| fun () ->
        let a = Array2D.zeroCreate<float> 2 3
        a.[1, 2] <- 5.5
        Array2D.set a 0 1 2.5
        a.[1, 2] |> equal 5.5
        Array2D.get a 0 1 |> equal 2.5

    testCase "Array2D.init calls the function row by row" <| fun () ->
        let calls = ResizeArray<int>()
        let a = Array2D.init 2 3 (fun i j -> calls.Add(i * 10 + j); i * 10 + j)
        a.[1, 2] |> equal 12
        List.ofSeq calls |> equal [0; 1; 2; 10; 11; 12]

    testCase "array2D works" <| fun () ->
        let a = array2D [ [1; 2; 3]; [4; 5; 6] ]
        Array2D.length2 a |> equal 3
        a.[1, 0] |> equal 4
        let empty: int[,] = array2D ([]: int list list)
        empty.Length |> equal 0

    testCase "Array2D access out of bounds throws" <| fun () ->
        let a = Array2D.zeroCreate<int> 2 3
        let fails f = try f () |> ignore; false with _ -> true
        fails (fun () -> a.[0, 3]) |> equal true
        fails (fun () -> (Array2D.zeroCreate<int> -1 2).Length) |> equal true
        fails (fun () -> (array2D [ [1]; [1; 2] ]).Length) |> equal true

    testCase "Array2D.map and mapi work" <| fun () ->
        let a = array2D [ [1; 2]; [3; 4] ]
        let b = a |> Array2D.map (fun x -> string (x * 2))
        b.[1, 0] |> equal "6"
        let c = a |> Array2D.mapi (fun i j x -> i * 100 + j * 10 + x)
        c.[1, 1] |> equal 114

    testCase "Array2D.iter and iteri work" <| fun () ->
        let a = array2D [ [1; 2]; [3; 4] ]
        let res = ResizeArray<int>()
        a |> Array2D.iter (fun x -> res.Add x)
        a |> Array2D.iteri (fun i j x -> res.Add(i * 100 + j * 10 + x))
        List.ofSeq res |> equal [1; 2; 3; 4; 1; 12; 103; 114]

    testCase "Array2D can be used in a for loop" <| fun () ->
        let a = array2D [ [1; 2]; [3; 4] ]
        let mutable res = 0
        for x in a do
            res <- res * 10 + unbox<int> x
        res |> equal 1234

    testCase "Array2D.copy makes a new array" <| fun () ->
        let a = array2D [ [1; 2]; [3; 4] ]
        let b = Array2D.copy a
        b.[0, 0] <- 9
        a.[0, 0] |> equal 1

    testCase "Array2D.blit works" <| fun () ->
        let a = array2D [ [1; 2; 3]; [4; 5; 6] ]
        let b = Array2D.zeroCreate<int> 3 3
        Array2D.blit a 0 1 b 1 0 2 2
        b |> equal (array2D [ [0; 0; 0]; [2; 3; 0]; [5; 6; 0] ])
        let fails = try Array2D.blit a 1 1 b 0 0 2 2; false with _ -> true
        equal true fails

    testCase "Array2D bounds and lengths work" <| fun () ->
        let a = Array2D.zeroCreate<int> 2 3
        a.GetLength(0) |> equal 2
        a.GetLength(1) |> equal 3
        a.GetLowerBound(1) |> equal 0
        a.GetUpperBound(1) |> equal 2
        a.Rank |> equal 2
        Array2D.base1 a |> equal 0

    testCase "Array2D Rank throws on null" <| fun () ->
        let a: int[,] = null
        throwsAnyError (fun () -> a.Rank)

    testCase "Array2D structural equality and comparison work" <| fun () ->
        let a = array2D [ [1; 2]; [3; 4] ]
        let b = array2D [ [1; 2]; [3; 4] ]
        let c = array2D [ [1; 2]; [3; 5] ]
        let row = array2D [ [1; 2; 3; 4] ]
        a = b |> equal true
        a = c |> equal false
        a = row |> equal false
        compare a c < 0 |> equal true
        compare a row > 0 |> equal true
        hash a = hash b |> equal true

    testCase "Array2D equality keeps the equality of its items" <| fun () ->
        array2D [ [ ResizeArray [1] ] ] = array2D [ [ ResizeArray [1] ] ] |> equal false

    testCase "Array2D slices work" <| fun () ->
        let a = array2D [ [1; 2; 3]; [4; 5; 6]; [7; 8; 9] ]
        a.[1, *] |> equal [|4; 5; 6|]
        a.[*, 1] |> equal [|2; 5; 8|]
        a.[0..1, 1..2] |> equal (array2D [ [2; 3]; [5; 6] ])
        a.[-1..1, 2..9] |> equal (array2D [ [3]; [6] ])
        a.[2..1, *].Length |> equal 0

    testCase "Array2D slices can be set" <| fun () ->
        let a = Array2D.zeroCreate<int> 3 3
        a.[0, *] <- [|1; 2; 3|]
        a.[1.., 0] <- [|4; 5|]
        a.[1..2, 1..2] <- array2D [ [6; 7]; [8; 9] ]
        a |> equal (array2D [ [1; 2; 3]; [4; 6; 7]; [5; 8; 9] ])

    testCase "Array2D slice assignment does not clamp explicit bounds" <| fun () ->
        let a = Array2D.zeroCreate<int> 2 2
        let fails f = try f (); false with _ -> true
        fails (fun () -> a.[-1..0, 0..0] <- array2D [ [9] ]) |> equal true
        fails (fun () -> a.[0..2, 0..0] <- array2D [ [9]; [9]; [9] ]) |> equal true

    testCase "Array2D can be used in generic functions" <| fun () ->
        let transpose (m: 'T[,]) = Array2D.init (Array2D.length2 m) (Array2D.length1 m) (fun i j -> m.[j, i])
        transpose (array2D [ [1; 2; 3]; [4; 5; 6] ]) |> equal (array2D [ [1; 4]; [2; 5]; [3; 6] ])

    testCase "Array2D can be printed with %A" <| fun () ->
        sprintf "%A" (array2D [ [1; 2]; [3; 4] ]) |> equal "[[1; 2]\n [3; 4]]"
        sprintf "%A" (array2D [ ["a"] ]) |> equal "[[\"a\"]]"

    testCase "Array2D type tests work" <| fun () ->
        let kind (x: obj) =
            match x with
            | :? (int[,]) -> "2D"
            | :? (int[]) -> "1D"
            | _ -> "other"
        kind (box (Array2D.zeroCreate<int> 1 1)) |> equal "2D"
        kind (box [|1|]) |> equal "1D"

    testCase "Array2D passes a System.Array type test" <| fun () ->
        match box (Array2D.zeroCreate<int> 1 1) with
        | :? System.Array -> true
        | _ -> false
        |> equal true

    testCase "Array2D.Length works through System.Array" <| fun () ->
        let length (a: System.Array) = a.Length
        length (Array2D.zeroCreate<int> 2 3) |> equal 6

    testCase "Array2D reflection works" <| fun () ->
        typeof<int[,]>.IsArray |> equal true
        typeof<int[,]>.GetElementType() |> equal typeof<int>
        typeof<int[,]> = typeof<int[]> |> equal false
        typeof<int[,]>.Name |> equal "Int32[,]"

    testCase "Dictionary compares Array2D keys by reference" <| fun () ->
        let dic = System.Collections.Generic.Dictionary<int[,], int>()
        dic.[array2D [ [1] ]] <- 1
        dic.[array2D [ [1] ]] <- 2
        dic.Count |> equal 2

    testCase "Array2D.Equals compares by reference" <| fun () ->
        (array2D [ [1] ]).Equals(array2D [ [1] ]) |> equal false

    testCase "Array2D.GetHashCode does not change when an item changes" <| fun () ->
        let a = array2D [ [1] ]
        let h = a.GetHashCode()
        a.[0, 0] <- 2
        a.GetHashCode() |> equal h

    testCase "Array2D hash as obj does not change when an item changes" <| fun () ->
        let getHash (x: obj) = x.GetHashCode()
        let a = array2D [ [1] ]
        let h = getHash a
        a.[0, 0] <- 2
        getHash a |> equal h

    testCase "Array2D hash as System.Array is structural" <| fun () ->
        let getHash (x: System.Array) = hash x
        getHash (array2D [ [1] ]) |> equal (getHash (array2D [ [1] ]))

    testCase "Array2D option can hold null" <| fun () ->
        let a: int[,] option = makeSome null
        match a with
        | Some v -> isNull v
        | None -> false
        |> equal true
  ]
