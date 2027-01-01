module Fable.Tests.Array2DTests

open Util.Testing

[<Fact>]
let ``test Array2D zeroCreate and create work`` () =
    let a = Array2D.zeroCreate<int> 2 3
    Array2D.length1 a |> equal 2
    Array2D.length2 a |> equal 3
    a.[1, 2] |> equal 0
    let b = Array2D.create 2 2 "x"
    b.[1, 1] |> equal "x"

[<Fact>]
let ``test Array2D items can be read and written`` () =
    let a = Array2D.zeroCreate<float> 2 3
    a.[1, 2] <- 5.5
    Array2D.set a 0 1 2.5
    a.[1, 2] |> equal 5.5
    Array2D.get a 0 1 |> equal 2.5

[<Fact>]
let ``test Array2D init calls the function row by row`` () =
    let calls = ResizeArray<int>()
    let a = Array2D.init 2 3 (fun i j -> calls.Add(i * 10 + j); i * 10 + j)
    a.[1, 2] |> equal 12
    List.ofSeq calls |> equal [0; 1; 2; 10; 11; 12]

[<Fact>]
let ``test array2D works`` () =
    let a = array2D [ [1; 2; 3]; [4; 5; 6] ]
    Array2D.length2 a |> equal 3
    a.[1, 0] |> equal 4
    let empty: int[,] = array2D ([]: int list list)
    empty.Length |> equal 0

[<Fact>]
let ``test array2D works with string rows`` () =
    let a = array2D [ "ab"; "cd" ]
    Array2D.length2 a |> equal 2
    a.[0, 1] |> equal 'b'
    a.[1, 0] |> equal 'c'

[<Fact>]
let ``test array2D works with set rows`` () =
    let a = array2D [ set [ 2; 1 ]; set [ 3; 4 ] ]
    a.[0, 0] |> equal 1
    a.[1, 1] |> equal 4

#if !NO_STD_NO_EXCEPTIONS
[<Fact>]
let ``test Array2D access out of bounds throws`` () =
    let a = Array2D.zeroCreate<int> 2 3
    let fails f = try f () |> ignore; false with _ -> true
    fails (fun () -> a.[0, 3]) |> equal true
    fails (fun () -> (Array2D.zeroCreate<int> -1 2).Length) |> equal true
    fails (fun () -> (array2D [ [1]; [1; 2] ]).Length) |> equal true
#endif

[<Fact>]
let ``test Array2D map and mapi work`` () =
    let a = array2D [ [1; 2]; [3; 4] ]
    let b = a |> Array2D.map (fun x -> string (x * 2))
    b.[1, 0] |> equal "6"
    let c = a |> Array2D.mapi (fun i j x -> i * 100 + j * 10 + x)
    c.[1, 1] |> equal 114

[<Fact>]
let ``test Array2D iter and iteri work`` () =
    let a = array2D [ [1; 2]; [3; 4] ]
    let res = ResizeArray<int>()
    a |> Array2D.iter (fun x -> res.Add x)
    a |> Array2D.iteri (fun i j x -> res.Add(i * 100 + j * 10 + x))
    List.ofSeq res |> equal [1; 2; 3; 4; 1; 12; 103; 114]

[<Fact>]
let ``test Array2D can be used with Seq cast`` () =
    let a = array2D [ [1; 2]; [3; 4] ]
    a |> Seq.cast<int> |> Seq.toList |> equal [1; 2; 3; 4]

[<Fact>]
let ``test Array2D copy makes a new array`` () =
    let a = array2D [ [1; 2]; [3; 4] ]
    let b = Array2D.copy a
    b.[0, 0] <- 9
    a.[0, 0] |> equal 1

[<Fact>]
let ``test Array2D blit works`` () =
    let a = array2D [ [1; 2; 3]; [4; 5; 6] ]
    let b = Array2D.zeroCreate<int> 3 3
    Array2D.blit a 0 1 b 1 0 2 2
    b |> equal (array2D [ [0; 0; 0]; [2; 3; 0]; [5; 6; 0] ])
#if !NO_STD_NO_EXCEPTIONS
    let fails = try Array2D.blit a 1 1 b 0 0 2 2; false with _ -> true
    equal true fails
#endif

[<Fact>]
let ``test Array2D bounds and lengths work`` () =
    let a = Array2D.zeroCreate<int> 2 3
    a.GetLength(0) |> equal 2
    a.GetLength(1) |> equal 3
    a.GetLowerBound(1) |> equal 0
    a.GetUpperBound(1) |> equal 2
    a.Rank |> equal 2
    Array2D.base1 a |> equal 0

[<Fact>]
let ``test Array2D structural equality and comparison work`` () =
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

[<Fact>]
let ``test Array2D comparison works with NaN`` () =
    compare (array2D [ [nan; 1.0] ]) (array2D [ [nan; 2.0] ]) |> equal -1

[<Fact>]
let ``test Array2D comparison works with NaN inside collections`` () =
    compare [ array2D [ [nan; 1.0] ] ] [ array2D [ [nan; 2.0] ] ] |> equal -1

[<Fact>]
let ``test Array2D slices work`` () =
    let a = array2D [ [1; 2; 3]; [4; 5; 6]; [7; 8; 9] ]
    a.[1, *] |> equal [|4; 5; 6|]
    a.[*, 1] |> equal [|2; 5; 8|]
    a.[0..1, 1..2] |> equal (array2D [ [2; 3]; [5; 6] ])
    a.[-1..1, 2..9] |> equal (array2D [ [3]; [6] ])
    a.[2..1, *].Length |> equal 0

[<Fact>]
let ``test Array2D slices can be set`` () =
    let a = Array2D.zeroCreate<int> 3 3
    a.[0, *] <- [|1; 2; 3|]
    a.[1.., 0] <- [|4; 5|]
    a.[1..2, 1..2] <- array2D [ [6; 7]; [8; 9] ]
    a |> equal (array2D [ [1; 2; 3]; [4; 6; 7]; [5; 8; 9] ])

#if !NO_STD_NO_EXCEPTIONS
[<Fact>]
let ``test Array2D slice assignment does not clamp explicit bounds`` () =
    let a = Array2D.zeroCreate<int> 2 2
    let fails f = try f (); false with _ -> true
    fails (fun () -> a.[-1..0, 0..0] <- array2D [ [9] ]) |> equal true
    fails (fun () -> a.[0..2, 0..0] <- array2D [ [9]; [9]; [9] ]) |> equal true
#endif

[<Fact>]
let ``test Array2D can be used in generic functions`` () =
    let transpose (m: 'T[,]) = Array2D.init (Array2D.length2 m) (Array2D.length1 m) (fun i j -> m.[j, i])
    transpose (array2D [ [1; 2; 3]; [4; 5; 6] ]) |> equal (array2D [ [1; 4]; [2; 5]; [3; 6] ])

[<Fact>]
let ``test Array2D can be printed with %A`` () =
    sprintf "%A" (array2D [ [1; 2]; [3; 4] ]) |> equal "[[1; 2]\n [3; 4]]"

[<Fact>]
let ``test Array2D.Equals compares by reference`` () =
    (array2D [ [1] ]).Equals(array2D [ [1] ]) |> equal false

[<Fact>]
let ``test Array2D sequences see later changes`` () =
    let a = array2D [ [1; 2] ]
    let s = Seq.cast<int> a
    a.[0, 0] <- 3
    List.ofSeq s |> equal [3; 2]
