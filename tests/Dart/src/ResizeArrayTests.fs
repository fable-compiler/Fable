module Fable.Tests.Dart.ResizeArray

open Util

type AscendingComparer() =
    interface System.Collections.Generic.IComparer<int> with
        member _.Compare(x, y) = compare x y

type DescendingComparer() =
    interface System.Collections.Generic.IComparer<int> with
        member _.Compare(x, y) = compare y x

type LoggingComparer(calls: ResizeArray<int * int>) =
    interface System.Collections.Generic.IComparer<int> with
        member _.Compare(x, y) =
            calls.Add((x, y))
            compare x y

let addIfMissing (xs: ResizeArray<int>) x =
    if xs.Contains x then
        0
    else
        xs.Add x
        1

type ResizeArrayBox = ResizeArrayBox of ResizeArray<int>

let addToBox (ResizeArrayBox xs) x =
    xs.Add x
    xs.Count

let tests() =
    testCase "ResizeArray zero creation works" <| fun () ->
        let li = ResizeArray<float>()
        equal 0 li.Count

    testCase "ResizeArray zero creation with size works" <| fun () ->
        let li = ResizeArray<string>(5)
        equal 0 li.Count

    testCase "ResizeArray creation with seq works" <| fun () ->
        let li = ResizeArray<_>(seq{1..5})
        Seq.sum li
        |> equal 15

    testCase "ResizeArray creation with literal array works" <| fun () ->
        let li = ResizeArray<_> [|1;2;3;4;5|]
        Seq.sum li
        |> equal 15

    testCase "ResizeArray creation with literal list works" <| fun () ->
        let li = ResizeArray<_> [1;2;3;4;5]
        Seq.sum li
        |> equal 15

    testCase "ResizeArray casting to seq works" <| fun () ->
        let xs = ResizeArray<_>(seq{1..5}) :> seq<_>
        Seq.sum xs
        |> equal 15

    testCase "ResizeArray iteration works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        let mutable acc = 0.
        for i in li do
           acc <- acc + i
        equal 15. acc

    testCase "ResizeArray iteration with index works" <| fun () ->
        let li = ResizeArray<_>()
        for i = 1 to 4 do
           li.Add(i)
        let mutable x = 0
        for i = 0 to li.Count - 1 do
           x <- x + li.[i]
        equal 10 x

    testCase "ResizeArray folding works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li |> Seq.fold (fun acc item -> acc + item) 0.
        |> equal 15.

    testCase "ResizeArray.Count works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        equal 5 li.Count

    testCase "ResizeArray.ConvertAll works" <| fun () ->
        let xs = ResizeArray<_> [1.; 2.; 3.; 4.]
        let ys = xs.ConvertAll(System.Converter(fun x -> int x))
        ys |> Seq.toList |> equal [1;2;3;4]

    // Find/FindLast don't work because we cannot provide a default value for ref types with null safety in Dart
//    testCase "ResizeArray.Find works" <| fun () ->
//        let li = ResizeArray<_>()
//        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
//        System.Predicate<_> (fun x -> x = 1.)  |> li.Find |> equal 1.
//        System.Predicate<_> (fun x -> x = -1.) |> li.Find |> equal 0.
//
//    testCase "ResizeArray.Find with option works" <| fun () ->
//        let li = ResizeArray<_>()
//        li.Add(Some 1); li.Add(None);
//        System.Predicate<_> (fun _ -> true)  |> li.Find |> equal (Some 1)
//        System.Predicate<_> (fun _ -> false)  |> li.Find |> equal None
//        System.Predicate<_> Option.isNone  |> li.Find |> equal None
//        System.Predicate<_> Option.isSome  |> li.Find |> equal (Some 1)
//
//    testCase "ResizeArray.FindLast works" <| fun () ->
//        let li = ResizeArray<_>()
//        li.Add(1.,0.); li.Add(2.,0.); li.Add(3.,0.); li.Add(4.,0.); li.Add(5.,0.); li.Add(1.,1.)
//        System.Predicate<_> (fun (x, _) -> x = 1.)  |> li.FindLast |> snd |> equal 1.
//
//    testCase "ResizeArray.FindLast with option works" <| fun () ->
//        let li = ResizeArray<_>()
//        li.Add(Some 1); li.Add(None);
//        System.Predicate<_> (fun _ -> true)  |> li.FindLast |> equal None
//        System.Predicate<_> (fun _ -> false)  |> li.FindLast |> equal None
//        System.Predicate<_> Option.isSome  |> li.FindLast |> equal (Some 1)

    testCase "ResizeArray.FindAll works" <| fun () ->
        let xs = ResizeArray<_> [1.; 2.; 3.; 4.]
        System.Predicate<_> (fun x -> x <= 3.) |> xs.FindAll |> (fun l -> l.Count) |> equal 3
        System.Predicate<_> (fun x -> x = 5.) |> xs.FindAll |> (fun l -> l.Count) |> equal 0

    testCase "ResizeArray.FindIndex works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(2.); li.Add(5.)
        System.Predicate<_> (fun x -> x = 2.) |> li.FindIndex |> equal 1
        System.Predicate<_> (fun x -> x = 0.) |> li.FindIndex |> equal -1

    testCase "ResizeArray.FindLastIndex works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(2.); li.Add(5.)
        System.Predicate<_> (fun x -> x = 2.) |> li.FindLastIndex |> equal 3
        System.Predicate<_> (fun x -> x = 0.) |> li.FindLastIndex |> equal -1

    testCase "ResizeArray.ForEach works" <| fun () ->
        let li = ResizeArray<_>()
        let mutable sum = 0
        li.Add(1); li.Add(2); li.Add(3); li.Add(4); li.Add(5)
        System.Action<_> (fun x -> sum <- sum + x) |> li.ForEach
        sum |> equal 15

    testCase "ResizeArray indexer getter works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        equal 2. li.[1]

    testCase "ResizeArray indexer setter works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.[3] <- 10.
        equal 10. li.[3]

    testCase "ResizeArray.Clear works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.Clear()
        equal 0 li.Count

    testCase "ResizeArray.Add works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.Add(6.)
        equal 6 li.Count

    testCase "ResizeArray.AddRange works" <| fun () ->
        let li = ResizeArray<_>()
        li.AddRange [1;2;3]
        equal 3 li.Count

    testCase "ResizeArray.InsertRange works" <| fun () ->
        let li = ResizeArray<_>()
        let mutable sum = 0
        li.Add(1); li.Add(2); li.Add(5)
        li.InsertRange(2, [3;4])
        Seq.toList li |> equal [1;2;3;4;5]

    testCase "ResizeArray.GetRange works" <| fun () ->
        let li = ResizeArray<_>()
        li.AddRange [1;2;3]
        let sub = li.GetRange(1, 2)
        sub.Count |> equal 2
        sub.Contains(1) |> equal false

    testCase "ResizeArray.Contains works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add("ab")
        li.Add("ch")
        li.Contains("ab") |> equal true
        li.Contains("cd") |> equal false

    testCase "ResizeArray.IndexOf works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add("ch")
        li.Add("ab")
        li.IndexOf("ab") |> equal 1
        li.IndexOf("cd") |> equal -1

    testCase "ResizeArray.BinarySearch works" <| fun () ->
        let ra = ResizeArray [1; 3; 5; 7; 9]
        ra.BinarySearch(7) |> equal 3
        ra.BinarySearch(8) |> equal -5
        (ResizeArray [9; 7; 5; 3; 1]).BinarySearch(3, DescendingComparer()) |> equal 3
        // Comparer<int>.Default isn't supported in Dart
        ra.BinarySearch(1, 3, 7, AscendingComparer()) |> equal 3
        ra.BinarySearch(1, 2, 8, AscendingComparer()) |> equal -4
        ra.BinarySearch(1, 2, 3, null) |> equal 1

    testCase "ResizeArray.BinarySearch works with an empty list, duplicates and a null range comparer" <| fun () ->
        ResizeArray<int>().BinarySearch(1) |> equal -1
        (ResizeArray [2; 2; 2; 2]).BinarySearch(2) |> equal 1
        (ResizeArray [1; 2; 2; 2; 2; 3]).BinarySearch(2) |> equal 2
        let ra = ResizeArray [1; 3; 5; 7; 9]
        ra.BinarySearch(0, 5, 2, null) |> equal -2
        ra.BinarySearch(2, 3, 9, null) |> equal 4

    testCase "ResizeArray.BinarySearch with a range passes the element to the comparer first" <| fun () ->
        let ra = ResizeArray [1; 3; 5; 7; 9]
        let calls = ResizeArray<int * int>()
        let logging =
            LoggingComparer(calls)
        ra.BinarySearch(1, 3, 7, logging) |> equal 3
        List.ofSeq calls |> equal [(5, 7); (7, 7)]

    testCase "ResizeArray.BinarySearch with a range checks index and count together" <| fun () ->
        let ra = ResizeArray [1; 3; 5; 7; 9]
        let raised (f: unit -> int) =
            try
                f () |> ignore
                "none"
            with
            | :? System.ArgumentOutOfRangeException -> "ArgumentOutOfRangeException"
            | :? System.ArgumentException -> "ArgumentException"
            | _ -> "other"
        raised (fun () -> ra.BinarySearch(-1, -1, 3, null)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> ra.BinarySearch(6, 0, 3, null)) |> equal "ArgumentException"
        raised (fun () -> ra.BinarySearch(0, 6, 3, null)) |> equal "ArgumentException"

    testCase "ResizeArray.BinarySearch with a range checks its arguments" <| fun () ->
        let ra = ResizeArray [1; 3; 5; 7; 9]
        let raised (f: unit -> int) =
            try
                f () |> ignore
                "none"
            with
            | :? System.ArgumentOutOfRangeException -> "ArgumentOutOfRangeException"
            | :? System.ArgumentException -> "ArgumentException"
            | _ -> "other"
        raised (fun () -> ra.BinarySearch(-1, 2, 3, null)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> ra.BinarySearch(1, -1, 3, null)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> ra.BinarySearch(3, 3, 3, null)) |> equal "ArgumentException"

    testCase "ResizeArray.Remove works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add("ab")
        li.Add("ch")
        li.Remove("ab") |> equal true
        li.Remove("cd") |> equal false

    testCase "ResizeArray.RemoveAll works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add("ab")
        li.Add("ch")
        li.Add("ab")
        System.Predicate<_> (fun x -> x = "ab") |> li.RemoveAll |> equal 2
        System.Predicate<_> (fun x -> x = "ab") |> li.RemoveAll |> equal 0
        li.[0] |> equal "ch"

    testCase "ResizeArray.RemoveRange works" <| fun () ->
        let xs = ResizeArray<int>()
        for x in [1 .. 5] do xs.Add(x)
        xs.RemoveRange(1, 2) // [1;2;3;4;5] -> [1;4;5]
        equal 1 xs.[0]
        equal 4 xs.[1]
        equal 5 xs.[2]

    testCase "ResizeArray.Exists works" <| fun () ->
        let xs = ResizeArray<int>()
        for x in [1 .. 5] do xs.Add(x)
        xs.Exists (fun a -> a > 5) |> equal false
        xs.Exists (fun a -> a = 5) |> equal true
        xs.Exists (fun a -> a > 1) |> equal true
        xs.Exists (fun a -> a = 1) |> equal true
        xs.Exists (fun a -> a < 1) |> equal false
        xs.Exists (fun a -> a = 3) |> equal true

    testCase "ResizeArray.RemoveAt works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.RemoveAt(2)
        equal 4. li.[2]

    testCase "ResizeArray.Insert works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.Insert(2, 8.)
        equal 8. li.[2]

    testCase "ResizeArray.ReverseInPlace works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(1.); li.Add(2.); li.Add(3.); li.Add(4.); li.Add(5.)
        li.Reverse()
        equal 2. li.[3]

    testCase "ResizeArray.SortInPlace works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add("Ana"); li.Add("Pedro"); li.Add("Lucía"); li.Add("Paco")
        li.Sort()
        equal "Paco" li.[2]
        let li2 = ResizeArray [1;3;10;2]
        li2.Sort()
        equal 2 li2.[1]

    testCase "ResizeArray.SortInPlaceWith works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(3.); li.Add(6.); li.Add(5.); li.Add(4.); li.Add(8.)
        li.Sort(fun x y -> if x > y then -1 elif x < y then 1 else 0)
        equal 4. li.[3]

    testCase "ResizeArray.SortInPlaceWith works with custom comparison function" <| fun () -> // See #1386
        let ns = ResizeArray<int> [1;3;2]
        ns.Sort(fun x y -> if x < y then 1 else -1)
        Seq.toList ns |> equal [3; 2; 1]
        ns.Sort(compare)
        Seq.toList ns |> equal [1;2;3]

    // TODO
//    testCase "ResizeArray.SortInPlaceWith works with custom comparer" <| fun () -> // See #1386
//        let ns = ResizeArray<int> [1;3;2]
//        let comparer = System.Collections.Generic.Comparer<int>.Default
//        ns.Sort(comparer)
//        Seq.toList ns |> equal [1;2;3]

    testCase "ResizeArray.ToArray works" <| fun () ->
        let li = ResizeArray<_>()
        li.Add(3.); li.Add(6.); li.Add(5.); li.Add(4.); li.Add(8.)
        equal 5 li.Count
        let ar = li.ToArray()
        Array.length ar |> equal li.Count
        ar.[0] <- 2.
        equal 3. li.[0]
        equal 2. ar.[0]

    testCase "ResizeArray.Item is undefined when index is out of range" <| fun () ->
        let xs = ResizeArray [0]
        // throwsAnyError fails here, not sure why
        try (xs.Item 1) |> ignore; false with _ -> true
        |> equal true

    testCase "ResizeArray uses reference equality not structural equality" <| fun _ -> // See #3718
        let xs = ResizeArray [0; 1; 2]
        let ys = ResizeArray [0; 1; 2]
        equal false (xs = ys)
        equal true (xs = xs)
        equal true (xs <> ys)
        equal false (xs <> xs)

    testCase "ResizeArray used once in a for loop is created once" <| fun () ->
        let xs = ResizeArray<int>()
        let mutable count = 0
        for x in [ 1; 1; 2; 2 ] do
            count <- count + addIfMissing xs x
        equal 2 count

    testCase "ResizeArray used once in the guard of a while loop is created once" <| fun () ->
        let xs = ResizeArray<int>()
        let mutable count = 0
        while count < 5 && addIfMissing xs 1 = 1 do
            count <- count + 1
        equal 1 count

    testCase "ResizeArray in a union used once in a loop is created once" <| fun () ->
        let box = ResizeArrayBox(ResizeArray())
        let mutable count = 0
        for i in 1 .. 3 do
            count <- addToBox box i
        equal 3 count

    testCase "ResizeArray in a union captured by a closure is created once" <| fun () ->
        let box = ResizeArrayBox(ResizeArray())
        let addBox x = addToBox box x
        addBox 1 |> ignore
        addBox 2 |> equal 2

    testCase "ResizeArray bound by a pattern and used several times is created once" <| fun () ->
        let addTwice (k: int option) =
            1
            + (match k, ResizeArray<int>() with
               | Some n, xs when n > 0 -> addIfMissing xs n + addIfMissing xs n
               | _ -> 100)
        addTwice (Some 1) |> equal 2
