module Fable.Tests.Dictionaries

open System
open System.Collections.Generic
open Util
open Util.Testing

type MyRefType(i: int) =
    member x.Value = i

type MyRecord = { a: int }

type R = { i: int; s: string }

type DictKey =
    | Int of int
    | Str of string

[<CustomEquality; NoComparison>]
type CaseInsensitiveKey =
    { v: string }

    override this.Equals(o) =
        match o with
        | :? CaseInsensitiveKey as c -> c.v.ToLower() = this.v.ToLower()
        | _ -> false

    override this.GetHashCode() = this.v.ToLower().GetHashCode()

type CountingComparer() =
    member val Hashes = 0 with get, set

    interface IEqualityComparer<int * string> with
        member _.Equals(x, y) = x = y

        member this.GetHashCode(x) =
            this.Hashes <- this.Hashes + 1
            fst x

type Table<'K, 'V when 'K: equality and 'K: not null> () =

    let dic = new Dictionary<'K,'V>()

    let addKeyValue key value =
        dic.[key] <- value

    member _.add key value =
        addKeyValue key value

    member _.Dic = dic

type CountingDictionary() =
    inherit Dictionary<string, int>()

    member this.Increment(key: string) =
        this.[key] <- (if this.ContainsKey key then this.[key] else 0) + 1
type ArrayKeyDictionary() =
    inherit Dictionary<int[], int>()

let tests =
  testList "Dictionaries" [
    testCase "Dictionary KeyValuePattern works" <| fun () -> // See #509
        let dic = Dictionary<_,_>()
        for i in 1. .. 10. do dic.Add(i, i*i)
        let i = ref 0.
        for KeyValue(x,y) in dic do
           i := y + !i
        equal 385. !i

    testCase "Dictionary creation works" <| fun () ->
        let dic = Dictionary<_,_>()
        equal 0 dic.Count

    testCase "Interface IDictionary creation works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        equal 4. dic.["2"]

    testCase "Dictionary creation from IDictionary works" <| fun () ->
        let idic = dict <| seq { for i in 1 .. 10 -> i.ToString(), i*i }
        let dic = Dictionary<_,_>(idic)
        dic.Add("100", 100)
        equal 10 idic.Count
        equal 11 dic.Count

    testCase "Dictionaries with IEqualityComparer work" <| fun () ->
        let x = MyRefType(4)
        let y = MyRefType(4)
        let z = MyRefType(6)
        let dic = Dictionary<_,_>()
        dic.Add(x, "foo")
        dic.ContainsKey(x) |> equal true
        dic.ContainsKey(y) |> equal false

        let comparer =
            { new IEqualityComparer<MyRefType> with
                member _.Equals(x, y) = x.Value = y.Value
                member _.GetHashCode(x) = x.Value }
        let dic2 = Dictionary<_,_>(comparer)
        dic2.Add(x, "bar")
        dic2.ContainsKey(x) |> equal true
        dic2.ContainsKey(y) |> equal true
        dic2.ContainsKey(z) |> equal false

    testCase "Interface IDictionary iteration works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        let i = ref 0.
        for kv in dic do
           i := kv.Value + !i
        equal 385. !i

    testCase "Interface IDictionary folding works" <| fun () ->
        let dic = dict [ ("A", 1.); ("B", 2.); ("C", 3.) ]
        dic |> Seq.fold (fun acc item -> acc + item.Value) 0.
        |> equal 6.

    testCase "Dictionary iteration works" <| fun () ->
        let dic = Dictionary<_,_>()
        for i in 1. .. 10. do dic.Add(i, i*i)
        let i = ref 0.
        for kv in dic do
           i := kv.Value + !i
        !i + dic.[1.]
        |> equal 386.

    testCase "Dictionary folding works" <| fun () ->
        let dic = Dictionary<_,_>()
        for i in 1. .. 10. do dic.Add(i, i*i)
        dic |> Seq.fold (fun acc item -> acc + item.Value) 0.
        |> equal 385.

    testCase "Dictionary.Count works" <| fun () ->
        let dic = Dictionary<_,_>()
        for i in 1. .. 10. do dic.Add(i, i*i)
        dic.Count
        |> equal 10

    testCase "Dictionary indexer works" <| fun () ->
        let dic = Dictionary<string,obj>()
        dic.["A"] <- "Hello"
        dic.["B"] <- 2
        dic.["B"].ToString()
        |> equal "2"

    testCase "Dictionary.TryGetValue works" <| fun () ->
        let dic1 = dict ["A", 1]
        let dic2 = dict ["B", "2"]
        let success1, val1 = dic1.TryGetValue("A")
        let success2, val2 = dic1.TryGetValue("B")
        let success3, val3 = dic2.TryGetValue("B")
        let success4, val4 = dic2.TryGetValue("C")
        equal success1 true
        equal success2 false
        equal success3 true
        equal success4 false
        equal val1 1
        equal val2 0
        equal val3 "2"
        equal val4 null

    testCase "Dictionary.Keys works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Keys |> Seq.fold (fun acc k -> acc + dic.[k]) 0
        |> equal 3

    testCase "Dictionary.Keys.Count works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Keys.Count
        |> equal 2

    testCase "Dictionary.Values works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 1)
        dic.Add("B", 2)
        let i = ref 0
        for value in dic.Values do
           i := value + !i
        !i |> equal 3

    testCase "Dictionary.Values.Count works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Values.Count
        |> equal 2

    testCase "Dictionary.Clear works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Clear()
        dic.Count |> equal 0

    testCase "IDictionary.Clear works" <| fun () -> // see #1120
        let dic: IDictionary<_,_> = upcast Dictionary()
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Clear()
        dic.Count |> equal 0

    testCase "Dictionary.Add works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", "Hello")
        dic.Add("B", "World!")
        dic.Count |> equal 2

    testCase "Dictionary.ContainsKey works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", "Hello")
        dic.Add("B", "World!")
        dic.ContainsKey("A") |> equal true
        dic.ContainsKey("C") |> equal false

    testCase "Dictionary.ContainsValue works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", "Hello")
        dic.Add("B", "World!")
        dic.ContainsValue("Hello") |> equal true
        dic.ContainsValue("Everybody!") |> equal false

    testCase "Dictionary.Remove works" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", "Hello")
        dic.Add("B", "World!")
        dic.Remove("A") |> equal true
        dic.Remove("C") |> equal false
        dic.Count |> equal 1

    testCase "Dictionary works when keys share a hash" <| fun () ->
        let comparer =
            { new IEqualityComparer<string> with
                member _.Equals(x, y) = x = y
                member _.GetHashCode(_) = 1 }
        let dic = Dictionary<_,_>(comparer)
        dic.Add("A", 1)
        dic.Add("B", 2)
        dic.Add("C", 3)
        dic.Count |> equal 3
        dic.["C"] |> equal 3
        dic.ContainsKey("B") |> equal true
        dic.ContainsKey("D") |> equal false
        dic.Remove("B") |> equal true
        dic.Remove("B") |> equal false
        dic.ContainsKey("C") |> equal true
        dic.Count |> equal 2
        throwsAnyError (fun _ -> dic.Add("A", 4))

    testCase "Dictionary.Count works with indexer insert" <| fun () ->
        let dic = Dictionary<string,int>()
        dic.["A"] <- 1
        dic.["B"] <- 2
        dic.Count |> equal 2

    testCase "Dictionary.Count works with indexer replace" <| fun () ->
        let dic = Dictionary<string,int>()
        dic.Add("A", 1)
        dic.["A"] <- 2
        dic.Count |> equal 1
        dic.["A"] |> equal 2

    testCase "Dictionary works with union keys" <| fun () ->
        let dic = Dictionary<DictKey, int>()
        dic.Add(Int 1, 1)
        dic.Add(Str "a", 2)
        dic.[Int 1] |> equal 1
        dic.[Str "a"] |> equal 2
        dic.ContainsKey(Int 1) |> equal true
        dic.ContainsKey(Int 2) |> equal false
        dic.ContainsKey(Str "b") |> equal false
        dic.[Int 1] <- 3
        dic.[Int 1] |> equal 3
        dic.Count |> equal 2
        dic.Remove(Str "a") |> equal true
        dic.ContainsKey(Str "a") |> equal false
        dic.Count |> equal 1

    testCase "Dictionary.Remove with complex keys works" <| fun () ->
        let dic = Dictionary<_, _>()
        dic.Add((0,"A"), "Hello")
        dic.Add((1,"B"), "World!")
        dic.Remove((0,"A")) |> equal true
        dic.Remove((1,"B")) |> equal true
        dic.Count |> equal 0

    testCase "Dictionary.Remove with records as keys works" <| fun () ->
        let x1 = { a = 5 }
        let x2 = { a = 5 }
        let x3 = { a = 10 }
        let x4 = { a = 15 }
        let dic = Dictionary<_,_>()
        dic.Add(x1, "Hello")
        dic.Add(x3, "World!")
        dic.Remove(x2) |> equal true
        dic.Remove(x4) |> equal false
        dic.Count |> equal 1

    testCase "Interface IDictionary.Count works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        dic.Count |> equal 10

    testCase "Interface IDictionary indexer getter works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        dic.["2"] |> equal 4.

    testCase "Interface IDictionary.Keys works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        let i = ref ""
        for key in dic.Keys do
           i := key + !i
        !i |> equal "10987654321"

    testCase "Interface IDictionary.Values works" <| fun () ->
        let dic = dict <| seq { for i in 1. .. 10. -> i.ToString(), i*i }
        let i = ref 0.
        for value in dic.Values do
           i := value + !i
        !i |> equal 385.

    testCase "Interface IDictionary.ContainsKey works" <| fun () ->
        let dic = dict <| [ ("A", 1.); ("B", 2.) ]
        dic.ContainsKey("A") |> equal true
        dic.ContainsKey("C") |> equal false

    testCase "Adding 2 items with the same key throws" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 65)
        // throwsError "An item with the same key has already been added. Key: A" (fun _ -> dic.Add("A", 95))
        throwsAnyError (fun _ -> dic.Add("A", 95))

    testCase "Indexer throws when key not found" <| fun () ->
        let dic = Dictionary<_,_>()
        dic.Add("A", 65)
        // throwsError "The given key 'B' was not present in the dictionary." (fun _ -> dic.["B"] |> ignore)
        throwsAnyError (fun () -> dic.["B"])

    testCase "Dictionary.Add with a duplicate key throws ArgumentException" <| fun () ->
        let dic = Dictionary<string, int>()
        dic.Add("A", 65)
        raisedExceptionType (fun () -> dic.Add("A", 95)) |> equal "ArgumentException"
        throwsError "An item with the same key has already been added. Key: A" (fun () -> dic.Add("A", 95))
        let ints = Dictionary<int, int>()
        ints.Add(1, 1)
        throwsError "An item with the same key has already been added. Key: 1" (fun () -> ints.Add(1, 2))
        let floats = Dictionary<float, int>()
        floats.Add(1.5, 1)
        throwsError "An item with the same key has already been added. Key: 1.5" (fun () -> floats.Add(1.5, 2))
        let bools = Dictionary<bool, int>()
        bools.Add(true, 1)
        throwsError "An item with the same key has already been added. Key: True" (fun () -> bools.Add(true, 2))
        dic.Count |> equal 1

    testCase "Dictionary.Add with a duplicate non-primitive key throws ArgumentException" <| fun () ->
        let dic = Dictionary<R, int>()
        dic.Add({ i = 1; s = "a" }, 1)
        raisedExceptionType (fun () -> dic.Add({ i = 1; s = "a" }, 2)) |> equal "ArgumentException"
        let unions = Dictionary<DictKey, int>()
        unions.Add(Int 1, 1)
        throwsError "An item with the same key has already been added. Key: Int 1" (fun () -> unions.Add(Int 1, 2))

    testCase "IDictionary.Add and ICollection.Add with a duplicate key throw ArgumentException" <| fun () ->
        let dic = Dictionary<int, int>()
        let idic = dic :> IDictionary<int, int>
        idic.Add(1, 1)
        raisedExceptionType (fun () -> idic.Add(1, 2)) |> equal "ArgumentException"
        let col = dic :> ICollection<KeyValuePair<int, int>>
        raisedExceptionType (fun () -> col.Add(KeyValuePair(1, 2))) |> equal "ArgumentException"
        dic.[1] |> equal 1

    testCase "Dictionary constructor with duplicate keys throws ArgumentException" <| fun () ->
        raisedExceptionType (fun () -> Dictionary<int, int>([ KeyValuePair(1, 1); KeyValuePair(1, 2) ]))
        |> equal "ArgumentException"
        raisedExceptionType (fun () -> Dictionary<R, int>([ KeyValuePair({ i = 1; s = "a" }, 1); KeyValuePair({ i = 1; s = "a" }, 2) ]))
        |> equal "ArgumentException"
        let dic = Dictionary<string, int>(seq { KeyValuePair("a", 1); KeyValuePair("b", 2) })
        dic.Count |> equal 2
        dic.["b"] |> equal 2

    testCase "Dictionary indexer with a missing key throws KeyNotFoundException" <| fun () ->
        let dic = Dictionary<string, int>()
        dic.Add("A", 65)
        raisedExceptionType (fun () -> dic.["B"]) |> equal "KeyNotFoundException"
        throwsError "The given key 'B' was not present in the dictionary." (fun () -> dic.["B"])
        let ints = Dictionary<int, int>()
        throwsError "The given key '1' was not present in the dictionary." (fun () -> ints.[1])
        let records = Dictionary<R, int>()
        raisedExceptionType (fun () -> records.[{ i = 1; s = "a" }]) |> equal "KeyNotFoundException"
        let idic = ints :> IDictionary<int, int>
        raisedExceptionType (fun () -> idic.[1]) |> equal "KeyNotFoundException"

    testCase "dict and readOnlyDict lookups with a missing key throw KeyNotFoundException" <| fun () ->
        let dic = dict [ 1, "a" ]
        raisedExceptionType (fun () -> dic.[2]) |> equal "KeyNotFoundException"
        let records = dict [ { i = 1; s = "a" }, 1 ]
        raisedExceptionType (fun () -> records.[{ i = 2; s = "a" }]) |> equal "KeyNotFoundException"
        let ro = readOnlyDict [ 1, "a" ]
        raisedExceptionType (fun () -> ro.[2]) |> equal "KeyNotFoundException"
        let roRecords = readOnlyDict [ { i = 1; s = "a" }, 1 ]
        raisedExceptionType (fun () -> roRecords.[{ i = 2; s = "a" }]) |> equal "KeyNotFoundException"

    testCase "Dictionary.TryAdd works" <| fun () ->
        let dic = Dictionary<int, string>()
        dic.TryAdd(1, "a") |> equal true
        dic.TryAdd(1, "b") |> equal false
        dic.TryAdd(2, "c") |> equal true
        dic.[1] |> equal "a"
        dic.Count |> equal 2

    testCase "Dictionary.TryAdd works with non-primitive keys" <| fun () ->
        let dic = Dictionary<R, string>()
        dic.TryAdd({ i = 1; s = "a" }, "a") |> equal true
        dic.TryAdd({ i = 1; s = "a" }, "b") |> equal false
        dic.[{ i = 1; s = "a" }] |> equal "a"
        dic.Count |> equal 1

    testCase "IDictionary.TryAdd works" <| fun () ->
        let dic = Dictionary<int, string>() :> IDictionary<int, string>
        dic.TryAdd(1, "a") |> equal true
        dic.TryAdd(1, "b") |> equal false
        dic.[1] |> equal "a"

    testCase "IDictionary.TryAdd works with non-primitive keys" <| fun () ->
        let dic = Dictionary<R, string>() :> IDictionary<R, string>
        dic.TryAdd({ i = 1; s = "a" }, "a") |> equal true
        dic.TryAdd({ i = 1; s = "a" }, "b") |> equal false
        dic.[{ i = 1; s = "a" }] |> equal "a"

    testCase "conversion from array works" <| fun () ->
        let dic = [| "A",1; "B",2 |] |> dict
        dic.Values.Count
        |> equal 2

    testCase "conversion from array works with duplicates" <| fun () ->
        let dic = [| "A",1; "A",3; "B",2 |] |> dict
        dic.Values.Count
        |> equal 2

    testCase "Dictionary with type as key works" <| fun _ -> // See #2202
        let cache = Dictionary<Type, int>()
        cache.Add(typeof<int>, 1)
        cache.Add(typeof<string>, 2)
        cache.Add(typeof<int64>, 3)
        equal 3 cache.Count
        equal cache.[typeof<int>] 1
        equal cache.[typeof<string>] 2
        equal cache.[typeof<int64>] 3

    testCase "Check that generics are not duplicated " <| fun _ -> // See #3911
        let table = Table<_,_>()
        table.add "A" 1
        table.add "B" 2
        table.add "C" 3
        table.Dic.Count |> equal 3

    testCase "Dictionary IReadOnlyCollection.Count works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> IReadOnlyCollection<_>
        coll.Count |> equal 3

    testCase "Dictionary ICollection.IsReadOnly works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        coll.IsReadOnly |> equal false

    testCase "Dictionary ICollection.Count works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        coll.Count |> equal 3

    testCase "Dictionary ICollection.Contains works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        coll.Contains(KeyValuePair("B", 3)) |> equal false
        coll.Contains(KeyValuePair("D", 3)) |> equal false
        coll.Contains(KeyValuePair("B", 2)) |> equal true

    testCase "Dictionary ICollection.CopyTo works" <| fun _ -> // See #3914
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        let ys = [| ("D", 4); ("E", 5); ("F", 6) |] |> Array.map KeyValuePair
        coll.CopyTo(ys, 0)
        ys = xs |> equal true

    testCase "Dictionary ICollection.Clear works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        coll.Clear()
        coll.Count |> equal 0

    testCase "Dictionary ICollection.Add works" <| fun _ -> // See #3914
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        throwsAnyError (fun _ -> coll.Add(KeyValuePair("A", 1)))
        throwsAnyError (fun _ -> coll.Add(KeyValuePair("A", 2)))
        coll.Add(KeyValuePair("D", 4))
        coll.Count |> equal 4

    testCase "Dictionary ICollection.Remove works" <| fun _ -> // See #3914
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |] |> Array.map KeyValuePair
        let coll = (Dictionary xs) :> ICollection<KeyValuePair<_,_>>
        coll.Remove(KeyValuePair("B", 3)) |> equal false
        coll.Remove(KeyValuePair("D", 3)) |> equal false
        coll.Remove(KeyValuePair("B", 2)) |> equal true
        coll.Count |> equal 2

    testCase "Dictionary subclasses work" <| fun () ->
        let dic = CountingDictionary()
        dic.Increment "a"
        dic.Increment "a"
        dic.Increment "b"
        dic.["a"] |> equal 2
        dic.Count |> equal 2
        dic.ContainsKey "b" |> equal true
        dic.Remove "b" |> equal true
        dic |> Seq.map (fun kv -> kv.Key, kv.Value) |> List.ofSeq |> equal [ "a", 2 ]

    testCase "Dictionary compares array keys by reference" <| fun _ -> // See #5165
        let key = [| 1 |]
        let dic = Dictionary<int[], int>()
        dic.[key] <- 1
        dic.[[| 1 |]] <- 2
        dic.Count |> equal 2
        dic.ContainsKey key |> equal true
        dic.ContainsKey [| 1 |] |> equal false
        dic.[key] |> equal 1
        let copy = Dictionary<int[], int>(dic)
        copy.Count |> equal 2
        copy.ContainsKey key |> equal true
        copy.ContainsKey [| 1 |] |> equal false

    testCase "Dictionary subclasses compare array keys by reference" <| fun _ ->
        let key = [| 1 |]
        let dic = ArrayKeyDictionary()
        dic.[key] <- 1
        dic.ContainsKey key |> equal true
        dic.ContainsKey [| 1 |] |> equal false

    testCase "Dictionary compares ResizeArray keys by reference" <| fun _ ->
        let key = ResizeArray [ 1 ]
        let dic = Dictionary<ResizeArray<int>, int>()
        dic.[key] <- 1
        dic.[ResizeArray [ 1 ]] <- 2
        dic.Count |> equal 2
        dic.ContainsKey key |> equal true
        dic.ContainsKey(ResizeArray [ 1 ]) |> equal false

    testCase "Dictionary with a structural comparer compares array keys by value" <| fun _ ->
        let dic = Dictionary<int[], int>(HashIdentity.Structural)
        dic.[[| 1 |]] <- 1
        dic.ContainsKey [| 1 |] |> equal true
        (dict [ [| 1 |], 1 ]).ContainsKey [| 1 |] |> equal true
        (readOnlyDict [ [| 1 |], 1 ]).ContainsKey [| 1 |] |> equal true

    testCase "dict and readOnlyDict keep the first key and the last value of a duplicate key" <| fun _ ->
        let d = dict [ { v = "A" }, 1; { v = "b" }, 3; { v = "a" }, 2 ]
        [ for kv in d -> kv.Key.v, kv.Value ] |> equal [ "A", 2; "b", 3 ]
        let r = readOnlyDict [ { v = "A" }, 1; { v = "a" }, 2 ]
        [ for kv in r -> kv.Key.v, kv.Value ] |> equal [ "A", 2 ]
        let t = dict [ (1, 1), "a"; (2, 2), "x"; (1, 1), "b" ]
        [ for kv in t -> kv.Key, kv.Value ] |> equal [ (1, 1), "b"; (2, 2), "x" ]

    testCase "Dictionary indexer setter keeps the first key of an equal key" <| fun _ ->
        let d = Dictionary<CaseInsensitiveKey, int>()
        d.[{ v = "A" }] <- 1
        d.[{ v = "a" }] <- 2
        [ for kv in d -> kv.Key.v, kv.Value ] |> equal [ "A", 2 ]

    testCase "Dictionary hashes a structural key once per call" <| fun _ ->
        let comparer = CountingComparer()
        let dic = Dictionary<int * string, int>(comparer)

        let hashesOf f =
            comparer.Hashes <- 0
            f () |> ignore
            comparer.Hashes

        hashesOf (fun () -> dic.Add((1, "a"), 1)) |> equal 1
        hashesOf (fun () -> dic.TryAdd((1, "b"), 2)) |> equal 1
        hashesOf (fun () -> dic.[(1, "b")]) |> equal 1
        hashesOf (fun () -> dic.TryGetValue((1, "b"))) |> equal 1
        let xs = HashSet<int * string>(comparer)
        hashesOf (fun () -> xs.Add((1, "a"))) |> equal 1

    testCase "Dictionary lookups find None values" <| fun _ ->
        let byInt = Dictionary<int, int option>()
        let byTuple = Dictionary<int * int, int option>()
        byInt.[1] <- None
        byTuple.[(1, 1)] <- None

        byInt.[1] |> equal None
        byTuple.[(1, 1)] |> equal None
        byTuple.TryGetValue((1, 1)) |> equal (true, None)

    testCase "Dictionary names a missing structural key in the exception" <| fun _ ->
        let dic = Dictionary<decimal, int>()
        throwsError "The given key '1.5' was not present in the dictionary." (fun () -> dic.[1.5M])

#if FABLE_COMPILER
    testCase "Dictionary lookups do not call get on a missing key of a JS Map subclass" <| fun _ ->
        let dic: Dictionary<string, int> =
            Fable.Core.JsInterop.emitJsExpr () "new (class extends Map { get() { const k = arguments[0]; if (!this.has(k)) { this.set(k, 0); } return super.get(k); } })()"
        throwsAnyError (fun () -> dic.["a"])

    testCase "Dictionary lookups do not call get on a missing key of a JS Map with its own get" <| fun _ ->
        let dic: Dictionary<string, int> =
            Fable.Core.JsInterop.emitJsExpr () "(() => { const m = new Map(); const get = m.get; m.get = function (k) { if (!this.has(k)) { this.set(k, 0); } return get.call(this, k); }; return m; })()"
        raisedExceptionType (fun () -> dic.["a"]) |> equal "KeyNotFoundException"

    testCase "Dictionary lookups respect the has of a JS Map subclass" <| fun _ ->
        let dic: Dictionary<string, int> =
            Fable.Core.JsInterop.emitJsExpr () "(() => { const m = new (class extends Map { has() { const k = arguments[0]; return k !== 'a' && super.has(k); } })(); m.set('a', 1); return m; })()"
        raisedExceptionType (fun () -> dic.["a"]) |> equal "KeyNotFoundException"

    testCase "Dictionary with structural keys accepts a native JS Map" <| fun _ ->
        let dic: Dictionary<int * int, int> = Fable.Core.JsInterop.emitJsExpr () "new Map()"
        let key = (1, 2)
        dic.TryAdd(key, 1) |> equal true
        dic.[key] |> equal 1
        dic.TryGetValue key |> equal (true, 1)
#endif
  ]
