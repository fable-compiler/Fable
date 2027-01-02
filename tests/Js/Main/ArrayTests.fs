module Fable.Tests.Arrays

open System.Collections.Generic
open Util.Testing
open Fable.Tests.Util

type ParamArrayTest =
    static member Add([<System.ParamArray>] xs: int[]) = Array.sum xs

let add (xs: int[]) = ParamArrayTest.Add(xs)

type ParamArrayCtor([<System.ParamArray>] xs: int[]) =
    member _.Length = xs.Length
    member _.Sum = Array.sum xs

type ParamArrayCtorWithArg(name: string, [<System.ParamArray>] xs: int[]) =
    member _.Name = name
    member _.Length = xs.Length
    member _.Sum = Array.sum xs

type ParamArrayCtorDerived([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayCtor(ys)
    member _.DerivedLength = ys.Length

type ParamArrayCtorGeneric<'T>([<System.ParamArray>] xs: 'T[]) =
    member _.Items = xs

type ParamArrayMutable([<System.ParamArray>] xs: int[]) =
    new(name: string, [<System.ParamArray>] xs: int[]) = ParamArrayMutable(Array.append xs [| name.Length |])
    member _.Items = xs
    member _.Set(i, v) = xs.[i] <- v
    static member Append([<System.ParamArray>] xs: int[]) = Array.append xs [| 9 |]

    static member SetFirst([<System.ParamArray>] xs: int[]) =
        xs.[0] <- 7
        xs

type ParamArrayBase([<System.ParamArray>] xs: int[]) =
    member _.BaseItems = xs

type ParamArrayBaseArray(xs: int[]) =
    member _.Set(i, v) = xs.[i] <- v
    member _.Items = xs

type ParamArrayDerivedAppend([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBase(Array.append ys ys)

type ParamArrayDerivedArray([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBaseArray(ys)

type ParamArrayDerivedSet([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBaseArray((ys.[0] <- 100; ys))
    member _.Own = ys

type ParamArrayDerivedSecondary(n: int, xs: int[]) =
    inherit ParamArrayBaseArray(xs)
    new([<System.ParamArray>] ys: int[]) = ParamArrayDerivedSecondary(ys.Length, Array.append ys [| 0 |])
    member _.N = n

type ParamArrayThis([<System.ParamArray>] ys: int[]) as this =
    inherit ParamArrayBaseArray(Array.append ys [| 5 |])
    let doubled = Array.append ys ys
    do this.Set(0, doubled.Length)
    member _.Doubled = doubled

type ParamArrayThen =
    val Items: int[]
    val mutable Extra: int[]
    new([<System.ParamArray>] ys: int[]) as this =
        { Items = Array.append ys [| 1 |]; Extra = [||] }
        then
            ys.[0] <- 50
            this.Extra <- Array.append ys [| 2 |]

#if FABLE_COMPILER
open Fable.Core

[<Emit("$1.constructor.name == $0")>]
let jsConstructorIs (s: string) (ar: 'T[]) = true

/// Expected JS constructor name of a numeric array, depending on the --typedArrays option
let typedArrayOr (typedArrayName: string) =
    if Compiler.typedArrays then typedArrayName else "Array"
#endif

type ExceptFoo = { Bar:string }

type SortEnum =
    | Low = 1
    | High = 2

let makeArrayInGenericCode (x: 'T) (y: 'T) (z: 'T) = [| x; y; z |]

let replicateGeneric<'T> (count: int) (value: 'T) = Array.replicate count value

let createGeneric<'T> (count: int) (value: 'T) = Array.create count value

let f (x:obj) (y:obj) (z:obj) = (string x) + (string y) + (string z)

let map f ar = Array.map f ar

let padLeft (n: int) (x: 'T) (xs: 'T[]) = Array.append (Array.create (n - xs.Length) x) xs

let padRight (n: int) (x: 'T) (xs: 'T[]) = Array.append xs (Array.replicate (n - xs.Length) x)

let concatWithCreated (x: 'T) (xs: 'T[]) = Array.concat [ Array.create 2 x; xs ]

let insertManyAtCreated (x: 'T) (ys: 'T[]) = Array.insertManyAt 1 ys (Array.create 2 x)

let initGeneric (n: int) (x: 'T) = Array.init n (fun _ -> x)


type Point =
    { x: int; y: int }
    static member Zero = { x=0; y=0 }
    static member Neg(p: Point) = { x = -p.x; y = -p.y }
    static member (+) (p1, p2) = { x= p1.x + p2.x; y = p1.y + p2.y }

type MyNumber =
    | MyNumber of int
    static member Zero = MyNumber 0
    static member (+) (MyNumber x, MyNumber y) =
        MyNumber(x + y)
    static member DivideByInt (MyNumber x, i: int) =
        MyNumber(x / i)

type MyNumberWrapper =
    { MyNumber: MyNumber }

type Things =
    { MainThing: int
      OtherThing: string }

type Animal = Duck of int | Dog of int

[<Struct>]
type MyStruct(value: int, flag: bool) =
    member _.Value = value
    member _.Flag = flag

type ReadOnlyListWrapper<'T>(xs: 'T[]) =
    interface IReadOnlyList<'T> with
        member _.Item with get i = xs.[xs.Length - 1 - i]
        member _.Count = xs.Length
        member _.GetEnumerator() : IEnumerator<'T> = (xs :> seq<'T>).GetEnumerator()
        member _.GetEnumerator() : System.Collections.IEnumerator = (xs :> System.Collections.IEnumerable).GetEnumerator()

let readOnlyListItem (xs: IReadOnlyList<'T>) (index: int) = xs.[index]

let readOnlyListFirstLength (xs: IReadOnlyList<string>) = xs.[0].Length

let setAndSum (xs: int[]) i =
    xs.[i] <- i
    Array.sum xs

type ArrayHolder(size: int) =
    let items: int[] = Array.zeroCreate size
    member _.Items = items
    member _.Set(index, value) = items[index] <- value

type ArrayRecord = { Values: string[] }

let tests =
  testList "Arrays" [
    testCase "Pattern matching with arrays works" <| fun () ->
        match [||] with [||] -> true | _ -> false
        |> equal true
        match [|1|] with [||] -> 0 | [|x|] -> 1 | _ -> 2
        |> equal 1
        match [|"a";"b"|] with [|"a";"b"|] -> 1 | _ -> 2
        |> equal 1

    testCase "ParamArrayAttribute works" <| fun () ->
        ParamArrayTest.Add(1, 2) |> equal 3

    testCase "Passing an array to ParamArrayAttribute works" <| fun () ->
        ParamArrayTest.Add([|3; 2|]) |> equal 5

    testCase "Passing an array to ParamArrayAttribute from another function works" <| fun () ->
        add [|5;-7|] |> equal -2

    testCase "Can spread a complex expression" <| fun _ ->
        let sideEffect (ar: int[]) = ar.[1] <- 5
        ParamArrayTest.Add(let ar = [|1;2;3|] in sideEffect ar; ar)
        |> equal 9

    testCase "ParamArrayAttribute works in a primary constructor" <| fun () ->
        ParamArrayCtor().Length |> equal 0
        ParamArrayCtor(7).Length |> equal 1
        ParamArrayCtor(1, 2, 3).Length |> equal 3
        ParamArrayCtor(1, 2, 3).Sum |> equal 6

    testCase "Passing an array to ParamArrayAttribute works in a primary constructor" <| fun () ->
        let xs = [| 4; 5 |]
        ParamArrayCtor([| 1; 2; 3 |]).Length |> equal 3
        ParamArrayCtor(xs).Length |> equal 2
        ParamArrayCtor(xs).Sum |> equal 9

    testCase "ParamArrayAttribute works in a primary constructor with other arguments" <| fun () ->
        ParamArrayCtorWithArg("a").Length |> equal 0
        ParamArrayCtorWithArg("a", 7).Length |> equal 1
        ParamArrayCtorWithArg("a", 1, 2, 3).Length |> equal 3
        ParamArrayCtorWithArg("a", [| 1; 2; 3 |]).Sum |> equal 6
        ParamArrayCtorWithArg("a", 1, 2, 3).Name |> equal "a"

    testCase "ParamArrayAttribute works in the primary constructor of a derived class" <| fun () ->
        let d = ParamArrayCtorDerived(1, 2)
        d.Length |> equal 2
        d.DerivedLength |> equal 2
        d.Sum |> equal 3
        ParamArrayCtorDerived().Length |> equal 0

    testCase "ParamArrayAttribute works in a generic primary constructor" <| fun () ->
        ParamArrayCtorGeneric<int>().Items.Length |> equal 0
        ParamArrayCtorGeneric("a", "b").Items |> equal [| "a"; "b" |]

    testCase "ParamArrayAttribute works in a constructor called from a lambda" <| fun () ->
        let f = fun x -> ParamArrayCtorWithArg("q", x, x, x)
        [ 1; 2 ] |> List.sumBy (fun x -> (f x).Sum) |> equal 9

    testCase "ParamArrayAttribute argument is an array in a method" <| fun () ->
        ParamArrayMutable.Append(1, 2) |> equal [| 1; 2; 9 |]
        ParamArrayMutable.SetFirst(1, 2) |> equal [| 7; 2 |]

    testCase "ParamArrayAttribute argument is an array in a constructor" <| fun () ->
        let m = ParamArrayMutable(1, 2, 3)
        m.Set(0, 5)
        m.Items |> equal [| 5; 2; 3 |]
        Array.append m.Items [| 1 |] |> equal [| 5; 2; 3; 1 |]
        ParamArrayMutable("ab", 1, 2).Items |> equal [| 1; 2; 2 |]

    testCase "ParamArrayAttribute argument is an array in a base constructor call" <| fun () ->
        ParamArrayDerivedAppend(1, 2).BaseItems |> equal [| 1; 2; 1; 2 |]
        let d = ParamArrayDerivedArray(1, 2)
        d.Set(0, 9)
        d.Items |> equal [| 9; 2 |]
        Array.append (ParamArrayDerivedArray(1, 2)).Items [| 0 |] |> equal [| 1; 2; 0 |]
        let s = ParamArrayDerivedSet(1, 2)
        s.Items |> equal [| 100; 2 |]
        s.Own |> equal [| 100; 2 |]

    testCase "ParamArrayAttribute argument is an array in constructors with self reference" <| fun () ->
        let s = ParamArrayDerivedSecondary(1, 2)
        s.N |> equal 2
        s.Items |> equal [| 1; 2; 0 |]
        let t = ParamArrayThis(1, 2)
        t.Items |> equal [| 4; 2; 5 |]
        t.Doubled |> equal [| 1; 2; 1; 2 |]
        let t2 = ParamArrayThen(1, 2)
        t2.Items |> equal [| 1; 2; 1 |]
        t2.Extra |> equal [| 50; 2; 2 |]

#if FABLE_COMPILER_JAVASCRIPT
    testCase "Typed Arrays work" <| fun () ->
        let xs = [| 1; 2; 3; |]
        let ys = [| 1.; 2.; 3.; |]
        let zs = [| "This is a string" |]
        xs |> jsConstructorIs "Int32Array" |> equal true
        ys |> jsConstructorIs "Float64Array" |> equal true
        zs |> jsConstructorIs "Array" |> equal true

    testCase "Mapping from Typed to Typed Arrays works" <| fun () ->
        let xs = [| 1.; 2.; 3.; |] |> Array.map int
        xs |> jsConstructorIs "Int32Array" |> equal true
        xs |> Array.sum |> equal 6
        let ys = [| 1; 2; 3; |] |> Array.map float
        ys |> jsConstructorIs "Float64Array" |> equal true
        ys |> Array.sum |> equal 6.0

    testCase "Byte arrays are not clamped by default" <| fun () ->
        let ar = Util2.Helper2.CreateArray()
        ar.[0] <- ar.[0] + 255uy
        equal 4uy ar.[0]

    testCase "Mapping from Dynamic to Typed Arrays works" <| fun () ->
        let xs = [| "1"; "2"; "3"; |] |> Array.map int
        xs |> jsConstructorIs "Int32Array" |> equal true
        xs |> Array.sum |> equal 6
#endif

#if FABLE_COMPILER
    testCase "Numeric array literals respect --typedArrays" <| fun () ->
        [| 1y |] |> jsConstructorIs (typedArrayOr "Int8Array") |> equal true
        [| 1uy |] |> jsConstructorIs (typedArrayOr "Uint8Array") |> equal true
        [| 1s |] |> jsConstructorIs (typedArrayOr "Int16Array") |> equal true
        [| 1us |] |> jsConstructorIs (typedArrayOr "Uint16Array") |> equal true
        [| 1 |] |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
        [| 1u |] |> jsConstructorIs (typedArrayOr "Uint32Array") |> equal true
        [| 1L |] |> jsConstructorIs (typedArrayOr "BigInt64Array") |> equal true
        [| 1UL |] |> jsConstructorIs (typedArrayOr "BigUint64Array") |> equal true
        [| 1.f |] |> jsConstructorIs (typedArrayOr "Float32Array") |> equal true
        [| 1. |] |> jsConstructorIs (typedArrayOr "Float64Array") |> equal true
        [| 1M |] |> jsConstructorIs "Array" |> equal true
        [| 1I |] |> jsConstructorIs "Array" |> equal true
        [| 'a' |] |> jsConstructorIs "Array" |> equal true

    testCase "Array.zeroCreate respects --typedArrays" <| fun () ->
        Array.zeroCreate<int8> 2 |> jsConstructorIs (typedArrayOr "Int8Array") |> equal true
        Array.zeroCreate<uint8> 2 |> jsConstructorIs (typedArrayOr "Uint8Array") |> equal true
        Array.zeroCreate<int16> 2 |> jsConstructorIs (typedArrayOr "Int16Array") |> equal true
        Array.zeroCreate<uint16> 2 |> jsConstructorIs (typedArrayOr "Uint16Array") |> equal true
        Array.zeroCreate<int> 2 |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
        Array.zeroCreate<uint32> 2 |> jsConstructorIs (typedArrayOr "Uint32Array") |> equal true
        Array.zeroCreate<int64> 2 |> jsConstructorIs (typedArrayOr "BigInt64Array") |> equal true
        Array.zeroCreate<uint64> 2 |> jsConstructorIs (typedArrayOr "BigUint64Array") |> equal true
        Array.zeroCreate<float32> 2 |> jsConstructorIs (typedArrayOr "Float32Array") |> equal true
        Array.zeroCreate<float> 2 |> jsConstructorIs (typedArrayOr "Float64Array") |> equal true
        Array.zeroCreate<decimal> 2 |> jsConstructorIs "Array" |> equal true
        Array.zeroCreate<int64> 2 |> equal [| 0L; 0L |]
        Array.zeroCreate<float> 2 |> equal [| 0.; 0. |]
        Array.zeroCreate<decimal> 2 |> equal [| 0M; 0M |]

    testCase "Array module functions respect --typedArrays" <| fun () ->
        let xs = Array.init 3 int8
        xs |> jsConstructorIs (typedArrayOr "Int8Array") |> equal true
        xs |> equal [| 0y; 1y; 2y |]
        let xs = Array.create 2 7us
        xs |> jsConstructorIs (typedArrayOr "Uint16Array") |> equal true
        xs |> equal [| 7us; 7us |]
        let xs = Array.ofSeq (seq { 1L; 2L })
        xs |> jsConstructorIs (typedArrayOr "BigInt64Array") |> equal true
        xs |> Array.sum |> equal 3L
        let xs = Array.ofSeq (seq { 1UL; 2UL })
        xs |> jsConstructorIs (typedArrayOr "BigUint64Array") |> equal true
        xs |> Array.sum |> equal 3UL
        let xs = [| 1; 2 |] |> Array.map float32
        xs |> jsConstructorIs (typedArrayOr "Float32Array") |> equal true
        xs |> equal [| 1.f; 2.f |]
        let xs = [| 1.5; 2.5 |] |> Array.map string
        xs |> jsConstructorIs "Array" |> equal true
        xs |> equal [| "1.5"; "2.5" |]

    testCase "Byte arrays respect --typedArrays" <| fun () ->
        let xs = System.Text.Encoding.UTF8.GetBytes("ab")
        xs |> jsConstructorIs (typedArrayOr "Uint8Array") |> equal true
        xs |> equal [| 97uy; 98uy |]
        let xs = System.BitConverter.GetBytes(1s)
        xs |> jsConstructorIs (typedArrayOr "Uint8Array") |> equal true
        xs |> equal [| 1uy; 0uy |]
#endif

    testCase "Array.zeroCreate and Array.create evaluate the count once" <| fun () ->
        let mutable calls = 0
        let size () =
            calls <- calls + 1
            2
        Array.zeroCreate<decimal> (size ()) |> equal [| 0M; 0M |]
        calls |> equal 1
        Array.create (size ()) "a" |> equal [| "a"; "a" |]
        calls |> equal 2

    testCase "Array.zeroCreate fills with the default value" <| fun () ->
        Array.zeroCreate<bool> 2 |> equal [| false; false |]
        Array.zeroCreate<char> 2 |> equal [| '\000'; '\000' |]
        Array.zeroCreate<int> 2 |> equal [| 0; 0 |]
        Array.zeroCreate<bigint> 2 |> equal [| 0I; 0I |]
        Array.zeroCreate<obj> 2 |> equal [| null; null |]
        Array.zeroCreate<int option> 2 |> equal [| None; None |]
        Array.zeroCreate<string> 0 |> equal [||]
        Array.zeroCreate<string> 3 |> Array.length |> equal 3
        Array.zeroCreate<obj> 3 |> Array.fold (fun n _ -> n + 1) 0 |> equal 3

    testCase "Array.create evaluates the count before the value" <| fun () ->
        let mutable calls = 0
        let next () =
            calls <- calls + 1
            calls
        Array.create (next ()) (string (next ())) |> equal [| "2" |]
        Array.create (next ()) (next ()) |> equal [| 4; 4; 4 |]

    testCase "Array.replicate works" <| fun () ->
        Array.replicate 3 "a" |> equal [| "a"; "a"; "a" |]
        Array.replicate 2 1.5 |> equal [| 1.5; 1.5 |]
        Array.replicate 2 7uy |> equal [| 7uy; 7uy |]
        Array.replicate 0 1 |> equal [||]
        Array.replicate 2 [| 1 |] |> equal [| [| 1 |]; [| 1 |] |]

    testCase "Array.replicate picks the storage from the element type" <| fun () ->
        let xs = Array.replicate 2 (Some 1)
        xs.[0] <- None
        xs |> equal [| None; Some 1 |]
        let xs = Array.replicate 2 (ValueSome 1)
        xs.[0] <- ValueNone
        xs |> equal [| ValueNone; ValueSome 1 |]
        let xs = Array.replicate 2 (Some 1.5)
        xs.[1] <- None
        xs |> equal [| Some 1.5; None |]
        let xs = Array.replicate 2 (Some true)
        xs.[1] <- None
        xs |> equal [| Some true; None |]
        let xs = Array.replicate 2 (box 1)
        xs.[0] <- box "x"
        xs |> equal [| box "x"; box 1 |]
        let xs = Array.replicate 2 (box 1.5)
        xs.[0] <- box "x"
        xs |> equal [| box "x"; box 1.5 |]
        let xs = Array.replicate 2 1I
        xs.[0] <- 100000000000000000000I
        xs |> equal [| 100000000000000000000I; 1I |]
        let xs = replicateGeneric 2 (Some 1)
        xs.[0] <- None
        xs |> equal [| None; Some 1 |]

    testCase "Array.create picks the storage from the element type" <| fun () ->
        let xs = Array.create 2 (Some 1)
        xs.[0] <- None
        xs |> equal [| None; Some 1 |]
        let xs = Array.create 2 (ValueSome 1)
        xs.[0] <- ValueNone
        xs |> equal [| ValueNone; ValueSome 1 |]
        let xs = Array.create 2 (Some 1.5)
        xs.[1] <- None
        xs |> equal [| Some 1.5; None |]
        let xs = Array.create 2 (Some true)
        xs.[1] <- None
        xs |> equal [| Some true; None |]
        let xs = Array.create 2 (box 1)
        xs.[0] <- box "x"
        xs |> equal [| box "x"; box 1 |]
        let xs = Array.create 2 (box 1.5)
        xs.[0] <- box "x"
        xs |> equal [| box "x"; box 1.5 |]
        let xs = Array.create 2 1I
        xs.[0] <- 100000000000000000000I
        xs |> equal [| 100000000000000000000I; 1I |]
        let xs = createGeneric 2 (Some 1)
        xs.[0] <- None
        xs |> equal [| None; Some 1 |]

    testCase "Array.zeroCreate and Array.create throw on negative count" <| fun () ->
        let count () = -1
        throwsAnyError (fun () -> Array.zeroCreate<string> (count ()))
        throwsAnyError (fun () -> Array.zeroCreate<int> (count ()))
        throwsAnyError (fun () -> Array.create (count ()) "a")
        throwsAnyError (fun () -> Array.create (count ()) 1)

    testCase "Array.replicate with a negative count throws ArgumentException" <| fun () ->
        let raised (f: unit -> int) =
            try
                f () |> ignore
                "none"
            with
            | :? System.ArgumentException -> "ArgumentException"
            | _ -> "other"
        raised (fun () -> Array.replicate -1 1 |> Array.length) |> equal "ArgumentException"
        raised (fun () -> Array.replicate -1 "a" |> Array.length) |> equal "ArgumentException"

    testCase "Array.append works with an array created in generic code" <| fun () ->
        padLeft 4 0 [| 1; 2 |] |> equal [| 0; 0; 1; 2 |]
        padRight 4 0 [| 1; 2 |] |> equal [| 1; 2; 0; 0 |]
        padLeft 3 0.5 [| 1.5 |] |> equal [| 0.5; 0.5; 1.5 |]
        padLeft 3 0uy [| 7uy |] |> equal [| 0uy; 0uy; 7uy |]
        padLeft 3 0L [| 7L |] |> equal [| 0L; 0L; 7L |]
        padLeft 3 false [| true |] |> equal [| false; false; true |]
        padLeft 3 "a" [| "b" |] |> equal [| "a"; "a"; "b" |]
        Array.append (createGeneric 2 1) [| 3 |] |> equal [| 1; 1; 3 |]
        Array.append [| 3 |] (replicateGeneric 2 1) |> equal [| 3; 1; 1 |]
        Array.append (createGeneric 2 1) (createGeneric 1 3) |> equal [| 1; 1; 3 |]
        let xs = padLeft 4 0 [| 1; 2 |]
        xs.[0] <- 5
        Array.sum xs |> equal 8
        Array.append xs [| 4 |] |> equal [| 5; 0; 1; 2; 4 |]

    testCase "Array.concat works with an array created in generic code" <| fun () ->
        Array.concat [ createGeneric 2 1; [| 3 |] ] |> equal [| 1; 1; 3 |]
        Array.concat [ [| 3 |]; createGeneric 2 1 ] |> equal [| 3; 1; 1 |]
        Array.concat [ [| 3 |]; replicateGeneric 2 1 ] |> equal [| 3; 1; 1 |]
        Array.concat [ createGeneric 2 1; createGeneric 1 3 ] |> equal [| 1; 1; 3 |]
        concatWithCreated 1 [| 3 |] |> equal [| 1; 1; 3 |]
        concatWithCreated 0.5 [| 1.5 |] |> equal [| 0.5; 0.5; 1.5 |]
        concatWithCreated 1uy [| 3uy |] |> equal [| 1uy; 1uy; 3uy |]

    testCase "Array.insertAt works with an array created in generic code" <| fun () ->
        Array.insertAt 1 5 (createGeneric 2 0) |> equal [| 0; 5; 0 |]
        Array.insertAt 1 5.5 (createGeneric 2 0.5) |> equal [| 0.5; 5.5; 0.5 |]
        Array.insertAt 1 5.5 (replicateGeneric 2 0.5) |> equal [| 0.5; 5.5; 0.5 |]
        Array.insertAt 1 5uy (createGeneric 2 0uy) |> equal [| 0uy; 5uy; 0uy |]
        Array.insertManyAt 1 [| 5; 6 |] (createGeneric 2 0) |> equal [| 0; 5; 6; 0 |]
        insertManyAtCreated 0 [| 5; 6 |] |> equal [| 0; 5; 6; 0 |]

    testCase "Array slicing functions work with an array created in generic code" <| fun () ->
        Array.skip 1 (createGeneric 3 1) |> equal [| 1; 1 |]
        Array.take 2 (createGeneric 3 1) |> equal [| 1; 1 |]
        Array.tail (createGeneric 3 1) |> equal [| 1; 1 |]
        Array.tail (replicateGeneric 3 1) |> equal [| 1; 1 |]
        Array.skipWhile (fun x -> x = 0) (createGeneric 2 1) |> equal [| 1; 1 |]
        Array.takeWhile (fun x -> x = 1) (createGeneric 2 1) |> equal [| 1; 1 |]
        Array.updateAt 0 9 (createGeneric 2 1) |> equal [| 9; 1 |]

    testCase "Array.append works with bool arrays" <| fun () ->
        Array.append (Array.create 2 true) [| false |] |> equal [| true; true; false |]
        Array.append [| false |] (Array.replicate 2 true) |> equal [| false; true; true |]
        Array.append (Array.zeroCreate<bool> 2) [| true |] |> equal [| false; false; true |]
        Array.concat [ Array.create 2 true; [| false |] ] |> equal [| true; true; false |]

    testCase "Array.append works with arrays from generic init and map" <| fun () ->
        Array.append (initGeneric 2 1) [| 3 |] |> equal [| 1; 1; 3 |]
        Array.append (map (fun x -> x + 1) [| 1 |]) [| 3 |] |> equal [| 2; 3 |]
        Array.concat [ initGeneric 2 1; [| 3 |] ] |> equal [| 1; 1; 3 |]
        Array.insertAt 1 5 (initGeneric 2 0) |> equal [| 0; 5; 0 |]
        Array.append (initGeneric 2 0.5) [| 1.5 |] |> equal [| 0.5; 0.5; 1.5 |]

    testCase "Array.zeroCreate and Array.create raise ArgumentException on negative count" <| fun () ->
        let count () = -1
        raisedExceptionType (fun () -> Array.zeroCreate<string> (count ())) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.zeroCreate<int> (count ())) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.zeroCreate<int> -1) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.create (count ()) "a") |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.create (count ()) 1) |> equal "ArgumentException"
        throwsError "The input must be non-negative.\ncount = -1 (Parameter 'count')" (fun () -> Array.zeroCreate<int> (count ()))

    testCase "Mapping from values to functions works" <| fun () ->
        let a = [| "a"; "b"; "c" |]
        let b = [| 1; 2; 3 |]
        let concaters1 = a |> Array.map (fun x y -> y + x)
        let concaters2 = a |> Array.map (fun x -> (fun y -> y + x))
        let concaters3 = a |> Array.map (fun x -> let f = (fun y -> y + x) in f)
        let concaters4 = a |> Array.map f
        concaters4.[0] "x" "y" |> equal "axy"
        let concaters5 = b |> Array.mapi f
        concaters1.[0] "x" |> equal "xa"
        concaters2.[1] "x" |> equal "xb"
        concaters3.[2] "x" |> equal "xc"
        concaters5.[1] "x" |> equal "12x"
        let f2 = f
        a |> Array.mapi f2 |> Array.item 2 <| "x" |> equal "2cx"

    testCase "Mapping from typed arrays to non-numeric arrays doesn't coerce values" <| fun () -> // See #120, #171
        let xs = map string [|1;2|]
        (box xs.[0]) :? string |> equal true
        let xs2 = Array.map string [|1;2|]
        (box xs2.[1]) :? string |> equal true

    // TODO: How to test at the same time that both clamped and non-clamped arrays work?
// #if FABLE_COMPILER
//     testCase "Clamped byte arrays work" <| fun () ->
//         let ar = DllRef.Lib.createClampedArray()
//         ar.[0] <- ar.[0] + 255uy
//         equal 255uy ar.[0]
// #endif

    testCase "Array slice with upper index work" <| fun () ->
        let xs = [| 1; 2; 3; 4; 5; 6 |]
        let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
        xs.[..2] |> Array.sum |> equal 6
        xs.[..2] <- ys
        xs |> Array.sum |> equal 39

    testCase "Array slice with lower index work" <| fun () ->
        let xs = [| 1; 2; 3; 4; 5; 6 |]
        let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
        xs.[4..] |> Array.sum |> equal 11
        xs.[4..] <- ys
        xs |> Array.sum |> equal 26

    testCase "Array slice with both indices work" <| fun () ->
        let xs = [| 1; 2; 3; 4; 5; 6 |]
        let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
        xs.[1..3] |> Array.sum |> equal 9
        xs.[1..3] <- ys
        xs |> Array.sum |> equal 36

    testCase "Array slice with non-numeric arrays work" <| fun () ->
        let xs = [|"A";"B";"C";"D"|]
        xs.[1..2] <- [|"X";"X";"X";"X"|]
        equal xs.[2] "X"
        equal xs.[3] "D"

    testCase "Array slice works for slices of length 1 starting at 0" <| fun () -> // See #2844
        let a = [|1;2;3;4;5;6|]
        a.[0..0] <- [|999|]
        a.[3..3] <- [|999|]
        a |> equal [|999; 2; 3; 999; 5; 6|]

    testCase "Array slice assignment copies like System.Array.Copy" <| fun () ->
        let xs = [| 1; 2; 3; 4 |]
        xs.[1..3] <- xs
        xs |> equal [| 1; 1; 2; 3 |]
        let ys = [| "a"; "b"; "c"; "d" |]
        ys.[1..3] <- ys
        ys |> equal [| "a"; "a"; "b"; "c" |]
        let zs = [| 1; 2; 3; 4 |]
        zs.[2..] <- zs
        zs |> equal [| 1; 2; 1; 2 |]
        zs.[.. -1] <- [| 9; 8 |]
        zs.[3..1] <- [| 9; 8 |]
        zs.[4..] <- [| 9; 8 |]
        zs |> equal [| 1; 2; 1; 2 |]
        zs.[..0] <- [| 9; 8 |]
        zs |> equal [| 9; 2; 1; 2 |]
        raisedExceptionType (fun () -> zs.[1..3] <- [| 7 |]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> zs.[2..5] <- [| 7; 7; 7; 7 |]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> zs.[-1..1] <- [| 7; 7; 7 |]) |> equal "ArgumentOutOfRangeException"
        zs |> equal [| 9; 2; 1; 2 |]

    testCase "Array slices clamp the bounds like .NET" <| fun () -> // See #5164
        let xs = [| 1; 2; 3 |]
        xs.[-1..1] |> equal [| 1; 2 |]
        xs.[-5..] |> equal [| 1; 2; 3 |]
        xs.[1..5] |> equal [| 2; 3 |]
        xs.[..5] |> equal [| 1; 2; 3 |]
        xs.[.. -2] |> equal [||]
        xs.[-5.. -1] |> equal [||]
        xs.[5..6] |> equal [||]
        xs.[2..1] |> equal [||]
        let lower, upper = -1, 1
        xs.[lower..upper] |> equal [| 1; 2 |]
        let strings = [| "a"; "b"; "c" |]
        strings.[-1..1] |> equal [| "a"; "b" |]

    testCase "Array literals work" <| fun () ->
        let x = [| 1; 2; 3; 4; 5 |]
        equal 5 x.Length

    testCase "Array indexer getter works" <| fun () ->
        let x = [| 1.; 2.; 3.; 4.; 5. |]
        x.[2] |> equal 3.

    testCase "Array indexer setter works" <| fun () ->
        let x = [| 1.; 2.; 3.; 4.; 5. |]
        x.[3] <- 10.
        equal 10. x.[3]

    testCase "Array getter works" <| fun () ->
        let x = [| 1.; 2.; 3.; 4.; 5. |]
        Array.get x 2 |> equal 3.

    testCase "Array getter throws an exception when out of bounds" <| fun () ->
        let a = [| 1.; 2.; 3.; 4.; 5. |]
        throwsAnyError (fun () -> Array.get a 5)
        throwsAnyError (fun () -> Array.get a -10)
        // Check empty array
        let b = [| |]
        throwsAnyError (fun () -> Array.get b 0)

    testCase "Array `arr[idx]` throws an exception when out of bounds" <| fun () ->
        let a = [| 1.; 2.; 3.; 4.; 5. |]
        throwsAnyError (fun () -> a[5])
        throwsAnyError (fun () -> a[-10])
        // Check empty array
        let b = [| |]
        throwsAnyError (fun () -> b[0])

    testCase "Array `arr.[idx]` throws an exception when out of bounds" <| fun () ->
        let a = [| 1.; 2.; 3.; 4.; 5. |]
        throwsAnyError (fun () -> a.[5])
        throwsAnyError (fun () -> a.[-10])
        // Check empty array
        let b = [| |]
        throwsAnyError (fun () -> b.[0])

    testCase "Array out of bounds access raises IndexOutOfRangeException" <| fun () ->
        let xs = [| 1; 2; 3 |]
        let ys = [| "a"; "b"; "c" |]
        raisedExceptionType (fun () -> xs.[3]) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> xs.[-1]) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> ys.[3]) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.get xs 3) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.get ys -1) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.item 3 xs) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.item -1 ys) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> xs.[3] <- 0) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> xs.[-1] <- 0) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> ys.[3] <- "z") |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.set xs 3 0) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.set ys -1 "z") |> equal "IndexOutOfRangeException"
        throwsError "Index was outside the bounds of the array." (fun () -> xs.[3])
        throwsError "Index was outside the bounds of the array." (fun () -> xs.[3] <- 0)
        xs |> equal [| 1; 2; 3 |]
        ys |> equal [| "a"; "b"; "c" |]

    testCase "Array indexer evaluates the array once" <| fun () ->
        let mutable calls = 0
        let size () =
            calls <- calls + 1
            3
        (Array.zeroCreate<int> (size ())).[1] |> equal 0
        calls |> equal 1
        throwsAnyError (fun () -> (Array.zeroCreate<int> (size ())).[5])
        calls |> equal 2

    testCase "Array getter returns None for an in-bounds option element" <| fun () ->
        let xs = [| Some 1; None; Some 3 |]
        Array.get xs 1 |> equal None
        xs[1] |> equal None
        xs.[1] |> equal None
        Array.item 1 xs |> equal None
        xs[2] |> equal (Some 3)
        throwsAnyError (fun () -> xs[3])

    testCase "Array getter evaluates the array and the index once" <| fun () ->
        let mutable calls = 0
        let xs = [| 10; 20; 30 |]
        let next () =
            calls <- calls + 1
            calls
        xs.[next ()] |> equal 20
        calls |> equal 1
        let ys = ResizeArray [ "a"; "b" ]
        let pick () =
            calls <- calls + 1
            ys
        (pick ()).[1] |> equal "b"
        calls |> equal 2
        throwsAnyError (fun () -> xs.[next ()])
        calls |> equal 3

    testCase "Array setter works" <| fun () ->
        let x = [| 1.; 2.; 3.; 4.; 5. |]
        Array.set x 3 10.
        equal 10. x.[3]

    testCase "Array setter throws when the array is a field or a property and the index is out of bounds" <| fun () ->
        let holder = ArrayHolder(2)
        throwsAnyError (fun () -> holder.Items[2] <- 1)
        throwsAnyError (fun () -> holder.Items[-1] <- 1)
        throwsAnyError (fun () -> holder.Set(2, 1))
        holder.Set(1, 4)
        holder.Items[0] <- 5
        holder.Items |> equal [| 5; 4 |]
        let record = { Values = [| "a"; "b" |] }
        throwsAnyError (fun () -> record.Values[2] <- "c")
        record.Values[1] <- "c"
        record.Values |> equal [| "a"; "c" |]

    testCase "Array setter throws when the array is an element of another array and the index is out of bounds" <| fun () ->
        let xss = [| [| 1; 2 |]; [| 3 |] |]
        throwsAnyError (fun () -> xss[1][1] <- 4)
        xss[0][1] <- 5
        xss |> equal [| [| 1; 5 |]; [| 3 |] |]

    testCase "Array setter throws an exception when out of bounds" <| fun () ->
        let a = [| 1.; 2.; 3.; 4.; 5. |]
        throwsAnyError (fun () -> Array.set a 5 10.)
        throwsAnyError (fun () -> Array.set a -10 10.)
        throwsAnyError (fun () -> a[5] <- 10.)
        throwsAnyError (fun () -> a[-5] <- 10.)
        throwsAnyError (fun () -> a.[5] <- 10.)
        throwsAnyError (fun () -> a.[-5] <- 10.)
        // Check empty array
        let b = [| |]
        throwsAnyError (fun () -> Array.set b 0 10.)
        throwsAnyError (fun () -> b[0] <- 10.)
        throwsAnyError (fun () -> b.[0] <- 10.)

    testCase "Array equality works" <| fun () ->
        let a1 = [|1; 2; 3|]
        let a2 = [|1; 2; 3|]
        let a3 = [|1; 2; 4|]
        let a4 = [|1; 2; 3; 4|]
        a1 = a1 |> equal true
        a1 = a2 |> equal true
        a1 = a3 |> equal false
        a1 = a4 |> equal false
        a1 <> a1 |> equal false
        a1 <> a2 |> equal false
        a1 <> a3 |> equal true
        a1 <> a4 |> equal true

    testCase "Array.Equals works" <| fun () ->
        let a1 = [|1; 2; 3|]
        let a2 = [|1; 2; 3|]
        let a3 = [|1; 2; 4|]
        let a4 = [|1; 2; 3; 4|]
        a1.Equals(a1) |> equal true
        a1.Equals(a2) |> equal false // reference equality
        a1.Equals(a3) |> equal false
        a1.Equals(a4) |> equal false
        (a1 :> obj).Equals(a2 :> obj) |> equal false // reference equality

    testCase "Array comparison works" <| fun () ->
        let a1 = [|1; 2; 3|]
        let a2 = [|1; 2; 3|]
        let a3 = [|1; 2; 4|]
        let a4 = [|1; 2; 3; 4|]
        a1 < a1 |> equal false
        a1 < a2 |> equal false
        a1 < a3 |> equal true
        a1 < a4 |> equal true
        a3 < a4 |> equal true
        a3 < a2 |> equal false
        a4 < a2 |> equal false
        a4 < a3 |> equal false

    testCase "Array compare works" <| fun () ->
        let a1 = [|1; 2; 3|]
        let a2 = [|1; 2; 3|]
        let a3 = [|1; 2; 4|]
        let a4 = [|1; 2; 3; 4|]
        compare a1 a1 |> equal 0
        compare a1 a2 |> equal 0
        compare a1 a3 |> equal -1
        compare a1 a4 |> equal -1
        compare a3 a4 |> equal -1
        compare a3 a2 |> equal 1
        compare a4 a2 |> equal 1
        compare a4 a3 |> equal 1

    testCase "Array get by index works" <| fun () ->
        let arr = [|1; 2; 3|]
        arr[0] |> equal 1
        arr[1] |> equal 2
        arr[2] |> equal 3

    testCase "Array set by index works" <| fun () ->
        let arr = [|1; 2; 3|]
        arr[1] <- arr[2] + 1
        arr |> equal [|1; 4; 3|]

    testCase "Array pass by reference works" <| fun () ->
        let incElem (arr: int[]) index =
            arr[index] <- arr[index] + 1
            arr
        let incElem2 (arr: int[]) index =
            arr[index] <- arr[index] + 1
            arr
        let arr = [|1; 2; 3|]
        incElem arr 2 |> equal [|1; 2; 4|]
        arr |> equal [|1; 2; 4|]
        let _ = incElem arr 1
        arr |> equal [|1; 3; 4|]
        let _ = incElem2 arr 0
        arr |> equal [|2; 3; 4|]

    testCase "Array.Length works" <| fun () ->
        let xs = [| 1.; 2.; 3.; 4. |]
        xs.Length |> equal 4

    testCase "System.Array.ConvertAll works" <| fun () ->
        let xs = [| 1.; 2.; 3.; 4. |]
        let ys = System.Array.ConvertAll(xs, System.Converter(fun x -> int x))
        ys |> Seq.toList |> equal [1;2;3;4]

    testCase "Array.zeroCreate works" <| fun () ->
        let xs = Array.zeroCreate 2
        equal 2 xs.Length
        equal 0 xs.[1]

    // See https://github.com/fable-compiler/repl/issues/96
    testCase "Array.zeroCreate works with KeyValuePair" <| fun () ->
        let a = Array.zeroCreate<System.Collections.Generic.KeyValuePair<float,bool>> 3
        equal 0. a.[1].Key
        equal false a.[2].Value

    testCase "Array.zeroCreate works with struct" <| fun () ->
        let arr = Array.zeroCreate<MyStruct> 3
        equal 0 arr.[0].Value
        equal false arr.[0].Flag
        equal 3 arr.Length

    testCase "Array.create works" <| fun () ->
        let xs = Array.create 2 5
        equal 2 xs.Length
        Array.sum xs |> equal 10

    testCase "Array.blit works" <| fun () ->
        let xs = [| 1..10 |]
        let ys = Array.zeroCreate 20
        Array.blit xs 3 ys 5 4        // [|0; 0; 0; 0; 0; 4; 5; 6; 7; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0|]
        ys.[5] + ys.[6] + ys.[7] + ys.[8] |> equal 22

    testCase "Array.blit works with non typed arrays" <| fun () ->
        let xs = [| 'a'..'h' |] |> Array.map string
        let ys = Array.zeroCreate 20
        Array.blit xs 3 ys 5 4
        ys.[5] + ys.[6] + ys.[7] + ys.[8] |> equal "defg"

    testCase "Array.blit works with overlapping ranges in the same array" <| fun () ->
        let xs = [| "a"; "b"; "c"; "d"; "e" |]
        Array.blit xs 0 xs 1 3
        xs |> equal [| "a"; "a"; "b"; "c"; "e" |]
        let ys = [| "a"; "b"; "c"; "d"; "e" |]
        Array.blit ys 1 ys 0 3
        ys |> equal [| "b"; "c"; "d"; "d"; "e" |]

#if FABLE_COMPILER
    testCase "Array.blit works with deceiving typed arrays" <| fun () ->
        let xs = Fable.Core.JsInterop.emitJsExpr () "[1,2,3,4,5,6,7,8,9,10]"
        let ys = Array.zeroCreate 20
        Array.blit xs 3 ys 5 4
        ys.[5] + ys.[6] + ys.[7] + ys.[8] |> equal 22
#endif

// Performance test for Array.blit
// let numloops = 10000
// do
//     let src: uint8[] = Array.zeroCreate 16384
//     let trg: uint8[] = Array.zeroCreate 131072
//     measureTime <| fun () ->
//         for _ in 1 .. numloops do
//           let rec loopi i =
//             if i < trg.Length then
//               Array.blit src 0 trg i src.Length
//               loopi (i + src.Length) in loopi 0
// do
//     let src: char[] = Array.zeroCreate 16384
//     let trg: char[] = Array.zeroCreate 131072
//     measureTime <| fun () ->
//         for _ in 1 .. numloops do
//           let rec loopi i =
//             if i < trg.Length then
//               Array.blit src 0 trg i src.Length
//               loopi (i + src.Length) in loopi 0

    testCase "Array.copy works" <| fun () ->
        let xs = [| 1; 2; 3; 4 |]
        let ys = Array.copy xs
        xs.[0] <- 0                   // Ensure a deep copy
        ys |> Array.sum |> equal 10

    testCase "Array.distinct works" <| fun () ->
        let xs = [| 1; 1; 1; 2; 2; 3; 3 |]
        let ys = xs |> Array.distinct
        ys |> Array.length |> equal 3
        ys |> Array.sum |> equal 6

    testCase "Array.distinct with tuples works" <| fun () ->
        let xs = [|(1, 2); (2, 3); (1, 2)|]
        let ys = xs |> Array.distinct
        ys |> Array.length |> equal 2
        ys |> Array.sumBy fst |> equal 3

    testCase "Array.distinctBy works" <| fun () ->
        let xs = [| 4; 4; 4; 6; 6; 5; 5 |]
        let ys = xs |> Array.distinctBy (fun x -> x % 2)
        ys |> Array.length |> equal 2
        ys |> Array.head >= 4 |> equal true

    testCase "Array.distinctBy with tuples works" <| fun () ->
          let xs = [| 4,1; 4,2; 4,3; 6,4; 6,5; 5,6; 5,7 |]
          let ys = xs |> Array.distinctBy (fun (x,_) -> x % 2)
          ys |> Array.length |> equal 2
          ys |> Array.head |> fst >= 4 |> equal true

    testCase "Array distinctBy works on large array" <| fun () ->
        let xs = [| 0 .. 50000 |]
        let ys =
            Array.append xs xs
            |> Array.distinctBy(fun x -> x.ToString())
        ys |> equal xs

    testCase "Array.sub works" <| fun () ->
        let xs = [|0..99|]
        let ys = Array.sub xs 5 10    // [|5; 6; 7; 8; 9; 10; 11; 12; 13; 14|]
        ys |> Array.sum |> equal 95

    testCase "Array.fill works" <| fun () ->
        let xs = Array.zeroCreate 4   // [|0; 0; 0; 0|]
        Array.fill xs 1 2 3           // [|0; 3; 3; 0|]
        xs |> Array.sum |> equal 6

    testCase "Array.empty works" <| fun () ->
        let xs = Array.empty<int>
        xs.Length |> equal 0

    testCase "Array.empty generic works" <| fun () ->
        let xs = [||]
        xs.Length |> equal 0

    testCase "Array.append works" <| fun () ->
        let xs1 = [|1; 2; 3; 4|]
        let zs1 = Array.append [|0|] xs1
        zs1.[0] + zs1.[1] |> equal 1
        let xs2 = [|"a"; "b"; "c"|]
        let zs2 = Array.append [|"x";"y"|] xs2
        zs2.[1] + zs2.[3] |> equal "yb"

    testCase "Array.average works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.average xs
        |> equal 2.5

    testCase "Array.averageBy works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.averageBy (fun x -> x * 2.) xs
        |> equal 5.

    testCase "Array.average works with custom types" <| fun () ->
        [|MyNumber 1; MyNumber 2; MyNumber 3|] |> Array.average |> equal (MyNumber 2)

    testCase "Array.averageBy works with custom types" <| fun () ->
        [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
        |> Array.averageBy (fun x -> x.MyNumber) |> equal (MyNumber 4)

    testCase "Array.choose with ints works" <| fun () ->
        let xs = [| 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 |]
        let result = xs |> Array.choose (fun i ->
            if i % 2 = 1 then Some i
            else None)
        result.Length |> equal 5

    testCase "Array.choose with longs works" <| fun () ->
        let xs = [|1L; 2L; 3L; 4L|]
        let result = xs |> Array.choose (fun x ->
           if x > 2L then Some x
           else None)
        result.[0] + result.[1]
        |> equal 7L

    testCase "Array.create with struct tuple works" <| fun () ->
        let xs = Array.create 3 struct (2, "a")
        xs.Length |> equal 3
        xs |> equal [|struct (2, "a"); struct (2, "a"); struct (2, "a")|]

    testCase "Array.create with object tuple works" <| fun () ->
        let xs = Array.create 3 (2, "a")
        xs.Length |> equal 3
        xs |> equal [|(2, "a"); (2, "a"); (2, "a")|]

    testCase "Array.zeroCreate with string works" <| fun () ->
        let xs = Array.zeroCreate<string> 3
        xs.Length |> equal 3

    testCase "Array.zeroCreate with struct tuple works" <| fun () ->
        let xs = Array.zeroCreate<struct (int * string)> 3
        xs.Length |> equal 3

    testCase "Array.choose must construct array of output type" <| fun () -> // See #1658
        let source = [|1; 3; 5; 7|]
        let target = source |> Array.choose (fun x -> Some { MainThing=x; OtherThing="asd" })
        target.[3].MainThing |> equal 7

    testCase "Array.collect works" <| fun () ->
        let xs = [|[|1|]; [|2|]; [|3|]; [|4|]|]
        let ys = xs |> Array.collect id
        ys.[0] + ys.[1]
        |> equal 3

        let xs1 = [|[|1.; 2.|]; [|3.|]; [|4.; 5.; 6.;|]; [|7.|]|]
        let ys1 = xs1 |> Array.collect id
        ys1.[0] + ys1.[1] + ys1.[2] + ys1.[3] + ys1.[4]
        |> equal 15.

    testCase "Array.concat works" <| fun () ->
        let xs = [|[|1.|]; [|2.|]; [|3.|]; [|4.|]|]
        let ys = xs |> Array.concat
        ys.[0] + ys.[1]
        |> equal 3.

    testCase "Array.concat works with strings" <| fun () ->
        [| [| "One" |]; [| "Two" |] |]
        |> Array.concat
        |> List.ofArray
        |> equal [ "One"; "Two" ]

    testCase "Array.exists works" <| fun () ->
        let xs = [|1u; 2u; 3u; 4u|]
        xs |> Array.exists (fun x -> x = 2u)
        |> equal true

    testCase "Array.exists2 works" <| fun () ->
        let xs = [|1UL; 2UL; 3UL; 4UL|]
        let ys = [|1UL; 2UL; 3UL; 4UL|]
        Array.exists2 (fun x y -> x * y = 16UL) xs ys
        |> equal true

    testCase "Array.contains works" <| fun () ->
        let xs = [|1; 2; 3; 4|]
        xs |> Array.contains 2 |> equal true
        xs |> Array.contains 0 |> equal false

    testCase "Array.filter works" <| fun () ->
        let xs = [|1s; 2s; 3s; 4s|]
        let ys = xs |> Array.filter (fun x -> x > 2s)
        ys.Length |> equal 2

    testCase "Array.filter with chars works" <| fun () ->
        let xs = [|'a'; '2'; 'b'; 'c'|]
        let ys = xs |> Array.filter System.Char.IsLetter
        ys.Length |> equal 3

    testCase "Array.where works" <| fun () ->
        let xs = [|1; 2; 3; 4|]
        let ys = xs |> Array.where (fun x -> x % 2 = 1)
        ys |> equal [|1; 3|]

    testCase "Array.find works" <| fun () ->
        let xs = [|1us; 2us; 3us; 4us|]
        xs |> Array.find ((=) 2us)
        |> equal 2us

    testCase "System.Array.IndexOf works with non-primitive types" <| fun _ ->
        let myArray = [|Duck 5|]
        System.Array.IndexOf(myArray, Duck 3) |> equal -1
        System.Array.IndexOf(myArray, Dog 5) |> equal -1
        System.Array.IndexOf(myArray, Duck 5) |> equal 0
        let myArray = [|Duck 5; Dog 3|]
        System.Array.IndexOf(myArray, Dog 3) |> equal 1
        System.Array.IndexOf(myArray, Dog 3, 0, 1) |> equal -1
        System.Array.IndexOf(myArray, Duck 5, 1) |> equal -1

    testCase "System.Array.BinarySearch works" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        System.Array.BinarySearch(xs, 0) |> equal -1
        System.Array.BinarySearch(xs, 1) |> equal 0
        System.Array.BinarySearch(xs, 2) |> equal -2
        System.Array.BinarySearch(xs, 7) |> equal 3
        System.Array.BinarySearch(xs, 8) |> equal -5
        System.Array.BinarySearch(xs, 10) |> equal -6
        System.Array.BinarySearch(([||]: int[]), 3) |> equal -1

    testCase "System.Array.BinarySearch works with duplicates" <| fun () ->
        System.Array.BinarySearch([|2; 2; 2; 2; 2; 2; 2; 2|], 2) |> equal 3
        System.Array.BinarySearch([|1; 2; 2; 2; 2; 3; 4; 5; 6|], 2) |> equal 4

    testCase "System.Array.BinarySearch works with a range" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        System.Array.BinarySearch(xs, 1, 3, 7) |> equal 3
        System.Array.BinarySearch(xs, 1, 3, 2) |> equal -2
        System.Array.BinarySearch(xs, 1, 3, 9) |> equal -5
        System.Array.BinarySearch(xs, 1, 2, 9) |> equal -4
        System.Array.BinarySearch(xs, 2, 0, 5) |> equal -3
        System.Array.BinarySearch(xs, 5, 0, 5) |> equal -6

    testCase "System.Array.BinarySearch works with a comparer" <| fun () ->
        let desc = ComparisonIdentity.FromFunction(fun (a: int) b -> compare b a)
        let ys = [|9; 7; 5; 3; 1|]
        System.Array.BinarySearch(ys, 3, desc) |> equal 3
        System.Array.BinarySearch(ys, 4, desc) |> equal -4
        System.Array.BinarySearch(ys, 1, 3, 3, desc) |> equal 3
        System.Array.BinarySearch([|1; 3; 5; 7; 9|], 7, (null: IComparer<int>)) |> equal 3

    testCase "System.Array.BinarySearch passes the array element to the comparer first" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        let calls = ResizeArray<int * int>()
        let logging =
            { new IComparer<int> with
                member _.Compare(x, y) =
                    calls.Add((x, y))
                    compare x y }
        System.Array.BinarySearch(xs, 9, logging) |> equal 4
        List.ofSeq calls |> equal [(5, 9); (7, 9); (9, 9)]
        calls.Clear()
        System.Array.BinarySearch(xs, 4, logging) |> equal -3
        List.ofSeq calls |> equal [(5, 4); (1, 4); (3, 4)]

    testCase "System.Array.BinarySearch works with other element types" <| fun () ->
        let strings = [|"apple"; "banana"; "cherry"|]
        System.Array.BinarySearch(strings, "banana") |> equal 1
        System.Array.BinarySearch(strings, "blue") |> equal -3
        let floats = [|1.5; 2.5; 3.5|]
        System.Array.BinarySearch(floats, 2.5) |> equal 1
        System.Array.BinarySearch(floats, 3.0) |> equal -3
        let longs = [|1L; 5L; 10L|]
        System.Array.BinarySearch(longs, 10L) |> equal 2
        System.Array.BinarySearch(longs, 6L) |> equal -3
        let things = [|{ MainThing = 1; OtherThing = "x" }; { MainThing = 2; OtherThing = "a" }; { MainThing = 2; OtherThing = "b" }|]
        System.Array.BinarySearch(things, { MainThing = 2; OtherThing = "b" }) |> equal 2
        System.Array.BinarySearch(things, { MainThing = 1; OtherThing = "z" }) |> equal -2
        let animals = [|Duck 1; Duck 4; Dog 0|]
        System.Array.BinarySearch(animals, Dog 0) |> equal 2
        System.Array.BinarySearch(animals, Duck 2) |> equal -2

    testCase "System.Array.BinarySearch works with a range and a null comparer" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        System.Array.BinarySearch(xs, 1, 3, 7, null) |> equal 3
        System.Array.BinarySearch(xs, 1, 3, 2, null) |> equal -2

    testCase "System.Array.BinarySearch works with a single element and a large array" <| fun () ->
        System.Array.BinarySearch([|5|], 5) |> equal 0
        System.Array.BinarySearch([|5|], 3) |> equal -1
        System.Array.BinarySearch([|5|], 7) |> equal -2
        let big = Array.init 1000 (fun i -> i * 2)
        System.Array.BinarySearch(big, 998) |> equal 499
        System.Array.BinarySearch(big, 999) |> equal -501

    testCase "System.Array.BinarySearch works with more element types" <| fun () ->
        System.Array.BinarySearch([|1uy; 3uy; 5uy|], 3uy) |> equal 1
        System.Array.BinarySearch([|1uy; 3uy; 5uy|], 4uy) |> equal -3
        System.Array.BinarySearch([|-5s; 0s; 5s|], 0s) |> equal 1
        System.Array.BinarySearch([|-5s; 0s; 5s|], -6s) |> equal -1
        System.Array.BinarySearch([|'a'; 'c'; 'e'|], 'c') |> equal 1
        System.Array.BinarySearch([|'a'; 'c'; 'e'|], 'd') |> equal -3
        System.Array.BinarySearch([|(1, "a"); (1, "b"); (2, "a")|], (1, "b")) |> equal 1
        System.Array.BinarySearch([|(1, "a"); (1, "b"); (2, "a")|], (1, "c")) |> equal -3
        System.Array.BinarySearch([|1.5M; 2.5M; 3.5M|], 2.5M) |> equal 1
        System.Array.BinarySearch([|1.5M; 2.5M; 3.5M|], 3.0M) |> equal -3
        let dates = [|System.DateTime(2020, 1, 1); System.DateTime(2021, 1, 1)|]
        System.Array.BinarySearch(dates, System.DateTime(2021, 1, 1)) |> equal 1
        System.Array.BinarySearch(dates, System.DateTime(2020, 6, 1)) |> equal -2
        System.Array.BinarySearch([|1I; 5I; 10I|], 5I) |> equal 1
        System.Array.BinarySearch([|1I; 5I; 10I|], 11I) |> equal -4
        System.Array.BinarySearch([|None; Some 1; Some 3|], Some 1) |> equal 1
        System.Array.BinarySearch([|None; Some 1; Some 3|], Some 2) |> equal -3

    testCase "System.Array.BinarySearch with a range passes the array element to the comparer first" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        let calls = ResizeArray<int * int>()
        let logging =
            { new System.Collections.Generic.IComparer<int> with
                    member _.Compare(x, y) =
                        calls.Add((x, y))
                        compare x y }
        System.Array.BinarySearch(xs, 1, 3, 4, logging) |> equal -3
        List.ofSeq calls |> equal [(5, 4); (3, 4)]

    testCase "System.Array.BinarySearch non-generic overloads work" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        System.Array.BinarySearch(xs :> System.Array, box 7) |> equal 3
        System.Array.BinarySearch(xs :> System.Array, box 4) |> equal -3
        System.Array.BinarySearch(xs :> System.Array, 1, 3, box 5) |> equal 2

    testCase "System.Array.BinarySearch with a range checks its arguments" <| fun () ->
        let xs = [|1; 3; 5; 7; 9|]
        let raised (f: unit -> int) =
            try
                f () |> ignore
                "none"
            with
            | :? System.ArgumentOutOfRangeException -> "ArgumentOutOfRangeException"
            | :? System.ArgumentException -> "ArgumentException"
            | _ -> "other"
        raised (fun () -> System.Array.BinarySearch(xs, -1, 2, 5)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> System.Array.BinarySearch(xs, -1, -1, 5)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> System.Array.BinarySearch(xs, 1, -1, 5)) |> equal "ArgumentOutOfRangeException"
        raised (fun () -> System.Array.BinarySearch(xs, 3, 3, 5)) |> equal "ArgumentException"
        raised (fun () -> System.Array.BinarySearch(xs, 6, 0, 5)) |> equal "ArgumentException"

    testCase "Array.findIndex works" <| fun () ->
        let xs = [|1.f; 2.f; 3.f; 4.f|]
        xs |> Array.findIndex ((=) 2.f)
        |> equal 1

    testCase "Array.findBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.find ((>) 4.) |> equal 1.
        xs |> Array.findBack ((>) 4.) |> equal 3.

    testCase "Array.findIndexBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.findIndex ((>) 4.) |> equal 0
        xs |> Array.findIndexBack ((>) 4.) |> equal 2

    testCase "Array.tryFindBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.tryFind ((>) 4.) |> equal (Some 1.)
        xs |> Array.tryFindBack ((>) 4.) |> equal (Some 3.)
        xs |> Array.tryFindBack ((=) 5.) |> equal None

    testCase "Array.tryFindIndexBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.tryFindIndex ((>) 4.) |> equal (Some 0)
        xs |> Array.tryFindIndexBack ((>) 4.) |> equal (Some 2)
        xs |> Array.tryFindIndexBack ((=) 5.) |> equal None

    testCase "Array.fold works" <| fun () ->
        let xs = [|1y; 2y; 3y; 4y|]
        let total = xs |> Array.fold (+) 0y
        total |> equal 10y

    testCase "Array.fold2 works" <| fun () ->
        let xs = [|1uy; 2uy; 3uy; 4uy|]
        let ys = [|1uy; 2uy; 3uy; 4uy|]
        let total = Array.fold2 (fun x y z -> x + y + z) 0uy xs ys
        total |> equal 20uy

    testCase "Array.foldBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let total = Array.foldBack (fun x acc -> acc - x) xs 0.
        total |> equal -10.

    testCase "Array.foldBack2 works" <| fun () ->
        let xs = [|1; 2; 3; 4|]
        let ys = [|1; 2; 3; 4|]
        let total = Array.foldBack2 (fun x y acc -> x + y - acc) xs ys 0
        total |> equal -4

    testCase "Array.forall works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.forall ((>) 5.) xs
        |> equal true

    testCase "Array.forall2 works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let ys = [|1.; 2.; 3.; 5.|]
        Array.forall2 (=) xs ys
        |> equal false
        Array.forall2 (fun x y -> x <= 4. && y <= 5.) xs ys
        |> equal true

    testCase "Array.init works" <| fun () ->
        let xs = Array.init 4 (float >> sqrt)
        xs.[0] + xs.[1]
        |> equal 1.
        (xs.[2] > 1. && xs.[3] < 2.)
        |> equal true

    testCase "Array.isEmpty works" <| fun () ->
        Array.isEmpty [|"a"|] |> equal false
        Array.isEmpty [||] |> equal true

    testCase "Array.iter works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let total = ref 0.
        xs |> Array.iter (fun x ->
           total := !total + x
        )
        !total |> equal 10.

    testCase "Array.iter2 works" <| fun () ->
        let xs = [|1; 2; 3; 4|]
        let mutable total = 0
        Array.iter2 (fun x y ->
           total <- total - x - y
        ) xs xs
        total |> equal -20

    testCase "Array.iteri works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let total = ref 0.
        xs |> Array.iteri (fun i x ->
           total := !total + (float i) * x
        )
        !total |> equal 20.

    testCase "Array.iteri2 works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let total = ref 0.
        Array.iteri2 (fun i x y ->
           total := !total + (float i) * x + (float i) * y
        ) xs xs
        !total |> equal 40.

    testCase "Array.length works" <| fun () ->
        let xs = [|"a"; "a"; "a"; "a"|]
        Array.length xs |> equal 4

    testCase "Array.groupBy keeps each NaN key in its own group" <| fun () ->
        Array.groupBy id [| System.Double.NaN; System.Double.NaN; 1.0; 1.0 |]
        |> Array.map (fun (k, v) -> System.Double.IsNaN k, Array.length v)
        |> equal [| true, 1; true, 1; false, 2 |]

    testCase "Array.countBy counts each NaN key separately" <| fun () ->
        Array.countBy id [| System.Double.NaN; System.Double.NaN; 1.0; 1.0 |]
        |> Array.map (fun (k, n) -> System.Double.IsNaN k, n)
        |> equal [| true, 1; true, 1; false, 2 |]

    testCase "Array.countBy works" <| fun () ->
        let xs = [|1; 2; 3; 4|]
        xs |> Array.countBy (fun x -> x % 2)
        |> Array.length |> equal 2

    testCase "Array.map works" <| fun () ->
        let xs = [|1.|]
        let ys = xs |> Array.map (fun x -> x * 2.)
        ys.[0] |> equal 2.

    testCase "Array.map doesn't execute side effects twice" <| fun () -> // See #1140
        let mutable c = 0
        let i () = c <- c + 1; c
        [| i (); i (); i () |] |> Array.map (fun x -> x + 1) |> ignore
        equal 3 c

    testCase "Array.map2 works" <| fun () ->
        let xs = [|1.|]
        let ys = [|2.|]
        let zs = Array.map2 (*) xs ys
        zs.[0] |> equal 2.

    testCase "Array.map3 works" <| fun () ->
        let value1 = [|1.|]
        let value2 = [|2.|]
        let value3 = [|3.|]
        let zs = Array.map3 (fun a b c -> a * b * c) value1 value2 value3
        zs.[0] |> equal 6.

    testCase "Array.mapi works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = xs |> Array.mapi (fun i x -> float i + x)
        ys.[1] |> equal 3.

    testCase "Array.mapi2 works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = [|2.; 3.|]
        let zs = Array.mapi2 (fun i x y -> float i + x * y) xs ys
        zs.[1] |> equal 7.

    testCase "Array.mapFold works" <| fun () ->
        let xs = [|1y; 2y; 3y; 4y|]
        let result = xs |> Array.mapFold (fun acc x -> (x * 2y, acc + x)) 0y
        fst result |> Array.sum |> equal 20y
        snd result |> equal 10y

    testCase "Array.mapFoldBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let result = Array.mapFoldBack (fun x acc -> (x * -2., acc - x)) xs 0.
        fst result |> Array.sum |> equal -20.
        snd result |> equal -10.

    testCase "Array.max works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.max
        |> equal 2.

    testCase "Array.maxBy works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.maxBy (fun x -> -x)
        |> equal 1.

    testCase "Array.min works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.min
        |> equal 1.

    testCase "Array.minBy works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.minBy (fun x -> -x)
        |> equal 2.

    testCase "Array.minBy and Array.maxBy keep the first of tied elements" <| fun () ->
        let xs = [| "a", 1; "b", 0; "c", 0; "d", 1 |]
        xs |> Array.minBy snd |> equal ("b", 0)
        xs |> Array.maxBy snd |> equal ("a", 1)
        xs |> Array.minBy (fun _ -> 0) |> equal ("a", 1)

    testCase "Array.minBy and Array.maxBy call the projection once per element" <| fun () ->
        let mutable calls = 0
        let f x = calls <- calls + 1; x
        [| 5; 3; 8; 1; 9 |] |> Array.minBy f |> equal 1
        [| 5; 3; 8; 1; 9 |] |> Array.maxBy f |> equal 9
        calls |> equal 10

    testCase "Array.min and Array.max keep the first of equal elements" <| fun () ->
        Array.min [| 1.0m; 1.00m |] |> string |> equal "1.0"
        Array.max [| 1.00m; 1.0m |] |> string |> equal "1.00"
        // Computed, since the standalone compiler writes a -0. literal as 0
        let negZero = 1. / System.Double.NegativeInfinity
        1. / Array.min [| negZero; 0. |] |> equal System.Double.NegativeInfinity
        1. / Array.max [| 0.; negZero |] |> equal System.Double.PositiveInfinity

    testCase "Array.ofList works" <| fun () ->
        let xs = [1.; 2.]
        let ys = Array.ofList xs
        ys.Length |> equal 2

    testCase "Array.ofSeq works" <| fun () ->
        let xs = seq { yield 1; yield 2 }
        let ys = Array.ofSeq xs
        ys.[0] |> equal 1

    testCase "Array.partition works" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys, zs = xs |> Array.partition (fun x -> x <= 1.)
        equal ys [| 1. |]
        equal zs [| 2.; 3. |]

    testCase "Array.permute works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = xs |> Array.permute (fun i -> i + 1 - 2 * (i % 2))
        ys.[0] |> equal 2.

    testCase "Array.pick works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.pick (fun x ->
           match x with
           | 2. -> Some x
           | _ -> None)
        |> equal 2.

    testCase "Array.range works" <| fun () ->
        [|1..5|]
        |> Array.reduce (+)
        |> equal 15
        [|0..2..9|]
        |> Array.reduce (+)
        |> equal 20

    testCase "Array.reduce works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.reduce (-)
        |> equal -8.

    testCase "Array.reduce Array.append works" <| fun _ -> // See #2372
        let nums =
            [|
                [| 0 |]
                [| 1 |]
            |]
        Array.reduce Array.append nums |> equal [|0; 1|]

        let nums2d =
            [|
                [| [| 0 |] |]
                [| [| 1 |] |]
            |]
        Array.reduce Array.append nums2d
        |> equal [|[|0|]; [|1|]|]

        let strs =
            [|
                [| "a" |]
                [| "b" |]
            |]
        Array.reduce Array.append strs
        |> equal [|"a"; "b"|]

    testCase "Array.reduceBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.reduceBack (-)
        |> equal -2.

    testCase "Array.reduceBack applies the reduction from the last element" <| fun () ->
        Array.reduceBack (-) [|1; 2; 4|] |> equal 3
        Array.reduceBack (-) [|1.; 2.; 4.|] |> equal 3.
        Array.reduceBack (+) [|"a"; "b"; "c"|] |> equal "abc"
        Array.reduceBack (-) [|7|] |> equal 7

    testCase "Array.rev works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = xs |> Array.rev
        xs.[0] |> equal 1. // Make sure there is no side effects
        ys.[0] |> equal 2.

    testCase "Array.scan works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let ys = xs |> Array.scan (+) 0.
        ys.[2] + ys.[3]
        |> equal 9.

    testCase "Array.scanBack works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        let ys = Array.scanBack (-) xs 0.
        ys.[2] + ys.[3]
        |> equal 3.

    testCase "Array.sort works" <| fun () ->
        let xs = [|3; 4; 1; -3; 2; 10|]
        let ys = [|"a"; "c"; "B"; "d"|]
        xs |> Array.sort |> Array.take 3 |> Array.sum |> equal 0
        ys |> Array.sort |> Array.item 1 |> equal "a"

    testCase "Array.sort with tuples works" <| fun () ->
        let xs = [|3; 1; 1; -3|]
        let ys = [|"a"; "c"; "B"; "d"|]
        (xs, ys) ||> Array.zip |> Array.sort |> Array.item 1 |> equal (1, "B")

    testCase "Array.truncate works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.; 5.|]
        xs |> Array.truncate 2
        |> Array.last
        |> equal 2.

        xs.Length |> equal 5 // Make sure there is no side effects

        // Array.truncate shouldn't throw an exception if there're not enough elements
        try xs |> Array.truncate 20 |> Array.length with _ -> -1
        |> equal 5

    testCase "Array.sortDescending works" <| fun () ->
        let xs = [|3; 4; 1; -3; 2; 10|]
        xs |> Array.sortDescending |> Array.take 3 |> Array.sum |> equal 17
        xs.[0] |> equal 3  // Make sure there is no side effects

        let ys = [|"a"; "c"; "B"; "d"|]
        ys |> Array.sortDescending |> Array.item 1 |> equal "c"

    testCase "Array.sortBy works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.|]
        let ys = xs |> Array.sortBy (fun x -> -x)
        ys.[0] + ys.[1]
        |> equal 7.

    testCase "Array.sortBy projects each element once, in order" <| fun () ->
        let projected = ResizeArray()
        [|3; 1; 2|] |> Array.sortBy (fun x -> projected.Add x; -x) |> equal [|3; 2; 1|]
        List.ofSeq projected |> equal [3; 1; 2]
        [|4|] |> Array.sortBy (fun x -> projected.Add x; x) |> equal [|4|]
        projected.Count |> equal 3

    testCase "Array.sortByDescending works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.|]
        let ys = xs |> Array.sortByDescending (fun x -> -x)
        ys.[0] + ys.[1]
        |> equal 3.

    testCase "Array.sortWith works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.|]
        let ys = xs |> Array.sortWith (fun x y -> int(x - y))
        ys.[0] + ys.[1]
        |> equal 3.

    testCase "Array.sortInPlace works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.; 10.|]
        Array.sortInPlace xs
        xs.[0] + xs.[1]
        |> equal 3.

    testCase "Array.sortInPlaceBy works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.; 10.|]
        Array.sortInPlaceBy (fun x -> -x) xs
        xs.[0] + xs.[1]
        |> equal 14.

    testCase "Array.sortInPlaceBy projects each element once, in order" <| fun () ->
        let projected = ResizeArray()
        let xs = [|3; 1; 2|]
        Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
        xs |> equal [|3; 2; 1|]
        List.ofSeq projected |> equal [3; 1; 2]

    testCase "Array.sortInPlaceBy sorts the array as it is after all projections" <| fun () ->
        let xs = [|30; 10; 20|]
        Array.sortInPlaceBy (fun x -> (if x = 20 then xs.[0] <- 99); x) xs
        xs |> equal [|10; 20; 99|]
        let ys = [|3; 1; 2|]
        let mutable i = 0
        Array.sortInPlaceBy (fun y -> ys.[i] <- y * 10; i <- i + 1; y) ys
        ys |> equal [|10; 20; 30|]

    testCase "Array.sortInPlaceBy works with larger arrays" <| fun () ->
        let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
        Array.sortInPlaceBy (fun x -> -x) xs
        xs |> equal (Array.init 1001 (fun i -> 1000 - i))
        let ys = Array.init 1001 (fun i -> string ((i * 7919) % 1001))
        Array.sortInPlaceBy (fun (y: string) -> y.Length, y) ys
        ys |> equal (Array.init 1001 string)

    testCase "Array.sortInPlaceBy projects each element once with larger arrays" <| fun () ->
        let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
        let input = Array.copy xs
        let projected = ResizeArray()
        Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
        projected.ToArray() |> equal input
        xs |> equal (Array.init 1001 (fun i -> 1000 - i))
        let ys = List.init 1001 (fun i -> (i * 7919) % 1001)
        let projectedList = ResizeArray()
        ys |> List.sortBy (fun y -> projectedList.Add y; y) |> equal (List.init 1001 id)
        List.ofSeq projectedList |> equal ys

    testCase "Array.sortInPlaceBy works with presorted runs" <| fun () ->
        let check (xs: int[]) =
            Array.sortInPlaceBy (fun x -> -x) xs
            xs |> equal (Array.init 1000 (fun i -> 999 - i))
        check (Array.init 1000 id)
        check (Array.init 1000 (fun i -> 999 - i))
        check (Array.init 1000 (fun i -> if i < 500 then i * 2 else 1999 - i * 2))
        check (Array.init 1000 (fun i -> i / 100 * 100 + 99 - i % 100))
        check (Array.init 1000 (fun i -> if i < 997 then i + 3 else i - 997))
        let ys = Array.init 1000 (fun i -> i % 3)
        Array.sortInPlaceBy (fun y -> -y) ys
        ys |> equal (Array.init 1000 (fun i -> if i < 333 then 2 elif i < 666 then 1 else 0))
        let zs = Array.create 1000 "a"
        Array.sortInPlaceBy (fun (z: string) -> z.Length) zs
        zs |> equal (Array.create 1000 "a")

    testCase "Array.sortInPlaceBy leaves the array untouched when the projection throws" <| fun () ->
        let xs = [|3; 1; 4; 2|]
        throwsAnyError (fun () -> Array.sortInPlaceBy (fun x -> (if x = 4 then failwith "boom"); x) xs)
        xs |> equal [|3; 1; 4; 2|]
        let ys = [|"c"; "a"; "d"; "b"|]
        throwsAnyError (fun () -> Array.sortInPlaceBy (fun y -> (if y = "d" then failwith "boom"); y) ys)
        ys |> equal [|"c"; "a"; "d"; "b"|]

    testCase "Array.sortInPlaceWith works" <| fun () ->
        let xs = [|3.; 4.; 1.; 2.; 10.|]
        Array.sortInPlaceWith (fun x y -> int(x - y)) xs
        xs.[0] + xs.[1]
        |> equal 3.

    testCase "Array.sum works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.sum
        |> equal 3.

    testCase "Array.sumBy works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.sumBy (fun x -> x * 2.)
        |> equal 6.

    testCase "Array.sum with non numeric types works" <| fun () ->
        let p1 = {x=1; y=10}
        let p2 = {x=2; y=20}
        [|p1; p2|] |> Array.sum |> equal {x=3;y=30}

    testCase "Array.sumBy with non numeric types works" <| fun () ->
        let p1 = {x=1; y=10}
        let p2 = {x=2; y=20}
        [|p1; p2|] |> Array.sumBy Point.Neg |> equal {x = -3; y = -30}

    testCase "Array.sumBy with numeric projection works" <| fun () ->
        let p1 = {x=1; y=10}
        let p2 = {x=2; y=20}
        [|p1; p2|] |> Array.sumBy (fun p -> p.y) |> equal 30

    testCase "Array.sum with non numeric types works II" <| fun () ->
        [|MyNumber 1; MyNumber 2; MyNumber 3|] |> Array.sum |> equal (MyNumber 6)

    testCase "Array.sumBy with non numeric types works II" <| fun () ->
        [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
        |> Array.sumBy (fun x -> x.MyNumber) |> equal (MyNumber 12)

    testCase "Array.toList works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = xs |> Array.toList
        ys.[0] + ys.[1]
        |> equal 3.

    testCase "Array.toSeq works" <| fun () ->
        let xs = [|1.; 2.|]
        let ys = xs |> Array.toSeq
        ys |> Seq.head
        |> equal 1.

    testCase "Array.tryFind works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.tryFind ((=) 1.)
        |> Option.isSome |> equal true
        xs |> Array.tryFind ((=) 3.)
        |> Option.isSome |> equal false

    testCase "Array.tryFindIndex works" <| fun () ->
        let xs = [|1.; 2.|]
        xs |> Array.tryFindIndex ((=) 2.)
        |> equal (Some 1)
        xs |> Array.tryFindIndex ((=) 3.)
        |> equal None

    testCase "Array.tryPick works" <| fun () ->
        let xs = [|1.; 2.|]
        let r = xs |> Array.tryPick (fun x ->
           match x with
           | 2. -> Some x
           | _ -> None)
        match r with
        | Some x -> x
        | None -> 0.
        |> equal 2.

    testCase "Array.unzip works" <| fun () ->
        let xs = [|1., 2.|]
        let ys, zs = xs |> Array.unzip
        ys.[0] + zs.[0]
        |> equal 3.

    testCase "Array.unzip3 works" <| fun () ->
        let xs = [|1., 2., 3.|]
        let ys, zs, ks = xs |> Array.unzip3
        ys.[0] + zs.[0] + ks.[0]
        |> equal 6.

    testCase "Array.zip works" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys = [|1.; 2.; 3.|]
        let zs = Array.zip xs ys
        let x, y = zs.[0]
        x + y |> equal 2.

    testCase "Array.zip3 works" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys = [|1.; 2.; 3.|]
        let zs = [|1.; 2.; 3.|]
        let ks = Array.zip3 xs ys zs
        let x, y, z = ks.[0]
        x + y + z |> equal 3.

    testCase "Array as IList indexer has same behaviour" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys = xs :> _ System.Collections.Generic.IList
        ys.[0] <- -3.
        ys.[0] + ys.[2]
        |> equal 0.

    testCase "Array as IList count has same behaviour" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys = xs :> _ System.Collections.Generic.IList
        ys.Count |> equal 3

    testCase "Array as IList Seq.length has same behaviour" <| fun () ->
        let xs = [|1.; 2.; 3.|]
        let ys = xs :> _ System.Collections.Generic.IList
        ys |> Seq.length |> equal 3

    testCase "Mapping with typed arrays doesn't coerce" <| fun () ->
        let data = [| 1 .. 12 |]
        let page size page data =
            data
            |> Array.skip ((page-1) * size)
            |> Array.take size
        let test1 =
            [| 1..4 |]
            |> Array.map (fun x -> page 3 x data)
        let test2 =
            [| 1..4 |]
            |> Seq.map (fun x -> page 3 x data)
            |> Array.ofSeq
        test1 |> Array.concat |> Array.sum |> equal 78
        test2 |> Array.concat |> Array.sum |> equal 78

    testCase "Array.item works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.item 2 xs |> equal 3.

    testCase "Array.tryItem works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.tryItem 3 xs |> equal (Some 4.)
        Array.tryItem 4 xs |> equal None
        Array.tryItem -1 xs |> equal None

    testCase "Array.head works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.head xs |> equal 1.

    testCase "Array.tryHead works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.tryHead xs |> equal (Some 1.)
        Array.tryHead [||] |> equal None

    testCase "Array.last works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        xs |> Array.last
        |> equal 4.

    testCase "Array.tryLast works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.tryLast xs |> equal (Some 4.)
        Array.tryLast [||] |> equal None

    testCase "Array.tail works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.|]
        Array.tail xs |> Array.length |> equal 3

    testCase "Array.groupBy returns valid array" <| fun () ->
        let xs = [|1; 2|]
        let actual = Array.groupBy (fun _ -> true) xs
        let actualKey, actualGroup = actual.[0]
        let worked = actualKey && actualGroup.[0] = 1 && actualGroup.[1] = 2
        worked |> equal true

    testCase "Array.groupBy does not run into undefined exception" <| fun () ->
        let ys = [| 1;2;3 |] |> Array.groupBy (fun x -> x = 2)
        ys |> equal [| (false, [| 1;3 |]); (true, [| 2 |]) |]

    testCase "Array.groupBy maintains order" <| fun () ->
        let xs = [| 0,5; 1,5; 2,5; 3,5; 0,6; 1,6; 2,6; 3,6 |]
        let mapped = xs |> Array.take 4 |> Array.map (fun (x,y) -> x, [|x,y; x,y+1|])
        let grouped = xs |> Array.groupBy fst
        grouped |> equal mapped

    testCase "Array.except works" <| fun () ->
        Array.except [|2|] [|1; 3; 2|] |> Array.last |> equal 3
        Array.except [|2|] [|2; 4; 6|] |> Array.head |> equal 4
        Array.except [|1|] [|1; 1; 1; 1|] |> Array.isEmpty |> equal true
        Array.except [|'t'; 'e'; 's'; 't'|] [|'t'; 'e'; 's'; 't'|] |> Array.isEmpty |> equal true
        Array.except [|'t'; 'e'; 's'; 't'|] [|'t'; 't'|] |> Array.isEmpty |> equal true
        Array.except [|(1, 2)|] [|(1, 2)|] |> Array.isEmpty |> equal true
        Array.except [|Map.empty |> (fun m -> m.Add(1, 2))|] [|Map.ofList [(1, 2)]|] |> Array.isEmpty |> equal true
        Array.except [|{ Bar= "test" }|] [|{ Bar = "test" }|] |> Array.isEmpty |> equal true


    testCase "Array iterators from range do rewind" <| fun () ->
        let xs = [|1..5|] |> Array.toSeq
        xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"
        xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"

    testCase "Array indexed works" <| fun () ->
        let xs = [|"a"; "b"; "c"|] |> Array.indexed
        xs.Length |> equal 3
        fst xs.[2] |> equal 2
        snd xs.[2] |> equal "c"

    testCase "Array.chunkBySize works" <| fun () ->
        [|1..8|] |> Array.chunkBySize 4 |> equal [| [|1..4|]; [|5..8|] |]
        [|1..10|] |> Array.chunkBySize 4 |> equal [| [|1..4|]; [|5..8|]; [|9..10|] |]

    testCase "Array.splitAt works" <| fun () ->
        let ar = [|1;2;3;4|]
        Array.splitAt 0 ar |> equal ([||], [|1;2;3;4|])
        Array.splitAt 3 ar |> equal ([|1;2;3|], [|4|])
        Array.splitAt 4 ar |> equal ([|1;2;3;4|], [||])

    testCase "Array.unfold works" <| fun () ->
        Array.unfold (fun s -> if s < 4 then Some(s * 2, s + 1) else None) 0 |> equal [|0; 2; 4; 6|]
        Array.unfold (fun s -> if s < 3 then Some(byte s, s + 1) else None) 0 |> equal [|0uy; 1uy; 2uy|]
        Array.unfold (fun (_: int) -> Option<string * int>.None) 0 |> equal [||]

    testCase "Arrays are independent from type of the elements" <| fun () ->
        let fromArrayToListAndBack a = a |> Array.toList |> List.toArray
        [|"a";"b"|] |> fromArrayToListAndBack |> equal [|"a";"b"|]
        [|1;2|] |> fromArrayToListAndBack |> equal [|1;2|]

    testCase "Arrays are independent from being binded to a name" <| fun () ->
        let intList = [1;2;3]
        intList |> List.toArray |> equal [|1;2;3|]
        [1;2;3] |> List.toArray |> equal [|1;2;3|]

    testCase "Functions on arrays should behave the same whether binded to a name or not" <| fun () ->
        // TODO: Fix inlined generic local functions in TypeScript
        let fromArrayToListAndBack (a: int[]) = a |> Array.toList |> List.toArray
        [|1;2|] |> Array.toList |> List.toArray  |> equal ([|1;2|] |> fromArrayToListAndBack)

    testCase "Array.skip works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.; 5.|]
        let ys = xs |> Array.skip 1
        ys |> Array.head
        |> equal 2.

    testCase "Array.skipWhile works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.; 5.|]
        xs |> Array.skipWhile (fun i -> i <= 3.)
        |> Array.head
        |> equal 4.

    testCase "Array.take works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.; 5.|]
        xs |> Array.take 2
        |> Array.last
        |> equal 2.
        // Array.take should throw an exception if there're not enough elements
        try xs |> Array.take 20 |> Array.length with _ -> -1
        |> equal -1

    testCase "Array.takeWhile works" <| fun () ->
        let xs = [|1.; 2.; 3.; 4.; 5.|]
        xs |> Array.takeWhile (fun i -> i < 3.)
        |> Array.last
        |> equal 2.

    testCase "Array.windowed works" <| fun () -> // See #1716
        let nums = [| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]
        Array.windowed 3 nums |> equal [|[|1.0; 1.5; 2.0|]; [|1.5; 2.0; 1.5|]; [|2.0; 1.5; 1.0|]; [|1.5; 1.0; 1.5|]|]
        Array.windowed 5 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0 |]; [| 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
        Array.windowed 6 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
        Array.windowed 7 nums |> Array.isEmpty |> equal true

    testCase "Array.allPairs works" <| fun () ->
        let xs = [|1;2;3;4|]
        let ys = [|'a';'b';'c';'d';'e';'f'|]
        Array.allPairs xs ys
        |> equal
            [|(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
              (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
              (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
              (4, 'd'); (4, 'e'); (4, 'f')|]

    testCase "Casting to System.Array works" <| fun () ->
        let xs = [|1;2;3;4|] :> System.Array // Numeric array
        let ys = [|'a';'b';'c';'d';'e';'f'|] :> System.Array
        [ for i in xs do for j in ys do yield (unbox i, unbox j) ]
        |> equal
            [ (1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
              (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
              (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
              (4, 'd'); (4, 'e'); (4, 'f') ]

    testCase "Testing against System.Array works" <| fun () ->
        let xs = box [|1;2;3;4|]
        let ys = box [|'a';'b';'c';'d';'e';'f'|]
        let zs = box [1;2;3;4]
        xs :? System.Array |> equal true
        ys :? System.Array |> equal true
        zs :? System.Array |> equal false

    testCase "System.Array.Copy works with numeric arrays" <| fun () ->
        let source = [| 99 |]
        let destination = [| 1; 2; 3 |]
        System.Array.Copy(source, 0, destination, 0, 1)
        equal [| 99; 2; 3 |] destination

    testCase "System.Array.Copy works with non-numeric arrays" <| fun () ->
        let source = [| "xy"; "xx"; "xyz" |]
        let destination = [| "a"; "b"; "c" |]
        System.Array.Copy(source, 1, destination, 1, 2)
        equal [| "a"; "xx"; "xyz" |] destination

    testCase "System.Array.Copy works with Int64 indexes and length" <| fun () ->
        let source = [| "xy"; "xx"; "xyz" |]
        let destination = [| "a"; "b"; "c"; "d" |]
        System.Array.Copy(source, destination, 3L)
        equal [| "xy"; "xx"; "xyz"; "d" |] destination
        System.Array.Copy(source, 1L, destination, 2L, 2L)
        equal [| "xy"; "xx"; "xx"; "xyz" |] destination

    testCase "Array.splitInto works" <| fun () ->
        [|1..10|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..7|]; [|8..10|] |]
        [|1..11|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..11|] |]
        [|1..12|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..12|] |]
        [|1..5|] |> Array.splitInto 4 |> equal [| [|1..2|]; [|3|]; [|4|]; [|5|] |]
        [|1..4|] |> Array.splitInto 20 |> equal [| [|1|]; [|2|]; [|3|]; [|4|] |]

    testCase "Array.exactlyOne works" <| fun () ->
            [|1.|] |> Array.exactlyOne |> equal 1.
            (try Array.exactlyOne [|1.;2.|] |> ignore; false with | _ -> true) |> equal true
            (try Array.exactlyOne [||] |> ignore; false with | _ -> true) |> equal true

    testCase "Array.tryExactlyOne works" <| fun () ->
            [|1.|] |> Array.tryExactlyOne |> equal (Some 1.)
            [|1.;2.|] |> Array.tryExactlyOne |> equal None
            [||] |> Array.tryExactlyOne |> equal None

    testCase "Array.pairwise works" <| fun () ->
        Array.pairwise<int> [||] |> equal [||]
        Array.pairwise [|1|] |> equal [||]
        Array.pairwise [|1; 2|] |> equal [|(1, 2)|]
        let xs = [|1; 2; 3; 4|]
        let xs2 = xs |> Array.pairwise
        equal [|(1, 2); (2, 3); (3, 4)|] xs2
        xs2 |> Array.map (fun (x, y) -> sprintf "%i%i" x y)
        |> String.concat ""
        |> equal "122334"

    testCase "Array.transpose works" <| fun () ->
        // integer array
        Array.transpose (seq [[|1..3|]; [|4..6|]])
        |> equal [|[|1;4|]; [|2;5|]; [|3;6|]|]
        Array.transpose [|[|1..3|]|]
        |> equal [|[|1|]; [|2|]; [|3|]|]
        Array.transpose [|[|1|]; [|2|]|]
        |> equal [|[|1..2|]|]
        // string array
        Array.transpose (seq [[|"a";"b";"c"|]; [|"d";"e";"f"|]])
        |> equal [|[|"a";"d"|]; [|"b";"e"|]; [|"c";"f"|]|]
        // empty array
        Array.transpose [| |]
        |> equal [| |]
        // array of empty arrays - m x 0 array transposes to 0 x m (i.e. empty)
        Array.transpose [| [||] |]
        |> equal [| |]
        Array.transpose [| [||]; [||] |]
        |> equal [| |]
        // jagged arrays
        throwsAnyError (fun () -> Array.transpose [| [|1; 2|]; [|3|] |])
        throwsAnyError (fun () -> Array.transpose [| [|1|]; [|2; 3|] |])

    testCase "Array.udpateAt works" <| fun () ->
        // integer list
        equal [|0; 2; 3; 4; 5|] (Array.updateAt 0 0 [|1..5|])
        equal [|1; 2; 0; 4; 5|] (Array.updateAt 2 0 [|1..5|])
        equal [|1; 2; 3; 4; 0|] (Array.updateAt 4 0 [|1..5|])

        //string list
        equal [|"0"; "2"; "3"; "4"; "5"|] (Array.updateAt 0 "0" [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "0"; "4"; "5"|] (Array.updateAt 2 "0" [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "3"; "4"; "0"|] (Array.updateAt 4 "0" [|"1"; "2"; "3"; "4"; "5"|])

        // empty list & out of bounds
        throwsAnyError (fun () -> Array.updateAt 0 0 [||] |> ignore)
        throwsAnyError (fun () -> Array.updateAt -1 0 [|1|] |> ignore)
        throwsAnyError (fun () -> Array.updateAt 2 0 [|1|] |> ignore)

    testCase "Array.insertAt works" <| fun () ->
        // integer list
        equal [|0; 1; 2; 3; 4; 5|] (Array.insertAt 0 0 [|1..5|])
        equal [|1; 2; 0; 3; 4; 5|] (Array.insertAt 2 0 [|1..5|])
        equal [|1; 2; 3; 4; 0; 5|] (Array.insertAt 4 0 [|1..5|])

        //string list
        equal [|"0"; "1"; "2"; "3"; "4"; "5"|] (Array.insertAt 0 "0" [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "0"; "3"; "4"; "5"|] (Array.insertAt 2 "0" [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "3"; "4"; "0"; "5"|] (Array.insertAt 4 "0" [|"1"; "2"; "3"; "4"; "5"|])

        // empty list & out of bounds
        equal [|0|] (Array.insertAt 0 0 [||])
        throwsAnyError (fun () -> Array.insertAt -1 0 [|1|] |> ignore)
        throwsAnyError (fun () -> Array.insertAt 2 0 [|1|] |> ignore)

    testCase "Array.insertManyAt works" <| fun () ->
        // integer list
        equal [|0; 0; 1; 2; 3; 4; 5|] (Array.insertManyAt 0 [0; 0] [|1..5|])
        equal [|1; 2; 0; 0; 3; 4; 5|] (Array.insertManyAt 2 [0; 0] [|1..5|])
        equal [|1; 2; 3; 4; 0; 0; 5|] (Array.insertManyAt 4 [0; 0] [|1..5|])

        //string list
        equal [|"0"; "0"; "1"; "2"; "3"; "4"; "5"|] (Array.insertManyAt 0 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "0"; "0"; "3"; "4"; "5"|] (Array.insertManyAt 2 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "3"; "4"; "0"; "0"; "5"|] (Array.insertManyAt 4 ["0"; "0"] [|"1"; "2"; "3"; "4"; "5"|])

        // empty list & out of bounds
        equal [|0; 0|] (Array.insertManyAt 0 [0; 0] [||])
        throwsAnyError (fun () -> Array.insertManyAt -1 [0; 0] [|1|] |> ignore)
        throwsAnyError (fun () -> Array.insertManyAt 2 [0; 0] [|1|] |> ignore)

    testCase "Array.removeAt works" <| fun () ->
        // integer list
        equal [|2; 3; 4; 5|] (Array.removeAt 0 [|1..5|])
        equal [|1; 2; 4; 5|] (Array.removeAt 2 [|1..5|])
        equal [|1; 2; 3; 4|] (Array.removeAt 4 [|1..5|])

        //string list
        equal [|"2"; "3"; "4"; "5"|] (Array.removeAt 0 [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "4"; "5"|] (Array.removeAt 2 [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "3"; "4"|] (Array.removeAt 4 [|"1"; "2"; "3"; "4"; "5"|])

        // empty list & out of bounds
        throwsAnyError (fun () -> Array.removeAt 0 [||] |> ignore)
        throwsAnyError (fun () -> Array.removeAt -1 [|1|] |> ignore)
        throwsAnyError (fun () -> Array.removeAt 2 [|1|] |> ignore)

    testCase "Array.removeManyAt works" <| fun () ->
        // integer list
        equal [|3; 4; 5|] (Array.removeManyAt 0 2 [|1..5|])
        equal [|1; 2; 5|] (Array.removeManyAt 2 2 [|1..5|])
        equal [|1; 2; 3|] (Array.removeManyAt 3 2 [|1..5|])

        //string list
        equal [|"3"; "4"; "5"|] (Array.removeManyAt 0 2 [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "5"|] (Array.removeManyAt 2 2 [|"1"; "2"; "3"; "4"; "5"|])
        equal [|"1"; "2"; "3"|] (Array.removeManyAt 3 2 [|"1"; "2"; "3"; "4"; "5"|])

        // empty list & out of bounds
        throwsAnyError (fun () -> Array.removeManyAt 0 2 [||] |> ignore)
        throwsAnyError (fun () -> Array.removeManyAt -1 2 [|1|] |> ignore)
        throwsAnyError (fun () -> Array.removeManyAt 2 2 [|1|] |> ignore)

    testCase "Array.removeManyAt works with a negative count like FSharp.Core" <| fun () ->
        Array.removeManyAt 1 -1 [|1; 2; 3|] |> equal [|1; 1; 2; 3|]
        Array.removeManyAt 3 -1 [|1; 2; 3|] |> equal [|1; 2; 3; 3|]
        Array.removeManyAt 2 -2 [|1; 2; 3|] |> equal [|1; 2; 1; 2; 3|]
        Array.removeManyAt 1 -1 [|"a"; "b"; "c"|] |> equal [|"a"; "a"; "b"; "c"|]
        raisedExceptionType (fun () -> Array.removeManyAt 0 -1 [|1; 2; 3|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.removeManyAt 1 -5 [|1; 2; 3|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.removeManyAt 4 -1 [|1; 2; 3|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 4 0 [|1; 2; 3|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 2 2 [|1; 2; 3|]) |> equal "ArgumentException"
        Array.removeManyAt 3 0 [|1; 2; 3|] |> equal [|1; 2; 3|]
        Array.removeManyAt 0 3 [|1; 2; 3|] |> equal [||]

    testCase "Array.randomShuffle works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let shuffled = Array.randomShuffle xs
        Array.sort shuffled |> equal xs
        Array.length shuffled |> equal 5

    testCase "Array.randomShuffleWith works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let rng = System.Random(42)
        let shuffled = Array.randomShuffleWith rng xs
        Array.sort shuffled |> equal xs
        Array.length shuffled |> equal 5

    testCase "Array.randomShuffleBy works" <| fun () ->
        let shuffled = Array.randomShuffleBy (fun () -> 0.0) [|1; 2; 3; 4; 5|]
        Array.sort shuffled |> equal [|1; 2; 3; 4; 5|]
        throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> 1.0) [|1; 2|] |> ignore)
        throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> -0.1) [|1; 2|] |> ignore)

    testCase "Array.randomShuffleInPlace works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        Array.randomShuffleInPlace xs
        Array.sort xs |> equal [|1; 2; 3; 4; 5|]

    testCase "Array.randomShuffleInPlaceWith works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let rng = System.Random(42)
        Array.randomShuffleInPlaceWith rng xs
        Array.sort xs |> equal [|1; 2; 3; 4; 5|]

    testCase "Array.randomShuffleInPlaceBy works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        Array.randomShuffleInPlaceBy (fun () -> 0.0) xs
        Array.sort xs |> equal [|1; 2; 3; 4; 5|]
        throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> 1.0) [|1; 2|])
        throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> -0.1) [|1; 2|])

    testCase "Array.randomChoice works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let x = Array.randomChoice xs
        Array.contains x xs |> equal true
        throwsAnyError (fun () -> Array.randomChoice<int> [||] |> ignore)

    testCase "Array.randomChoiceWith works" <| fun () ->
        let xs = [|10; 20; 30|]
        let rng = System.Random(42)
        let x = Array.randomChoiceWith rng xs
        Array.contains x xs |> equal true

    testCase "Array.randomChoiceBy works" <| fun () ->
        let x = Array.randomChoiceBy (fun () -> 0.0) [|42; 99; 7|]
        x |> equal 42
        throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 1.0) [|1|] |> ignore)
        throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 0.5) [||] |> ignore)

    testCase "Array.randomChoices works" <| fun () ->
        let xs = [|1; 2; 3|]
        let choices = Array.randomChoices 5 xs
        Array.length choices |> equal 5
        choices |> Array.forall (fun x -> Array.contains x xs) |> equal true
        Array.randomChoices 0 xs |> equal [||]
        throwsAnyError (fun () -> Array.randomChoices -1 xs |> ignore)
        throwsAnyError (fun () -> Array.randomChoices 1 [||] |> ignore)

    testCase "Array.randomChoicesWith works" <| fun () ->
        let xs = [|10; 20; 30|]
        let rng = System.Random(42)
        let choices = Array.randomChoicesWith rng 4 xs
        Array.length choices |> equal 4
        choices |> Array.forall (fun x -> Array.contains x xs) |> equal true

    testCase "Array.randomChoicesBy works" <| fun () ->
        let choices = Array.randomChoicesBy (fun () -> 0.5) 3 [|10; 20; 30|]
        Array.length choices |> equal 3
        choices |> Array.forall (fun x -> x = 20) |> equal true

    testCase "Array.randomSample works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let sample = Array.randomSample 3 xs
        Array.length sample |> equal 3
        sample |> Array.forall (fun x -> Array.contains x xs) |> equal true
        Array.distinct sample |> Array.length |> equal 3
        Array.randomSample 0 xs |> equal [||]
        Array.randomSample 5 xs |> Array.sort |> equal xs
        throwsAnyError (fun () -> Array.randomSample -1 xs |> ignore)
        throwsAnyError (fun () -> Array.randomSample 6 xs |> ignore)
        throwsAnyError (fun () -> Array.randomSample 1 [||] |> ignore)

    testCase "Array.randomSampleWith works" <| fun () ->
        let xs = [|1; 2; 3; 4; 5|]
        let rng = System.Random(42)
        let sample = Array.randomSampleWith rng 3 xs
        Array.length sample |> equal 3
        sample |> Array.forall (fun x -> Array.contains x xs) |> equal true
        Array.distinct sample |> Array.length |> equal 3

    testCase "Array.randomSampleBy works" <| fun () ->
        let sample = Array.randomSampleBy (fun () -> 0.0) 3 [|1; 2; 3; 4; 5|]
        Array.length sample |> equal 3
        Array.distinct sample |> Array.length |> equal 3
        throwsAnyError (fun () -> Array.randomSampleBy (fun () -> 1.0) 1 [|1; 2|] |> ignore)
        throwsAnyError (fun () -> Array.randomSampleBy (fun () -> -0.1) 1 [|1; 2|] |> ignore)

    testCase "Array.randomShuffleWith gives .NET's results for the same seed" <| fun () ->
        let rng = System.Random(42)
        Array.randomShuffleWith rng [|0 .. 4|] |> equal [|3; 1; 2; 4; 0|]
        rng.Next() |> equal 361709742
        let rng = System.Random(12345)
        Array.randomShuffleWith rng [|0 .. 9|] |> equal [|0; 1; 8; 6; 2; 9; 3; 5; 4; 7|]
        rng.Next() |> equal 1086637143
        let rng = System.Random(42)
        let xs = [|0 .. 9|]
        Array.randomShuffleInPlaceWith rng xs
        xs |> equal [|6; 2; 3; 0; 5; 1; 8; 4; 7; 9|]
        rng.Next() |> equal 1634773126

    testCase "Array.randomShuffleBy gives .NET's results" <| fun () ->
        Array.randomShuffleBy (fun () -> 0.0) [|0 .. 4|] |> equal [|0; 1; 2; 3; 4|]
        Array.randomShuffleBy (fun () -> 0.999) [|0 .. 4|] |> equal [|4; 0; 1; 2; 3|]
        let xs = [|0 .. 4|]
        Array.randomShuffleInPlaceBy (fun () -> 0.999) xs
        xs |> equal [|4; 0; 1; 2; 3|]

    testCase "Array.randomSampleWith gives .NET's results for the same seed" <| fun () ->
        let rng = System.Random(42)
        Array.randomSampleWith rng 3 [|0 .. 4|] |> equal [|3; 0; 4|]
        rng.Next() |> equal 1122627734
        let rng = System.Random(12345)
        Array.randomSampleWith rng 10 [|0 .. 29|] |> equal [|2; 29; 21; 13; 20; 25; 3; 16; 5; 10|]
        rng.Next() |> equal 494509053
        let rng = System.Random(42)
        Array.randomSampleWith rng 10 [|0 .. 99|] |> equal [|66; 14; 12; 52; 16; 26; 72; 51; 17; 76|]
        rng.Next() |> equal 503774878
        // Draws again on a repeated index
        let rng = System.Random(7)
        Array.randomSampleWith rng 5 [|0 .. 21|] |> equal [|8; 19; 14; 1; 0|]
        rng.Next() |> equal 2048632168

    testCase "Array.randomSampleBy gives .NET's results" <| fun () ->
        Array.randomSampleBy (fun () -> 0.0) 3 [|0 .. 4|] |> equal [|0; 4; 3|]
        Array.randomSampleBy (fun () -> 0.999) 3 [|0 .. 4|] |> equal [|4; 3; 2|]

    testCase "Array.randomChoicesWith gives .NET's results for the same seed" <| fun () ->
        let rng = System.Random(42)
        Array.randomChoicesWith rng 4 [|0 .. 9|] |> equal [|6; 1; 1; 5|]
        rng.Next() |> equal 361709742

    testCase "Array random functions give FSharp.Core's error messages" <| fun () ->
        let nanMessage = "The index is outside the legal range.\nrandomizer returned NaN, should be in range [0.0, 1.0). (Parameter 'randomizer')"
        throwsError nanMessage (fun () -> Array.randomShuffleBy (fun () -> nan) [|1; 2|])
        throwsError nanMessage (fun () -> Array.randomShuffleInPlaceBy (fun () -> nan) [|1; 2|])
        throwsError nanMessage (fun () -> Array.randomChoiceBy (fun () -> nan) [|1; 2|])
        throwsError nanMessage (fun () -> Array.randomChoicesBy (fun () -> nan) 2 [|1; 2|])
        throwsError nanMessage (fun () -> Array.randomSampleBy (fun () -> nan) 1 [|1; 2|])
        raisedExceptionType (fun () -> Array.randomSampleBy (fun () -> nan) 1 [|1; 2|]) |> equal "ArgumentOutOfRangeException"
        throwsError "The index is outside the legal range.\nrandomizer returned 1, should be in range [0.0, 1.0). (Parameter 'randomizer')" (fun () -> Array.randomChoiceBy (fun () -> 1.0) [|1; 2|])
        throwsError "The input array was empty. (Parameter 'source')" (fun () -> Array.randomChoiceWith (System.Random(1)) ([||]: int[]))
        throwsError "The input sequence was empty. (Parameter 'source')" (fun () -> Array.randomSampleWith (System.Random(1)) 1 ([||]: int[]))
        throwsError "The input must be non-negative.\ncount = -1 (Parameter 'count')" (fun () -> Array.randomChoicesWith (System.Random(1)) -1 [|1|])
        throwsError "The input must be non-negative.\ncount = -1 (Parameter 'count')" (fun () -> Array.randomSampleBy (fun () -> 0.0) -1 [|1|])

    testCase "Array.compareWith works" <| fun () -> // See #2961
        let a = [|1;3|]
        let b = [|1;2;3|]
        // compares lengths first, then elements
        let c1 = a < b
        let c2 = compare a b
        // should compare elements first, then lengths
        let c3 = Array.compareWith compare a b
        equal c1 true
        equal c2 -1
        equal c3 1

    testCase "System.Array.Resize works" <| fun () ->
        let mutable xs = [|1; 2; 3; 4; 5|]
        System.Array.Resize(&xs, 3)
        xs |> equal [|1; 2; 3|]
        System.Array.Resize(&xs, 7)
        xs |> equal [|1; 2; 3; 0; 0; 0; 0|]
        System.Array.Resize(&xs, 0)
        xs |> equal [||]
        xs <- null
        System.Array.Resize(&xs, 3)
        xs |> equal [|0; 0; 0|]
        xs <- null
        System.Array.Resize(&xs, 0)
        xs |> equal [||]

    testCase "System.Array.Resize raises ArgumentOutOfRangeException for a negative size" <| fun () ->
        let mutable xs = [|1; 2; 3|]
        raisedExceptionType (fun () -> System.Array.Resize(&xs, -1)) |> equal "ArgumentOutOfRangeException"
        xs |> equal [|1; 2; 3|]

    testCase "Array IReadOnlyCollection.Count works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |]
        let coll = xs :> IReadOnlyCollection<_>
        coll.Count |> equal 3

    testCase "Array ICollection.IsReadOnly works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |]
        let coll = xs :> ICollection<_>
#if FABLE_COMPILER_JAVASCRIPT || FABLE_COMPILER_TYPESCRIPT
        coll.IsReadOnly |> equal false // Arrays are the same as ResizeArrays
#else
        coll.IsReadOnly |> equal true
#endif

    testCase "Array ICollection.Count works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |]
        let coll = xs :> ICollection<_>
        coll.Count |> equal 3

    testCase "Array ICollection.Contains works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |]
        let coll = xs :> ICollection<_>
        coll.Contains(("B", 3)) |> equal false
        coll.Contains(("D", 3)) |> equal false
        coll.Contains(("B", 2)) |> equal true

    testCase "Array ICollection.CopyTo works" <| fun _ ->
        let xs = [| ("A", 1); ("B", 2); ("C", 3) |]
        let coll = xs :> ICollection<_>
        let ys = [| ("D", 4); ("E", 5); ("F", 6) |]
        coll.CopyTo(ys, 0)
        ys = xs |> equal true

    testCase "Array IReadOnlyCollection.Count with typed arrays works" <| fun _ ->
        let xs = [| 1; 2; 3 |]
        let coll = xs :> IReadOnlyCollection<_>
        coll.Count |> equal 3

    testCase "Array ICollection.IsReadOnly with typed arrays works" <| fun _ ->
        let xs = [| 1; 2; 3 |]
        let coll = xs :> ICollection<_>
#if FABLE_COMPILER_JAVASCRIPT || FABLE_COMPILER_TYPESCRIPT
        coll.IsReadOnly |> equal false // Arrays are the same as ResizeArrays
#else
        coll.IsReadOnly |> equal true
#endif

    testCase "Array ICollection.Count with typed arrays works" <| fun _ ->
        let xs = [| 1; 2; 3 |]
        let coll = xs :> ICollection<_>
        coll.Count |> equal 3

    testCase "Array ICollection.Contains with typed arrays works" <| fun _ ->
        let xs = [| 1; 2; 3 |]
        let coll = xs :> ICollection<_>
        coll.Contains(4) |> equal false
        coll.Contains(2) |> equal true

    testCase "Array ICollection.CopyTo with typed arrays works" <| fun _ ->
        let xs = [| 1; 2; 3 |]
        let coll = xs :> ICollection<_>
        let ys = [| 4; 5; 6 |]
        coll.CopyTo(ys, 0)
        ys = xs |> equal true

    testCase "IReadOnlyList indexer works" <| fun () ->
        let xs = [| "a"; "b"; "c" |]
        readOnlyListItem xs 2 |> equal "c"
        readOnlyListItem (ResizeArray xs) 2 |> equal "c"
        readOnlyListItem (List.ofArray xs) 2 |> equal "c"
        readOnlyListItem (ReadOnlyListWrapper xs) 0 |> equal "c"
        readOnlyListFirstLength [| "abc" |] |> equal 3

    testCase "IReadOnlyList indexer throws when out of range" <| fun () ->
        let xs = [| "a"; "b"; "c" |]
        raisedExceptionType (fun () -> readOnlyListItem xs 3) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> readOnlyListItem xs -1) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> readOnlyListItem [ "a" ] 1) |> equal "ArgumentException"
        throwsError "Index was out of range. Must be non-negative and less than the size of the collection. (Parameter 'index')" (fun () -> readOnlyListItem xs 3)
        throwsError "The index was outside the range of elements in the list. (Parameter 'n')" (fun () -> readOnlyListItem [ "a" ] 1)

    testCase "Array functions raise ArgumentException on empty arrays" <| fun () ->
        let xs: int[] = [||]
        let ys: string[] = [||]
        raisedExceptionType (fun () -> Array.reduce (+) xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.reduce (+) ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.reduceBack (+) xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.reduceBack (+) ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.Parallel.reduce (+) xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.min xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.max ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.minBy id xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.maxBy id ys) |> equal "ArgumentException"

    testCase "Array functions raise FSharp.Core's exception types for out of range counts" <| fun () ->
        raisedExceptionType (fun () -> Array.take 5 [|1|]) |> equal "InvalidOperationException"
        raisedExceptionType (fun () -> Array.take -1 [|1|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.skip 5 [|1|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.splitAt 5 [|1|]) |> equal "InvalidOperationException"
        raisedExceptionType (fun () -> Array.splitAt -1 [|1|]) |> equal "ArgumentException"

    testCase "Array functions raise ArgumentException for arrays of different lengths" <| fun () ->
        let xs = [|1|]
        let ys = [|1; 2|]
        raisedExceptionType (fun () -> Array.zip xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.zip3 xs ys xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.map2 (+) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.mapi2 (fun i x y -> i + x + y) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.map3 (fun x y z -> x + y + z) xs ys xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.iter2 (fun _ _ -> ()) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.iteri2 (fun _ _ _ -> ()) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.fold2 (fun acc x y -> acc + x + y) 0 xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.foldBack2 (fun x y acc -> x + y + acc) xs ys 0) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.forall2 (fun x y -> x = y) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.exists2 (fun x y -> x = y) xs ys) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.transpose [| xs; ys |]) |> equal "ArgumentException"

    testCase "Array functions raise KeyNotFoundException when nothing satisfies the predicate" <| fun () ->
        let xs = [|1; 2|]
        raisedExceptionType (fun () -> Array.find (fun x -> x > 2) xs) |> equal "KeyNotFoundException"
        raisedExceptionType (fun () -> Array.findBack (fun x -> x > 2) xs) |> equal "KeyNotFoundException"
        raisedExceptionType (fun () -> Array.findIndex (fun x -> x > 2) xs) |> equal "KeyNotFoundException"
        raisedExceptionType (fun () -> Array.findIndexBack (fun x -> x > 2) xs) |> equal "KeyNotFoundException"
        raisedExceptionType (fun () -> Array.pick (fun x -> if x > 2 then Some x else None) xs) |> equal "KeyNotFoundException"

    testCase "Array functions raise FSharp.Core's exception types for invalid arguments" <| fun () ->
        raisedExceptionType (fun () -> Array.windowed 0 [|1|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.permute (fun i -> i + 1) [|1; 2|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.permute (fun _ -> 0) [|1; 2|]) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.randomShuffleInPlaceBy (fun () -> 1.0) [|1; 2|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.randomShuffleBy (fun () -> 1.0) [|1; 2|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.randomChoiceBy (fun () -> 1.0) [|1; 2|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.randomChoicesBy (fun () -> 1.0) 2 [|1; 2|]) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.randomSampleBy (fun () -> -0.1) 1 [|1; 2|]) |> equal "ArgumentOutOfRangeException"

    testCase "hash, equality and comparison work with a null array" <| fun () ->
        let mutable xs: int[] = null
        let mutable ys: string[] = null
        hash xs |> equal 0
        hash ys |> equal 0
        hash (xs, 1) |> equal (hash (xs, 1))
        xs = [| 1 |] |> equal false
        [| 1 |] = xs |> equal false
        xs = null |> equal true
        compare xs [| 1 |] |> equal -1
        compare [| 1 |] xs |> equal 1
        compare xs [||] |> equal -1
        compare ys ys |> equal 0

    testCase "Array functions raise ArgumentNullException for a null array" <| fun () ->
        let mutable xs: int[] = null
        let mutable ys: string[] = null
        let zs = [| 1; 2; 3 |]
        raisedExceptionType (fun () -> Array.fill xs 0 1 5) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.fill ys -1 0 "a") |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.blit xs 0 zs 0 1) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.blit zs 0 xs 0 1) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.blit xs -1 zs 0 1) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, 0, zs, 0, 1)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> System.Array.Copy(zs, 0, xs, 0, 1)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, zs, 1)) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.sortInPlace xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.sortInPlace ys) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.sortInPlaceBy id xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> xs.[0..1] <- [| 1; 2 |]) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> zs.[0..1] <- xs) |> equal "ArgumentNullException"
        zs.[2..1] <- xs
        raisedExceptionType (fun () -> Array.removeAt 0 xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.removeManyAt 0 1 xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.insertAt 0 1 xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.insertManyAt 0 [ 1 ] xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.updateAt 0 1 xs) |> equal "ArgumentNullException"
        raisedExceptionType (fun () -> Array.sub xs 0 1) |> equal "ArgumentNullException"
        throwsError "Value cannot be null. (Parameter 'target')" (fun () -> Array.fill xs 0 1 5)
        throwsError "Value cannot be null. (Parameter 'sourceArray')" (fun () -> Array.blit xs 0 zs 0 1)
        throwsError "Value cannot be null. (Parameter 'destinationArray')" (fun () -> Array.blit zs 0 xs 0 1)
        throwsError "Value cannot be null. (Parameter 'array')" (fun () -> Array.sortInPlace xs)
        throwsError "Value cannot be null. (Parameter 'source')" (fun () -> Array.removeAt 0 xs)
        zs |> equal [| 1; 2; 3 |]

    testCase "Array.sub raises FSharp.Core's exception types for out of range arguments" <| fun () ->
        let xs = [|1; 2; 3|]
        raisedExceptionType (fun () -> Array.sub xs -1 2) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.sub xs 1 -1) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.sub xs 2 5) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.sub xs 4 0) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.sub [|"a"; "b"; "c"|] 3 1) |> equal "ArgumentOutOfRangeException"
        Array.sub xs 3 0 |> equal [||]

    testCase "Array.fill raises FSharp.Core's exception types for out of range arguments" <| fun () ->
        let xs = [|1; 2; 3|]
        raisedExceptionType (fun () -> Array.fill xs -1 2 0) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.fill xs 0 -1 0) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.fill xs 3 1 0) |> equal "IndexOutOfRangeException"
        raisedExceptionType (fun () -> Array.fill [|"a"; "b"; "c"|] 2 5 "z") |> equal "IndexOutOfRangeException"
        xs |> equal [|1; 2; 3|]
        Array.fill xs 4 0 0
        xs |> equal [|1; 2; 3|]

    testCase "Array.blit raises System.Array.Copy's exception types for out of range arguments" <| fun () ->
        let xs = [|1; 2; 3|]
        let ys: int[] = Array.zeroCreate 5
        raisedExceptionType (fun () -> Array.blit xs 0 ys 0 -1) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit xs -1 ys 0 2) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit xs 0 ys -1 2) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit xs 2 ys 0 2) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.blit xs 0 ys 4 2) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.blit xs 4 ys 0 0) |> equal "ArgumentException"
        ys |> equal [|0; 0; 0; 0; 0|]
        let zs = [|"a"; "b"; "c"|]
        let ws = Array.create 5 "_"
        raisedExceptionType (fun () -> Array.blit zs 0 ws 0 -1) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit zs -1 ws 0 2) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit zs 0 ws -1 2) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> Array.blit zs 2 ws 0 2) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.blit zs 0 ws 4 2) |> equal "ArgumentException"
        ws |> equal [|"_"; "_"; "_"; "_"; "_"|]
        Array.blit zs 3 ws 5 0
        Array.blit zs 1 ws 3 2
        ws |> equal [|"_"; "_"; "_"; "b"; "c"|]

    testCase "System.Array.Copy raises .NET's exception types for out of range arguments" <| fun () ->
        let xs = [|1; 2; 3|]
        let ys: int[] = Array.zeroCreate 5
        raisedExceptionType (fun () -> System.Array.Copy(xs, 0, ys, 0, -1)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, -1, ys, 0, 2)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, 0, ys, -1, 2)) |> equal "ArgumentOutOfRangeException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, 2, ys, 0, 2)) |> equal "ArgumentException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, 0, ys, 4, 2)) |> equal "ArgumentException"
        raisedExceptionType (fun () -> System.Array.Copy(xs, ys, 4)) |> equal "ArgumentException"
        raisedExceptionType (fun () -> System.Array.Copy([|"a"; "b"|], [|"c"|], 2)) |> equal "ArgumentException"
        ys |> equal [|0; 0; 0; 0; 0|]

    testCase "Array.removeManyAt raises ArgumentException only when FSharp.Core does" <| fun () ->
        let xs = [|1; 2; 3|]
        let empty: int[] = [||]
        raisedExceptionType (fun () -> Array.removeManyAt -1 0 xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt -1 1 xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 1 3 xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 3 1 xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 4 0 xs) |> equal "ArgumentException"
        raisedExceptionType (fun () -> Array.removeManyAt 0 1 empty) |> equal "ArgumentException"
        Array.removeManyAt 0 0 xs |> equal [|1; 2; 3|]
        Array.removeManyAt 1 0 xs |> equal [|1; 2; 3|]
        Array.removeManyAt 3 0 xs |> equal [|1; 2; 3|]
        Array.removeManyAt 0 0 empty |> equal [||]
        Array.removeManyAt 1 2 xs |> equal [|1|]
        Array.removeManyAt 0 2 [|"a"; "b"; "c"|] |> equal [|"c"|]

    testCase "Array folds visit numeric arrays in order" <| fun () ->
        let xs = [|5; -3; 9|]
        Array.fold (fun acc x -> acc + string x) "" xs |> equal "5-39"
        Array.foldBack (fun x acc -> acc + string x) xs "" |> equal "9-35"
        Array.reduce (fun a b -> a * 2 - b) xs |> equal 17
        Array.fold (fun acc x -> acc - x) 0L [|1L; 2L|] |> equal -3L
        Array.foldBack (fun x acc -> acc + string x) [|1.5; 2.5|] "" |> equal "2.51.5"
        let visited = ResizeArray()
        xs |> Array.iter visited.Add
        visited.ToArray() |> equal xs

    testCase "Array predicates stop at the first match on numeric arrays" <| fun () ->
        let xs = [|5; -3; 9; 0; -3|]
        let calls = ref 0
        let isNegative x =
            calls.Value <- calls.Value + 1
            x < 0
        Array.exists isNegative xs |> equal true
        calls.Value |> equal 2
        calls.Value <- 0
        Array.forall (isNegative >> not) xs |> equal false
        calls.Value |> equal 2
        calls.Value <- 0
        Array.tryFind isNegative xs |> equal (Some -3)
        calls.Value |> equal 2
        calls.Value <- 0
        Array.tryFindIndex isNegative xs |> equal (Some 1)
        calls.Value |> equal 2
        Array.exists (fun x -> x > 9) xs |> equal false
        Array.forall (fun x -> x > -4) xs |> equal true
        Array.tryFind (fun x -> x > 9) xs |> equal None
        Array.tryFindIndex (fun x -> x > 9) xs |> equal None
        Array.tryFind (fun x -> x = 0) xs |> equal (Some 0)
        Array.find (fun x -> x = 0) xs |> equal 0
        Array.exists (fun x -> x > 0) (Array.empty<int>) |> equal false
        Array.forall (fun x -> x > 0) (Array.empty<int>) |> equal true

    testCase "Array.filter works with numeric arrays" <| fun () ->
        let xs = [|5; -3; 9; 0; -3|]
        xs |> Array.filter (fun x -> x > 0) |> equal [|5; 9|]
        xs |> Array.where (fun x -> x < 0) |> equal [|-3; -3|]
        xs |> Array.filter (fun x -> x > 9) |> equal [||]
        let ys = xs |> Array.filter (fun _ -> true)
        ys |> equal xs
        ys.[0] <- 100
        xs.[0] |> equal 5
        [|1uy; 200uy; 255uy|] |> Array.filter (fun x -> x > 1uy) |> equal [|200uy; 255uy|]
        [|1L; -2L; 3L|] |> Array.filter (fun x -> x > 0L) |> equal [|1L; 3L|]
        [|1.5; -2.5; 3.5|] |> Array.filter (fun x -> x > 0.) |> equal [|1.5; 3.5|]

#if FABLE_COMPILER
    testCase "Array.filter keeps the array type" <| fun () ->
        [|1; 2|] |> Array.filter (fun x -> x > 1) |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
        [|1; 2|] |> Array.filter (fun x -> x > 2) |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
        [|1uy; 2uy|] |> Array.filter (fun x -> x > 1uy) |> jsConstructorIs (typedArrayOr "Uint8Array") |> equal true
        [|1L; 2L|] |> Array.filter (fun x -> x > 1L) |> jsConstructorIs (typedArrayOr "BigInt64Array") |> equal true
        [|1.; 2.|] |> Array.where (fun x -> x > 1.) |> jsConstructorIs (typedArrayOr "Float64Array") |> equal true
        [|"a"; "bb"|] |> Array.filter (fun x -> x.Length > 1) |> jsConstructorIs "Array" |> equal true
        [|3; 1; 2|] |> Array.sort |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
        [|3; 1; 2|] |> Array.sortDescending |> jsConstructorIs (typedArrayOr "Int32Array") |> equal true
#endif

    testCase "Array.sort works with every integer type" <| fun () ->
        Array.sort [|10y; -128y; 127y; -1y; 2y|] |> equal [|-128y; -1y; 2y; 10y; 127y|]
        Array.sort [|10uy; 255uy; 0uy; 100uy; 9uy|] |> equal [|0uy; 9uy; 10uy; 100uy; 255uy|]
        Array.sort [|10s; -32768s; 32767s; -1s; 9s|] |> equal [|-32768s; -1s; 9s; 10s; 32767s|]
        Array.sort [|10us; 65535us; 0us; 9us|] |> equal [|0us; 9us; 10us; 65535us|]
        Array.sort [|10; System.Int32.MinValue; System.Int32.MaxValue; -1; 9|]
        |> equal [|System.Int32.MinValue; -1; 9; 10; System.Int32.MaxValue|]
        Array.sort [|10u; System.UInt32.MaxValue; 0u; 9u; 2147483648u|]
        |> equal [|0u; 9u; 10u; 2147483648u; System.UInt32.MaxValue|]
        Array.sort [|10L; System.Int64.MinValue; System.Int64.MaxValue; -1L; 9L|]
        |> equal [|System.Int64.MinValue; -1L; 9L; 10L; System.Int64.MaxValue|]
        Array.sort [|10UL; System.UInt64.MaxValue; 0UL; 9UL|] |> equal [|0UL; 9UL; 10UL; System.UInt64.MaxValue|]
        Array.sort [|SortEnum.High; SortEnum.Low|] |> equal [|SortEnum.Low; SortEnum.High|]

    testCase "Array.sortDescending and Array.sortInPlace work with integer types" <| fun () ->
        Array.sortDescending [|10y; -128y; 127y; -1y; 2y|] |> equal [|127y; 10y; 2y; -1y; -128y|]
        Array.sortDescending [|10u; System.UInt32.MaxValue; 0u; 9u|] |> equal [|System.UInt32.MaxValue; 10u; 9u; 0u|]
        Array.sortDescending [|10UL; System.UInt64.MaxValue; 0UL; 9UL|] |> equal [|System.UInt64.MaxValue; 10UL; 9UL; 0UL|]
        let xs = [|10; -100; 9; -1|]
        Array.sort xs |> equal [|-100; -1; 9; 10|]
        Array.sortDescending xs |> equal [|10; 9; -1; -100|]
        xs |> equal [|10; -100; 9; -1|]
        Array.sortInPlace xs
        xs |> equal [|-100; -1; 9; 10|]
        let ys = [|10L; -100L; 9L|]
        Array.sortInPlace ys
        ys |> equal [|-100L; 9L; 10L|]

    testCase "Array.sort works with integer arrays created in generic code" <| fun () ->
        let xs = makeArrayInGenericCode 10 9 -100
        Array.sort xs |> equal [|-100; 9; 10|]
        Array.sortDescending xs |> equal [|10; 9; -100|]
        xs |> equal [|10; 9; -100|]
        Array.sortInPlace xs
        xs |> equal [|-100; 9; 10|]
        let ys = makeArrayInGenericCode 10 9 -100
        ys |> Array.filter (fun x -> x > 0) |> equal [|10; 9|]
        ys |> Array.exists (fun x -> x = 9) |> equal true
        ys |> Array.forall (fun x -> x = 9) |> equal false
        ys |> Array.reduce (-) |> equal 101

    testCase "Array.sort puts NaN first" <| fun () ->
        let xs = Array.sort [|2.; nan; -1.; infinity; -infinity|]
        System.Double.IsNaN xs.[0] |> equal true
        xs.[1..] |> equal [|-infinity; -1.; 2.; infinity|]
        let ys = Array.sortDescending [|2.; nan; -1.|]
        System.Double.IsNaN ys.[2] |> equal true
        ys.[..1] |> equal [|2.; -1.|]

    testCase "Reading an array with a calculated index checks the bounds" <| fun () ->
        let read (xs: int[]) i width = xs[i * width + 1]
        let xs = [| 1..6 |]
        read xs 1 2 |> equal 4
        read xs 0 2 |> equal 2
        throwsAnyError (fun () -> read xs 3 2)
        throwsAnyError (fun () -> read xs -1 2)

    testCase "Reading nested arrays checks the bounds" <| fun () ->
        let read (xs: string[][]) i j = xs[i][j + 1]
        let xs = [| [| "a"; "b" |]; [| "c"; null |] |]
        read xs 0 0 |> equal "b"
        read xs 1 0 |> equal null
        throwsAnyError (fun () -> read xs 0 1)
        throwsAnyError (fun () -> read xs 2 0)

    testCase "The index of an array read is evaluated once" <| fun () ->
        let mutable calls = 0

        let next () =
            calls <- calls + 1
            calls

        let xs: string[] = [| "a"; null; null; "d" |]
        xs[next () + 1] |> equal null
        calls |> equal 1

    testCase "Array.partitionWith works" <| fun () ->
        let xs, ys = [| 1..5 |] |> Array.partitionWith (fun x -> if x % 2 = 0 then Choice1Of2 x else Choice2Of2(string x))
        xs |> equal [| 2; 4 |]
        ys |> equal [| "1"; "3"; "5" |]

    testCase "Array.zeroCreate used once in a loop is created once" <| fun () ->
        let xs = Array.zeroCreate 3
        let mutable sum = 0
        for i in 0 .. 2 do
            sum <- setAndSum xs i
        equal 3 sum
  ]
