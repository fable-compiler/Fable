module Fable.Tests.ArrayTests

open System.Collections.Generic
open Util.Testing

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
    new(name: string, [<System.ParamArray>] xs: int[]) = ParamArrayMutable(Array.append xs [|name.Length|])
    member _.Items = xs
    member _.Set(i, v) = xs[i] <- v
    static member Append([<System.ParamArray>] xs: int[]) = Array.append xs [|9|]
    static member SetFirst([<System.ParamArray>] xs: int[]) =
        xs[0] <- 7
        xs

type ParamArrayBase([<System.ParamArray>] xs: int[]) =
    member _.BaseItems = xs

type ParamArrayBaseArray(xs: int[]) =
    member _.Set(i, v) = xs[i] <- v
    member _.Items = xs

type ParamArrayDerivedAppend([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBase(Array.append ys ys)

type ParamArrayDerivedArray([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBaseArray(ys)

type ParamArrayDerivedSet([<System.ParamArray>] ys: int[]) =
    inherit ParamArrayBaseArray((ys[0] <- 100; ys))
    member _.Own = ys

type ParamArrayDerivedSecondary(n: int, xs: int[]) =
    inherit ParamArrayBaseArray(xs)
    new([<System.ParamArray>] ys: int[]) = ParamArrayDerivedSecondary(ys.Length, Array.append ys [|0|])
    member _.N = n

// Unsupported on Rust: constructor self references with a base class can lower with unit return shape.
// type ParamArrayThis([<System.ParamArray>] ys: int[]) as this =
//     inherit ParamArrayBaseArray(Array.append ys [|5|])
//     let doubled = Array.append ys ys
//     do this.Set(0, doubled.Length)
//     member _.Doubled = doubled

// Unsupported on Rust: Fable only supports constructor self identifiers on JS, TS, and Python
// for classes with no base class and no [<AttachMembers>].
// type ParamArrayThen =
//     val Items: int[]
//     val mutable Extra: int[]
//     new([<System.ParamArray>] ys: int[]) as this =
//         { Items = Array.append ys [|1|]; Extra = [||] }
//         then
//             ys[0] <- 50
//             this.Extra <- Array.append ys [|2|]

type ExceptFoo = { Bar: string }

// let f (x:obj) (y:obj) (z:obj) = (string x) + (string y) + (string z)
let inline f x y z = (string x) + (string y) + (string z) //TODO: non-inline

let map f ar = Array.map f ar

let makeArrayInGenericCode (x: 'T) (y: 'T) (z: 'T) = [| x; y; z |]
let replicateGeneric<'T> (count: int) (value: 'T) = Array.replicate count value
let createGeneric<'T> (count: int) (value: 'T) = Array.create count value
let initGeneric (n: int) (x: 'T) = Array.init n (fun _ -> x)
let padLeft (n: int) (x: 'T) (xs: 'T[]) = Array.append (Array.create (n - xs.Length) x) xs
let padRight (n: int) (x: 'T) (xs: 'T[]) = Array.append xs (Array.replicate (n - xs.Length) x)
let concatWithCreated (x: 'T) (xs: 'T[]) = Array.concat [Array.create 2 x; xs]
let insertManyAtCreated (x: 'T) (ys: 'T[]) = Array.insertManyAt 1 ys (Array.create 2 x)

let inc_elem2 (a: _[]) i =
    a[i] <- a[i] + 1
    a

[<Struct>]
type Point =
    { x: int; y: int }
    static member Zero = { x=0; y=0 }
    static member Neg (p: Point) = { x = -p.x; y = -p.y }
    static member (+) (p1, p2) = { x = p1.x + p2.x; y = p1.y + p2.y }

type PointObj =
    { x: int; y: int; z: int }
    static member Zero = { x=0; y=0; z=0 }
    static member Neg (p: PointObj) = { x = -p.x; y = -p.y; z = -p.z }
    static member (+) (p1, p2) = { x = p1.x + p2.x; y = p1.y + p2.y; z = p1.z + p2.z }

[<Struct>]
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

type SortEnum =
    | Low = 1
    | High = 2

[<Fact>]
let ``Array expressions works`` () =
    let a1: int[] = [||]
    a1 |> equal [||]
    a1.Length |> equal 0
    let a2 = [|1;2;3|]
    a2 |> equal [|1;2;3|]
    a2.Length |> equal 3

[<Fact>]
let ``Array equality works`` () =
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

[<Fact>]
let ``Array.Equals works`` () =
    let a1 = [|1; 2; 3|]
    let a2 = [|1; 2; 3|]
    let a3 = [|1; 2; 4|]
    let a4 = [|1; 2; 3; 4|]
    a1.Equals(a1) |> equal true
    a1.Equals(a2) |> equal false // reference equality
    a1.Equals(a3) |> equal false
    a1.Equals(a4) |> equal false
    (a1 :> obj).Equals(a2 :> obj) |> equal false // reference equality

[<Fact>]
let ``Array comparison works`` () =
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

[<Fact>]
let ``Array compare works`` () =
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

[<Fact>]
let ``Array.compareWith works`` () =
    let a1 = [|1; 2; 3|]
    let a2 = [|1; 2; 3|]
    let a3 = [|1; 2; 4|]
    let a4 = [|1; 2; 3; 4|]
    Array.compareWith compare a1 a1 |> equal 0
    Array.compareWith compare a1 a2 |> equal 0
    Array.compareWith compare a1 a3 |> equal -1
    Array.compareWith compare a1 a4 |> equal -1
    Array.compareWith compare a3 a4 |> equal 1
    Array.compareWith compare a3 a2 |> equal 1
    Array.compareWith compare a4 a2 |> equal 1
    Array.compareWith compare a4 a3 |> equal -1

[<Fact>]
let ``Array get by index works`` () =
    let arr = [|1;2;3|]
    arr[0] |> equal 1
    arr[1] |> equal 2
    arr[2] |> equal 3

[<Fact>]
let ``Array set by index works`` () =
    let arr = [|1;2;3|]
    arr[1] <- arr[2] + 1
    arr |> equal [|1;4;3|]

[<Fact>]
let ``Array pass by reference works`` () =
    let inc_elem (a: _[]) i =
        a[i] <- a[i] + 1
        a
    let arr = [|1;2;3|]
    inc_elem arr 2 |> equal [|1;2;4|]
    arr |> equal [|1;2;4|]
    let _ = inc_elem arr 1
    arr |> equal [|1;3;4|]
    let _ = inc_elem2 arr 0
    arr |> equal [|2;3;4|]

[<Fact>]
let ``Array.empty works`` () =
    let xs = Array.empty<int>
    xs.Length |> equal 0

[<Fact>]
let ``Array.empty generic works`` () =
    let xs = [||]
    xs.Length |> equal 0

[<Fact>]
let ``Array.create with integer works`` () =
    let xs = Array.create 3 2
    xs.Length |> equal 3
    xs |> equal [|2;2;2|]

[<Fact>]
let ``Array.create with string works`` () =
    let xs = Array.create 3 "a"
    xs.Length |> equal 3
    xs |> equal [|"a";"a";"a"|]

[<Fact>]
let ``Array.create with struct tuple works`` () =
    let xs = Array.create 3 struct (2, "a")
    xs.Length |> equal 3
    xs |> equal [|struct (2, "a"); struct (2, "a"); struct (2, "a")|]

[<Fact>]
let ``Array.create with object tuple works`` () =
    let xs = Array.create 3 (2, "a")
    xs.Length |> equal 3
    xs |> equal [|(2, "a"); (2, "a"); (2, "a")|]

[<Fact>]
let ``Array.zeroCreate and Array.create evaluate the count once`` () =
    let mutable calls = 0
    let size () =
        calls <- calls + 1
        2
    Array.zeroCreate<decimal> (size ()) |> equal [|0M; 0M|]
    calls |> equal 1
    Array.create (size ()) "a" |> equal [|"a"; "a"|]
    calls |> equal 2

[<Fact>]
let ``Array.create evaluates the count before the value`` () =
    let mutable calls = 0
    let next () =
        calls <- calls + 1
        calls
    Array.create (next ()) (string (next ()) ) |> equal [|"2"|]
    Array.create (next ()) (next ()) |> equal [|4; 4; 4|]

[<Fact>]
let ``Array.zeroCreate fills with the default value`` () =
    Array.zeroCreate<bool> 2 |> equal [|false; false|]
    Array.zeroCreate<char> 2 |> equal [|'\000'; '\000'|]
    Array.zeroCreate<int> 2 |> equal [|0; 0|]
    Array.zeroCreate<bigint> 2 |> equal [|0I; 0I|]
    Array.zeroCreate<int option> 2 |> equal [|None; None|]
    Array.zeroCreate<string> 0 |> equal [||]
    Array.zeroCreate<string> 3 |> Array.length |> equal 3

[<Fact>]
let ``Array.replicate picks the storage from the element type`` () =
    let xs = Array.replicate 2 (Some 1)
    xs[0] <- None
    xs |> equal [|None; Some 1|]
    let xs = Array.replicate 2 (ValueSome 1)
    xs[0] <- ValueNone
    xs |> equal [|ValueNone; ValueSome 1|]
    let xs = Array.replicate 2 (Some 1.5)
    xs[1] <- None
    xs |> equal [|Some 1.5; None|]
    let xs = Array.replicate 2 (Some true)
    xs[1] <- None
    xs |> equal [|Some true; None|]
    let xs = Array.replicate 2 1I
    xs[0] <- 100000000000000000000I
    xs |> equal [|100000000000000000000I; 1I|]
    replicateGeneric 2 (Some 1) |> equal [|Some 1; Some 1|]

[<Fact>]
let ``Array.create picks the storage from the element type`` () =
    let xs = Array.create 2 (Some 1)
    xs[0] <- None
    xs |> equal [|None; Some 1|]
    let xs = Array.create 2 (ValueSome 1)
    xs[0] <- ValueNone
    xs |> equal [|ValueNone; ValueSome 1|]
    let xs = Array.create 2 (Some 1.5)
    xs[1] <- None
    xs |> equal [|Some 1.5; None|]
    let xs = Array.create 2 (Some true)
    xs[1] <- None
    xs |> equal [|Some true; None|]
    let xs = Array.create 2 1I
    xs[0] <- 100000000000000000000I
    xs |> equal [|100000000000000000000I; 1I|]
    createGeneric 2 (Some 1) |> equal [|Some 1; Some 1|]

[<Fact>]
let ``Array.zeroCreate and Array.create throw on negative count`` () =
    throwsAnyError (fun () -> Array.zeroCreate<string> -1)
    throwsAnyError (fun () -> Array.zeroCreate<int> -1)
    throwsAnyError (fun () -> Array.create -1 "a")
    throwsAnyError (fun () -> Array.create -1 1)

[<Fact>]
let ``ParamArrayAttribute works in a constructor called from a lambda`` () =
    let f = fun x -> ParamArrayCtorWithArg("q", x, x, x)
    [1; 2] |> List.sumBy (fun x -> (f x).Sum) |> equal 9

[<Fact>]
let ``ParamArrayAttribute works in a primary constructor`` () =
    ParamArrayCtor().Length |> equal 0
    ParamArrayCtor(7).Length |> equal 1
    ParamArrayCtor(1, 2, 3).Length |> equal 3
    ParamArrayCtor(1, 2, 3).Sum |> equal 6

[<Fact>]
let ``Passing an array to ParamArrayAttribute works in a primary constructor`` () =
    let xs = [|4; 5|]
    ParamArrayCtor([|1; 2; 3|]).Length |> equal 3
    ParamArrayCtor(xs).Length |> equal 2
    ParamArrayCtor(xs).Sum |> equal 9

[<Fact>]
let ``ParamArrayAttribute works in a primary constructor with other arguments`` () =
    ParamArrayCtorWithArg("a").Length |> equal 0
    ParamArrayCtorWithArg("a", 7).Length |> equal 1
    ParamArrayCtorWithArg("a", 1, 2, 3).Length |> equal 3
    ParamArrayCtorWithArg("a", [|1; 2; 3|]).Sum |> equal 6

[<Fact>]
let ``ParamArrayAttribute works in a generic primary constructor`` () =
    ParamArrayCtorGeneric<int>().Items.Length |> equal 0
    ParamArrayCtorGeneric("a", "b").Items |> equal [|"a"; "b"|]

[<Fact>]
let ``ParamArrayAttribute works in the primary constructor of a derived class`` () =
    let d = ParamArrayCtorDerived(1, 2)
    d.Length |> equal 2
    d.DerivedLength |> equal 2
    d.Sum |> equal 3
    ParamArrayCtorDerived().Length |> equal 0

[<Fact>]
let ``Array.zeroCreate with integer works`` () =
    let xs = Array.zeroCreate<int> 3
    xs.Length |> equal 3
    xs |> equal [|0;0;0|]

[<Fact>]
let ``Array.zeroCreate with string works`` () =
    let xs = Array.zeroCreate<string> 3
    xs.Length |> equal 3
    //xs |> equal [|null; null; null|]

[<Fact>]
let ``Array.zeroCreate with struct tuple works`` () =
    let xs = Array.zeroCreate<struct (int * string)> 3
    xs.Length |> equal 3
    //xs |> equal [|(0, null); (0, null); (0, null)|]

[<Fact>]
let ``Array.zeroCreate with object tuple works`` () =
    let xs = Array.zeroCreate<int * string> 3
    xs.Length |> equal 3
    //xs |> equal [|null; null; null|]

// See https://github.com/fable-compiler/repl/issues/96
[<Fact>]
let ``Array.zeroCreate works with KeyValuePair`` () =
    let a = Array.zeroCreate<System.Collections.Generic.KeyValuePair<float,bool>> 3
    equal 0. a[1].Key
    equal false a[2].Value

[<Fact>]
let ``Array.copy works`` () =
    let xs = [|1;2;3|]
    let ys = Array.copy xs
    xs[1] <- xs[1] + 1
    ys |> equal [|1;2;3|]

[<Fact>]
let ``Pattern matching with arrays works`` () =
    // match [||]: int[] with [||] -> true | _ -> false
    // |> equal true // TODO: needs reference equality to work
    match [|1|] with [||] -> 0 | [|x|] -> 1 | _ -> 2
    |> equal 1
    match [|"a";"b"|] with [|"a";"b"|] -> 1 | _ -> 2
    |> equal 1

[<Fact>]
let ``ParamArrayAttribute works`` () =
    ParamArrayTest.Add(1, 2) |> equal 3

[<Fact>]
let ``ParamArrayAttribute argument is an array in a method`` () =
    ParamArrayMutable.Append(1, 2) |> equal [|1; 2; 9|]
    ParamArrayMutable.SetFirst(1, 2) |> equal [|7; 2|]

[<Fact>]
let ``ParamArrayAttribute argument is an array in a constructor`` () =
    let m = ParamArrayMutable(1, 2, 3)
    m.Set(0, 5)
    m.Items |> equal [|5; 2; 3|]
    ParamArrayMutable("ab", 1, 2).Items |> equal [|1; 2; 2|]

[<Fact>]
let ``ParamArrayAttribute argument is an array in a base constructor call`` () =
    ParamArrayDerivedAppend(1, 2).BaseItems |> equal [|1; 2; 1; 2|]
    let d = ParamArrayDerivedArray(1, 2)
    d.Set(0, 9)
    d.Items |> equal [|9; 2|]
    let s = ParamArrayDerivedSet(1, 2)
    s.Items |> equal [|100; 2|]

[<Fact>]
let ``ParamArrayAttribute argument is an array in constructors with self reference`` () =
    let s = ParamArrayDerivedSecondary(1, 2)
    s.N |> equal 2
    s.Items |> equal [|1; 2; 0|]

[<Fact>]
let ``Passing an array to ParamArrayAttribute works`` () =
    ParamArrayTest.Add([|3; 2|]) |> equal 5

[<Fact>]
let ``Passing an array to ParamArrayAttribute from another function works`` () =
    add [|5;-7|] |> equal -2

[<Fact>]
let ``Can spread a complex expression`` () =
    let sideEffect (ar: int[]) = ar[1] <- 5
    ParamArrayTest.Add(let ar = [|1;2;3|] in sideEffect ar; ar)
    |> equal 9

[<Fact>]
let ``Mapping from values to functions works`` () =
    let a = [| "a"; "b"; "c" |]
    let b = [| 1; 2; 3 |]
    let concaters1 = a |> Array.map (fun x y -> y + x)
    let concaters2 = a |> Array.map (fun x -> (fun y -> y + x))
    let concaters3 = a |> Array.map (fun x -> let f = (fun y -> y + x) in f)
    let concaters4 = a |> Array.map f
    let concaters5 = b |> Array.mapi f
    concaters1[0] "x" |> equal "xa"
    concaters2[1] "x" |> equal "xb"
    concaters3[2] "x" |> equal "xc"
    concaters4[0] "x" "y" |> equal "axy"
    concaters5[1] "x" |> equal "12x"
    let f2 = f
    a |> Array.mapi f2 |> Array.item 2 <| "x" |> equal "2cx"

[<Fact>]
let ``Mapping from typed arrays to non-numeric arrays doesn't coerce values`` () = // See #120, #171
    let xs = map string [|1;2|]
    (box xs[0]) :? string |> equal true
    let xs2 = Array.map string [|1;2|]
    (box xs2[1]) :? string |> equal true

[<Fact>]
let ``Array slice with upper index work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8 |]
    xs[..2] |> equal [| 1; 2; 3 |]
    xs[..2] <- ys
    xs |> equal [| 8; 8; 8; 4; 5; 6 |]

[<Fact>]
let ``Array slice with lower index work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8 |]
    xs[4..] |> equal [| 5; 6 |]
    xs[4..] <- ys
    xs |> equal [| 1; 2; 3; 4; 8; 8 |]

[<Fact>]
let ``Array slice with both indices work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8 |]
    xs[1..3] |> equal [| 2; 3; 4 |]
    xs[1..3] <- ys
    xs |> equal [| 1; 8; 8; 8; 5; 6 |]

[<Fact>]
let ``Array slice works for slices of length 1 starting at 0`` () =
    let a = [|1; 2; 3; 4; 5; 6|]
    a[0..0] <- [|999|]
    a[3..3] <- [|999|]
    a |> equal [|999; 2; 3; 999; 5; 6|]

[<Fact>]
let ``Array slices clamp the bounds like .NET`` () =
    let xs = [|1; 2; 3|]
    xs[-1..1] |> equal [|1; 2|]
    xs[-5..] |> equal [|1; 2; 3|]
    xs[1..5] |> equal [|2; 3|]
    xs[..5] |> equal [|1; 2; 3|]
    xs[.. -2] |> equal [||]
    xs[-5.. -1] |> equal [||]
    xs[5..6] |> equal [||]
    xs[2..1] |> equal [||]

[<Fact>]
let ``Array slice with invalid indices work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8 |]
    xs[0..-1] |> equal [||]
    xs[-50..50] |> equal [| 1; 2; 3; 4; 5; 6 |]
    xs[0..-1] <- ys
    xs |> equal [| 1; 2; 3; 4; 5; 6 |]

[<Fact>]
let ``Array slice with non-numeric arrays work`` () =
    let xs = [|"A";"B";"C";"D"|]
    xs[1..2] <- [|"X";"X";"X";"X"|]
    xs |> equal [|"A";"X";"X";"D"|]

[<Fact>]
let ``Array literals work`` () =
    let x = [| 1; 2; 3; 4; 5 |]
    x.Length |> equal 5

[<Fact>]
let ``Array indexer getter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    x[2] |> equal 3.

[<Fact>]
let ``Array indexer setter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    x[3] <- 10.
    equal 10. x[3]

[<Fact>]
let ``Array getter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    Array.get x 2 |> equal 3.

[<Fact>]
let ``Array setter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    Array.set x 3 10.
    equal 10. x[3]

[<Fact>]
let ``Array arr dot-index throws an exception when out of bounds`` () =
    let a = [|1.; 2.; 3.; 4.; 5.|]
    throwsAnyError (fun () -> a.[5])
    throwsAnyError (fun () -> a.[-10])
    let b: float[] = [||]
    throwsAnyError (fun () -> b.[0])

[<Fact>]
let ``Array getter throws an exception when out of bounds`` () =
    let a = [|1.; 2.; 3.; 4.; 5.|]
    throwsAnyError (fun () -> Array.get a 5)
    throwsAnyError (fun () -> Array.get a -10)
    let b: float[] = [||]
    throwsAnyError (fun () -> Array.get b 0)

[<Fact>]
let ``Array arr index throws an exception when out of bounds`` () =
    let a = [|1.; 2.; 3.; 4.; 5.|]
    throwsAnyError (fun () -> a[5])
    throwsAnyError (fun () -> a[-10])
    let b: float[] = [||]
    throwsAnyError (fun () -> b[0])

[<Fact>]
let ``Array indexer evaluates the array once`` () =
    let mutable calls = 0
    let size () =
        calls <- calls + 1
        3
    (Array.zeroCreate<int> (size ()))[1] |> equal 0
    calls |> equal 1
#if !NO_STD_NO_EXCEPTIONS
    throwsAnyError (fun () -> (Array.zeroCreate<int> (size ()))[5])
    calls |> equal 2
#endif

[<Fact>]
let ``Array getter returns None for an in-bounds option element`` () =
    let xs = [|Some 1; None; Some 3|]
    Array.get xs 1 |> equal None
    xs[1] |> equal None
    Array.item 1 xs |> equal None
    xs[2] |> equal (Some 3)
    throwsAnyError (fun () -> xs[3])

[<Fact>]
let ``Array getter evaluates the array and the index once`` () =
    let mutable calls = 0
    let xs = [|10; 20; 30|]
    let next () =
        calls <- calls + 1
        calls
    xs[next ()] |> equal 20
    calls |> equal 1
    let ys = ResizeArray ["a"; "b"]
    let pick () =
        calls <- calls + 1
        ys
    (pick()).[1] |> equal "b"
    calls |> equal 2
#if !NO_STD_NO_EXCEPTIONS
    throwsAnyError (fun () -> xs[next ()])
    calls |> equal 3
#endif

[<Fact>]
let ``Array setter throws an exception when out of bounds`` () =
    let a = [|1.; 2.; 3.; 4.; 5.|]
    throwsAnyError (fun () -> Array.set a 5 10.)
    throwsAnyError (fun () -> Array.set a -10 10.)
    throwsAnyError (fun () -> a[5] <- 10.)
    throwsAnyError (fun () -> a[-5] <- 10.)
    let b: float[] = [||]
    throwsAnyError (fun () -> Array.set b 0 10.)
    throwsAnyError (fun () -> b[0] <- 10.)

[<Fact>]
let ``Array.length works`` () =
    let xs = [|1;2;3|]
    Array.length xs |> equal 3

[<Fact>]
let ``Array.Length works`` () =
    let xs = [| 1.; 2.; 3.; 4. |]
    xs.Length |> equal 4

[<Fact>]
let ``Array.length works with non-numeric arrays`` () =
    let xs = [|"a"; "a"; "a"; "a"|]
    Array.length xs |> equal 4

[<Fact>]
let ``System.Array.ConvertAll works`` () =
    let xs = [| 1.; 2.; 3.; 4. |]
    let ys = System.Array.ConvertAll(xs, System.Converter(fun x -> int x))
    ys |> Seq.toList |> equal [1;2;3;4]

[<Fact>]
let ``Array.blit works`` () =
    let xs = [| 1..10 |]
    let ys = Array.zeroCreate 20
    Array.blit xs 3 ys 5 4
    ys[5] + ys[6] + ys[7] + ys[8] |> equal 22

[<Fact>]
let ``Array.blit works with overlapping ranges in the same array`` () =
    let xs = [|"a"; "b"; "c"; "d"; "e"|]
    Array.blit xs 0 xs 1 3
    xs |> equal [|"a"; "a"; "b"; "c"; "e"|]

[<Fact>]
let ``Array.blit works with non typed arrays`` () =
    let xs = [| 'a'..'h' |] |> Array.map string
    let ys = Array.zeroCreate 20
    Array.blit xs 3 ys 5 4
    ys[5] + ys[6] + ys[7] + ys[8] |> equal "defg"

[<Fact>]
let ``Array.distinct works`` () =
    let xs = [| 1; 1; 1; 2; 2; 3; 3 |]
    let ys = xs |> Array.distinct
    ys |> Array.length |> equal 3
    ys |> Array.sum |> equal 6

[<Fact>]
let ``Array.distinct with tuples works`` () =
    let xs = [|(1, 2); (2, 3); (1, 2)|]
    let ys = xs |> Array.distinct
    ys |> Array.length |> equal 2
    ys |> Array.sumBy fst |> equal 3

[<Fact>]
let ``Array.distinctBy works`` () =
    let xs = [| 4; 4; 4; 6; 6; 5; 5 |]
    let ys = xs |> Array.distinctBy (fun x -> x % 2)
    ys |> Array.length |> equal 2
    ys |> Array.head >= 4 |> equal true

[<Fact>]
let ``Array.distinctBy with tuples works`` () =
    let xs = [| 4,1; 4,2; 4,3; 6,4; 6,5; 5,6; 5,7 |]
    let ys = xs |> Array.distinctBy (fun (x,_) -> x % 2)
    ys |> Array.length |> equal 2
    ys |> Array.head |> fst >= 4 |> equal true

[<Fact>]
let ``Array distinctBy works on large array`` () =
    let xs = [| 0 .. 50000 |]
    let ys =
        Array.append xs xs
        |> Array.distinctBy(fun x -> x.ToString())
    ys |> equal xs

[<Fact>]
let ``Array.sub works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let ys = Array.sub xs 2 2
    ys |> equal [|3; 4|]

[<Fact>]
let ``Array.fill works`` () =
    let xs = Array.zeroCreate 4
    Array.fill xs 1 2 3
    xs |> equal [|0; 3; 3; 0|]

[<Fact>]
let ``Array.append works with an array created in generic code`` () =
    padLeft 4 0 [|1; 2|] |> equal [|0; 0; 1; 2|]
    padRight 4 0 [|1; 2|] |> equal [|1; 2; 0; 0|]
    padLeft 3 0.5 [|1.5|] |> equal [|0.5; 0.5; 1.5|]
    padLeft 3 0uy [|7uy|] |> equal [|0uy; 0uy; 7uy|]
    padLeft 3 0L [|7L|] |> equal [|0L; 0L; 7L|]
    padLeft 3 false [|true|] |> equal [|false; false; true|]
    padLeft 3 "a" [|"b"|] |> equal [|"a"; "a"; "b"|]

[<Fact>]
let ``Array.append works with arrays from generic init and map`` () =
    Array.append (initGeneric 2 1) [|3|] |> equal [|1; 1; 3|]
    Array.append (map (fun x -> x + 1) [|1|]) [|3|] |> equal [|2; 3|]
    Array.concat [initGeneric 2 1; [|3|]] |> equal [|1; 1; 3|]
    Array.insertAt 1 5 (initGeneric 2 0) |> equal [|0; 5; 0|]
    Array.append (initGeneric 2 0.5) [|1.5|] |> equal [|0.5; 0.5; 1.5|]

[<Fact>]
let ``Array.append works with bool arrays`` () =
    Array.append (Array.create 2 true) [|false|] |> equal [|true; true; false|]
    Array.append [|false|] (Array.replicate 2 true) |> equal [|false; true; true|]
    Array.append (Array.zeroCreate<bool> 2) [|true|] |> equal [|false; false; true|]
    Array.concat [Array.create 2 true; [|false|]] |> equal [|true; true; false|]

[<Fact>]
let ``Array.append works`` () =
    let xs1 = [|1; 2; 3; 4|]
    let zs1 = Array.append [|5|] xs1
    zs1[0] + zs1[1] |> equal 6

[<Fact>]
let ``Array.append works II`` () =
    let xs2 = [|"a"; "b"; "c"|]
    let zs2 = Array.append [|"x";"y"|] xs2
    zs2[1] + zs2[3] |> equal "yb"

[<Fact>]
let ``Array.average works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.average xs
    |> equal 2.5

[<Fact>]
let ``Array.averageBy works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.averageBy (fun x -> x * 2.) xs
    |> equal 5.

[<Fact>]
let ``Array.average works with custom types`` () =
    [|MyNumber 1; MyNumber 2; MyNumber 3|] |> Array.average |> equal (MyNumber 2)

[<Fact>]
let ``Array.averageBy works with custom types`` () =
    [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
    |> Array.averageBy (fun x -> x.MyNumber) |> equal (MyNumber 4)

[<Fact>]
let ``Array.choose with ints works`` () =
    let xs = [| 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 |]
    let res = xs |> Array.choose (fun i ->
        if i % 2 = 1 then Some i
        else None)
    res.Length |> equal 5

[<Fact>]
let ``Array.choose with longs works`` () =
    let xs = [|1L; 2L; 3L; 4L|]
    let res = xs |> Array.choose (fun x ->
        if x > 2L then Some x
        else None)
    res[0] + res[1]
    |> equal 7L

[<Fact>]
let ``Array.choose must construct array of output type`` () = // See #1658
    let source = [|1; 3; 5; 7|]
    let target = source |> Array.choose (fun x -> Some { MainThing=x; OtherThing="asd" })
    target[3].MainThing |> equal 7

[<Fact>]
let ``Array.collect works`` () =
    let xs = [|[|1|]; [|2|]; [|3|]; [|4|]|]
    let ys = xs |> Array.collect id
    ys[0] + ys[1] |> equal 3
    let xs1 = [|[|1.; 2.|]; [|3.|]; [|4.; 5.; 6.;|]; [|7.|]|]
    let ys1 = xs1 |> Array.collect id
    ys1[0] + ys1[1] + ys1[2] + ys1[3] + ys1[4]
    |> equal 15.

[<Fact>]
let ``Array.concat works with an array created in generic code`` () =
    Array.concat [createGeneric 2 1; [|3|]] |> equal [|1; 1; 3|]
    Array.concat [[|3|]; createGeneric 2 1] |> equal [|3; 1; 1|]
    Array.concat [[|3|]; replicateGeneric 2 1] |> equal [|3; 1; 1|]
    Array.concat [createGeneric 2 1; createGeneric 1 3] |> equal [|1; 1; 3|]
    concatWithCreated 1 [|3|] |> equal [|1; 1; 3|]
    concatWithCreated 0.5 [|1.5|] |> equal [|0.5; 0.5; 1.5|]
    concatWithCreated 1uy [|3uy|] |> equal [|1uy; 1uy; 3uy|]

[<Fact>]
let ``Array.concat works`` () =
    let xs = [|[|1.|]; [|2.|]; [|3.|]; [|4.|]|]
    let ys = xs |> Array.concat
    ys[0] + ys[1]
    |> equal 3.

[<Fact>]
let ``Array.concat works with strings`` () =
    [| [| "One" |]; [| "Two" |] |]
    |> Array.concat
    |> List.ofArray
    |> equal [ "One"; "Two" ]

[<Fact>]
let ``Array.contains works`` () =
    let xs = [|1; 2; 3; 4|]
    xs |> Array.contains 2 |> equal true
    xs |> Array.contains 0 |> equal false

[<Fact>]
let ``Array.exists works`` () =
    let xs = [|1u; 2u; 3u; 4u|]
    xs |> Array.exists (fun x -> x = 2u)
    |> equal true

[<Fact>]
let ``Array.exists2 works`` () =
    let xs = [|1UL; 2UL; 3UL; 4UL|]
    let ys = [|1UL; 2UL; 3UL; 4UL|]
    Array.exists2 (fun x y -> x * y = 16UL) xs ys
    |> equal true

[<Fact>]
let ``Array.filter works`` () =
    let xs = [|1s; 2s; 3s; 4s|]
    let ys = xs |> Array.filter (fun x -> x > 2s)
    ys |> equal [|3s; 4s|]

[<Fact>]
let ``Array.filter with chars works`` () =
    let xs = [|'a'; '2'; 'b'; 'c'|]
    let ys = xs |> Array.filter System.Char.IsLetter
    ys.Length |> equal 3

[<Fact>]
let ``Array.where works`` () =
    let xs = [|1; 2; 3; 4|]
    let ys = xs |> Array.where (fun x -> x % 2 = 1)
    ys |> equal [|1; 3|]

[<Fact>]
let ``Array.find works`` () =
    let xs = [|1us; 2us; 3us; 4us|]
    xs |> Array.find ((=) 2us)
    |> equal 2us

[<Fact>]
let ``System.Array.IndexOf works with non-primitive types`` () =
    let myArray = [|Duck 5|]
    System.Array.IndexOf(myArray, Duck 3) |> equal -1
    System.Array.IndexOf(myArray, Dog 5) |> equal -1
    System.Array.IndexOf(myArray, Duck 5) |> equal 0
    let myArray = [|Duck 5; Dog 3|]
    System.Array.IndexOf(myArray, Dog 3) |> equal 1
    System.Array.IndexOf(myArray, Dog 3, 0, 1) |> equal -1
    System.Array.IndexOf(myArray, Duck 5, 1) |> equal -1

[<Fact>]
let ``System.Array.BinarySearch works`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 0) |> equal -1
    System.Array.BinarySearch(xs, 1) |> equal 0
    System.Array.BinarySearch(xs, 2) |> equal -2
    System.Array.BinarySearch(xs, 7) |> equal 3
    System.Array.BinarySearch(xs, 8) |> equal -5
    System.Array.BinarySearch(xs, 10) |> equal -6
    System.Array.BinarySearch(([||]: int[]), 3) |> equal -1

[<Fact>]
let ``System.Array.BinarySearch works with duplicates`` () =
    System.Array.BinarySearch([|2; 2; 2; 2; 2; 2; 2; 2|], 2) |> equal 3
    System.Array.BinarySearch([|1; 2; 2; 2; 2; 3; 4; 5; 6|], 2) |> equal 4

[<Fact>]
let ``System.Array.BinarySearch works with a range`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 1, 3, 7) |> equal 3
    System.Array.BinarySearch(xs, 1, 3, 2) |> equal -2
    System.Array.BinarySearch(xs, 1, 3, 9) |> equal -5
    System.Array.BinarySearch(xs, 1, 2, 9) |> equal -4
    System.Array.BinarySearch(xs, 2, 0, 5) |> equal -3
    System.Array.BinarySearch(xs, 5, 0, 5) |> equal -6

[<Fact>]
let ``System.Array.BinarySearch works with a comparer`` () =
    let desc = { new IComparer<int> with member _.Compare(a, b) = compare b a }
    let ys = [|9; 7; 5; 3; 1|]
    System.Array.BinarySearch(ys, 3, desc) |> equal 3
    System.Array.BinarySearch(ys, 4, desc) |> equal -4
    System.Array.BinarySearch(ys, 1, 3, 3, desc) |> equal 3
    // Null IComparer trait-object overload is unsupported on Rust; non-null comparers are covered above.

[<Fact>]
let ``System.Array.BinarySearch works with other element types`` () =
    let strings = [|"apple"; "banana"; "cherry"|]
    System.Array.BinarySearch(strings, "banana") |> equal 1
    System.Array.BinarySearch(strings, "blue") |> equal -3
    let floats = [|1.5; 2.5; 3.5|]
    System.Array.BinarySearch(floats, 2.5) |> equal 1
    System.Array.BinarySearch(floats, 3.0) |> equal -3
    let longs = [|1L; 5L; 10L|]
    System.Array.BinarySearch(longs, 10L) |> equal 2
    System.Array.BinarySearch(longs, 6L) |> equal -3

[<Fact>]
let ``System.Array.BinarySearch passes the array element to the comparer first`` () =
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

[<Fact>]
let ``System.Array.BinarySearch with a range passes the array element to the comparer first`` () =
    let xs = [|1; 3; 5; 7; 9|]
    let calls = ResizeArray<int * int>()
    let logging =
        { new IComparer<int> with
            member _.Compare(x, y) =
                calls.Add((x, y))
                compare x y }
    System.Array.BinarySearch(xs, 1, 3, 4, logging) |> equal -3
    List.ofSeq calls |> equal [(5, 4); (3, 4)]

// Unsupported on Rust: null trait-object IComparer<T> values have no stable NullableRef lowering.
// [<Fact>]
// let ``System.Array.BinarySearch works with a range and a null comparer`` () =
//     let xs = [|1; 3; 5; 7; 9|]
//     System.Array.BinarySearch(xs, 1, 3, 7, null) |> equal 3
//     System.Array.BinarySearch(xs, 1, 3, 2, null) |> equal -2

[<Fact>]
let ``System.Array.BinarySearch works with a single element and a large array`` () =
    System.Array.BinarySearch([|5|], 5) |> equal 0
    System.Array.BinarySearch([|5|], 3) |> equal -1
    System.Array.BinarySearch([|5|], 7) |> equal -2
    let big = Array.init 1000 (fun i -> i * 2)
    System.Array.BinarySearch(big, 998) |> equal 499
    System.Array.BinarySearch(big, 999) |> equal -501

[<Fact>]
let ``System.Array.BinarySearch works with more element types`` () =
    System.Array.BinarySearch([|1uy; 3uy; 5uy|], 3uy) |> equal 1
    System.Array.BinarySearch([|1uy; 3uy; 5uy|], 4uy) |> equal -3
    System.Array.BinarySearch([|-5s; 0s; 5s|], 0s) |> equal 1
    System.Array.BinarySearch([|-5s; 0s; 5s|], -6s) |> equal -1
    System.Array.BinarySearch([|'a'; 'c'; 'e'|], 'c') |> equal 1
    System.Array.BinarySearch([|'a'; 'c'; 'e'|], 'd') |> equal -3
    System.Array.BinarySearch([|(1, "a"); (1, "b"); (2, "a")|], (1, "b")) |> equal 1
    System.Array.BinarySearch([|(1, "a"); (1, "b"); (2, "a")|], (1, "c")) |> equal -3

// Unsupported exact exception-subclass matching for BinarySearch range arguments.
// [<Fact>]
// let ``System.Array.BinarySearch with a range checks its arguments`` () =
[<Fact>]
let ``Array.findIndex works`` () =
    let xs = [|1.f; 2.f; 3.f; 4.f|]
    xs |> Array.findIndex ((=) 2.f)
    |> equal 1

[<Fact>]
let ``Array.findBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.find ((>) 4.) |> equal 1.
    xs |> Array.findBack ((>) 4.) |> equal 3.

[<Fact>]
let ``Array.findIndexBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.findIndex ((>) 4.) |> equal 0
    xs |> Array.findIndexBack ((>) 4.) |> equal 2

[<Fact>]
let ``Array.tryFindBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.tryFind ((>) 4.) |> equal (Some 1.)
    xs |> Array.tryFindBack ((>) 4.) |> equal (Some 3.)
    xs |> Array.tryFindBack ((=) 5.) |> equal None

[<Fact>]
let ``Array.tryFindIndexBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.tryFindIndex ((>) 4.) |> equal (Some 0)
    xs |> Array.tryFindIndexBack ((>) 4.) |> equal (Some 2)
    xs |> Array.tryFindIndexBack ((=) 5.) |> equal None

[<Fact>]
let ``Array.fold works`` () =
    let xs = [|1y; 2y; 3y; 4y|]
    let total = xs |> Array.fold (+) 0y
    total |> equal 10y

[<Fact>]
let ``Array.fold2 works`` () =
    let xs = [|1uy; 2uy; 3uy; 4uy|]
    let ys = [|1uy; 2uy; 3uy; 4uy|]
    let total = Array.fold2 (fun x y z -> x + y + z) 0uy xs ys
    total |> equal 20uy

[<Fact>]
let ``Array.foldBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let total = Array.foldBack (fun x acc -> acc - x) xs 0.
    total |> equal -10.

[<Fact>]
let ``Array.foldBack2 works`` () =
    let xs = [|1; 2; 3; 4|]
    let ys = [|1; 2; 3; 4|]
    let total = Array.foldBack2 (fun x y acc -> x + y - acc) xs ys 0
    total |> equal -4

[<Fact>]
let ``Array folds visit numeric arrays in order`` () =
    let xs = [|5; -3; 9|]
    Array.fold (fun acc x -> acc + string x) "" xs |> equal "5-39"
    Array.foldBack (fun x acc -> acc + string x) xs "" |> equal "9-35"
    Array.reduce (fun a b -> a * 2 - b) xs |> equal 17
    Array.fold (fun acc x -> acc - x) 0L [|1L; 2L|] |> equal -3L
    Array.foldBack (fun x acc -> acc + string x) [|1.5; 2.5|] "" |> equal "2.51.5"
    let visited = ResizeArray()
    xs |> Array.iter visited.Add
    visited.ToArray() |> equal xs

[<Fact>]
let ``Array predicates stop at the first match on numeric arrays`` () =
    let xs = [|5; -3; 9; 0; -3|]
    let mutable calls = 0
    let isNegative x =
        calls <- calls + 1
        x < 0
    Array.exists isNegative xs |> equal true
    calls |> equal 2
    calls <- 0
    Array.forall (isNegative >> not) xs |> equal false
    calls |> equal 2
    calls <- 0
    Array.tryFind isNegative xs |> equal (Some -3)
    calls |> equal 2
    calls <- 0
    Array.tryFindIndex isNegative xs |> equal (Some 1)
    calls |> equal 2
    Array.exists (fun x -> x > 9) xs |> equal false
    Array.forall (fun x -> x > -4) xs |> equal true
    Array.tryFind (fun x -> x > 9) xs |> equal None
    Array.tryFindIndex (fun x -> x > 9) xs |> equal None
    Array.tryFind (fun x -> x = 0) xs |> equal (Some 0)
    Array.find (fun x -> x = 0) xs |> equal 0
    Array.exists (fun x -> x > 0) (Array.empty<int>) |> equal false
    Array.forall (fun x -> x > 0) (Array.empty<int>) |> equal true

[<Fact>]
let ``Array.forall works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.forall ((>) 5.) xs
    |> equal true

[<Fact>]
let ``Array.forall2 works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = [|1.; 2.; 3.; 5.|]
    Array.forall2 (=) xs ys
    |> equal false
    Array.forall2 (fun x y -> x <= 4. && y <= 5.) xs ys
    |> equal true

[<Fact>]
let ``Array.init works`` () =
    let xs = Array.init 4 (float >> sqrt)
    xs[0] + xs[1]
    |> equal 1.
    (xs[2] > 1. && xs[3] < 2.)
    |> equal true

[<Fact>]
let ``Array.isEmpty works`` () =
    Array.isEmpty [|"a"|] |> equal false
    // Array.isEmpty [||] |> equal true //TODO: untyped
    Array.isEmpty Array.empty<int> |> equal true

[<Fact>]
let ``Array.iter works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let mutable total = 0.
    xs |> Array.iter (fun x ->
        total <- total + x
    )
    total |> equal 10.

[<Fact>]
let ``Array.iter2 works`` () =
    let xs = [|1; 2; 3; 4|]
    let mutable total = 0
    Array.iter2 (fun x y ->
        total <- total - x - y
    ) xs xs
    total |> equal -20

[<Fact>]
let ``Array.iteri works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let mutable total = 0.
    xs |> Array.iteri (fun i x ->
        total <- total + (float i) * x
    )
    total |> equal 20.

[<Fact>]
let ``Array.iteri2 works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let mutable total = 0.
    Array.iteri2 (fun i x y ->
        total <- total + (float i) * x + (float i) * y
    ) xs xs
    total |> equal 40.

[<Fact>]
let ``Array.groupBy keeps each NaN key in its own group`` () =
    Array.groupBy id [| System.Double.NaN; System.Double.NaN; 1.0; 1.0 |]
    |> Array.map (fun (k, v) -> System.Double.IsNaN k, Array.length v)
    |> equal [| true, 1; true, 1; false, 2 |]

[<Fact>]
let ``Array.countBy counts each NaN key separately`` () =
    Array.countBy id [| System.Double.NaN; System.Double.NaN; 1.0; 1.0 |]
    |> Array.map (fun (k, n) -> System.Double.IsNaN k, n)
    |> equal [| true, 1; true, 1; false, 2 |]

[<Fact>]
let ``Array.countBy works`` () =
    let xs = [|1; 2; 3; 4|]
    let ys = xs |> Array.countBy (fun x -> x % 2)
    ys |> equal [|(1, 2); (0, 2)|]

[<Fact>]
let ``Array.map works`` () =
    let xs = [|1.|]
    let ys = xs |> Array.map (fun x -> x * 2.)
    ys[0] |> equal 2.

[<Fact>]
let ``Array.map doesn't execute side effects twice`` () = // See #1140
    let mutable c = 0
    let i () = c <- c + 1; c
    [| i (); i (); i () |] |> Array.map (fun x -> x + 1) |> ignore
    equal 3 c

[<Fact>]
let ``Array.map2 works`` () =
    let xs = [|1.|]
    let ys = [|2.|]
    let zs = Array.map2 (*) xs ys
    zs[0] |> equal 2.

[<Fact>]
let ``Array.map3 works`` () =
    let value1 = [|1.|]
    let value2 = [|2.|]
    let value3 = [|3.|]
    let zs = Array.map3 (fun a b c -> a * b * c) value1 value2 value3
    zs[0] |> equal 6.

[<Fact>]
let ``Array.mapi works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.mapi (fun i x -> float i + x)
    ys[1] |> equal 3.

[<Fact>]
let ``Array.mapi2 works`` () =
    let xs = [|1.; 2.|]
    let ys = [|2.; 3.|]
    let zs = Array.mapi2 (fun i x y -> float i + x * y) xs ys
    zs[1] |> equal 7.

[<Fact>]
let ``Array.mapFold works`` () =
    let xs = [|1y; 2y; 3y; 4y|]
    let res = xs |> Array.mapFold (fun acc x -> (x * 2y, acc + x)) 0y
    fst res |> equal [|2y; 4y; 6y; 8y|]
    snd res |> equal 10y

[<Fact>]
let ``Array.mapFoldBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let res = Array.mapFoldBack (fun x acc -> (x * -2., acc - x)) xs 0.
    fst res |> equal [|-2.; -4.; -6.; -8.|]
    snd res |> equal -10.

[<Fact>]
let ``Array.max works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.max
    |> equal 2.

[<Fact>]
let ``Array.maxBy works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.maxBy (fun x -> -x)
    |> equal 1.

[<Fact>]
let ``Array.min works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.min
    |> equal 1.

[<Fact>]
let ``Array.minBy works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.minBy (fun x -> -x)
    |> equal 2.

[<Fact>]
let ``Array.minBy and Array.maxBy keep the first of tied elements`` () =
    let xs = [| "a", 1; "b", 0; "c", 0; "d", 1 |]
    xs |> Array.minBy snd |> equal ("b", 0)
    xs |> Array.maxBy snd |> equal ("a", 1)
    xs |> Array.minBy (fun _ -> 0) |> equal ("a", 1)

[<Fact>]
let ``Array.minBy and Array.maxBy call the projection once per element`` () =
    let mutable calls = 0
    let f (x: int) = calls <- calls + 1; x
    [| 5; 3; 8; 1; 9 |] |> Array.minBy f |> equal 1
    [| 5; 3; 8; 1; 9 |] |> Array.maxBy f |> equal 9
    calls |> equal 10

[<Fact>]
let ``Array.min and Array.max keep the first of equal elements`` () =
    Array.min [| 1.0m; 1.00m |] |> string |> equal "1.0"
    Array.max [| 1.00m; 1.0m |] |> string |> equal "1.00"

[<Fact>]
let ``Array.ofList works`` () =
    let xs = [1.; 2.]
    let ys = Array.ofList xs
    ys.Length |> equal 2

[<Fact>]
let ``Array.ofSeq works`` () =
    let xs = seq { yield 1; yield 2 }
    let ys = Array.ofSeq xs
    ys[0] |> equal 1

[<Fact>]
let ``Array.partition works`` () =
    let xs = [| 1; 2; 3; 4; 5 |]
    let ys, zs = xs |> Array.partition (fun x -> x % 2 = 0)
    ys |> equal [| 2; 4 |]
    zs |> equal [| 1; 3; 5 |]

[<Fact>]
let ``Array.pairwise works`` () =
    Array.pairwise<int> [||] |> equal [||]
    Array.pairwise [|1|] |> equal [||]
    Array.pairwise [|1; 2|] |> equal [|(1, 2)|]
    let xs = [|1; 2; 3; 4|]
    let ys = xs |> Array.pairwise
    ys |> equal [|(1, 2); (2, 3); (3, 4)|]

[<Fact>]
let ``Array.permute works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.; 6.|]
    let ys = xs |> Array.permute (fun i -> i + 1 - 2 * (i % 2))
    ys |> equal [|2.; 1.; 4.; 3.; 6.; 5.|]

[<Fact>]
let ``Array.pick works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.pick (fun x ->
        match x with
        | 2. -> Some x
        | _ -> None)
    |> equal 2.

[<Fact>]
let ``Array.range works`` () =
    [|1..5|]
    |> Array.reduce (+)
    |> equal 15
    [|0..2..9|]
    |> Array.reduce (+)
    |> equal 20

[<Fact>]
let ``Array.reduce works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.reduce (-)
    |> equal -8.

[<Fact>]
let ``Array.reduceBack applies the reduction from the last element`` () =
    Array.reduceBack (-) [|1; 2; 4|] |> equal 3
    Array.reduceBack (-) [|1.; 2.; 4.|] |> equal 3.
    Array.reduceBack (+) [|"a"; "b"; "c"|] |> equal "abc"
    Array.reduceBack (-) [|7|] |> equal 7

[<Fact>]
let ``Array.reduceBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.reduceBack (-)
    |> equal -2.

[<Fact>]
let ``Array.reduce Array.append works`` () = // See #2372
    let nums = [| [| 0 |]; [| 1 |] |]
    Array.reduce Array.append nums |> equal [|0; 1|]
    let nums2d = [| [| [| 0 |] |]; [| [| 1 |] |] |]
    Array.reduce Array.append nums2d
    |> equal [|[|0|]; [|1|]|]
    let strs = [| [| "a" |]; [| "b" |] |]
    Array.reduce Array.append strs
    |> equal [|"a"; "b"|]

[<Fact>]
let ``Array.replicate works`` () =
    Array.replicate 3 4
    |> equal [|4;4;4|]

[<Fact>]
let ``Array.rev works`` () =
    let xs = [|1;2;3|]
    let ys = xs |> Array.rev
    xs |> equal [|1;2;3|] // Make sure there is no side effects
    ys |> equal [|3;2;1|]

[<Fact>]
let ``Array.scan works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = xs |> Array.scan (+) 0.
    ys[2] + ys[3]
    |> equal 9.

[<Fact>]
let ``Array.scanBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = Array.scanBack (-) xs 0.
    ys[2] + ys[3]
    |> equal 3.

[<Fact>]
let ``Array.sort works`` () =
    let xs = [|3; 4; 1; -3; 2; 10|]
    let ys = [|"a"; "c"; "B"; "d"|]
    xs |> Array.sort |> equal [|-3; 1; 2; 3; 4; 10|]
    ys |> Array.sort |> equal [|"B"; "a"; "c"; "d"|]
    xs[0] |> equal 3 // Make sure there is no side effects

[<Fact>]
let ``Array.sort with tuples works`` () =
    let xs = [|3; 1; 1; -3|]
    let ys = [|"a"; "c"; "B"; "d"|]
    (xs, ys) ||> Array.zip |> Array.sort |> Array.item 1 |> equal (1, "B")

[<Fact>]
let ``Array.sortDescending works`` () =
    let xs = [|3; 4; 1; -3; 2; 10|]
    let ys = [|"a"; "c"; "B"; "d"|]
    xs |> Array.sortDescending |> equal [|10; 4; 3; 2; 1; -3|]
    ys |> Array.sortDescending |> equal [|"d"; "c"; "a"; "B"|]
    xs[0] |> equal 3 // Make sure there is no side effects

[<Fact>]
let ``Array.sortBy works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortBy (fun x -> -x)
    ys[0] + ys[1] |> equal 7.

[<Fact>]
let ``Array.sortByDescending works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortByDescending (fun x -> -x)
    ys[0] + ys[1] |> equal 3.

[<Fact>]
let ``Array.sortWith works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortWith (fun x y -> int(x - y))
    ys |> equal [|1.; 2.; 3.; 4.|]

[<Fact>]
let ``Array.sortInPlace works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlace xs
    xs[0] + xs[1] |> equal 3.

[<Fact>]
let ``Array.sortInPlaceBy works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlaceBy (fun x -> -x) xs
    xs[0] + xs[1] |> equal 14.

[<Fact>]
let ``Array.sortBy projects each element once, in order`` () =
    let projected = ResizeArray()
    [|3; 1; 2|] |> Array.sortBy (fun x -> projected.Add x; -x) |> equal [|3; 2; 1|]
    List.ofSeq projected |> equal [3; 1; 2]

[<Fact>]
let ``Array.sortInPlaceBy projects each element once, in order`` () =
    let projected = ResizeArray()
    let xs = [|3; 1; 2|]
    Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
    xs |> equal [|3; 2; 1|]
    List.ofSeq projected |> equal [3; 1; 2]

[<Fact>]
let ``Array.sortInPlaceBy sorts the array as it is after all projections`` () =
    let xs = [|30; 10; 20|]
    Array.sortInPlaceBy (fun x -> (if x = 20 then xs[0] <- 99); x) xs
    xs |> equal [|10; 20; 99|]
    let ys = [|3; 1; 2|]
    let mutable i = 0
    Array.sortInPlaceBy (fun y -> ys[i] <- y * 10; i <- i + 1; y) ys
    ys |> equal [|10; 20; 30|]

[<Fact>]
let ``Array.sortInPlaceBy leaves the array untouched when the projection throws`` () =
    let xs = [|3; 1; 4; 2|]
    throwsAnyError (fun () -> Array.sortInPlaceBy (fun x -> (if x = 4 then failwith "boom"); x) xs)
    xs |> equal [|3; 1; 4; 2|]

[<Fact>]
let ``Array.sortInPlaceBy projects each element once with larger arrays`` () =
    let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
    let input = Array.copy xs
    let projected = ResizeArray()
    Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
    projected.ToArray() |> equal input

[<Fact>]
let ``Array.sortInPlaceBy works with presorted runs`` () =
    let check (xs: int[]) =
        Array.sortInPlaceBy (fun x -> -x) xs
        xs |> equal (Array.init 1000 (fun i -> 999 - i))
    check (Array.init 1000 id)
    check (Array.init 1000 (fun i -> 999 - i))

[<Fact>]
let ``Array.sortInPlaceBy works with larger arrays`` () =
    let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
    Array.sortInPlaceBy (fun x -> -x) xs
    xs |> equal (Array.init 1001 (fun i -> 1000 - i))

[<Fact>]
let ``Array.sort puts NaN first`` () =
    let xs = Array.sort [|2.; nan; -1.; infinity; -infinity|]
    System.Double.IsNaN xs[0] |> equal true
    xs[1..] |> equal [|-infinity; -1.; 2.; infinity|]
    let ys = Array.sortDescending [|2.; nan; -1.|]
    System.Double.IsNaN ys[2] |> equal true
    ys[..1] |> equal [|2.; -1.|]

[<Fact>]
let ``Array.sort works with every integer type`` () =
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

[<Fact>]
let ``Array.sortDescending and Array.sortInPlace work with integer types`` () =
    Array.sortDescending [|10y; -128y; 127y; -1y; 2y|] |> equal [|127y; 10y; 2y; -1y; -128y|]
    Array.sortDescending [|10u; System.UInt32.MaxValue; 0u; 9u|] |> equal [|System.UInt32.MaxValue; 10u; 9u; 0u|]
    Array.sortDescending [|10UL; System.UInt64.MaxValue; 0UL; 9UL|] |> equal [|System.UInt64.MaxValue; 10UL; 9UL; 0UL|]
    let xs = [|10; -100; 9; -1|]
    Array.sort xs |> equal [|-100; -1; 9; 10|]
    Array.sortDescending xs |> equal [|10; 9; -1; -100|]
    xs |> equal [|10; -100; 9; -1|]
    Array.sortInPlace xs
    xs |> equal [|-100; -1; 9; 10|]

[<Fact>]
let ``Array.sort works with integer arrays created in generic code`` () =
    let xs = makeArrayInGenericCode 10 9 -100
    Array.sort xs |> equal [|-100; 9; 10|]
    Array.sortDescending xs |> equal [|10; 9; -100|]
    xs |> equal [|10; 9; -100|]
    Array.sortInPlace xs
    xs |> equal [|-100; 9; 10|]

[<Fact>]
let ``Array.filter works with numeric arrays`` () =
    let xs = [|5; -3; 9; 0; -3|]
    xs |> Array.filter (fun x -> x > 0) |> equal [|5; 9|]
    xs |> Array.where (fun x -> x < 0) |> equal [|-3; -3|]
    xs |> Array.filter (fun x -> x > 9) |> equal [||]
    let ys = xs |> Array.filter (fun _ -> true)
    ys |> equal xs
    ys[0] <- 100
    xs[0] |> equal 5
    [|1uy; 200uy; 255uy|] |> Array.filter (fun x -> x > 1uy) |> equal [|200uy; 255uy|]
    [|1L; -2L; 3L|] |> Array.filter (fun x -> x > 0L) |> equal [|1L; 3L|]
    [|1.5; -2.5; 3.5|] |> Array.filter (fun x -> x > 0.) |> equal [|1.5; 3.5|]

[<Fact>]
let ``Array.sortInPlaceWith works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlaceWith (fun x y -> int(x - y)) xs
    xs |> equal [|1.; 2.; 3.; 4.; 10.|]

[<Fact>]
let ``Array.sum with numbers works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.sum |> equal 3.

[<Fact>]
let ``Array.sumBy with numbers works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.sumBy (fun x -> x * 2.) |> equal 6.

[<Fact>]
let ``Array.sum with structs works`` () =
    let p1 = {x=1; y=10}
    let p2 = {x=2; y=20}
    [|p1; p2|] |> Array.sum |> equal {x=3; y=30}

[<Fact>]
let ``Array.sumBy with structs works`` () =
    let p1 = {x=1; y=10}
    let p2 = {x=2; y=20}
    [|p1; p2|] |> Array.sumBy (fun p -> p.y) |> equal 30
    [|p1; p2|] |> Array.sumBy Point.Neg |> equal {x = -3; y = -30}

// [<Fact>]
// let ``Array.sum with objects works`` () =
//     let p1 = {x=1; y=10; z=2}
//     let p2 = {x=2; y=20; z=1}
//     [|p1; p2|] |> Array.sum |> equal {x=3; y=30; z=3}

// [<Fact>]
// let ``Array.sumBy with objects works`` () =
//     let p1 = {x=1; y=10; z=2}
//     let p2 = {x=2; y=20; z=1}
//     [|p1; p2|] |> Array.sumBy (fun p -> p.y) |> equal 30
//     [|p1; p2|] |> Array.sumBy PointObj.Neg |> equal {x = -3; y = -30; z = -3}

[<Fact>]
let ``Array.sum with unions works`` () =
    [|MyNumber 1; MyNumber 2; MyNumber 3|]
    |> Array.sum |> equal (MyNumber 6)

[<Fact>]
let ``Array.sumBy with unions works`` () =
    [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
    |> Array.sumBy (fun x -> x.MyNumber) |> equal (MyNumber 12)

[<Fact>]
let ``Array.toList works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.toList
    ys[0] + ys[1]
    |> equal 3.

[<Fact>]
let ``Array.toSeq works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.toSeq
    ys |> Seq.head
    |> equal 1.

[<Fact>]
let ``Arrays can be enumerated`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let mutable total = 0
    for x in (xs :> seq<_>) do
        total <- total + int x
    total |> equal 10

[<Fact>]
let ``Array.truncate works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    xs |> Array.truncate 2
    |> Array.last
    |> equal 2.
    xs.Length |> equal 5 // Make sure there is no side effects
    // Array.truncate shouldn't throw an exception if there're not enough elements
    try xs |> Array.truncate 20 |> Array.length with _ -> -1
    |> equal 5

[<Fact>]
let ``Array.tryFind works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.tryFind ((=) 1.)
    |> Option.isSome |> equal true
    xs |> Array.tryFind ((=) 3.)
    |> Option.isSome |> equal false

[<Fact>]
let ``Array.tryFindIndex works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.tryFindIndex ((=) 2.)
    |> equal (Some 1)
    xs |> Array.tryFindIndex ((=) 3.)
    |> equal None

[<Fact>]
let ``Array.tryPick works`` () =
    let xs = [|1.; 2.|]
    let r = xs |> Array.tryPick (fun x ->
        match x with
        | 2. -> Some x
        | _ -> None)
    match r with
    | Some x -> x
    | None -> 0.
    |> equal 2.

[<Fact>]
let ``Array.unfold works`` () =
    let xs = 0. |> Array.unfold (fun n -> if n < 3.0 then Some(n+1., n+1.) else None)
    xs |> equal [|1.;2.;3.|]

[<Fact>]
let ``Array.unzip works`` () =
    let xs = [|1., 2.|]
    let ys, zs = xs |> Array.unzip
    ys[0] + zs[0]
    |> equal 3.

[<Fact>]
let ``Array.unzip3 works`` () =
    let xs = [|1., 2., 3.|]
    let ys, zs, ks = xs |> Array.unzip3
    ys[0] + zs[0] + ks[0]
    |> equal 6.

[<Fact>]
let ``Array.zip works`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = [|1.; 2.; 3.|]
    let zs = Array.zip xs ys
    let x, y = zs[0]
    x + y |> equal 2.

[<Fact>]
let ``Array.zip3 works`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = [|1.; 2.; 3.|]
    let zs = [|1.; 2.; 3.|]
    let ks = Array.zip3 xs ys zs
    let x, y, z = ks[0]
    x + y + z |> equal 3.

// [<Fact>]
// let ``Array as IList indexer has same behaviour`` () =
//     let xs = [|1.; 2.; 3.|]
//     let ys = xs :> _ System.Collections.Generic.IList
//     ys[0] <- -3.
//     ys[0] + ys[2]
//     |> equal 0.

// [<Fact>]
// let ``Array as IList count has same behaviour`` () =
//     let xs = [|1.; 2.; 3.|]
//     let ys = xs :> _ System.Collections.Generic.IList
//     ys.Count |> equal 3

// [<Fact>]
// let ``Array as IList Seq.length has same behaviour`` () =
//     let xs = [|1.; 2.; 3.|]
//     let ys = xs :> _ System.Collections.Generic.IList
//     ys |> Seq.length |> equal 3

[<Fact>]
let ``Mapping with typed arrays doesn't coerce`` () =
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

[<Fact>]
let ``Array.item works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.item 2 xs |> equal 3.

[<Fact>]
let ``Array.tryItem works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryItem 3 xs |> equal (Some 4.)
    Array.tryItem 4 xs |> equal None
    Array.tryItem -1 xs |> equal None

[<Fact>]
let ``Array.head works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.head xs |> equal 1.

[<Fact>]
let ``Array.tryHead works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryHead xs |> equal (Some 1.)
    Array.tryHead<float> [||] |> equal None

[<Fact>]
let ``Array.last works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.last |> equal 4.

[<Fact>]
let ``Array.tryLast works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryLast xs |> equal (Some 4.)
    Array.tryLast<float> [||] |> equal None

[<Fact>]
let ``Array.tail works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tail xs |> Array.length |> equal 3

[<Fact>]
let ``Array.groupBy returns valid array`` () =
    let xs = [|1; 2|]
    let actual = Array.groupBy (fun _ -> true) xs
    let actualKey, actualGroup = actual[0]
    let worked = actualKey && actualGroup[0] = 1 && actualGroup[1] = 2
    worked |> equal true

[<Fact>]
let ``Array.groupBy does not run into undefined exception`` () =
    let ys = [| 1;2;3 |] |> Array.groupBy (fun x -> x = 2)
    ys |> equal [| (false, [| 1;3 |]); (true, [| 2 |]) |]

[<Fact>]
let ``Array.groupBy maintains order`` () =
    let xs = [| 0,5; 1,5; 2,5; 3,5; 0,6; 1,6; 2,6; 3,6 |]
    let mapped = xs |> Array.take 4 |> Array.map (fun (x,y) -> x, [|x,y; x,y+1|])
    let grouped = xs |> Array.groupBy fst
    grouped |> equal mapped

[<Fact>]
let ``Array.except works`` () =
    Array.except [|2|] [|1; 3; 2|] |> Array.last |> equal 3
    Array.except [|2|] [|2; 4; 6|] |> Array.head |> equal 4
    Array.except [|1|] [|1; 1; 1; 1|] |> Array.isEmpty |> equal true
    Array.except [|49|] [|7; 49|] |> Array.last |> equal 7
    Array.except [|'t'; 'e'; 's'; 't'|] [|'t'; 'e'; 's'; 't'|] |> Array.isEmpty |> equal true
    Array.except [|'t'; 'e'; 's'; 't'|] [|'t'; 't'|] |> Array.isEmpty |> equal true
    Array.except [|(1, 2)|] [|(1, 2)|] |> Array.isEmpty |> equal true
    Array.except [|{ Bar= "test" }|] [|{ Bar = "test" }|] |> Array.isEmpty |> equal true
    // Array.except [|Map.empty |> (fun m -> m.Add(1, 2))|] [|Map.ofList [(1, 2)]|] |> Array.isEmpty |> equal true

[<Fact>]
let ``Array[i] is undefined in Fable when i is out of range`` () =
    let xs = [|0|]
#if FABLE_COMPILER_JAVASCRIPT
    isNull <| box xs[1] |> equal true
#else
    throwsAnyError (fun () -> xs[1] |> ignore)
#endif

[<Fact>]
let ``Array iterators from range do rewind`` () =
    let xs = [|1..5|] |> Array.toSeq
    xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"
    xs |> Seq.map string |> String.concat "," |> equal "1,2,3,4,5"

[<Fact>]
let ``Array indexed works`` () =
    let xs = [|1.; 2.; 3.|] |> Array.indexed
    xs.Length |> equal 3
    fst xs[2] |> equal 2
    snd xs[2] |> equal 3.

[<Fact>]
let ``Array.chunkBySize works`` () =
    [|1..8|] |> Array.chunkBySize 4 |> equal [| [|1..4|]; [|5..8|] |]
    [|1..10|] |> Array.chunkBySize 4 |> equal [| [|1..4|]; [|5..8|]; [|9..10|] |]

[<Fact>]
let ``Array.splitAt works`` () =
    let ar = [|1;2;3;4|]
    Array.splitAt 0 ar |> equal ([||], [|1;2;3;4|])
    Array.splitAt 3 ar |> equal ([|1;2;3|], [|4|])
    Array.splitAt 4 ar |> equal ([|1;2;3;4|], [||])

[<Fact>]
let ``Arrays are independent from type of the elements`` () =
    let fromArrayToListAndBack a = a |> Array.toList |> List.toArray
    [|"a";"b"|] |> fromArrayToListAndBack |> equal [|"a";"b"|]
    [|1;2|] |> fromArrayToListAndBack |> equal [|1;2|]

[<Fact>]
let ``Arrays are independent from being binded to a name`` () =
    let intList = [1;2;3]
    intList  |> List.toArray  |> equal [|1;2;3|]
    [1;2;3]  |> List.toArray  |> equal [|1;2;3|]

[<Fact>]
let ``Functions on arrays should behave the same whether binded to a name or not`` () =
    let fromArrayToListAndBack a = a |> Array.toList |> List.toArray
    [|1;2|] |> Array.toList |> List.toArray |> equal ([|1;2|] |> fromArrayToListAndBack)

[<Fact>]
let ``Array.skip works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    let ys = xs |> Array.skip 1
    ys |> Array.head |> equal 2.

[<Fact>]
let ``Array.skipWhile works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    let ys = xs |> Array.skipWhile (fun i -> i <= 3.)
    ys |> Array.head |> equal 4.

[<Fact>]
let ``Array.take works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    xs |> Array.take 2
    |> equal [|1.; 2.|]

[<Fact>]
let ``Array.take works II`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    // Array.take should throw an exception if there're not enough elements
    throwsAnyError (fun () -> xs |> Array.take 20 |> Array.length |> ignore)

[<Fact>]
let ``Array.takeWhile works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    xs |> Array.takeWhile (fun i -> i < 4.)
    |> equal [|1.; 2.; 3.|]

[<Fact>]
let ``Array.windowed works`` () = // See #1716
    let nums = [| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]
    Array.windowed 3 nums |> equal [|[|1.0; 1.5; 2.0|]; [|1.5; 2.0; 1.5|]; [|2.0; 1.5; 1.0|]; [|1.5; 1.0; 1.5|]|]
    Array.windowed 5 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0 |]; [| 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
    Array.windowed 6 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
    Array.windowed 7 nums |> Array.isEmpty |> equal true

[<Fact>]
let ``Array.allPairs works`` () =
    let xs = [|1;2;3;4|]
    let ys = [|'a';'b';'c';'d';'e';'f'|]
    Array.allPairs xs ys
    |> equal
        [|(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
            (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
            (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
            (4, 'd'); (4, 'e'); (4, 'f')|]

// [<Fact>]
// let ``Casting to System.Array works`` () =
//     let xs = [|1;2;3;4|] :> System.Array // Numeric array
//     let ys = [|'a';'b';'c';'d';'e';'f'|] :> System.Array
//     [ for i in xs do for j in ys do yield (unbox i, unbox j) ]
//     |> equal
//         [ (1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
//             (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
//             (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
//             (4, 'd'); (4, 'e'); (4, 'f') ]

// [<Fact>]
// let ``Testing against System.Array works`` () =
//     let xs = box [|1;2;3;4|]
//     let ys = box [|'a';'b';'c';'d';'e';'f'|]
//     let zs = box [1;2;3;4]
//     xs :? System.Array |> equal true
//     ys :? System.Array |> equal true
//     zs :? System.Array |> equal false

[<Fact>]
let ``System.Array.Copy works with numeric arrays`` () =
    let source = [| 99 |]
    let destination = [| 1; 2; 3 |]
    System.Array.Copy(source, 0, destination, 0, 1)
    equal [| 99; 2; 3 |] destination

[<Fact>]
let ``System.Array.Copy works with Int64 indexes and length`` () =
    let source = [|"xy"; "xx"; "xyz"|]
    let destination = [|"a"; "b"; "c"; "d"|]
    System.Array.Copy(source, destination, 3L)
    equal [|"xy"; "xx"; "xyz"; "d"|] destination
    System.Array.Copy(source, 1L, destination, 2L, 2L)
    equal [|"xy"; "xx"; "xx"; "xyz"|] destination

[<Fact>]
let ``System.Array.Copy works with non-numeric arrays`` () =
    let source = [| "xy"; "xx"; "xyz" |]
    let destination = [| "a"; "b"; "c" |]
    System.Array.Copy(source, 1, destination, 1, 2)
    equal [| "a"; "xx"; "xyz" |] destination

[<Fact>]
let ``Array.splitInto works`` () =
    [|1..10|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..7|]; [|8..10|] |]
    [|1..11|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..11|] |]
    [|1..12|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..12|] |]
    [|1..5|] |> Array.splitInto 4 |> equal [| [|1..2|]; [|3|]; [|4|]; [|5|] |]
    [|1..4|] |> Array.splitInto 20 |> equal [| [|1|]; [|2|]; [|3|]; [|4|] |]

[<Fact>]
let ``Array.exactlyOne works`` () =
    [|1.|] |> Array.exactlyOne |> equal 1.
    throwsAnyError (fun () -> Array.exactlyOne [|1.; 2.|] |> ignore)
    throwsAnyError (fun () -> Array.exactlyOne<int> [||] |> ignore)

[<Fact>]
let ``Array.tryExactlyOne works`` () =
    [|1.|] |> Array.tryExactlyOne |> equal (Some 1.)
    [|1.; 2.|] |> Array.tryExactlyOne |> equal None
    [||] |> Array.tryExactlyOne<float> |> equal None

[<Fact>]
let ``Array.replicate with a negative count throws ArgumentException`` () =
    throwsAnyError (fun () -> Array.replicate -1 1 |> ignore)
    throwsAnyError (fun () -> Array.replicate -1 "a" |> ignore)

[<Fact>]
let ``Array.randomShuffle works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let shuffled = Array.randomShuffle xs
    Array.sort shuffled |> equal xs
    Array.length shuffled |> equal 5

[<Fact>]
let ``Array.randomShuffleWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    let shuffled = Array.randomShuffleWith rng xs
    Array.sort shuffled |> equal xs
    Array.length shuffled |> equal 5

[<Fact>]
let ``Array.randomShuffleBy works`` () =
    let shuffled = Array.randomShuffleBy (fun () -> 0.0) [|1; 2; 3; 4; 5|]
    Array.sort shuffled |> equal [|1; 2; 3; 4; 5|]
    throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> 1.0) [|1; 2|] |> ignore)
    throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> -0.1) [|1; 2|] |> ignore)

[<Fact>]
let ``Array.randomShuffleInPlace works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    Array.randomShuffleInPlace xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]

[<Fact>]
let ``Array.randomShuffleInPlaceWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    Array.randomShuffleInPlaceWith rng xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]

[<Fact>]
let ``Array.randomShuffleInPlaceBy works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    Array.randomShuffleInPlaceBy (fun () -> 0.0) xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]
    throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> 1.0) [|1; 2|])
    throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> -0.1) [|1; 2|])

[<Fact>]
let ``Array.randomChoice works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let x = Array.randomChoice xs
    Array.contains x xs |> equal true
    throwsAnyError (fun () -> Array.randomChoice<int> [||] |> ignore)

[<Fact>]
let ``Array.randomChoiceWith works`` () =
    let xs = [|10; 20; 30|]
    let rng = System.Random(42)
    let x = Array.randomChoiceWith rng xs
    Array.contains x xs |> equal true

[<Fact>]
let ``Array.randomChoiceBy works`` () =
    let x = Array.randomChoiceBy (fun () -> 0.0) [|42; 99; 7|]
    x |> equal 42
    throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 1.0) [|1|] |> ignore)
    throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 0.5) [||] |> ignore)

[<Fact>]
let ``Array.randomChoices works`` () =
    let xs = [|1; 2; 3|]
    let choices = Array.randomChoices 5 xs
    Array.length choices |> equal 5
    choices |> Array.forall (fun x -> Array.contains x xs) |> equal true
    Array.randomChoices 0 xs |> equal [||]
    throwsAnyError (fun () -> Array.randomChoices -1 xs |> ignore)
    throwsAnyError (fun () -> Array.randomChoices 1 [||] |> ignore)

[<Fact>]
let ``Array.randomChoicesWith works`` () =
    let xs = [|10; 20; 30|]
    let rng = System.Random(42)
    let choices = Array.randomChoicesWith rng 4 xs
    Array.length choices |> equal 4
    choices |> Array.forall (fun x -> Array.contains x xs) |> equal true

[<Fact>]
let ``Array.randomChoicesBy works`` () =
    let choices = Array.randomChoicesBy (fun () -> 0.5) 3 [|10; 20; 30|]
    Array.length choices |> equal 3
    choices |> Array.forall (fun x -> x = 20) |> equal true

[<Fact>]
let ``Array.randomSample works`` () =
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

[<Fact>]
let ``Array.randomSampleWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    let sample = Array.randomSampleWith rng 3 xs
    Array.length sample |> equal 3
    sample |> Array.forall (fun x -> Array.contains x xs) |> equal true
    Array.distinct sample |> Array.length |> equal 3

[<Fact>]
let ``Array.randomSampleBy works`` () =
    let sample = Array.randomSampleBy (fun () -> 0.0) 3 [|1; 2; 3; 4; 5|]
    Array.length sample |> equal 3
    Array.distinct sample |> Array.length |> equal 3
    throwsAnyError (fun () -> Array.randomSampleBy (fun () -> 1.0) 1 [|1; 2|] |> ignore)
    throwsAnyError (fun () -> Array.randomSampleBy (fun () -> -0.1) 1 [|1; 2|] |> ignore)

// Exact Rust System.Random seed sequences do not yet match all .NET/FSharp.Core draws.
// [<Fact>]
// let ``Array.randomChoicesWith gives .NET's results for the same seed`` () = ()
// [<Fact>]
// let ``Array.randomChoicesWith gives FSharp.Core's results for the same seed`` () = ()
// [<Fact>]
// let ``Array.randomSampleWith gives .NET's results for the same seed`` () = ()
// [<Fact>]
// let ``Array.randomSampleWith gives FSharp.Core's results for the same seed`` () = ()
// [<Fact>]
// let ``Array.randomShuffleWith gives .NET's results for the same seed`` () = ()
// [<Fact>]
// let ``Array.randomShuffleWith gives FSharp.Core's results for the same seed`` () = ()

[<Fact>]
let ``Array.randomShuffleBy gives .NET's results`` () =
    Array.randomShuffleBy (fun () -> 0.0) [|0 .. 4|] |> equal [|0; 1; 2; 3; 4|]
    Array.randomShuffleBy (fun () -> 0.999) [|0 .. 4|] |> equal [|4; 0; 1; 2; 3|]

[<Fact>]
let ``Array.randomSampleBy gives .NET's results`` () =
    Array.randomSampleBy (fun () -> 0.0) 3 [|0 .. 4|] |> equal [|0; 4; 3|]
    Array.randomSampleBy (fun () -> 0.999) 3 [|0 .. 4|] |> equal [|4; 3; 2|]

[<Fact>]
let ``Array.randomShuffleBy matches FSharp.Core`` () =
    Array.randomShuffleBy (fun () -> 0.0) [|0 .. 4|] |> equal [|0; 1; 2; 3; 4|]
    Array.randomShuffleBy (fun () -> 0.999) [|0 .. 4|] |> equal [|4; 0; 1; 2; 3|]
    let xs = [|0 .. 4|]
    Array.randomShuffleInPlaceBy (fun () -> 0.999) xs
    xs |> equal [|4; 0; 1; 2; 3|]
    let mutable calls = 0
    let next () =
        calls <- calls + 1
        float ((calls * 37) % 100) / 100.0
    Array.randomShuffleBy next [|0 .. 9|] |> equal [|3; 7; 2; 6; 9; 0; 8; 4; 5; 1|]
    calls |> equal 9

[<Fact>]
let ``Array.randomSampleBy matches FSharp.Core`` () =
    Array.randomSampleBy (fun () -> 0.0) 3 [|0 .. 4|] |> equal [|0; 4; 3|]
    Array.randomSampleBy (fun () -> 0.999) 3 [|0 .. 4|] |> equal [|4; 3; 2|]
    Array.randomSampleBy (fun () -> 0.0) 0 ([||]: int[]) |> equal [||]
    // Above the max set size it draws again on a repeated index
    let values = [|0.0; 0.0; 0.5|]
    let mutable calls = 0
    let next () =
        calls <- calls + 1
        values[calls - 1]
    Array.randomSampleBy next 2 [|0 .. 21|] |> equal [|0; 11|]
    calls |> equal 3

[<Fact>]
let ``Array random functions draw from the given Random like FSharp.Core`` () =
    let rng = System.Random(42)
    let shuffled = Array.randomShuffleWith rng [|0 .. 9|]
    Array.randomShuffleWith (System.Random(42)) [|0 .. 9|] |> equal shuffled
    let reference = System.Random(42)
    for i in 0 .. 8 do reference.Next(i, 10) |> ignore
    rng.Next() |> equal (reference.Next())
    let rng = System.Random(42)
    let sample = Array.randomSampleWith rng 3 [|0 .. 9|]
    Array.randomSampleWith (System.Random(42)) 3 [|0 .. 9|] |> equal sample
    let reference = System.Random(42)
    for i in 0 .. 2 do reference.Next(0, 10 - i) |> ignore
    rng.Next() |> equal (reference.Next())

[<Fact>]
let ``Array random functions give FSharp.Core's error messages`` () =
    let message = "randomizer returned NaN, should be in range [0.0, 1.0)."
    throwsErrorContaining message (fun () -> Array.randomShuffleBy (fun () -> nan) [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomChoiceBy (fun () -> nan) [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomChoicesBy (fun () -> nan) 2 [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomSampleBy (fun () -> nan) 1 [|1; 2|])
    throwsErrorContaining "The input array was empty." (fun () -> Array.randomChoiceWith (System.Random(1)) ([||]: int[]))
    throwsErrorContaining "The input must be non-negative.\ncount = -1" (fun () -> Array.randomSampleBy (fun () -> 0.0) -1 [|1|])

[<Fact>]
let ``Array.transpose works`` () =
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
    Array.transpose<int> [| |]
    |> equal [| |]
    // array of empty arrays - m x 0 array transposes to 0 x m (i.e. empty)
    Array.transpose<int> [| [||] |]
    |> equal [| |]
    Array.transpose<int> [| [||]; [||] |]
    |> equal [| |]

    // jagged arrays throw on transpose
    throwsAnyError (fun () -> Array.transpose [| [|1; 2|]; [|3|] |])
    throwsAnyError (fun () -> Array.transpose [| [|1|]; [|2; 3|] |])

[<Fact>]
let ``Array.updateAt works`` () =
    // integer list
    equal [|0; 2; 3; 4; 5|] (Array.updateAt 0 0 [|1..5|])
    equal [|1; 2; 0; 4; 5|] (Array.updateAt 2 0 [|1..5|])
    equal [|1; 2; 3; 4; 0|] (Array.updateAt 4 0 [|1..5|])

    //string list
    equal [|"0"; "2"; "3"; "4"; "5"|] (Array.updateAt 0 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "0"; "4"; "5"|] (Array.updateAt 2 "0" [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"; "0"|] (Array.updateAt 4 "0" [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.updateAt<int> 0 0 [||] |> ignore)
    throwsAnyError (fun () -> Array.updateAt -1 0 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.updateAt 2 0 [|1|] |> ignore)

[<Fact>]
let ``Array.insertAt works`` () =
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

[<Fact>]
let ``Array.insertAt works with an array created in generic code`` () =
    Array.insertAt 1 5 (createGeneric 2 0) |> equal [|0; 5; 0|]
    Array.insertAt 1 5.5 (createGeneric 2 0.5) |> equal [|0.5; 5.5; 0.5|]
    Array.insertAt 1 5uy (createGeneric 2 0uy) |> equal [|0uy; 5uy; 0uy|]
    Array.insertManyAt 1 [|5; 6|] (createGeneric 2 0) |> equal [|0; 5; 6; 0|]
    insertManyAtCreated 0 [|5; 6|] |> equal [|0; 5; 6; 0|]

[<Fact>]
let ``Array slicing functions work with an array created in generic code`` () =
    Array.skip 1 (createGeneric 3 1) |> equal [|1; 1|]
    Array.take 2 (createGeneric 3 1) |> equal [|1; 1|]
    Array.tail (createGeneric 3 1) |> equal [|1; 1|]
    Array.tail (replicateGeneric 3 1) |> equal [|1; 1|]
    Array.skipWhile (fun x -> x = 0) (createGeneric 2 1) |> equal [|1; 1|]
    Array.takeWhile (fun x -> x = 1) (createGeneric 2 1) |> equal [|1; 1|]
    Array.updateAt 0 9 (createGeneric 2 1) |> equal [|9; 1|]

[<Fact>]
let ``Array.insertManyAt works`` () =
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

[<Fact>]
let ``Array.removeAt works`` () =
    // integer list
    equal [|2; 3; 4; 5|] (Array.removeAt 0 [|1..5|])
    equal [|1; 2; 4; 5|] (Array.removeAt 2 [|1..5|])
    equal [|1; 2; 3; 4|] (Array.removeAt 4 [|1..5|])

    //string list
    equal [|"2"; "3"; "4"; "5"|] (Array.removeAt 0 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "4"; "5"|] (Array.removeAt 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"; "4"|] (Array.removeAt 4 [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.removeAt<int> 0 [||] |> ignore)
    throwsAnyError (fun () -> Array.removeAt -1 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.removeAt 2 [|1|] |> ignore)

[<Fact>]
let ``Array.removeManyAt works`` () =
    // integer list
    equal [|3; 4; 5|] (Array.removeManyAt 0 2 [|1..5|])
    equal [|1; 2; 5|] (Array.removeManyAt 2 2 [|1..5|])
    equal [|1; 2; 3|] (Array.removeManyAt 3 2 [|1..5|])

    //string list
    equal [|"3"; "4"; "5"|] (Array.removeManyAt 0 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "5"|] (Array.removeManyAt 2 2 [|"1"; "2"; "3"; "4"; "5"|])
    equal [|"1"; "2"; "3"|] (Array.removeManyAt 3 2 [|"1"; "2"; "3"; "4"; "5"|])

    // empty list & out of bounds
    throwsAnyError (fun () -> Array.removeManyAt<int> 0 2 [||] |> ignore)
    throwsAnyError (fun () -> Array.removeManyAt -1 2 [|1|] |> ignore)
    throwsAnyError (fun () -> Array.removeManyAt 2 2 [|1|] |> ignore)

// [<Fact>]
// let ``System.Array.Resize works`` () =
//     let mutable xs = [|1; 2; 3; 4; 5|]
//     System.Array.Resize(&xs, 3)
//     xs |> equal [|1; 2; 3|]
//     System.Array.Resize(&xs, 7)
//     xs |> equal [|1; 2; 3; 0; 0; 0; 0|]
//     System.Array.Resize(&xs, 0)
//     xs |> equal [||]
//     xs <- null
//     System.Array.Resize(&xs, 3)
//     xs |> equal [|0; 0; 0|]
//     xs <- null
//     System.Array.Resize(&xs, 0)
//     xs |> equal [||]

// Unsupported/target-specific JS array tests:
// [<Fact>]
// let ``Typed Arrays work`` () = ()
// Reason: Rust arrays have no JavaScript typed-array constructors or typed-array storage modes.
//
// [<Fact>]
// let ``Numeric array literals respect --typedArrays`` () = ()
// Reason: --typedArrays and typedArrayOr are JavaScript-only.
//
// [<Fact>]
// let ``Array.zeroCreate respects --typedArrays`` () = ()
// Reason: Rust arrays do not expose JavaScript typed-array constructors.
//
// [<Fact>]
// let ``Array module functions respect --typedArrays`` () = ()
// Reason: Rust arrays do not use JavaScript typed-array storage.
//
// [<Fact>]
// let ``Byte arrays respect --typedArrays`` () = ()
// Reason: Rust byte arrays have native Rust representation, not JavaScript typed arrays.
//
// [<Fact>]
// let ``Array.filter keeps the array type`` () = ()
// Reason: This assertion checks JavaScript Int32Array/Uint8Array/Float64Array constructors.
//
// [<Fact>]
// let ``Array ICollection.IsReadOnly works`` () = ()
// [<Fact>]
// let ``Array IReadOnlyCollection.Count works`` () = ()
// [<Fact>]
// let ``IReadOnlyList indexer works`` () = ()
// Reason: generated Rust does not currently contain IReadOnlyCollection/IReadOnlyList lowering for arrays.
//
// [<Fact>]
// let ``Array ICollection.Contains works`` () = ()
// [<Fact>]
// let ``Array ICollection.Contains with typed arrays works`` () = ()
// [<Fact>]
// let ``Array ICollection.CopyTo works`` () = ()
// [<Fact>]
// let ``Array ICollection.CopyTo with typed arrays works`` () = ()
// [<Fact>]
// let ``Array ICollection.Count works`` () = ()
// [<Fact>]
// let ``Array ICollection.Count with typed arrays works`` () = ()
// [<Fact>]
// let ``Array ICollection.IsReadOnly works`` () = ()
// [<Fact>]
// let ``Array ICollection.IsReadOnly with typed arrays works`` () = ()
// [<Fact>]
// let ``Array IReadOnlyCollection.Count works`` () = ()
// [<Fact>]
// let ``Array IReadOnlyCollection.Count with typed arrays works`` () = ()
// Reason: Rust array lowering does not implement ICollection/IReadOnlyCollection interface members yet.
//
// [<Fact>]
// let ``IReadOnlyList indexer throws when out of range`` () = ()
// Reason: IReadOnlyList_1 generated imports are missing in Rust.
//
// [<Fact>]
// let ``Mapping from Dynamic to Typed Arrays works`` () = ()
// [<Fact>]
// let ``Mapping from Typed to Typed Arrays works`` () = ()
// Reason: these are JavaScript typed-array interconversion tests.
//
// [<Fact>]
// let ``Byte arrays are not clamped by default`` () = ()
// [<Fact>]
// let ``Clamped byte arrays work`` () = ()
// Reason: byte clamping is JavaScript Uint8Array behavior, not Rust array behavior.
//
// [<Fact>]
// let ``Array as IList indexer has same behaviour`` () = ()
// [<Fact>]
// let ``Array as IList count has same behaviour`` () = ()
// [<Fact>]
// let ``Array as IList Seq.length has same behaviour`` () = ()
// Reason: generic/non-generic IList casts are not supported by the Rust array lowering.
//
// [<Fact>]
// let ``Casting to System.Array works`` () = ()
// [<Fact>]
// let ``Testing against System.Array works`` () = ()
// [<Fact>]
// let ``System.Array.BinarySearch non-generic overloads work`` () = ()
// Reason: System.Array as a boxed array/unboxing and non-generic BinarySearch overload lowering are unsupported.
//
// [<Fact>]
// let ``Array.blit works with deceiving typed arrays`` () = ()
// Reason: this uses JavaScript-only Emit/interop to manufacture an array with the wrong constructor.
//
// [<Fact>]
// let ``Array[i] is undefined in Fable when i is out of range`` () = ()
// Reason: Rust throws on out-of-range array access instead of returning JS undefined.
