module Fable.Tests.Arrays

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
#endif

type ExceptFoo = { Bar:string }

let f (x:obj) (y:obj) (z:obj) = (string x) + (string y) + (string z)

let map f ar = Array.map f ar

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

[<CustomEquality; CustomComparison>]
type NeverEqualKey =
    { V: int }
    override this.Equals(other) = match other with :? NeverEqualKey as k -> k.V = this.V | _ -> false
    override this.GetHashCode() = this.V
    interface System.IComparable with
        member this.CompareTo(other) =
            match other with
            | :? NeverEqualKey as k -> if this.V < k.V then -1 else 1
            | _ -> invalidArg "other" "not a NeverEqualKey"

[<CustomEquality; CustomComparison>]
type NeverEqualDescKey =
    { W: int }
    override this.Equals(other) = match other with :? NeverEqualDescKey as k -> k.W = this.W | _ -> false
    override this.GetHashCode() = this.W
    interface System.IComparable with
        member this.CompareTo(other) =
            match other with
            | :? NeverEqualDescKey as k -> if this.W > k.W then 1 else -1
            | _ -> invalidArg "other" "not a NeverEqualDescKey"

[<CustomEquality; CustomComparison>]
type ThrowingKey =
    { T: int }
    override this.Equals(other) = match other with :? ThrowingKey as k -> k.T = this.T | _ -> false
    override this.GetHashCode() = this.T
    interface System.IComparable with
        member this.CompareTo(other) =
            match other with
            | :? ThrowingKey as k -> if this.T = 7 || k.T = 7 then failwith "boom" else compare this.T k.T
            | _ -> invalidArg "other" "not a ThrowingKey"

type Things =
    { MainThing: int
      OtherThing: string }

type Animal = Duck of int | Dog of int

[<Fact>]
let ``test Array expressions works`` () =
    let a1: int[] = [||]
    a1 |> equal [||]
    a1.Length |> equal 0
    let a2 = [|1; 2; 3|]
    a2 |> equal [|1; 2; 3|]
    a2.Length |> equal 3

[<Fact>]
let ``test Array equality works`` () =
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
let ``test Array.Equals works`` () =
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
let ``test Array comparison works`` () =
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
let ``test Array compare works`` () =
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
let ``test Array get by index works`` () =
    let arr = [|1; 2; 3|]
    arr[0] |> equal 1
    arr[1] |> equal 2
    arr[2] |> equal 3

[<Fact>]
let ``test Array set by index works`` () =
    let arr = [|1; 2; 3|]
    arr[1] <- arr[2] + 1
    arr |> equal [|1; 4; 3|]

[<Fact>]
let ``test Array pass by reference works`` () =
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

[<Fact>]
let ``test Array.empty generic works`` () =
    let xs = [||]
    xs.Length |> equal 0

[<Fact>]
let ``test Array.create with struct tuple works`` () =
    let xs = Array.create 3 struct (2, "a")
    xs.Length |> equal 3
    xs |> equal [|struct (2, "a"); struct (2, "a"); struct (2, "a")|]

[<Fact>]
let ``test Array.create with object tuple works`` () =
    let xs = Array.create 3 (2, "a")
    xs.Length |> equal 3
    xs |> equal [|(2, "a"); (2, "a"); (2, "a")|]

[<Fact>]
let ``test Array.zeroCreate with string works`` () =
    let xs = Array.zeroCreate<string> 3
    xs.Length |> equal 3

[<Fact>]
let ``test Array.zeroCreate with struct tuple works`` () =
    let xs = Array.zeroCreate<struct (int * string)> 3
    xs.Length |> equal 3

[<Fact>]
let ``test Pattern matching with arrays works`` () =
    match [||] with [||] -> true | _ -> false
    |> equal true
    match [|1|] with [||] -> 0 | [|x|] -> 1 | _ -> 2
    |> equal 1
    match [|"a";"b"|] with [|"a";"b"|] -> 1 | _ -> 2
    |> equal 1

[<Fact>]
let ``test ParamArrayAttribute works`` () =
    ParamArrayTest.Add(1, 2) |> equal 3

[<Fact>]
let ``test Passing an array to ParamArrayAttribute works`` () =
    ParamArrayTest.Add([|3; 2|]) |> equal 5

[<Fact>]
let ``test Passing an array to ParamArrayAttribute from another function works`` () =
    add [|5;-7|] |> equal -2

[<Fact>]
let ``test Can spread a complex expression`` () =
    let sideEffect (ar: int[]) = ar.[1] <- 5
    ParamArrayTest.Add(let ar = [|1;2;3|] in sideEffect ar; ar)
    |> equal 9

[<Fact>]
let ``test ParamArrayAttribute works in a primary constructor`` () =
    ParamArrayCtor().Length |> equal 0
    ParamArrayCtor(7).Length |> equal 1
    ParamArrayCtor(1, 2, 3).Length |> equal 3
    ParamArrayCtor(1, 2, 3).Sum |> equal 6

[<Fact>]
let ``test Passing an array to ParamArrayAttribute works in a primary constructor`` () =
    let xs = [| 4; 5 |]
    ParamArrayCtor([| 1; 2; 3 |]).Length |> equal 3
    ParamArrayCtor(xs).Length |> equal 2
    ParamArrayCtor(xs).Sum |> equal 9

[<Fact>]
let ``test ParamArrayAttribute works in a primary constructor with other arguments`` () =
    ParamArrayCtorWithArg("a").Length |> equal 0
    ParamArrayCtorWithArg("a", 7).Length |> equal 1
    ParamArrayCtorWithArg("a", 1, 2, 3).Length |> equal 3
    ParamArrayCtorWithArg("a", [| 1; 2; 3 |]).Sum |> equal 6
    ParamArrayCtorWithArg("a", 1, 2, 3).Name |> equal "a"

[<Fact>]
let ``test ParamArrayAttribute works in the primary constructor of a derived class`` () =
    let d = ParamArrayCtorDerived(1, 2)
    d.Length |> equal 2
    d.DerivedLength |> equal 2
    d.Sum |> equal 3
    ParamArrayCtorDerived().Length |> equal 0

[<Fact>]
let ``test ParamArrayAttribute works in a generic primary constructor`` () =
    ParamArrayCtorGeneric<int>().Items.Length |> equal 0
    ParamArrayCtorGeneric("a", "b").Items |> equal [| "a"; "b" |]

[<Fact>]
let ``test ParamArrayAttribute works in a constructor called from a lambda`` () =
    let f = fun x -> ParamArrayCtorWithArg("q", x, x, x)
    [ 1; 2 ] |> List.sumBy (fun x -> (f x).Sum) |> equal 9

[<Fact>]
let ``test ParamArrayAttribute argument is an array in a method`` () =
    ParamArrayMutable.Append(1, 2) |> equal [| 1; 2; 9 |]
    ParamArrayMutable.SetFirst(1, 2) |> equal [| 7; 2 |]

[<Fact>]
let ``test ParamArrayAttribute argument is an array in a constructor`` () =
    let m = ParamArrayMutable(1, 2, 3)
    m.Set(0, 5)
    m.Items |> equal [| 5; 2; 3 |]
    Array.append m.Items [| 1 |] |> equal [| 5; 2; 3; 1 |]
    ParamArrayMutable("ab", 1, 2).Items |> equal [| 1; 2; 2 |]

[<Fact>]
let ``test ParamArrayAttribute argument is an array in a base constructor call`` () =
    ParamArrayDerivedAppend(1, 2).BaseItems |> equal [| 1; 2; 1; 2 |]
    let d = ParamArrayDerivedArray(1, 2)
    d.Set(0, 9)
    d.Items |> equal [| 9; 2 |]
    Array.append (ParamArrayDerivedArray(1, 2)).Items [| 0 |] |> equal [| 1; 2; 0 |]
    let s = ParamArrayDerivedSet(1, 2)
    s.Items |> equal [| 100; 2 |]
    s.Own |> equal [| 100; 2 |]

[<Fact>]
let ``test ParamArrayAttribute argument is an array in constructors with self reference`` () =
    let s = ParamArrayDerivedSecondary(1, 2)
    s.N |> equal 2
    s.Items |> equal [| 1; 2; 0 |]
    let t = ParamArrayThis(1, 2)
    t.Items |> equal [| 4; 2; 5 |]
    t.Doubled |> equal [| 1; 2; 1; 2 |]
    let t2 = ParamArrayThen(1, 2)
    t2.Items |> equal [| 1; 2; 1 |]
    t2.Extra |> equal [| 50; 2; 2 |]

[<Fact>]
let ``test Mapping from values to functions works`` () =
    let a = [| "a"; "b"; "c" |]
    let b = [| 1; 2; 3 |]
    let concaters1 = a |> Array.map (fun x y -> y + x)
    let concaters2 = a |> Array.map (fun x -> (fun y -> y + x))
    let concaters3 = a |> Array.map (fun x -> let f = (fun y -> y + x) in f)
    let concaters4 = a |> Array.map f
    let concaters5 = b |> Array.mapi f
    concaters1.[0] "x" |> equal "xa"
    concaters2.[1] "x" |> equal "xb"
    concaters3.[2] "x" |> equal "xc"
    concaters4.[0] "x" "y" |> equal "axy"
    concaters5.[1] "x" |> equal "12x"
    let f2 = f
    a |> Array.mapi f2 |> Array.item 2 <| "x" |> equal "2cx"

[<Fact>]
let ``test Mapping from typed arrays to non-numeric arrays doesn't coerce values`` ()=
    let xs = map string [|1;2|]
    (box xs.[0]) :? string |> equal true
    let xs2 = Array.map string [|1;2|]
    (box xs2.[1]) :? string |> equal true

[<Fact>]
let ``test Array slice with upper index work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
    xs.[..2] |> Array.sum |> equal 6
    xs.[..2] <- ys
    xs |> Array.sum |> equal 39

[<Fact>]
let ``test Array slice with lower index work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
    xs.[4..] |> Array.sum |> equal 11
    xs.[4..] <- ys
    xs |> Array.sum |> equal 26

[<Fact>]
let ``test Array slice with both indices work`` () =
    let xs = [| 1; 2; 3; 4; 5; 6 |]
    let ys = [| 8; 8; 8; 8; 8; 8; 8; 8; |]
    xs.[1..3] |> Array.sum |> equal 9
    xs.[1..3] <- ys
    xs |> Array.sum |> equal 36

[<Fact>]
let ``test Array slice with non-numeric arrays work`` () =
    let xs = [|"A";"B";"C";"D"|]
    xs.[1..2] <- [|"X";"X";"X";"X"|]
    equal xs.[2] "X"
    equal xs.[3] "D"

[<Fact>]
let ``test Array slices clamp the bounds like .NET`` () =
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

[<Fact>]
let ``test Array literals work`` () =
    let x = [| 1; 2; 3; 4; 5 |]
    equal 5 x.Length

[<Fact>]
let ``test Array indexer getter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    x.[2] |> equal 3.

[<Fact>]
let ``test Array indexer setter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    x.[3] <- 10.
    equal 10. x.[3]

[<Fact>]
let ``test Array getter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    Array.get x 2 |> equal 3.

[<Fact>]
let ``test Array setter works`` () =
    let x = [| 1.; 2.; 3.; 4.; 5. |]
    Array.set x 3 10.
    equal 10. x.[3]

[<Fact>]
let ``test xs.Length works`` () =
    let xs = [| 1.; 2.; 3.; 4. |]
    xs.Length |> equal 4

[<Fact>]
let ``test Array.zeroCreate works`` () =
    let xs = Array.zeroCreate 2
    equal 2 xs.Length
    equal 0 xs.[1]

// See https://github.com/fable-compiler/repl/issues/96
[<Fact>]
let ``test Array.zeroCreate works with KeyValuePair`` () =
    let a = Array.zeroCreate<System.Collections.Generic.KeyValuePair<float,bool>> 3
    equal 0. a.[1].Key
    equal false a.[2].Value

let replicateGeneric<'T> (count: int) (value: 'T) = Array.replicate count value

let createGeneric<'T> (count: int) (value: 'T) = Array.create count value

[<Fact>]
let ``test Array.create works`` () =
    let xs = Array.create 2 5
    equal 2 xs.Length
    Array.sum xs |> equal 10

[<Fact>]
let ``test Array.replicate works`` () =
    Array.replicate 3 "a" |> equal [| "a"; "a"; "a" |]
    Array.replicate 2 1.5 |> equal [| 1.5; 1.5 |]
    Array.replicate 2 7uy |> equal [| 7uy; 7uy |]
    Array.replicate 0 1 |> equal [||]
    Array.replicate 2 [| 1 |] |> equal [| [| 1 |]; [| 1 |] |]

[<Fact>]
let ``test Array.replicate picks the storage from the element type`` () =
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

[<Fact>]
let ``test Array.create picks the storage from the element type`` () =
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

[<Fact>]
let ``test Array.replicate and Array.create with a negative count throw ArgumentException`` () =
    let raised (f: unit -> int) =
        try
            f () |> ignore
            "none"
        with
        | :? System.ArgumentException as e when e.Message.StartsWith("The input must be non-negative.") ->
            "ArgumentException"
        | _ -> "other"
    raised (fun () -> Array.replicate -1 1 |> Array.length) |> equal "ArgumentException"
    raised (fun () -> Array.replicate -1 "a" |> Array.length) |> equal "ArgumentException"
    raised (fun () -> Array.create -1 1 |> Array.length) |> equal "ArgumentException"
    raised (fun () -> Array.create -1 "a" |> Array.length) |> equal "ArgumentException"

let padLeft (n: int) (x: 'T) (xs: 'T[]) = Array.append (Array.create (n - xs.Length) x) xs

let padRight (n: int) (x: 'T) (xs: 'T[]) = Array.append xs (Array.replicate (n - xs.Length) x)

let concatWithCreated (x: 'T) (xs: 'T[]) = Array.concat [ Array.create 2 x; xs ]

let insertManyAtCreated (x: 'T) (ys: 'T[]) = Array.insertManyAt 1 ys (Array.create 2 x)

[<Fact>]
let ``test Array.append works with an array created in generic code`` () =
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

[<Fact>]
let ``test Array.concat works with an array created in generic code`` () =
    Array.concat [ createGeneric 2 1; [| 3 |] ] |> equal [| 1; 1; 3 |]
    Array.concat [ [| 3 |]; createGeneric 2 1 ] |> equal [| 3; 1; 1 |]
    Array.concat [ [| 3 |]; replicateGeneric 2 1 ] |> equal [| 3; 1; 1 |]
    Array.concat [ createGeneric 2 1; createGeneric 1 3 ] |> equal [| 1; 1; 3 |]
    concatWithCreated 1 [| 3 |] |> equal [| 1; 1; 3 |]
    concatWithCreated 0.5 [| 1.5 |] |> equal [| 0.5; 0.5; 1.5 |]
    concatWithCreated 1uy [| 3uy |] |> equal [| 1uy; 1uy; 3uy |]

[<Fact>]
let ``test Array.insertAt works with an array created in generic code`` () =
    Array.insertAt 1 5 (createGeneric 2 0) |> equal [| 0; 5; 0 |]
    Array.insertAt 1 5.5 (createGeneric 2 0.5) |> equal [| 0.5; 5.5; 0.5 |]
    Array.insertAt 1 5.5 (replicateGeneric 2 0.5) |> equal [| 0.5; 5.5; 0.5 |]
    Array.insertAt 1 5uy (createGeneric 2 0uy) |> equal [| 0uy; 5uy; 0uy |]
    Array.insertManyAt 1 [| 5; 6 |] (createGeneric 2 0) |> equal [| 0; 5; 6; 0 |]
    insertManyAtCreated 0 [| 5; 6 |] |> equal [| 0; 5; 6; 0 |]

[<Fact>]
let ``test Array slicing functions work with an array created in generic code`` () =
    Array.skip 1 (createGeneric 3 1) |> equal [| 1; 1 |]
    Array.take 2 (createGeneric 3 1) |> equal [| 1; 1 |]
    Array.tail (createGeneric 3 1) |> equal [| 1; 1 |]
    Array.tail (replicateGeneric 3 1) |> equal [| 1; 1 |]
    Array.skipWhile (fun x -> x = 0) (createGeneric 2 1) |> equal [| 1; 1 |]
    Array.takeWhile (fun x -> x = 1) (createGeneric 2 1) |> equal [| 1; 1 |]
    Array.updateAt 0 9 (createGeneric 2 1) |> equal [| 9; 1 |]

[<Fact>]
let ``test Array.append works with bool arrays`` () =
    Array.append (Array.create 2 true) [| false |] |> equal [| true; true; false |]
    Array.append [| false |] (Array.replicate 2 true) |> equal [| false; true; true |]
    Array.append (Array.zeroCreate<bool> 2) [| true |] |> equal [| false; false; true |]
    Array.concat [ Array.create 2 true; [| false |] ] |> equal [| true; true; false |]

[<Fact>]
let ``test Array.append works with an array from generic map`` () =
    Array.append (map (fun x -> x + 1) [| 1 |]) [| 3 |] |> equal [| 2; 3 |]

[<Fact>]
let ``test System.Array.ConvertAll works`` () =
    let xs = [| 1.; 2.; 3.; 4. |]
    let ys = System.Array.ConvertAll(xs, System.Converter(fun x -> int x))
    ys |> Seq.toList |> equal [1;2;3;4]

[<Fact>]
let ``test Array.blit works`` () =
    let xs = [| 1..10 |]
    let ys = Array.zeroCreate 20
    Array.blit xs 3 ys 5 4        // [|0; 0; 0; 0; 0; 4; 5; 6; 7; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0|]
    ys.[5] + ys.[6] + ys.[7] + ys.[8] |> equal 22

[<Fact>]
let ``test Array.blit works with non typed arrays`` () =
    let xs = [| 'a'..'h' |] |> Array.map string
    let ys = Array.zeroCreate 20
    Array.blit xs 3 ys 5 4
    ys.[5] + ys.[6] + ys.[7] + ys.[8] |> equal "defg"

[<Fact>]
let ``test Array.copy works`` () =
    let xs = [| 1; 2; 3; 4 |]
    let ys = Array.copy xs
    xs.[0] <- 0                   // Ensure a deep copy
    ys |> Array.sum |> equal 10

[<Fact>]
let ``test Array.distinct works`` () =
    let xs = [| 1; 1; 1; 2; 2; 3; 3 |]
    let ys = xs |> Array.distinct
    ys |> Array.length |> equal 3
    ys |> Array.sum |> equal 6

[<Fact>]
let ``test Array.distinct with tuples works`` () =
    let xs = [|(1, 2); (2, 3); (1, 2)|]
    let ys = xs |> Array.distinct
    ys |> Array.length |> equal 2
    ys |> Array.sumBy fst |> equal 3

[<Fact>]
let ``test Array.distinctBy works`` () =
    let xs = [| 4; 4; 4; 6; 6; 5; 5 |]
    let ys = xs |> Array.distinctBy (fun x -> x % 2)
    ys |> Array.length |> equal 2
    ys |> Array.head >= 4 |> equal true

[<Fact>]
let ``test Array.distinctBy with tuples works`` () =
    let xs = [| 4,1; 4,2; 4,3; 6,4; 6,5; 5,6; 5,7 |]
    let ys = xs |> Array.distinctBy (fun (x,_) -> x % 2)
    ys |> Array.length |> equal 2
    ys |> Array.head |> fst >= 4 |> equal true

[<Fact>]
let ``test Array distinctBy works on not so large array`` () =
    let xs = [| 0 .. 500 |]
    let ys =
        Array.append xs xs
        |> Array.distinctBy (fun x -> x.ToString())
    ys |> equal xs

[<Fact>]
let ``test Array.sub works`` () =
    let xs = [|0..99|]
    let ys = Array.sub xs 5 10    // [|5; 6; 7; 8; 9; 10; 11; 12; 13; 14|]
    ys |> Array.sum |> equal 95

[<Fact>]
let ``test Array.fill works`` () =
    let xs = Array.zeroCreate 4   // [|0; 0; 0; 0|]
    Array.fill xs 1 2 3           // [|0; 3; 3; 0|]
    xs |> Array.sum |> equal 6

[<Fact>]
let ``test Array.empty works`` () =
    let xs = Array.empty<int>
    xs.Length |> equal 0

[<Fact>]
let ``test Array.append works`` () =
    let xs1 = [|1; 2; 3; 4|]
    let zs1 = Array.append [|0|] xs1
    zs1.[0] + zs1.[1] |> equal 1
    let xs2 = [|"a"; "b"; "c"|]
    let zs2 = Array.append [|"x";"y"|] xs2
    zs2.[1] + zs2.[3] |> equal "yb"

[<Fact>]
let ``test Array.average works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.average xs
    |> equal 2.5

[<Fact>]
let ``test Array.averageBy works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.averageBy (fun x -> x * 2.) xs
    |> equal 5.

[<Fact>]
let ``test Array.average works with custom types`` () =
    [|MyNumber 1; MyNumber 2; MyNumber 3|] |> Array.average |> equal (MyNumber 2)

[<Fact>]
let ``test Array.averageBy works with custom types`` () =
    [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
    |> Array.averageBy (fun x -> x.MyNumber) |> equal (MyNumber 4)

[<Fact>]
let ``test Array.choose with ints works`` () =
    let xs = [| 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 |]
    let result = xs |> Array.choose (fun i ->
        if i % 2 = 1 then Some i
        else None)
    result.Length |> equal 5

[<Fact>]
let ``test Array.choose with longs works`` () =
    let xs = [|1L; 2L; 3L; 4L|]
    let result = xs |> Array.choose (fun x ->
       if x > 2L then Some x
       else None)
    result.[0] + result.[1]
    |> equal 7L

[<Fact>]
let ``test Array.choose must construct array of output type`` () =
    let source = [|1; 3; 5; 7|]
    let target = source |> Array.choose (fun x -> Some { MainThing=x; OtherThing="asd" })
    target.[3].MainThing |> equal 7

[<Fact>]
let ``test Array.collect works`` () =
    let xs = [|[|1|]; [|2|]; [|3|]; [|4|]|]
    let ys = xs |> Array.collect id
    ys.[0] + ys.[1]
    |> equal 3

    let xs1 = [|[|1.; 2.|]; [|3.|]; [|4.; 5.; 6.;|]; [|7.|]|]
    let ys1 = xs1 |> Array.collect id
    ys1.[0] + ys1.[1] + ys1.[2] + ys1.[3] + ys1.[4]
    |> equal 15.

[<Fact>]
let ``test Array.concat works`` () =
    let xs = [|[|1.|]; [|2.|]; [|3.|]; [|4.|]|]
    let ys = xs |> Array.concat
    ys.[0] + ys.[1]
    |> equal 3.

[<Fact>]
let ``test Array.concat works with strings`` () =
    [| [| "One" |]; [| "Two" |] |]
    |> Array.concat
    |> List.ofArray
    |> equal [ "One"; "Two" ]

let private genericAppend (xs: 'T[]) (ys: 'T[]) = Array.append xs ys
let private genericInit (count: int) (f: int -> 'T) : 'T[] = Array.init count f
let private genericConcat (xss: 'T[] list) : 'T[] = Array.concat xss

[<Fact>]
let ``test Array.append works with arrays built in generic code`` () =
    genericAppend [| 1; 2 |] (genericInit 2 id) |> List.ofArray |> equal [ 1; 2; 0; 1 ]
    genericAppend (genericInit 2 id) [| 1; 2 |] |> List.ofArray |> equal [ 0; 1; 1; 2 ]
    genericAppend [| 1uy; 2uy |] (genericInit 2 byte) |> List.ofArray |> equal [ 1uy; 2uy; 0uy; 1uy ]
    genericAppend (genericInit 2 float32) [| 1.5f |] |> List.ofArray |> equal [ 0.f; 1.f; 1.5f ]
    genericAppend (genericInit 2 int64) [| 5L |] |> List.ofArray |> equal [ 0L; 1L; 5L ]
    genericAppend (genericInit 2 float) [| 1.5 |] |> List.ofArray |> equal [ 0.; 1.; 1.5 ]
    Array.append [| 1; 2 |] (genericInit 2 id) |> List.ofArray |> equal [ 1; 2; 0; 1 ]
    Array.append (genericInit 2 byte) [| 1uy |] |> List.ofArray |> equal [ 0uy; 1uy; 1uy ]
    Array.append (genericInit 2 byte) (genericInit 1 byte) |> List.ofArray |> equal [ 0uy; 1uy; 0uy ]
    genericAppend (genericInit 2 id) [| 1; 2 |] |> equal [| 0; 1; 1; 2 |]

[<Fact>]
let ``test Array.concat works with arrays built in generic code`` () =
    genericConcat [ [| 1; 2 |]; genericInit 2 id ] |> List.ofArray |> equal [ 1; 2; 0; 1 ]
    genericConcat [ genericInit 2 byte; [| 1uy |] ] |> List.ofArray |> equal [ 0uy; 1uy; 1uy ]
    Array.concat [ genericInit 2 float32; [| 1.5f |] ] |> List.ofArray |> equal [ 0.f; 1.f; 1.5f ]
    Array.concat [ genericInit 2 int16; genericInit 1 int16 ] |> List.ofArray |> equal [ 0s; 1s; 0s ]

let private genericIsByte (x: 'T) = box x :? byte
let private genericIsInt64 (x: 'T) = box x :? int64
let private genericIsFloat32 (x: 'T) = box x :? float32
let private emptyBytes () : byte[] = [||]

[<Fact>]
let ``test Array.concat with an empty typed array keeps the element type`` () =
    genericConcat [ genericInit 2 byte; emptyBytes () ] |> Array.map genericIsByte |> List.ofArray |> equal [ true; true ]
    genericConcat [ emptyBytes (); genericInit 2 byte; emptyBytes () ] |> Array.map genericIsByte |> List.ofArray |> equal [ true; true ]
    genericConcat [ genericInit 2 int64; Array.empty<int64> ] |> Array.map genericIsInt64 |> List.ofArray |> equal [ true; true ]
    genericConcat [ genericInit 2 float32; Array.empty<float32> ] |> Array.map genericIsFloat32 |> List.ofArray |> equal [ true; true ]
    let xs = genericConcat [ genericInit 2 byte; emptyBytes () ]
    xs.[1] + 255uy |> equal 0uy
    genericConcat [ genericInit 2 (fun i -> float32 i + 0.1f); Array.empty<float32> ] |> Array.map string |> List.ofArray |> equal [ "0.1"; "1.1" ]
    genericConcat [ emptyBytes (); emptyBytes () ] |> Array.length |> equal 0

[<Fact>]
let ``test Array.append with an empty typed array keeps the element type`` () =
    genericAppend (genericInit 2 byte) (emptyBytes ()) |> Array.map genericIsByte |> List.ofArray |> equal [ true; true ]
    genericAppend (emptyBytes ()) (genericInit 2 byte) |> Array.map genericIsByte |> List.ofArray |> equal [ true; true ]
    let xs = genericAppend (genericInit 2 byte) (emptyBytes ())
    xs.[1] + 255uy |> equal 0uy
    genericAppend (genericInit 2 (fun i -> float32 i + 0.1f)) Array.empty<float32> |> Array.map string |> List.ofArray |> equal [ "0.1"; "1.1" ]
    genericAppend (emptyBytes ()) (emptyBytes ()) |> Array.length |> equal 0

[<Fact>]
let ``test Array.append and Array.concat raise for a null array`` () =
    let isNullReference (f: unit -> 'a) =
        try
            f () |> ignore
            false
        with
        | :? System.NullReferenceException -> true
        | _ -> false

    raisedExceptionType (fun () -> Array.append [|1|] (null: int[])) |> equal "ArgumentNullException"
    raisedExceptionType (fun () -> Array.append (null: int[]) [|1|]) |> equal "ArgumentNullException"
    raisedExceptionType (fun () -> Array.append [|"a"|] (null: string[])) |> equal "ArgumentNullException"
    raisedExceptionType (fun () -> genericAppend [|1uy|] null) |> equal "ArgumentNullException"
    raisedExceptionType (fun () -> Array.concat (null: seq<int[]>)) |> equal "ArgumentNullException"
    isNullReference (fun () -> Array.concat [ [|1|]; (null: int[]) ]) |> equal true
    isNullReference (fun () -> Array.concat [ (null: string[]); [|"a"|] ]) |> equal true
    isNullReference (fun () -> genericConcat [ [|1uy|]; null ]) |> equal true

[<Fact>]
let ``test Array.concat works with arrays from Encoding.GetBytes`` () =
    genericConcat [ System.Text.Encoding.UTF8.GetBytes "ab"; [| 7uy |] ] |> List.ofArray |> equal [ 97uy; 98uy; 7uy ]
    genericConcat [ [| 7uy |]; System.Text.Encoding.UTF8.GetBytes "ab" ] |> List.ofArray |> equal [ 7uy; 97uy; 98uy ]

[<Fact>]
let ``test Array functions work with typed arrays built in generic code`` () =
    Array.skip 1 (genericInit 3 byte) |> List.ofArray |> equal [ 1uy; 2uy ]
    Array.take 1 (genericInit 2 byte) |> List.ofArray |> equal [ 0uy ]
    Array.insertAt 1 9uy (genericInit 2 byte) |> List.ofArray |> equal [ 0uy; 9uy; 1uy ]
    Array.insertManyAt 1 [ 9uy; 8uy ] (genericInit 2 byte) |> List.ofArray |> equal [ 0uy; 9uy; 8uy; 1uy ]
    let mutable xs = genericInit 2 byte
    System.Array.Resize(&xs, 3)
    xs |> List.ofArray |> equal [ 0uy; 1uy; 0uy ]

[<Fact>]
let ``test Array.exists works`` () =
    let xs = [|1u; 2u; 3u; 4u|]
    xs |> Array.exists (fun x -> x = 2u)
    |> equal true

[<Fact>]
let ``test Array.contains works`` () =
    let xs = [|1; 2; 3; 4|]
    xs |> Array.contains 3 |> equal true
    xs |> Array.contains 5 |> equal false

    let ys = [|"apple"; "banana"; "cherry"|]
    ys |> Array.contains "banana" |> equal true
    ys |> Array.contains "grape" |> equal false

[<Fact>]
let ``test Array.exists2 works`` () =
    let xs = [|1UL; 2UL; 3UL; 4UL|]
    let ys = [|1UL; 2UL; 3UL; 4UL|]
    Array.exists2 (fun x y -> x * y = 16UL) xs ys
    |> equal true

[<Fact>]
let ``test Array.filter works`` () =
    let xs = [|1s; 2s; 3s; 4s|]
    let ys = xs |> Array.filter (fun x -> x > 2s)
    ys.Length |> equal 2

[<Fact>]
let ``test Array.filter with chars works`` () =
    let xs = [|'a'; '2'; 'b'; 'c'|]
    let ys = xs |> Array.filter System.Char.IsLetter
    ys.Length |> equal 3

[<Fact>]
let ``test Array.where works`` () =
    let xs = [|1; 2; 3; 4|]
    let ys = xs |> Array.where (fun x -> x % 2 = 1)
    ys |> equal [|1; 3|]

[<Fact>]
let ``test Array.find works`` () =
    let xs = [|1us; 2us; 3us; 4us|]
    xs |> Array.find ((=) 2us)
    |> equal 2us

[<Fact>]
let ``test System.Array.IndexOf works with non-primitive types`` () =
    let myArray = [|Duck 5|]
    System.Array.IndexOf(myArray, Duck 3) |> equal -1
    System.Array.IndexOf(myArray, Dog 5) |> equal -1
    System.Array.IndexOf(myArray, Duck 5) |> equal 0
    let myArray = [|Duck 5; Dog 3|]
    System.Array.IndexOf(myArray, Dog 3) |> equal 1
    System.Array.IndexOf(myArray, Dog 3, 0, 1) |> equal -1
    System.Array.IndexOf(myArray, Duck 5, 1) |> equal -1

[<Fact>]
let ``test System.Array.BinarySearch works`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 0) |> equal -1
    System.Array.BinarySearch(xs, 1) |> equal 0
    System.Array.BinarySearch(xs, 2) |> equal -2
    System.Array.BinarySearch(xs, 7) |> equal 3
    System.Array.BinarySearch(xs, 8) |> equal -5
    System.Array.BinarySearch(xs, 10) |> equal -6
    System.Array.BinarySearch(([||]: int[]), 3) |> equal -1

[<Fact>]
let ``test System.Array.BinarySearch works with duplicates`` () =
    System.Array.BinarySearch([|2; 2; 2; 2; 2; 2; 2; 2|], 2) |> equal 3
    System.Array.BinarySearch([|1; 2; 2; 2; 2; 3; 4; 5; 6|], 2) |> equal 4

[<Fact>]
let ``test System.Array.BinarySearch works with a range`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 1, 3, 7) |> equal 3
    System.Array.BinarySearch(xs, 1, 3, 2) |> equal -2
    System.Array.BinarySearch(xs, 1, 3, 9) |> equal -5
    System.Array.BinarySearch(xs, 1, 2, 9) |> equal -4
    System.Array.BinarySearch(xs, 2, 0, 5) |> equal -3
    System.Array.BinarySearch(xs, 5, 0, 5) |> equal -6

[<Fact>]
let ``test System.Array.BinarySearch works with a comparer`` () =
    let desc = ComparisonIdentity.FromFunction(fun (a: int) b -> compare b a)
    let ys = [|9; 7; 5; 3; 1|]
    System.Array.BinarySearch(ys, 3, desc) |> equal 3
    System.Array.BinarySearch(ys, 4, desc) |> equal -4
    System.Array.BinarySearch(ys, 1, 3, 3, desc) |> equal 3
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 7, (null: System.Collections.Generic.IComparer<int>)) |> equal 3

[<Fact>]
let ``test System.Array.BinarySearch passes the array element to the comparer first`` () =
    let xs = [|1; 3; 5; 7; 9|]
    let calls = ResizeArray<int * int>()
    let logging =
        { new System.Collections.Generic.IComparer<int> with
            member _.Compare(x, y) =
                calls.Add((x, y))
                compare x y }
    System.Array.BinarySearch(xs, 9, logging) |> equal 4
    List.ofSeq calls |> equal [(5, 9); (7, 9); (9, 9)]
    calls.Clear()
    System.Array.BinarySearch(xs, 4, logging) |> equal -3
    List.ofSeq calls |> equal [(5, 4); (1, 4); (3, 4)]

[<Fact>]
let ``test System.Array.BinarySearch works with other element types`` () =
    let strings = [|"apple"; "banana"; "cherry"|]
    System.Array.BinarySearch(strings, "banana") |> equal 1
    System.Array.BinarySearch(strings, "blue") |> equal -3
    let floats = [|1.5; 2.5; 3.5|]
    System.Array.BinarySearch(floats, 2.5) |> equal 1
    System.Array.BinarySearch(floats, 3.0) |> equal -3
    let longs = [|1L; 5L; 10L|]
    System.Array.BinarySearch(longs, 10L) |> equal 2
    System.Array.BinarySearch(longs, 6L) |> equal -3
    let records =
        [|{ MainThing = 1; OtherThing = "x" }; { MainThing = 2; OtherThing = "a" }; { MainThing = 2; OtherThing = "b" }|]
    System.Array.BinarySearch(records, { MainThing = 2; OtherThing = "b" }) |> equal 2
    System.Array.BinarySearch(records, { MainThing = 1; OtherThing = "z" }) |> equal -2
    let unions = [|Duck 1; Duck 4; Dog 0|]
    System.Array.BinarySearch(unions, Dog 0) |> equal 2
    System.Array.BinarySearch(unions, Duck 2) |> equal -2

[<Fact>]
let ``test System.Array.BinarySearch works with a range and a null comparer`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs, 1, 3, 7, null) |> equal 3
    System.Array.BinarySearch(xs, 1, 3, 2, null) |> equal -2

[<Fact>]
let ``test System.Array.BinarySearch works with a single element and a large array`` () =
    System.Array.BinarySearch([|5|], 5) |> equal 0
    System.Array.BinarySearch([|5|], 3) |> equal -1
    System.Array.BinarySearch([|5|], 7) |> equal -2
    let big = Array.init 1000 (fun i -> i * 2)
    System.Array.BinarySearch(big, 998) |> equal 499
    System.Array.BinarySearch(big, 999) |> equal -501

[<Fact>]
let ``test System.Array.BinarySearch works with more element types`` () =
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

[<Fact>]
let ``test System.Array.BinarySearch with a range passes the array element to the comparer first`` () =
    let xs = [|1; 3; 5; 7; 9|]
    let calls = ResizeArray<int * int>()
    let logging =
        { new System.Collections.Generic.IComparer<int> with
                member _.Compare(x, y) =
                    calls.Add((x, y))
                    compare x y }
    System.Array.BinarySearch(xs, 1, 3, 4, logging) |> equal -3
    List.ofSeq calls |> equal [(5, 4); (3, 4)]

[<Fact>]
let ``test System.Array.BinarySearch non-generic overloads work`` () =
    let xs = [|1; 3; 5; 7; 9|]
    System.Array.BinarySearch(xs :> System.Array, box 7) |> equal 3
    System.Array.BinarySearch(xs :> System.Array, box 4) |> equal -3
    System.Array.BinarySearch(xs :> System.Array, 1, 3, box 5) |> equal 2

[<Fact>]
let ``test System.Array.BinarySearch with a range checks its arguments`` () =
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

[<Fact>]
let ``test Array.findIndex works`` () =
    let xs = [|1.f; 2.f; 3.f; 4.f|]
    xs |> Array.findIndex ((=) 2.f)
    |> equal 1

[<Fact>]
let ``test Array.findBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.find ((>) 4.) |> equal 1.
    xs |> Array.findBack ((>) 4.) |> equal 3.

[<Fact>]
let ``test Array.findIndexBack works`` () =
     let xs = [|1.; 2.; 3.; 4.|]
     xs |> Array.findIndex ((>) 4.) |> equal 0
     xs |> Array.findIndexBack ((>) 4.) |> equal 2

[<Fact>]
let ``test Array.tryFindBack works`` () =
     let xs = [|1.; 2.; 3.; 4.|]
     xs |> Array.tryFind ((>) 4.) |> equal (Some 1.)
     xs |> Array.tryFindBack ((>) 4.) |> equal (Some 3.)
     xs |> Array.tryFindBack ((=) 5.) |> equal None

[<Fact>]
let ``test Array.tryFindIndexBack works`` () =
     let xs = [|1.; 2.; 3.; 4.|]
     xs |> Array.tryFindIndex ((>) 4.) |> equal (Some 0)
     xs |> Array.tryFindIndexBack ((>) 4.) |> equal (Some 2)
     xs |> Array.tryFindIndexBack ((=) 5.) |> equal None

[<Fact>]
let ``test Array.fold works`` () =
    let xs = [|1y; 2y; 3y; 4y|]
    let total = xs |> Array.fold (+) 0y
    total |> equal 10y

[<Fact>]
let ``test Array.fold2 works`` () =
    let xs = [|1uy; 2uy; 3uy; 4uy|]
    let ys = [|1uy; 2uy; 3uy; 4uy|]
    let total = Array.fold2 (fun x y z -> x + y + z) 0uy xs ys
    total |> equal 20uy

[<Fact>]
let ``test Array.foldBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let total = Array.foldBack (fun x acc -> acc - x) xs 0.
    total |> equal -10.

[<Fact>]
let ``test Array.foldBack2 works`` () =
    let xs = [|1; 2; 3; 4|]
    let ys = [|1; 2; 3; 4|]
    let total = Array.foldBack2 (fun x y acc -> x + y - acc) xs ys 0
    total |> equal -4

[<Fact>]
let ``test Array.forall works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.forall ((>) 5.) xs
    |> equal true

[<Fact>]
let ``test Array.forall2 works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = [|1.; 2.; 3.; 5.|]
    Array.forall2 (=) xs ys
    |> equal false
    Array.forall2 (fun x y -> x <= 4. && y <= 5.) xs ys
    |> equal true

[<Fact>]
let ``test Array.init works`` () =
    let xs = Array.init 4 (float >> sqrt)
    xs.[0] + xs.[1]
    |> equal 1.
    (xs.[2] > 1. && xs.[3] < 2.)
    |> equal true

[<Fact>]
let ``test Array.isEmpty works`` () =
    Array.isEmpty [|"a"|] |> equal false
    Array.isEmpty [||] |> equal true

[<Fact>]
let ``test Array.iter works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let total = ref 0.
    xs |> Array.iter (fun x ->
       total.Value <- total.Value + x
    )
    total.Value |> equal 10.

[<Fact>]
let ``test Array.iter2 works`` () =
    let xs = [|1; 2; 3; 4|]
    let mutable total = 0
    Array.iter2 (fun x y ->
       total <- total - x - y
    ) xs xs
    total |> equal -20

[<Fact>]
let ``test Array.iteri works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let total = ref 0.
    xs |> Array.iteri (fun i x ->
       total.Value <- total.Value + (float i) * x
    )
    total.Value |> equal 20.

[<Fact>]
let ``test Array.iteri2 works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let total = ref 0.
    Array.iteri2 (fun i x y ->
       total.Value <- total.Value + (float i) * x + (float i) * y
    ) xs xs
    total.Value |> equal 40.

[<Fact>]
let ``test Array.length works`` () =
    let xs = [|"a"; "a"; "a"; "a"|]
    Array.length xs |> equal 4

[<Fact>]
let ``test Array.countBy works`` () =
     let xs = [|1; 2; 3; 4|]
     xs |> Array.countBy (fun x -> x % 2)
     |> Array.length |> equal 2

[<Fact>]
let ``test Array.map works`` () =
    let xs = [|1.|]
    let ys = xs |> Array.map (fun x -> x * 2.)
    ys.[0] |> equal 2.

[<Fact>]
let ``test Array.map doesn't execute side effects twice`` () = // See #1140
    let mutable c = 0
    let i () = c <- c + 1; c
    [| i (); i (); i () |] |> Array.map (fun x -> x + 1) |> ignore
    equal 3 c

[<Fact>]
let ``test Array.map2 works`` () =
    let xs = [|1.|]
    let ys = [|2.|]
    let zs = Array.map2 (*) xs ys
    zs.[0] |> equal 2.

[<Fact>]
let ``test Array.map3 works`` () =
    let value1 = [|1.|]
    let value2 = [|2.|]
    let value3 = [|3.|]
    let zs = Array.map3 (fun a b c -> a * b * c) value1 value2 value3
    zs.[0] |> equal 6.

[<Fact>]
let ``test Array.mapi works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.mapi (fun i x -> float i + x)
    ys.[1] |> equal 3.

[<Fact>]
let ``test Array.mapi2 works`` () =
    let xs = [|1.; 2.|]
    let ys = [|2.; 3.|]
    let zs = Array.mapi2 (fun i x y -> float i + x * y) xs ys
    zs.[1] |> equal 7.

[<Fact>]
let ``test Array.mapFold works`` () =
    let xs = [|1y; 2y; 3y; 4y|]
    let result = xs |> Array.mapFold (fun acc x -> (x * 2y, acc + x)) 0y
    fst result |> Array.sum |> equal 20y
    snd result |> equal 10y

[<Fact>]
let ``test Array.mapFoldBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let result = Array.mapFoldBack (fun x acc -> (x * -2., acc - x)) xs 0.
    fst result |> Array.sum |> equal -20.
    snd result |> equal -10.

[<Fact>]
let ``test Array.max works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.max
    |> equal 2.

[<Fact>]
let ``test Array.maxBy works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.maxBy (fun x -> -x)
    |> equal 1.

[<Fact>]
let ``test Array.min works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.min
    |> equal 1.

[<Fact>]
let ``test Array.minBy works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.minBy (fun x -> -x)
    |> equal 2.

[<Fact>]
let ``test Array.minBy and Array.maxBy keep the first of tied elements`` () =
    let xs = [| "a", 1; "b", 0; "c", 0; "d", 1 |]
    xs |> Array.minBy snd |> equal ("b", 0)
    xs |> Array.maxBy snd |> equal ("a", 1)
    xs |> Array.minBy (fun _ -> 0) |> equal ("a", 1)

[<Fact>]
let ``test Array.minBy and Array.maxBy call the projection once per element`` () =
    let mutable calls = 0
    let f x = calls <- calls + 1; x
    [| 5; 3; 8; 1; 9 |] |> Array.minBy f |> equal 1
    [| 5; 3; 8; 1; 9 |] |> Array.maxBy f |> equal 9
    calls |> equal 10

[<Fact>]
let ``test Array.min and Array.max keep the first of equal elements`` () =
    1. / Array.min [| -0.; 0. |] |> equal System.Double.NegativeInfinity
    1. / Array.max [| 0.; -0. |] |> equal System.Double.PositiveInfinity

[<Fact>]
let ``test Array.ofList works`` () =
    let xs = [1.; 2.]
    let ys = Array.ofList xs
    ys.Length |> equal 2

[<Fact>]
let ``test Array.ofSeq works`` () =
    let xs = seq { yield 1; yield 2 }
    let ys = Array.ofSeq xs
    ys.[0] |> equal 1

[<Fact>]
let ``test Array.partition works`` () =
    let xs = [|1.; 2.; 3.|]
    let ys, zs = xs |> Array.partition (fun x -> x <= 1.)
    equal ys [| 1. |]
    equal zs [| 2.; 3. |]

[<Fact>]
let ``test Array.partitionWith works`` () =
    let xs, ys = [| 1..5 |] |> Array.partitionWith (fun x -> if x % 2 = 0 then Choice1Of2 x else Choice2Of2(string x))
    xs |> equal [| 2; 4 |]
    ys |> equal [| "1"; "3"; "5" |]

[<Fact>]
let ``test Array.permute works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.permute (fun i -> i + 1 - 2 * (i % 2))
    ys.[0] |> equal 2.

[<Fact>]
let ``test Array.pick works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.pick (fun x ->
        match x with
        | 2. -> Some x
        | _ -> None)
    |> equal 2.

[<Fact>]
let ``test Array.range works`` () =
    [|1..5|]
    |> Array.reduce (+)
    |> equal 15
    [|0..2..9|]
    |> Array.reduce (+)
    |> equal 20

[<Fact>]
let ``test Array.reduce works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.reduce (-)
    |> equal -8.

[<Fact>]
let ``test Array.reduce Array.append works`` () = // See #2372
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

[<Fact>]
let ``test Array.reduceBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.reduceBack (-)
    |> equal -2.

[<Fact>]
let ``test Array.rev works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.rev
    xs.[0] |> equal 1. // Make sure there is no side effects
    ys.[0] |> equal 2.

[<Fact>]
let ``test Array.scan works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = xs |> Array.scan (+) 0.
    ys.[2] + ys.[3]
    |> equal 9.

[<Fact>]
let ``test Array.scanBack works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    let ys = Array.scanBack (-) xs 0.
    ys.[2] + ys.[3]
    |> equal 3.

[<Fact>]
let ``test Array.sort works`` () =
    let xs = [|3; 4; 1; -3; 2; 10|]
    let ys = [|"a"; "c"; "B"; "d"|]
    xs |> Array.sort |> Array.take 3 |> Array.sum |> equal 0
    ys |> Array.sort |> Array.item 1 |> equal "a"

[<Fact>]
let ``test Array.sort with tuples works`` () =
    let xs = [|3; 1; 1; -3|]
    let ys = [|"a"; "c"; "B"; "d"|]
    (xs, ys) ||> Array.zip |> Array.sort |> Array.item 1 |> equal (1, "B")

[<Fact>]
let ``test Array.truncate works`` () =
    let xs = [|1.; 2.; 3.; 4.; 5.|]
    xs |> Array.truncate 2
    |> Array.last
    |> equal 2.

    xs.Length |> equal 5 // Make sure there is no side effects

    // Array.truncate shouldn't throw an exception if there're not enough elements
    try xs |> Array.truncate 20 |> Array.length with _ -> -1
    |> equal 5

[<Fact>]
let ``test Array.skipWhile works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    xs |> Array.skipWhile (fun x -> x < 3) |> equal [|3; 4; 5|]
    xs |> Array.skipWhile (fun x -> x < 1) |> equal [|1; 2; 3; 4; 5|]
    xs |> Array.skipWhile (fun x -> x < 6) |> equal [||]
    [||] |> Array.skipWhile (fun x -> x < 3) |> equal [||]

[<Fact>]
let ``test Array.takeWhile works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    xs |> Array.takeWhile (fun x -> x < 3) |> equal [|1; 2|]
    xs |> Array.takeWhile (fun x -> x < 1) |> equal [||]
    xs |> Array.takeWhile (fun x -> x < 6) |> equal [|1; 2; 3; 4; 5|]
    [||] |> Array.takeWhile (fun x -> x < 3) |> equal [||]

[<Fact>]
let ``test Array.sortDescending works`` () =
    let xs = [|3; 4; 1; -3; 2; 10|]
    xs |> Array.sortDescending |> Array.take 3 |> Array.sum |> equal 17
    xs.[0] |> equal 3

    let ys = [|"a"; "c"; "B"; "d"|]
    ys |> Array.sortDescending |> Array.item 1 |> equal "c"

[<Fact>]
let ``test Array.sortBy works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortBy (fun x -> -x)
    ys.[0] + ys.[1]
    |> equal 7.

[<Fact>]
let ``test Array.sortBy projects each element once, in order`` () =
    let projected = ResizeArray()
    [|3; 1; 2|] |> Array.sortBy (fun x -> projected.Add x; -x) |> equal [|3; 2; 1|]
    List.ofSeq projected |> equal [3; 1; 2]
    [|4|] |> Array.sortBy (fun x -> projected.Add x; x) |> equal [|4|]
    projected.Count |> equal 3
    let projectedStrings = ResizeArray()
    [|"c"; "a"; "b"|] |> Array.sortBy (fun (x: string) -> projectedStrings.Add x; x) |> equal [|"a"; "b"; "c"|]
    List.ofSeq projectedStrings |> equal ["c"; "a"; "b"]

[<Fact>]
let ``test Array.sortBy projects each element once with larger arrays`` () =
    let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
    let projected = ResizeArray()
    xs |> Array.sortBy (fun x -> projected.Add x; -x) |> equal (Array.init 1001 (fun i -> 1000 - i))
    projected.ToArray() |> equal xs
    let ys = Array.init 1001 (fun i -> string ((i * 7919) % 1001))
    let projectedStrings = ResizeArray()
    ys |> Array.sortBy (fun (y: string) -> projectedStrings.Add y; y.Length, y) |> equal (Array.init 1001 string)
    projectedStrings.ToArray() |> equal ys

[<Fact>]
let ``test Array.sortBy does not sort the changes that the projection makes to the source`` () =
    let xs = [|30; 10; 20|]
    xs |> Array.sortBy (fun x -> (if x = 20 then xs.[0] <- 99); x) |> equal [|10; 20; 30|]
    xs |> equal [|99; 10; 20|]

[<Fact>]
let ``test Array.sortBy keeps the order of equal keys`` () =
    [| 1, "a"; 2, "b"; 1, "c"; 2, "d"; 1, "e" |] |> Array.sortBy fst |> Array.map snd |> String.concat "" |> equal "acebd"

[<Fact>]
let ``test Array.sortBy keeps the order of keys whose CompareTo never returns 0`` () =
    [| 1, "a"; 1, "b"; 1, "c"; 0, "d" |] |> Array.sortBy (fun (k, _) -> { V = k }) |> Array.map snd |> String.concat "" |> equal "dabc"
    [| 2, "a"; 1, "b"; 1, "c"; 1, "d"; 0, "e" |] |> Array.sortBy (fun (k, _) -> { V = k }) |> Array.map snd |> String.concat "" |> equal "ebcda"
    Array.init 10 (fun i -> i % 2, string (char (97 + i))) |> Array.sortBy (fun (k, _) -> { V = k }) |> Array.map snd |> String.concat "" |> equal "acegibdfhj"
    [| 0; 1; 2; 3; 4; 5; 6; 7; 7 |] |> Array.mapi (fun i k -> k, string (char (97 + i))) |> Array.sortBy (fun (k, _) -> { W = k }) |> Array.map snd |> String.concat "" |> equal "abcdefgih"

[<Fact>]
let ``test Array.sortBy throws when the projection or the comparison throws`` () =
    throwsAnyError (fun () -> [|3; 1; 4; 2|] |> Array.sortBy (fun x -> (if x = 4 then failwith "boom"); x))
    throwsAnyError (fun () -> Array.init 100 (fun i -> (i * 7) % 100) |> Array.sortBy (fun x -> { T = x }))

[<Fact>]
let ``test Array.sortBy gives the projection values of the element type`` () =
    [|255uy; 0uy; 1uy|] |> Array.sortBy (fun x -> x + 1uy) |> equal [|255uy; 0uy; 1uy|]
    [|10y; 50y; 20y|] |> Array.sortBy (fun x -> x + 100y) |> equal [|50y; 10y; 20y|]
    [|200uy; 1uy; 100uy|] |> Array.sortBy (fun x -> x <<< 1) |> equal [|1uy; 200uy; 100uy|]
    [|10s; 30000s; 20s|] |> Array.sortBy (fun x -> x + 10000s) |> equal [|30000s; 10s; 20s|]
    [|1us; 2us; 0us|] |> Array.sortBy (fun x -> 0us - x) |> equal [|0us; 2us; 1us|]
    [|1u; 2147483648u; 2u|] |> Array.sortBy (fun x -> x * 2u) |> equal [|2147483648u; 1u; 2u|]
    [|1L; 9000000000000000000L; 2L|] |> Array.sortBy (fun x -> x * 2L) |> equal [|9000000000000000000L; 1L; 2L|]
    [|1UL; 9223372036854775808UL; 2UL|] |> Array.sortBy (fun x -> x * 2UL) |> equal [|9223372036854775808UL; 1UL; 2UL|]
    [|3y; 1y; 2y|] |> Array.sortBy (fun x -> match box x with :? sbyte -> -x | _ -> x) |> equal [|3y; 2y; 1y|]
    [|3.f; 1.f; 2.f|] |> Array.sortBy (fun x -> match box x with :? float32 -> -x | _ -> x) |> equal [|3.f; 2.f; 1.f|]
    [|0.25f; 0.1f; 0.3f|] |> Array.sortBy (fun (x: float32) -> string x) |> equal [|0.1f; 0.25f; 0.3f|]
    let keys = ResizeArray()
    [|0.3f; 0.1f|] |> Array.sortBy (fun x -> keys.Add(string x); x) |> equal [|0.1f; 0.3f|]
    List.ofSeq keys |> equal ["0.3"; "0.1"]

[<Fact>]
let ``test Array.sortByDescending works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortByDescending (fun x -> -x)
    ys.[0] + ys.[1]
    |> equal 3.

[<Fact>]
let ``test Array.sortByDescending gives the projection values of the element type`` () =
    [|255uy; 0uy; 1uy|] |> Array.sortByDescending (fun x -> x + 1uy) |> equal [|1uy; 0uy; 255uy|]
    [|10y; 50y; 20y|] |> Array.sortByDescending (fun x -> x + 100y) |> equal [|20y; 10y; 50y|]
    [|200uy; 1uy; 100uy|] |> Array.sortByDescending (fun x -> x <<< 1) |> equal [|100uy; 200uy; 1uy|]
    [|10s; 30000s; 20s|] |> Array.sortByDescending (fun x -> x + 10000s) |> equal [|20s; 10s; 30000s|]
    [|1us; 2us; 0us|] |> Array.sortByDescending (fun x -> 0us - x) |> equal [|1us; 2us; 0us|]
    [|1u; 2147483648u; 2u|] |> Array.sortByDescending (fun x -> x * 2u) |> equal [|2u; 1u; 2147483648u|]
    [|1L; 9000000000000000000L; 2L|] |> Array.sortByDescending (fun x -> x * 2L) |> equal [|2L; 1L; 9000000000000000000L|]
    [|1UL; 9223372036854775808UL; 2UL|] |> Array.sortByDescending (fun x -> x * 2UL) |> equal [|2UL; 1UL; 9223372036854775808UL|]
    [|3y; 1y; 2y|] |> Array.sortByDescending (fun x -> match box x with :? sbyte -> -x | _ -> x) |> equal [|1y; 2y; 3y|]
    [|3.f; 1.f; 2.f|] |> Array.sortByDescending (fun x -> match box x with :? float32 -> -x | _ -> x) |> equal [|1.f; 2.f; 3.f|]
    [|0.25f; 0.1f; 0.3f|] |> Array.sortByDescending (fun (x: float32) -> string x) |> equal [|0.3f; 0.25f; 0.1f|]
    let keys = ResizeArray()
    [|0.3f; 0.1f|] |> Array.sortByDescending (fun x -> keys.Add(string x); x) |> equal [|0.3f; 0.1f|]
    keys |> Seq.distinct |> Seq.sort |> List.ofSeq |> equal ["0.1"; "0.3"]

[<Fact>]
let ``test Array.sortWith works`` () =
    let xs = [|3.; 4.; 1.; 2.|]
    let ys = xs |> Array.sortWith (fun x y -> int(x - y))
    ys.[0] + ys.[1]
    |> equal 3.


[<Fact>]
let ``test Array.sortWith throws the error of the comparer`` () =
    let xs = Array.init 200 (fun i -> (i * 7919) % 1001)
    let sorted = Array.sort xs
    for stop in 0 .. 7 .. 1600 do
        let mutable calls = 0
        let comparer a b =
            calls <- calls + 1
            if calls > stop then failwith "boom"
            compare a b
        let ys = try Some (Array.sortWith comparer xs) with _ -> None
        ys |> Option.iter (equal sorted)
        let zs = Array.copy xs
        let completed = try Array.sortInPlaceWith comparer zs; true with _ -> false
        if completed then zs |> equal sorted

[<Fact>]
let ``test Array.sortInPlace works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlace xs
    xs.[0] + xs.[1]
    |> equal 3.

[<Fact>]
let ``test Array.sortInPlaceBy works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlaceBy (fun x -> -x) xs
    xs.[0] + xs.[1]
    |> equal 14.

[<Fact>]
let ``test Array.sortInPlaceBy projects each element once, in order`` () =
    let projected = ResizeArray()
    let xs = [|3; 1; 2|]
    Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
    xs |> equal [|3; 2; 1|]
    List.ofSeq projected |> equal [3; 1; 2]
    let ys = [|4|]
    Array.sortInPlaceBy (fun y -> projected.Add y; y) ys
    ys |> equal [|4|]
    projected.Count |> equal 3

[<Fact>]
let ``test Array.sortInPlaceBy sorts the array as it is after all projections`` () =
    let xs = [|30; 10; 20|]
    Array.sortInPlaceBy (fun x -> (if x = 20 then xs.[0] <- 99); x) xs
    xs |> equal [|10; 20; 99|]
    let ys = [|3; 1; 2|]
    let mutable i = 0
    Array.sortInPlaceBy (fun y -> ys.[i] <- y * 10; i <- i + 1; y) ys
    ys |> equal [|10; 20; 30|]
    let zs = [|"c"; "a"; "b"|]
    Array.sortInPlaceBy (fun z -> (if z = "b" then zs.[0] <- "z"); z) zs
    zs |> equal [|"a"; "b"; "z"|]

[<Fact>]
let ``test Array.sortInPlaceBy works with larger arrays`` () =
    let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
    Array.sortInPlaceBy (fun x -> -x) xs
    xs |> equal (Array.init 1001 (fun i -> 1000 - i))
    let ys = Array.init 1001 (fun i -> string ((i * 7919) % 1001))
    Array.sortInPlaceBy (fun (y: string) -> y.Length, y) ys
    ys |> equal (Array.init 1001 string)

[<Fact>]
let ``test Array.sortInPlaceBy projects each element once with larger arrays`` () =
    let xs = Array.init 1001 (fun i -> (i * 7919) % 1001)
    let input = Array.copy xs
    let projected = ResizeArray()
    Array.sortInPlaceBy (fun x -> projected.Add x; -x) xs
    projected.ToArray() |> equal input
    xs |> equal (Array.init 1001 (fun i -> 1000 - i))

[<Fact>]
let ``test Array.sortInPlaceBy works with presorted runs`` () =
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

[<Fact>]
let ``test Array.sortInPlaceBy keeps the order of keys whose CompareTo never returns 0`` () =
    let xs = [| 2, "a"; 1, "b"; 1, "c"; 1, "d"; 0, "e" |]
    Array.sortInPlaceBy (fun (k, _) -> { V = k }) xs
    xs |> Array.map snd |> String.concat "" |> equal "ebcda"
    let ys = [| 0; 1; 2; 3; 4; 5; 6; 7; 7 |] |> Array.mapi (fun i k -> k, string (char (97 + i)))
    Array.sortInPlaceBy (fun (k, _) -> { W = k }) ys
    ys |> Array.map snd |> String.concat "" |> equal "abcdefgih"

[<Fact>]
let ``test Array.sortInPlaceBy gives the projection values of the element type`` () =
    let sorted projection xs =
        Array.sortInPlaceBy projection xs
        xs
    [|255uy; 0uy; 1uy|] |> sorted (fun x -> x + 1uy) |> equal [|255uy; 0uy; 1uy|]
    [|10y; 50y; 20y|] |> sorted (fun x -> x + 100y) |> equal [|50y; 10y; 20y|]
    [|200uy; 1uy; 100uy|] |> sorted (fun x -> x <<< 1) |> equal [|1uy; 200uy; 100uy|]
    [|10s; 30000s; 20s|] |> sorted (fun x -> x + 10000s) |> equal [|30000s; 10s; 20s|]
    [|1us; 2us; 0us|] |> sorted (fun x -> 0us - x) |> equal [|0us; 2us; 1us|]
    [|1u; 2147483648u; 2u|] |> sorted (fun x -> x * 2u) |> equal [|2147483648u; 1u; 2u|]
    [|1L; 9000000000000000000L; 2L|] |> sorted (fun x -> x * 2L) |> equal [|9000000000000000000L; 1L; 2L|]
    [|1UL; 9223372036854775808UL; 2UL|] |> sorted (fun x -> x * 2UL) |> equal [|9223372036854775808UL; 1UL; 2UL|]
    [|3y; 1y; 2y|] |> sorted (fun x -> match box x with :? sbyte -> -x | _ -> x) |> equal [|3y; 2y; 1y|]
    [|3.f; 1.f; 2.f|] |> sorted (fun x -> match box x with :? float32 -> -x | _ -> x) |> equal [|3.f; 2.f; 1.f|]
    [|0.25f; 0.1f; 0.3f|] |> sorted (fun (x: float32) -> string x) |> equal [|0.1f; 0.25f; 0.3f|]
    let keys = ResizeArray()
    [|0.3f; 0.1f|] |> sorted (fun x -> keys.Add(string x); x) |> equal [|0.1f; 0.3f|]
    List.ofSeq keys |> equal ["0.3"; "0.1"]

[<Fact>]
let ``test Array.sortInPlaceBy leaves the array untouched when the projection throws`` () =
    let xs = [|3; 1; 4; 2|]
    throwsAnyError (fun () -> Array.sortInPlaceBy (fun x -> (if x = 4 then failwith "boom"); x) xs)
    xs |> equal [|3; 1; 4; 2|]
    let ys = [|"c"; "a"; "d"; "b"|]
    throwsAnyError (fun () -> Array.sortInPlaceBy (fun y -> (if y = "d" then failwith "boom"); y) ys)
    ys |> equal [|"c"; "a"; "d"; "b"|]

[<Fact>]
let ``test Array.sortInPlaceBy throws when the comparison throws`` () =
    let xs = Array.init 100 (fun i -> (i * 7) % 100)
    throwsAnyError (fun () -> Array.sortInPlaceBy (fun x -> { T = x }) xs)

[<Fact>]
let ``test Array.sortInPlaceWith works`` () =
    let xs = [|3.; 4.; 1.; 2.; 10.|]
    Array.sortInPlaceWith (fun x y -> int(x - y)) xs
    xs.[0] + xs.[1]
    |> equal 3.


[<Fact>]
let ``test Array.sum works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.sum
    |> equal 3.

[<Fact>]
let ``test Array.sumBy works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.sumBy (fun x -> x * 2.)
    |> equal 6.

[<Fact>]
let ``test Array.sum with non numeric types works`` () =
    let p1 = {x=1; y=10}
    let p2 = {x=2; y=20}
    [|p1; p2|] |> Array.sum |> equal {x=3;y=30}

[<Fact>]
let ``test Array.sumBy with non numeric types works`` () =
    let p1 = {x=1; y=10}
    let p2 = {x=2; y=20}
    [|p1; p2|] |> Array.sumBy Point.Neg |> equal {x = -3; y = -30}

[<Fact>]
let ``test Array.sumBy with numeric projection works`` () =
    let p1 = {x=1; y=10}
    let p2 = {x=2; y=20}
    [|p1; p2|] |> Array.sumBy (fun p -> p.y) |> equal 30

[<Fact>]
let ``test Array.sum with non numeric types works II`` () =
    [|MyNumber 1; MyNumber 2; MyNumber 3|] |> Array.sum |> equal (MyNumber 6)

[<Fact>]
let ``test Array.sumBy with non numeric types works II`` () =
    [|{ MyNumber = MyNumber 5 }; { MyNumber = MyNumber 4 }; { MyNumber = MyNumber 3 }|]
    |> Array.sumBy (fun x -> x.MyNumber) |> equal (MyNumber 12)

[<Fact>]
let ``test Array.toList works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.toList
    ys.[0] + ys.[1]
    |> equal 3.

[<Fact>]
let ``test Array.toSeq works`` () =
    let xs = [|1.; 2.|]
    let ys = xs |> Array.toSeq
    ys |> Seq.head
    |> equal 1.

[<Fact>]
let ``test Array.tryFind works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.tryFind ((=) 1.)
    |> Option.isSome |> equal true
    xs |> Array.tryFind ((=) 3.)
    |> Option.isSome |> equal false

[<Fact>]
let ``test Array.tryFindIndex works`` () =
    let xs = [|1.; 2.|]
    xs |> Array.tryFindIndex ((=) 2.)
    |> equal (Some 1)
    xs |> Array.tryFindIndex ((=) 3.)
    |> equal None

[<Fact>]
let ``test Array.tryPick works`` () =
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
let ``test Array.unzip works`` () =
    let xs = [|1., 2.|]
    let ys, zs = xs |> Array.unzip
    ys.[0] + zs.[0]
    |> equal 3.

[<Fact>]
let ``test Array.unzip3 works`` () =
    let xs = [|1., 2., 3.|]
    let ys, zs, ks = xs |> Array.unzip3
    ys.[0] + zs.[0] + ks.[0]
    |> equal 6.

[<Fact>]
let ``test Array.zip works`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = [|1.; 2.; 3.|]
    let zs = Array.zip xs ys
    let x, y = zs.[0]
    x + y |> equal 2.

[<Fact>]
let ``test Array.zip3 works`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = [|1.; 2.; 3.|]
    let zs = [|1.; 2.; 3.|]
    let ks = Array.zip3 xs ys zs
    let x, y, z = ks.[0]
    x + y + z |> equal 3.

[<Fact>]
let ``test Array as IList indexer has same behaviour`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = xs :> _ System.Collections.Generic.IList
    ys.[0] <- -3.
    ys.[0] + ys.[2]
    |> equal 0.

[<Fact>]
let ``test Array as IList count has same behaviour`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = xs :> _ System.Collections.Generic.IList
    ys.Count |> equal 3

[<Fact>]
let ``test Array as IList Seq.length has same behaviour`` () =
    let xs = [|1.; 2.; 3.|]
    let ys = xs :> _ System.Collections.Generic.IList
    ys |> Seq.length |> equal 3

[<Fact>]
let ``test Mapping with typed arrays doesnt coerce`` () =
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
let ``test Array.item works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.item 2 xs |> equal 3.

[<Fact>]
let ``test Array.tryItem works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryItem 3 xs |> equal (Some 4.)
    Array.tryItem 4 xs |> equal None
    Array.tryItem -1 xs |> equal None

[<Fact>]
let ``test Array.head works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.head xs |> equal 1.

[<Fact>]
let ``test Array.tryHead works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryHead xs |> equal (Some 1.)
    Array.tryHead [||] |> equal None

[<Fact>]
let ``test Array.last works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    xs |> Array.last
    |> equal 4.

[<Fact>]
let ``test Array.tryLast works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tryLast xs |> equal (Some 4.)
    Array.tryLast [||] |> equal None

[<Fact>]
let ``test Array.tail works`` () =
    let xs = [|1.; 2.; 3.; 4.|]
    Array.tail xs |> Array.length |> equal 3

[<Fact>]
let ``test Array.groupBy returns valid array`` () =
    let xs = [|1; 2|]
    let actual = Array.groupBy (fun _ -> true) xs
    let actualKey, actualGroup = actual.[0]
    let worked = actualKey && actualGroup.[0] = 1 && actualGroup.[1] = 2
    worked |> equal true

[<Fact>]
let ``test Array.windowed works`` () = // See #1716
    let nums = [| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]
    Array.windowed 3 nums |> equal [|[|1.0; 1.5; 2.0|]; [|1.5; 2.0; 1.5|]; [|2.0; 1.5; 1.0|]; [|1.5; 1.0; 1.5|]|]
    Array.windowed 5 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0 |]; [| 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
    Array.windowed 6 nums |> equal [|[| 1.0; 1.5; 2.0; 1.5; 1.0; 1.5 |]|]
    Array.windowed 7 nums |> Array.isEmpty |> equal true

[<Fact>]
let ``test Array.allPairs works`` () =
    let xs = [|1;2;3;4|]
    let ys = [|'a';'b';'c';'d';'e';'f'|]
    Array.allPairs xs ys
    |> equal
        [|(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
          (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
          (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
          (4, 'd'); (4, 'e'); (4, 'f')|]

[<Fact>]
let ``test Casting to System.Array works`` () =
    let xs = [|1;2;3;4|] :> System.Array // Numeric array
    let ys = [|'a';'b';'c';'d';'e';'f'|] :> System.Array
    [ for i in xs do for j in ys do yield (unbox i, unbox j) ]
    |> equal
        [ (1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); (1, 'e'); (1, 'f'); (2, 'a');
          (2, 'b'); (2, 'c'); (2, 'd'); (2, 'e'); (2, 'f'); (3, 'a'); (3, 'b');
          (3, 'c'); (3, 'd'); (3, 'e'); (3, 'f'); (4, 'a'); (4, 'b'); (4, 'c');
          (4, 'd'); (4, 'e'); (4, 'f') ]

[<Fact>]
let ``test Testing against System.Array works`` () =
    let xs = box [|1;2;3;4|]
    let ys = box [|'a';'b';'c';'d';'e';'f'|]
    let zs = box [1;2;3;4]
    xs :? System.Array |> equal true
    ys :? System.Array |> equal true
    zs :? System.Array |> equal false

[<Fact>]
let ``test System.Array.Copy works with numeric arrays`` () =
    let source = [| 99 |]
    let destination = [| 1; 2; 3 |]
    System.Array.Copy(source, 0, destination, 0, 1)
    equal [| 99; 2; 3 |] destination

[<Fact>]
let ``test System.Array.Copy works with non-numeric arrays`` () =
    let source = [| "xy"; "xx"; "xyz" |]
    let destination = [| "a"; "b"; "c" |]
    System.Array.Copy(source, 1, destination, 1, 2)
    equal [| "a"; "xx"; "xyz" |] destination

[<Fact>]
let ``test Array.splitAt works`` () =
    let ar = [|1;2;3;4|]
    Array.splitAt 0 ar |> equal ([||], [|1;2;3;4|])
    Array.splitAt 3 ar |> equal ([|1;2;3|], [|4|])
    Array.splitAt 4 ar |> equal ([|1;2;3;4|], [||])
    Array.splitAt 1 [|"a"; "b"|] |> equal ([|"a"|], [|"b"|])
    Array.splitAt 1 [|1uy; 2uy|] |> equal ([|1uy|], [|2uy|])
    Array.splitAt 0 ([||]: int[]) |> equal ([||], [||])
    let left, right = Array.splitAt 1 ar
    left.[0] <- 9
    right.[0] <- 9
    ar |> equal [|1;2;3;4|]

[<Fact>]
let ``test Array.splitAt works with an array from Encoding.GetBytes`` () =
    let left, right = Array.splitAt 1 (System.Text.Encoding.UTF8.GetBytes "ab")
    left |> equal [|97uy|]
    right |> equal [|98uy|]
    left.[0] <- 1uy
    left |> equal [|1uy|]
    Array.blit [|7uy|] 0 right 0 1
    right |> equal [|7uy|]
    Array.sortInPlace right
    right |> equal [|7uy|]
    box left :? byte[] |> equal true
    Array.splitAt 0 (System.Text.Encoding.UTF8.GetBytes "ab") |> equal ([||], [|97uy; 98uy|])
    Array.splitAt 2 (System.Text.Encoding.UTF8.GetBytes "ab") |> equal ([|97uy; 98uy|], [||])

[<Fact>]
let ``test Array.splitAt raises FSharp.Core's exception types for out of range indexes`` () =
    raisedExceptionType (fun () -> Array.splitAt 5 [|1|]) |> equal "InvalidOperationException"
    raisedExceptionType (fun () -> Array.splitAt -1 [|1|]) |> equal "ArgumentException"

[<Fact>]
let ``test Array.unfold works`` () =
    Array.unfold (fun s -> if s < 4 then Some(s * 2, s + 1) else None) 0 |> equal [|0; 2; 4; 6|]
    Array.unfold (fun s -> if s < 3 then Some(byte s, s + 1) else None) 0 |> equal [|0uy; 1uy; 2uy|]
    Array.unfold (fun (_: int) -> Option<string * int>.None) 0 |> equal [||]

[<Fact>]
let ``test Array.splitInto works`` () =
   [|1..10|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..7|]; [|8..10|] |]
   [|1..11|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..11|] |]
   [|1..12|] |> Array.splitInto 3 |> equal [| [|1..4|]; [|5..8|]; [|9..12|] |]
   [|1..5|] |> Array.splitInto 4 |> equal [| [|1..2|]; [|3|]; [|4|]; [|5|] |]
   [|1..4|] |> Array.splitInto 20 |> equal [| [|1|]; [|2|]; [|3|]; [|4|] |]

[<Fact>]
let ``test Array.exactlyOne works`` () =
    [|1.|] |> Array.exactlyOne |> equal 1.
    (try Array.exactlyOne [|1.;2.|] |> ignore; false with | _ -> true) |> equal true
    (try Array.exactlyOne [||] |> ignore; false with | _ -> true) |> equal true

[<Fact>]
let ``test Array.tryExactlyOne works`` () =
    [|1.|] |> Array.tryExactlyOne |> equal (Some 1.)
    [|1.;2.|] |> Array.tryExactlyOne |> equal None
    [||] |> Array.tryExactlyOne |> equal None

[<Fact>]
let ``test Array.pairwise works`` () =
    Array.pairwise<int> [||] |> equal [||]
    Array.pairwise [|1|] |> equal [||]
    Array.pairwise [|1; 2|] |> equal [|(1, 2)|]
    let xs = [|1; 2; 3; 4|]
    let xs2 = xs |> Array.pairwise
    equal [|(1, 2); (2, 3); (3, 4)|] xs2
    xs2 |> Array.map (fun (x, y) -> sprintf "%i%i" x y)
    |> String.concat ""
    |> equal "122334"

[<Fact>]
let ``test Array.transpose works`` () =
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

[<Fact>]
let ``test Array.updateAt works`` () =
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

[<Fact>]
let ``test Array.insertAt works`` () =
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
let ``test Array.insertManyAt works`` () =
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
let ``test Array.removeAt works`` () =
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

[<Fact>]
let ``test Array.removeManyAt works`` () =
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

[<Fact>]
let ``test Array.compareWith works`` () = // See #2961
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

[<Fact>]
let ``test System.Array.Resize works`` () =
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

[<Fact>]
let ``test Array.randomShuffle works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let shuffled = Array.randomShuffle xs
    Array.sort shuffled |> equal xs
    Array.length shuffled |> equal 5

[<Fact>]
let ``test Array.randomShuffleWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    let shuffled = Array.randomShuffleWith rng xs
    Array.sort shuffled |> equal xs
    Array.length shuffled |> equal 5

[<Fact>]
let ``test Array.randomShuffleBy works`` () =
    let shuffled = Array.randomShuffleBy (fun () -> 0.0) [|1; 2; 3; 4; 5|]
    Array.sort shuffled |> equal [|1; 2; 3; 4; 5|]
    throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> 1.0) [|1; 2|] |> ignore)
    throwsAnyError (fun () -> Array.randomShuffleBy (fun () -> -0.1) [|1; 2|] |> ignore)

[<Fact>]
let ``test Array.randomShuffleInPlace works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    Array.randomShuffleInPlace xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]

[<Fact>]
let ``test Array.randomShuffleInPlaceWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    Array.randomShuffleInPlaceWith rng xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]

[<Fact>]
let ``test Array.randomShuffleInPlaceBy works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    Array.randomShuffleInPlaceBy (fun () -> 0.0) xs
    Array.sort xs |> equal [|1; 2; 3; 4; 5|]
    throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> 1.0) [|1; 2|])
    throwsAnyError (fun () -> Array.randomShuffleInPlaceBy (fun () -> -0.1) [|1; 2|])

[<Fact>]
let ``test Array.randomChoice works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let x = Array.randomChoice xs
    Array.contains x xs |> equal true
    throwsAnyError (fun () -> Array.randomChoice<int> [||] |> ignore)

[<Fact>]
let ``test Array.randomChoiceWith works`` () =
    let xs = [|10; 20; 30|]
    let rng = System.Random(42)
    let x = Array.randomChoiceWith rng xs
    Array.contains x xs |> equal true

[<Fact>]
let ``test Array.randomChoiceBy works`` () =
    let x = Array.randomChoiceBy (fun () -> 0.0) [|42; 99; 7|]
    x |> equal 42
    throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 1.0) [|1|] |> ignore)
    throwsAnyError (fun () -> Array.randomChoiceBy (fun () -> 0.5) [||] |> ignore)

[<Fact>]
let ``test Array.randomChoices works`` () =
    let xs = [|1; 2; 3|]
    let choices = Array.randomChoices 5 xs
    Array.length choices |> equal 5
    choices |> Array.forall (fun x -> Array.contains x xs) |> equal true
    Array.randomChoices 0 xs |> equal [||]
    throwsAnyError (fun () -> Array.randomChoices -1 xs |> ignore)
    throwsAnyError (fun () -> Array.randomChoices 1 [||] |> ignore)

[<Fact>]
let ``test Array.randomChoicesWith works`` () =
    let xs = [|10; 20; 30|]
    let rng = System.Random(42)
    let choices = Array.randomChoicesWith rng 4 xs
    Array.length choices |> equal 4
    choices |> Array.forall (fun x -> Array.contains x xs) |> equal true

[<Fact>]
let ``test Array.randomChoicesBy works`` () =
    let choices = Array.randomChoicesBy (fun () -> 0.5) 3 [|10; 20; 30|]
    Array.length choices |> equal 3
    choices |> Array.forall (fun x -> x = 20) |> equal true

[<Fact>]
let ``test Array.randomSample works`` () =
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
let ``test Array.randomSampleWith works`` () =
    let xs = [|1; 2; 3; 4; 5|]
    let rng = System.Random(42)
    let sample = Array.randomSampleWith rng 3 xs
    Array.length sample |> equal 3
    sample |> Array.forall (fun x -> Array.contains x xs) |> equal true
    Array.distinct sample |> Array.length |> equal 3

[<Fact>]
let ``test Array.randomSampleBy works`` () =
    let sample = Array.randomSampleBy (fun () -> 0.0) 3 [|1; 2; 3; 4; 5|]
    Array.length sample |> equal 3
    Array.distinct sample |> Array.length |> equal 3
    throwsAnyError (fun () -> Array.randomSampleBy (fun () -> 1.0) 1 [|1; 2|] |> ignore)
    throwsAnyError (fun () -> Array.randomSampleBy (fun () -> -0.1) 1 [|1; 2|] |> ignore)

[<Fact>]
let ``test Array.randomShuffleBy matches FSharp.Core`` () =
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
let ``test Array.randomSampleBy matches FSharp.Core`` () =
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
let ``test Array random functions draw from the given Random`` () =
    let rng = System.Random(42)
    let shuffled = Array.randomShuffleWith rng [|0 .. 9|]
    Array.randomShuffleWith (System.Random(42)) [|0 .. 9|] |> equal shuffled
    let reference = System.Random(42)
    for _ in 1 .. 9 do reference.NextDouble() |> ignore
    rng.Next() |> equal (reference.Next())
    let rng = System.Random(42)
    let sample = Array.randomSampleWith rng 3 [|0 .. 9|]
    Array.randomSampleWith (System.Random(42)) 3 [|0 .. 9|] |> equal sample
    let reference = System.Random(42)
    for _ in 1 .. 3 do reference.NextDouble() |> ignore
    rng.Next() |> equal (reference.Next())

[<Fact>]
let ``test Array random functions give FSharp.Core's error messages`` () =
    let message = "randomizer returned NaN, should be in range [0.0, 1.0)."
    throwsErrorContaining message (fun () -> Array.randomShuffleBy (fun () -> nan) [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomChoiceBy (fun () -> nan) [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomChoicesBy (fun () -> nan) 2 [|1; 2|])
    throwsErrorContaining message (fun () -> Array.randomSampleBy (fun () -> nan) 1 [|1; 2|])
    throwsErrorContaining "The input array was empty." (fun () -> Array.randomChoiceWith (System.Random(1)) ([||]: int[]))
    throwsErrorContaining "The input must be non-negative.\ncount = -1" (fun () -> Array.randomSampleBy (fun () -> 0.0) -1 [|1|])

[<Fact>]
let ``test Int64 arrays roundtrip through their backing storage`` () =
    let xs = [| 1L; -2L; 3L |]
    Array.map (fun x -> x * 2L) xs |> equal [| 2L; -4L; 6L |]
    Array.filter (fun x -> x > 0L) xs |> equal [| 1L; 3L |]
    Array.append xs xs |> equal [| 1L; -2L; 3L; 1L; -2L; 3L |]
    Array.rev xs |> equal [| 3L; -2L; 1L |]
    Array.sort xs |> equal [| -2L; 1L; 3L |]
    Array.sum xs |> equal 2L
    Array.contains -2L xs |> equal true
    Array.item 1 xs |> equal -2L
    Array.map id xs = xs |> equal true

[<Fact>]
let ``test Int64 array values are not truncated`` () =
    let xs = [| System.Int64.MinValue; 0L; System.Int64.MaxValue |]
    Array.max xs |> equal System.Int64.MaxValue
    Array.min xs |> equal System.Int64.MinValue
    Array.sort xs |> equal [| System.Int64.MinValue; 0L; System.Int64.MaxValue |]
    Array.rev (Array.rev xs) = xs |> equal true
    Array.init 3 int64 |> equal [| 0L; 1L; 2L |]
    Array.zeroCreate<int64> 2 |> equal [| 0L; 0L |]

[<Fact>]
let ``test UInt64 arrays roundtrip through their backing storage`` () =
    let xs = [| 1UL; 2UL; System.UInt64.MaxValue |]
    Array.map id xs |> equal xs
    Array.filter (fun x -> x > 1UL) xs |> equal [| 2UL; System.UInt64.MaxValue |]
    Array.max xs |> equal System.UInt64.MaxValue
    Array.sort xs |> equal [| 1UL; 2UL; System.UInt64.MaxValue |]
    Array.contains System.UInt64.MaxValue xs |> equal true
    Array.zeroCreate<uint64> 2 |> equal [| 0UL; 0UL |]
