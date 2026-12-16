module Fable.Tests.Comparison

open System
open Util.Testing
open Fable.Tests.Util
open Fable.Core.JsInterop
open System.Collections.Generic
open FSharp.Data.UnitSystems.SI.UnitSymbols

type UTest = A of int | B of int
type RTest = { a: int; b: int }
type STest = struct val A: int; new(a: int) = { A = a }; end
type OTest(a) = member val A = a with get, set

[<CustomEquality; CustomComparison>]
type UTest2 =
    | String of string
    override x.GetHashCode() = x.GetHashCode()
    override x.Equals(yobj) =
       match yobj with
         | :? UTest2 as y ->
            match x, y with
            | String s1, String s2 -> (s1 + s1) = s2
         | _ -> false
    interface System.IEquatable<UTest2> with
        member x.Equals(y) =
            match x, y with
            | String s1, String s2 -> (s1 + s1) = s2
    interface System.IComparable with
        member x.CompareTo(yobj) =
            match yobj with
            | :? UTest2 as y ->
                match x, y with
                | String s1, String s2 -> compare (s1 + s1) s2
            | _ -> invalidArg "yobj" "cannot compare values of different types"

exception Ex of int

[<ReferenceEquality>]
type RTest2 = { a2: int; b2: int }

[<ReferenceEquality>]
type RefEqUnion = RefC of int | RefD of int

[<NoEquality; NoComparison>]
type NoEqRecord = { a3: int }

[<NoEquality; NoComparison>]
type NoEqUnion = NoEqCase of int

#nowarn "386"
[<NoEquality; NoComparison>]
type NoEqRecordWithOverride =
    { a4: int }
    override _.Equals(_) = true
    override _.GetHashCode() = 4

[<Struct; NoEquality; NoComparison>]
type NoEqStruct = { s2: int }

type Test(i: int) =
    member x.Value = i
    override x.GetHashCode() = i
    override x.Equals(yobj) =
       match yobj with
         | :? Test as y -> y.Value + 1 = x.Value
         | _ -> false
    interface System.IComparable with
        member x.CompareTo(yobj) =
            match yobj with
            | :? Test as y -> compare (y.Value + 1) x.Value
            | _ -> invalidArg "yobj" "cannot compare values of different types"
            // | _ -> -1

    interface System.IEquatable<Test> with
        member x.Equals(y) =
            y.Value + 1 = x.Value

type Status =
    | CreateScenePicture
    | ReadingOldDevice
    | CreateOldMeterReadingPicture
    | SelectingNewDevice
    | ReadingNewDevice
    | CreateNewMeterReadingPicture
    | GetSignature
    | Done

type MyClass(v) =
    member val Value: int = v with get, set

// See https://github.com/fable-compiler/Fable/issues/4834
type CustomValue(value: int, label: string) =
    member _.Value = value
    member _.Label = label

    override _.Equals(other) =
        match other with
        | :? CustomValue as other -> value = other.Value
        | _ -> false

    override _.GetHashCode() = value

type RankedValue(rank: int, label: string) =
    member _.Rank = rank
    member _.Label = label

    override _.Equals(other) =
        match other with
        | :? RankedValue as other -> rank = other.Rank
        | _ -> false

    override _.GetHashCode() = rank

    interface System.IComparable with
        member _.CompareTo(other) =
            match other with
            | :? RankedValue as other -> compare rank other.Rank
            | _ -> invalidArg "other" "cannot compare values of different types"

type WrappedUnion = WrappedUnion of CustomValue

type WrappedRecord = { Value: CustomValue }

[<CustomEquality; NoComparison>]
type FuzzyInt =
    | FuzzyInt of int
    override x.GetHashCode() =
        let (FuzzyInt x) = x
        x.GetHashCode()

    override x.Equals(y: obj) =
        match y with
        | :? FuzzyInt as y ->
            let (FuzzyInt x) = x
            let (FuzzyInt y) = y
            x - 2 <= y && y <= x + 2
        | _ -> false

type ShapeRecordA = { sx: int; sy: string }
type ShapeRecordB = { sx: int; sy: string }
type ShapeUnionA = ShapeCaseA of int * string
type ShapeUnionB = ShapeCaseB of int * string
type ShapeMultiA = ShapeMultiA1 of int * string | ShapeMultiA2 of int
type ShapeMultiB = ShapeMultiB1 of int * string | ShapeMultiB2 of int
type ConstructorRecord = { constructor: int; name: string }
type FloatRecord = { f: float; s: string }
type FloatUnion = FloatCase of float | OtherCase of string * int
type OrderRecord = { zz: int; aa: int; mm: string }
type DateRecord = { date: DateTime; offset: DateTimeOffset }
exception Ex2 of code: int * msg: string

type PrimRecord =
    { pb: bool
      pc: char
      ps: string
      pi: int
      pu: uint8
      pl: int64
      pd: decimal
      pg: bigint
      pf: float32
      pm: float<m>
      pe: DayOfWeek }

type PrimUnion =
    | PNone
    | PInt of int
    | PPair of string * float
    | PLong of int64 * decimal
    | PBool of bool * char
    | PRef of RTest * int option
    | PNone2
    | PInt2 of int

type GenRecord<'T> = { g: 'T; n: int }

type GenUnion<'T> =
    | GLeaf of 'T
    | GNode of GenUnion<'T> * GenUnion<'T>
    | GTagged of int * 'T

type other = { other: int; x: string }

type ClassFieldRecord = { cf: MyClass; ck: int }

type MixedRecord =
    { arr: int[]
      tup: int * string
      lst: string list
      opt: float option
      inner: RTest
      un: UTest
      date: DateTime
      map: Map<string, int> }

type SpacedRecord = { ``my field``: int; ``other-field``: string }

[<Struct>]
type StructRecord = { sa: int; sb: string }

[<Struct>]
type StructUnion =
    | SU1 of a: int
    | SU2 of b: string

[<NoComparison>]
type NoCmpRecord = { nc: int; ns: string }

#if FABLE_COMPILER
[<Fable.Core.Emit("Object.getPrototypeOf(Object.getPrototypeOf($0)).GetHashCode.call($0)")>]
let baseUnionHash (x: obj) : int = Fable.Core.Util.jsNative

[<Fable.Core.Emit("Reflect.set($0, $1, $2)")>]
let setJsProperty (x: obj) (name: string) (value: obj) : unit = Fable.Core.Util.jsNative
#endif

[<NoComparison>]
type NoCmpUnion = NoCmpCase of int * string

[<CustomEquality; NoComparison>]
type FuzzyRecord =
    { fz: int; fs: string }
    override x.GetHashCode() = 7
    override x.Equals(y: obj) =
        match y with
        | :? FuzzyRecord as y -> abs (x.fz - y.fz) <= 2
        | _ -> false

[<CustomEquality; CustomComparison>]
type ReverseRecord =
    { rv: int; rs: string }
    override x.GetHashCode() = x.rv
    override x.Equals(y: obj) =
        match y with
        | :? ReverseRecord as y -> x.rv = y.rv
        | _ -> false
    interface IComparable with
        member x.CompareTo(y: obj) =
            match y with
            | :? ReverseRecord as y -> compare y.rv x.rv
            | _ -> invalidArg "y" "cannot compare values of different types"

[<StructuralEquality; CustomComparison>]
type ReverseUnion =
    | Rev of int * string
    interface IComparable with
        member x.CompareTo(y: obj) =
            match x, y with
            | Rev(a, _), (:? ReverseUnion as y) ->
                let (Rev(b, _)) = y
                compare b a
            | _ -> invalidArg "y" "cannot compare values of different types"

type CharFieldRecord = { dch: char; dn: int }

type StringFieldRecord = { dst: string; dm: int }

type BoolFloatFieldRecord = { dbo: bool; dfl: float }

type DefaultHolder<'T>() =
    let mutable value = Unchecked.defaultof<'T>
    member _.Value = value

type HashHook(onHash: unit -> unit) =
    override _.GetHashCode() =
        onHash ()
        1
    override this.Equals(other) = obj.ReferenceEquals(this, other)

type MutableFieldRecord =
    { mutable ma: int
      mh: HashHook
      mutable mc: int }

type NumberNameRecord = { ``10``: int; ``9``: int }

let defaultOf<'T> () = Unchecked.defaultof<'T>

let zeroCreate<'T> (count: int) = Array.zeroCreate<'T> count

let structuralEquals (a: 'T) (b: 'T) : bool = a = b

let structuralCompare (a: 'T) (b: 'T) : int = compare a b

let genericEquals (a: 'T) (b: 'T) : bool =
    let cmp = EqualityComparer<'T>.Default
    cmp.Equals(a, b)

let genericHash (x: 'T) : int =
    let cmp = EqualityComparer<'T>.Default
    cmp.GetHashCode(x)

let genericCompare (a: 'T) (b: 'T) : int =
    let cmp = Comparer<'T>.Default
    cmp.Compare(a, b)

let tests =
  testList "Comparison" [
    testCase "ReferenceEquality record equality works" <| fun () ->
        let x = { a2 = 1; b2 = 2 }
        let y = { a2 = 1; b2 = 2 }
        equal true (x = x)
        equal false (x = y)
        equal true (x <> y)
        equal false (x.Equals y)
        equal true (genericEquals x x)
        equal false (genericEquals x y)
        equal false ([ x ] = [ y ])
        equal false ((x, 1) = (y, 1))
        equal false (Some x = Some y)
        equal true ([ x ] |> List.contains x)
        equal false ([ x ] |> List.contains y)

    testCase "ReferenceEquality record hash works" <| fun () ->
        let x = { a2 = 1; b2 = 2 }
        let y = { a2 = 1; b2 = 2 }
        equal (hash x) (hash x)
        equal (genericHash x) (genericHash x)
        let d = Dictionary<RTest2, int>()
        d[x] <- 1
        equal true (d.ContainsKey x)
        equal false (d.ContainsKey y)
        equal 2 (HashSet<RTest2>([ x; y ]).Count)

    testCase "ReferenceEquality union equality works" <| fun () ->
        let x = RefC 1
        let y = RefC 1
        equal true (x = x)
        equal false (x = y)
        equal false (x.Equals y)
        equal true (genericEquals x x)
        equal false (genericEquals x y)
        equal false ([ x ] |> List.contains y)
        equal 2 (HashSet<RefEqUnion>([ x; y ]).Count)

    testCase "NoEquality record and union compare by reference" <| fun () ->
        let x = { a3 = 1 }
        equal true ((box x).Equals(box x))
        equal false ((box x).Equals(box { a3 = 1 }))
        equal true (genericEquals x x)
        equal false (genericEquals x { a3 = 1 })
        let u = NoEqCase 1
        equal true ((box u).Equals(box u))
        equal false ((box u).Equals(box (NoEqCase 1)))
        equal true (genericEquals u u)
        equal false (genericEquals u (NoEqCase 1))

    testCase "NoEquality record keeps an explicit Equals override" <| fun () ->
        equal true ((box { a4 = 1 }).Equals(box { a4 = 2 }))
        equal 4 ((box { a4 = 1 }).GetHashCode())

    testCase "NoEquality struct record compares structurally when boxed" <| fun () ->
        equal true ((box { s2 = 1 }).Equals(box { s2 = 1 }))
        equal false ((box { s2 = 1 }).Equals(box { s2 = 2 }))

    testCase "Typed array equality works" <| fun () ->
        let xs1 = [| 1; 2; 3 |]
        let xs2 = [| 1; 2; 3 |]
        let xs3 = [| 1; 2; 4 |]
        let xs4 = [| 1; 2 |]
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)
        equal true (xs1 <> xs4)

    testCase "Array equality works" <| fun () ->
        let xs1 = [| "1"; "2"; "3" |]
        let xs2 = [| "1"; "2"; "3" |]
        let xs3 = [| "1"; "2"; "4" |]
        let xs4 = [| "1"; "2" |]
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)
        equal true (xs1 <> xs4)

    testCase "Array custom equality works" <| fun () ->
        let xs = [| FuzzyInt 3; FuzzyInt 5 |]
        let ys = [| FuzzyInt 2; FuzzyInt 4 |]
        let zs = [| FuzzyInt 2; FuzzyInt 8 |]
        xs = ys |> equal true
        xs = zs |> equal false

    testCase "Tuple equality works" <| fun () ->
        let xs1 = ( 1, 2, 3 )
        let xs2 = ( 1, 2, 3 )
        let xs3 = ( 1, 2, 4 )
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)

    testCase "List equality works" <| fun () ->
        let xs1 = [ 1; 2; 3 ]
        let xs2 = [ 1; 2; 3 ]
        let xs3 = [ 1; 2; 4 ]
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)

    testCase "Set equality works" <| fun () ->
        let xs1 = Set [ 1; 2; 3 ]
        let xs2 = Set [ 1; 2; 3 ]
        let xs3 = Set [ 1; 2; 4 ]
        let xs4 = Set [ 3; 2; 1 ]
        let xs5 = Set [ 1; 2; 3; 1 ]
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)
        equal true (xs1 = xs4)
        equal false (xs1 <> xs5)

    testCase "Map equality works" <| fun () ->
        let xs1 = Map [ ("a", 1); ("b", 2); ("c", 3) ]
        let xs2 = Map [ ("a", 1); ("b", 2); ("c", 3) ]
        let xs3 = Map [ ("a", 1); ("b", 2); ("c", 4) ]
        let xs4 = Map [ ("c", 3); ("b", 2); ("a", 1) ]
        equal true (xs1 = xs2)
        equal false (xs1 = xs3)
        equal true (xs1 <> xs3)
        equal false (xs1 <> xs2)
        equal true (xs1 = xs4)

    testCase "Union equality works" <| fun () ->
        // Prevents Fable from inlining so TypeScript doesn't complain
        let mutable run = fun u1 u2 u3 u4 ->
            equal true (u1 = u2)
            equal false (u1 = u3)
            equal true (u1 <> u3)
            equal false (u1 <> u2)
            equal false (u1 = u4)
            Object.ReferenceEquals(u1, u1) |> equal true
            Object.ReferenceEquals(u1, u2) |> equal false
        let u1 = A 2
        let u2 = A 2
        let u3 = A 4
        let u4 = B 2
        run u1 u2 u3 u4

    testCase "Union custom equality works" <| fun () ->
        let u1 = String "A"
        let u2 = String "A"
        let u3 = String "AA"
        equal false (u1 = u2)
        equal true (u1 = u3)

    testCase "Record equality works" <| fun () ->
        let r1 = { a = 1; b = 2 }
        let r2 = { a = 1; b = 2 }
        let r3 = { a = 1; b = 4 }
        equal true (r1 = r2)
        equal false (r1 = r3)
        equal true (r1 <> r3)
        equal false (r1 <> r2)
        Object.ReferenceEquals(r1, r1) |> equal true
        Object.ReferenceEquals(r1, r2) |> equal false

    testCase "Exception equality works" <| fun () ->
        equal true ((Ex 1) = (Ex 1))
        equal false ((Ex 1) = (Ex 2))

    // TODO: If we want to make this work in Fable 2 we'll have
    // to access reflection info for records

    // #if FABLE_COMPILER
    // testCase "Record equality ignores dynamic fields" <| fun () ->
    //     let r1 = { a = 1; b = 2 }
    //     r1?c <- 1
    //     let r2 = { a = 1; b = 2 }
    //     r2?c <- 2
    //     equal true (r1 = r2)
    //     equal false (r1 <> r2)

    // testCase "Record comparison ignores dynamic fields" <| fun () ->
    //     let r1 = { a = 1; b = 2 }
    //     r1?c <- 1
    //     let r2 = { a = 1; b = 2 }
    //     r2?c <- 2
    //     equal 0 (compare r1 r2)
    // #endif

    testCase "Equality with objects implementing IEquatable works" <| fun () ->
        let c1 = Test(5)
        let c2 = Test(4)
        let c3 = Test(5)
        equal true (c1 = c2)
        equal false (c1 = c3)
        equal true (c1 <> c3)
        equal false (c1 <> c2)
        Object.ReferenceEquals(c1, c1) |> equal true
        Object.ReferenceEquals(c1, c2) |> equal false

    testCase "Typed array comparison works" <| fun () ->
        let xs1 = [| 1; 2; 3 |]
        let xs2 = [| 1; 2; 3 |]
        let xs3 = [| 1; 2; 4 |]
        let xs4 = [| 1; 2; 2 |]
        let xs5 = [| 1; 2 |]
        let xs6 = [| 1; 2; 3; 1 |]
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)
        equal 1 (compare xs1 xs5)
        equal true (xs1 > xs5)
        equal -1 (compare xs1 xs6)
        equal false (xs1 > xs6)

    testCase "Array comparison works" <| fun () ->
        let xs1 = [| "1"; "2"; "3" |]
        let xs2 = [| "1"; "2"; "3" |]
        let xs3 = [| "1"; "2"; "4" |]
        let xs4 = [| "1"; "2"; "2" |]
        let xs5 = [| "1"; "2" |]
        let xs6 = [| "1"; "2"; "3"; "1" |]
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)
        equal 1 (compare xs1 xs5)
        equal true (xs1 > xs5)
        equal -1 (compare xs1 xs6)
        equal false (xs1 > xs6)

    testCase "Tuple comparison works" <| fun () ->
        let xs1 = ( 1, 2, 3 )
        let xs2 = ( 1, 2, 3 )
        let xs3 = ( 1, 2, 4 )
        let xs4 = ( 1, 2, 2 )
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)

    testCase "List comparison works" <| fun () ->
        let xs1 = [ 1; 2; 3 ]
        let xs2 = [ 1; 2; 3 ]
        let xs3 = [ 1; 2; 4 ]
        let xs4 = [ 1; 2; 2 ]
        let xs5 = [ 1; 2 ]
        let xs6 = [ 1; 2; 3; 1 ]
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)
        equal 1 (compare xs1 xs5)
        equal true (xs1 > xs5)
        equal -1 (compare xs1 xs6)
        equal false (xs1 > xs6)

    testCase "Set comparison works" <| fun () ->
        let xs1 = Set [ 1; 2; 3 ]
        let xs2 = Set [ 1; 2; 3 ]
        let xs3 = Set [ 1; 2; 4 ]
        let xs4 = Set [ 1; 2; 2 ]
        let xs5 = Set [ 1; 2 ]
        let xs6 = Set [ 1; 2; 3; 1 ]
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)
        equal 1 (compare xs1 xs5)
        equal true (xs1 > xs5)
        equal 0 (compare xs1 xs6)

    testCase "Map comparison works" <| fun () ->
        let xs1 = Map [ ("a", 1); ("b", 2); ("c", 3) ]
        let xs2 = Map [ ("a", 1); ("b", 2); ("c", 3) ]
        let xs3 = Map [ ("a", 1); ("b", 2); ("c", 4) ]
        let xs4 = Map [ ("a", 1); ("b", 2); ("c", 2) ]
        let xs5 = Map [ ("a", 1); ("b", 2) ]
        let xs6 = Map [ ("a", 1); ("b", 2); ("c", 3); ("d", 1) ]
        equal 0 (compare xs1 xs2)
        equal -1 (compare xs1 xs3)
        equal true (xs1 < xs3)
        equal 1 (compare xs1 xs4)
        equal false (xs1 < xs4)
        equal 1 (compare xs1 xs5)
        equal true (xs1 > xs5)
        equal -1 (compare xs1 xs6)
        equal false (xs1 > xs6)

    testCase "Union comparison works" <| fun () ->
        let mutable run = fun u1 u2 u3 u4 u5 ->
            equal 0 (compare u1 u2)
            equal -1 (compare u1 u3)
            equal true (u1 < u3)
            equal 1 (compare u1 u4)
            equal false (u1 < u4)
            (compare u1 u5) = 0 |> equal false
        let u1 = A 2
        let u2 = A 2
        let u3 = A 4
        let u4 = A 1
        let u5 = B 2
        run u1 u2 u3 u4 u5

    testCase "Union custom comparison works" <| fun () ->
        let u1 = String "A"
        let u2 = String "A"
        let u3 = String "AA"
        equal 0 (compare u1 u3)
        equal true (compare u1 u2 > 0)

    testCase "Record comparison works" <| fun () ->
        let r1 = { a = 1; b = 2 }
        let r2 = { a = 1; b = 2 }
        let r3 = { a = 1; b = 4 }
        equal 0 (compare r1 r2)
        (compare r1 r3) = 0 |> equal false

    testCase "Comparison with objects implementing IComparable works" <| fun () ->
        let c1 = Test(5)
        let c2 = Test(4)
        let c3 = Test(5)
        equal 0 (compare c1 c2)
        equal 1 (compare c1 c3)
        equal true (c1 > c3)

    testCase "compare with NaN follows .NET total ordering" <| fun () ->
        equal 0 (compare nan nan)
        equal -1 (compare nan 1.0)
        equal 1 (compare 1.0 nan)
        equal -1 (compare nan infinity)
        equal 1 (compare infinity nan)
        equal -1 (compare nan (-infinity))
        equal (compare nan 1.0) (-(compare 1.0 nan))

    testCase "List.sort with NaN puts NaN first" <| fun () ->
        let sorted = List.sort [ 3.; nan; 1.; 2. ]
        Double.IsNaN(List.head sorted) |> equal true
        equal [ 1.; 2.; 3. ] (List.tail sorted)

    testCase "min and max propagate NaN like .NET" <| fun () ->
        Double.IsNaN(min nan 1.0) |> equal true
        Double.IsNaN(min 1.0 nan) |> equal true
        Double.IsNaN(max nan 1.0) |> equal true
        Double.IsNaN(max 1.0 nan) |> equal true

    testCase "max works with primitives" <| fun () ->
        max 1 2 |> equal 2
        max 10m 2m |> equal 10m
        Math.Max(1, 2) |> equal 2
        max "a" "b" |> equal "b"

    testCase "max works with records" <| fun () ->
        let r1 = {a=1; b=1}
        let r2 = {a=1; b=2}
        max r1 r2 |> equal r2

    testCase "max with objects implementing IComparable works" <| fun () ->
        let c1 = Test(5)
        let c2 = Test(5)
        Object.ReferenceEquals(max c1 c2, c1) |> equal true

    testCase "min works with primitives" <| fun () ->
        min 1 2 |> equal 1
        min 10m 2m |> equal 2m
        Math.Min(1, 2) |> equal 1
        min "a" "b" |> equal "a"

    testCase "min works with records" <| fun () ->
        let r1 = {a=1; b=1}
        let r2 = {a=1; b=2}
        min r1 r2 |> equal r1

    testCase "min with objects implementing IComparable works" <| fun () ->
        let c1 = Test(5)
        let c2 = Test(5)
        Object.ReferenceEquals(min c1 c2, c2) |> equal true

    testCase "max and min of equal values return the same argument as .NET" <| fun () ->
        let x = RankedValue(0, "x")
        let y = RankedValue(0, "y")
        (max x y).Label |> equal "x"
        (min x y).Label |> equal "y"
        (max (0, x) (0, y) |> snd).Label |> equal "x"
        (min (0, x) (0, y) |> snd).Label |> equal "y"
        max 1.0m 1.00m |> string |> equal "1.0"
        min 1.0m 1.00m |> string |> equal "1.00"

    testCase "nullArg works" <| fun () ->
        try
            nullArg null
            true
        with _ex ->
            false
        |> equal false

    testCase "using function disposes the resource when action finishes" <| fun () ->
        let mutable disposed = false
        let resource = { new IDisposable with member _.Dispose() = disposed <- true }
        using resource (fun _resource -> ())
        equal true disposed

    testCase "using function disposes the resource when action fails" <| fun () ->
        let mutable disposed = false
        let resource = { new IDisposable with member _.Dispose() = disposed <- true }
        try
            using resource (fun _resource -> failwith "action failed")
        with
        | _ -> () // ignore
        equal true disposed

    testCase "isNull with primitives works" <| fun () ->
        isNull null |> equal true
        isNull (box 5) |> equal false
        isNull "" |> equal false
        isNull "0" |> equal false
        isNull "hello" |> equal false

    testCase "isNull with objects works" <| fun () ->
        let s1: String = null
        isNull s1 |> equal true
        let s2: String = "hello"
        isNull s2 |> equal false

#if FABLE_COMPILER
    testCase "isNull treats undefined as null" <| fun () ->
        let s: String = unbox Fable.Core.JS.undefined
        isNull s |> equal true
#endif

    testCase "Classes must use identity hashing by default" <| fun () -> // See #2291
        let x = MyClass(5)
        let y = MyClass(5)
        let h1 = hash(box x)
        let h2 = hash(box y)
        x.Value <- 8
        let h3 = hash(box x)
        h1 = h2 |> equal false
        h1 = h3 |> equal true

    testCase "GetHashCode with arrays works" <| fun () ->
        ([|1; 2|].GetHashCode(), [|1; 2|].GetHashCode()) ||> notEqual
        ([|2; 1|].GetHashCode(), [|1; 2|].GetHashCode()) ||> notEqual

    testCase "GetHashCode with lists works" <| fun () ->
        ([1; 2].GetHashCode(), [1; 2].GetHashCode()) ||> equal
        ([2; 1].GetHashCode(), [1; 2].GetHashCode()) ||> notEqual

    testCase "GetHashCode with tuples works" <| fun () ->
        ((1, 2).GetHashCode(), (1, 2).GetHashCode()) ||> equal
        ((2, 1).GetHashCode(), (1, 2).GetHashCode()) ||> notEqual

    testCase "GetHashCode with options works" <| fun () ->
        ((Some 1).GetHashCode(), (Some 1).GetHashCode()) ||> equal
        ((Some 2).GetHashCode(), (Some 1).GetHashCode()) ||> notEqual
        ((Some None).GetHashCode(), (Some 1).GetHashCode()) ||> notEqual

    testCase "GetHashCode with unions works" <| fun () ->
        ((UTest.A 1).GetHashCode(), (UTest.A 1).GetHashCode()) ||> equal
        ((UTest.A 2).GetHashCode(), (UTest.A 1).GetHashCode()) ||> notEqual
        ((UTest.B 1).GetHashCode(), (UTest.A 1).GetHashCode()) ||> notEqual

    testCase "GetHashCode with records works" <| fun () ->
        ({a=1; b=2}.GetHashCode(), {a=1; b=2}.GetHashCode()) ||> equal
        ({a=2; b=1}.GetHashCode(), {a=1; b=2}.GetHashCode()) ||> notEqual

    testCase "GetHashCode with structs works" <| fun () ->
        (STest(1).GetHashCode(), STest(1).GetHashCode()) ||> equal
        (STest(2).GetHashCode(), STest(1).GetHashCode()) ||> notEqual

    testCase "GetHashCode with objects works" <| fun () ->
        (OTest(1).GetHashCode(), OTest(1).GetHashCode()) ||> notEqual
        (OTest(2).GetHashCode(), OTest(1).GetHashCode()) ||> notEqual

    testCase "GetHashCode with objects that overwrite it works" <| fun () ->
        (Test(1).GetHashCode(), Test(1).GetHashCode()) ||> equal
        (Test(2).GetHashCode(), Test(1).GetHashCode()) ||> notEqual

    testCase "Custom Equals and GetHashCode are used by structural values" <| fun () -> // See #4834
        let left = CustomValue(1, "left")
        let right = CustomValue(1, "right")

        left = right |> equal true
        hash left = hash right |> equal true

        WrappedUnion left = WrappedUnion right |> equal true
        hash (WrappedUnion left) = hash (WrappedUnion right) |> equal true

        { Value = left } = { Value = right } |> equal true
        hash { Value = left } = hash { Value = right } |> equal true

        [| left |] = [| right |] |> equal true
        hash [| left |] = hash [| right |] |> equal true

    testCase "GetHashCode with same object works" <| fun () ->
        let o = OTest(1)
        let h1 = o.GetHashCode()
        o.A <- 2
        let h2 = o.GetHashCode()
        (h1, h2) ||> equal

    testCase "GetHashCode with primitives works" <| fun () ->
        ((1).GetHashCode(), (1).GetHashCode()) ||> equal
        ((2).GetHashCode(), (1).GetHashCode()) ||> notEqual
        ("1".GetHashCode(), "1".GetHashCode()) ||> equal
        ("2".GetHashCode(), "1".GetHashCode()) ||> notEqual

    testCase "Equals with primitives works" <| fun () ->
        (true).Equals(true) |> equal true
        ('1').Equals('1') |> equal true
        (1y).Equals(1y) |> equal true
        (1uy).Equals(1uy) |> equal true
        (1s).Equals(1s) |> equal true
        (1).Equals(1) |> equal true
        (1L).Equals(1L) |> equal true
        (1u).Equals(1u) |> equal true
        (1us).Equals(1us) |> equal true
        (1ul).Equals(1ul) |> equal true
        (1uL).Equals(1uL) |> equal true
        (1.f).Equals(1.f) |> equal true
        (1.).Equals(1.) |> equal true
        (1.m).Equals(1.m) |> equal true
        ("1").Equals("1") |> equal true

    testCase "CompareTo with primitives works" <| fun () ->
        (true).CompareTo(true) |> equal 0
        ('1').CompareTo('1') |> equal 0
        (1y).CompareTo(1y) |> equal 0
        (1uy).CompareTo(1uy) |> equal 0
        (1s).CompareTo(1s) |> equal 0
        (1).CompareTo(1) |> equal 0
        (1L).CompareTo(1L) |> equal 0
        (1u).CompareTo(1u) |> equal 0
        (1us).CompareTo(1us) |> equal 0
        (1ul).CompareTo(1ul) |> equal 0
        (1uL).CompareTo(1uL) |> equal 0
        (1.f).CompareTo(1.f) |> equal 0
        (1.).CompareTo(1.) |> equal 0
        (1.m).CompareTo(1.m) |> equal 0
        ("1").CompareTo("1") |> equal 0

    // This is going to give different results in .NET and JS
    // Just check no exception is thrown
    testCase "hash works with JS objects" <| fun () -> // See #2281
        let _ = obj () |> hash
        ()

    testCase "hash with arrays works" <| fun () ->
        (hash [|1; 2|], hash [|1; 2|]) ||> equal
        (hash [|2; 1|], hash [|1; 2|]) ||> notEqual

    testCase "hash with lists works" <| fun () ->
        (hash [1; 2], hash [1; 2]) ||> equal
        (hash [2; 1], hash [1; 2]) ||> notEqual

    testCase "hash with tuples works" <| fun () ->
        (hash (1, 2), hash (1, 2)) ||> equal
        (hash (2, 1), hash (1, 2)) ||> notEqual

    testCase "hash with options works" <| fun () ->
        (hash (Some 1), hash (Some 1)) ||> equal
        (hash (Some 2), hash (Some 1)) ||> notEqual
        (hash (Some None), hash (Some 1)) ||> notEqual

    testCase "hash with unions works" <| fun () ->
        (hash (UTest.A 1), hash (UTest.A 1)) ||> equal
        (hash (UTest.A 2), hash (UTest.A 1)) ||> notEqual
        (hash (UTest.B 1), hash (UTest.A 1)) ||> notEqual

    testCase "hash with records works" <| fun () ->
        (hash {a=1; b=2}, hash {a=1; b=2}) ||> equal
        (hash {a=2; b=1}, hash {a=1; b=2}) ||> notEqual

    testCase "hash with structs works" <| fun () ->
        (hash (STest(1)), hash (STest(1))) ||> equal
        (hash (STest(2)), hash (STest(1))) ||> notEqual

    testCase "hash with objects works" <| fun () ->
        (hash (OTest(1)), hash (OTest(1))) ||> notEqual
        (hash (OTest(2)), hash (OTest(1))) ||> notEqual

    testCase "hash with same object works" <| fun () ->
        let o = OTest(1)
        let h1 = hash o
        o.A <- 2
        let h2 = hash o
        (h1, h2) ||> equal

    testCase "hash with longs works" <| fun () ->
        (hash (1L<<<33), hash (1L<<<33)) ||> equal
        (hash (1L<<<34), hash (1L<<<33)) ||> notEqual
        (hash 3L, hash (3L + (1L<<<33))) ||> notEqual
        (hash (-3L), hash (3L))          ||> notEqual

    testCase "hash with primitives works" <| fun () ->
        (hash 111, hash 111) ||> equal
        (hash 222, hash 111) ||> notEqual
        (hash "1", hash "1") ||> equal
        (hash "2", hash "1") ||> notEqual

    testCase "Unchecked.hash with primitives works" <| fun () ->
        (Unchecked.hash 111, Unchecked.hash 111) ||> equal
        (Unchecked.hash 222, Unchecked.hash 333) ||> notEqual
        (Unchecked.hash "1", Unchecked.hash "1") ||> equal
        (Unchecked.hash "2", Unchecked.hash "3") ||> notEqual

    testCase "Unchecked.hash with lists works" <| fun () ->
        (Unchecked.hash [1;2], Unchecked.hash [1;2]) ||> equal
        (Unchecked.hash [2;1], Unchecked.hash [1;2]) ||> notEqual

    testCase "Unchecked.hash with arrays works" <| fun () ->
        (Unchecked.hash [|1;2|], Unchecked.hash [|1;2|]) ||> equal
        (Unchecked.hash [|2;1|], Unchecked.hash [|1;2|]) ||> notEqual

    testCase "Unchecked.hash with tuples works" <| fun () ->
        (Unchecked.hash (1,2), Unchecked.hash (1,2)) ||> equal
        (Unchecked.hash (2,1), Unchecked.hash (1,2)) ||> notEqual

    testCase "Unchecked.equals works" <| fun () ->
        Unchecked.equals 111 111 |> equal true
        Unchecked.equals 222 333 |> equal false
        Unchecked.equals "1" "1" |> equal true
        Unchecked.equals "2" "3" |> equal false
        Unchecked.equals [1] [1] |> equal true
        Unchecked.equals [2] [3] |> equal false
        // Use mutable values to prevent inlining
        let mutable ones = 111
        let mutable twos = 222
        let mutable threes = 333
        let mutable oneStr = "1"
        let mutable twoStr = "2"
        let mutable threeStr = "3"
        Unchecked.equals ones ones |> equal true
        Unchecked.equals twos threes |> equal false
        Unchecked.equals oneStr oneStr |> equal true
        Unchecked.equals twoStr threeStr |> equal false

    testCase "Unchecked.compare works" <| fun () ->
        Unchecked.compare 111 111 |> equal 0
        Unchecked.compare 222 333 |> equal -1
        Unchecked.compare 333 222 |> equal 1
        Unchecked.compare "1" "1" |> equal 0
        Unchecked.compare "2" "3" |> equal -1
        Unchecked.compare "3" "2" |> equal 1
        Unchecked.compare [1] [1] |> equal 0
        Unchecked.compare [2] [3] |> equal -1
        Unchecked.compare [3] [2] |> equal 1

    testCase "DU comparison works" <| fun () ->
        let hasStatusReached expectedStatus status =
            status >= expectedStatus
        let mutable run = fun x y ->
            x >= y |> equal true
            hasStatusReached y x |> equal true
        run Status.CreateNewMeterReadingPicture Status.SelectingNewDevice

    testCase "LanguagePrimitives.GenericHash with primitives works" <| fun () ->
        (LanguagePrimitives.GenericHash 111, LanguagePrimitives.GenericHash 111) ||> equal
        (LanguagePrimitives.GenericHash 222, LanguagePrimitives.GenericHash 111) ||> notEqual
        (LanguagePrimitives.GenericHash "1", LanguagePrimitives.GenericHash "1") ||> equal
        (LanguagePrimitives.GenericHash "2", LanguagePrimitives.GenericHash "1") ||> notEqual

    testCase "LanguagePrimitives.GenericHash with lists works" <| fun () ->
        (LanguagePrimitives.GenericHash [1;2], LanguagePrimitives.GenericHash [1;2]) ||> equal
        (LanguagePrimitives.GenericHash [2;1], LanguagePrimitives.GenericHash [1;2]) ||> notEqual

    testCase "LanguagePrimitives.GenericHash with arrays works" <| fun () ->
        (LanguagePrimitives.GenericHash [|1;2|], LanguagePrimitives.GenericHash [|1;2|]) ||> equal
        (LanguagePrimitives.GenericHash [|2;1|], LanguagePrimitives.GenericHash [|1;2|]) ||> notEqual

    testCase "LanguagePrimitives.GenericHash with tuples works" <| fun () ->
        (LanguagePrimitives.GenericHash (1,2), LanguagePrimitives.GenericHash (1,2)) ||> equal
        (LanguagePrimitives.GenericHash (2,1), LanguagePrimitives.GenericHash (1,2)) ||> notEqual

    testCase "LanguagePrimitives.PhysicalHash with primitives works" <| fun () ->
        (LanguagePrimitives.PhysicalHash "1", LanguagePrimitives.PhysicalHash "1") ||> equal
        (LanguagePrimitives.PhysicalHash "2", LanguagePrimitives.PhysicalHash "1") ||> notEqual

    testCase "LanguagePrimitives.PhysicalHash with lists works" <| fun () ->
        (LanguagePrimitives.PhysicalHash [1;2], LanguagePrimitives.PhysicalHash [1;2]) ||> notEqual
        (LanguagePrimitives.PhysicalHash [2;1], LanguagePrimitives.PhysicalHash [1;2]) ||> notEqual

    testCase "LanguagePrimitives.PhysicalHash with arrays works" <| fun () ->
        (LanguagePrimitives.PhysicalHash [|1;2|], LanguagePrimitives.PhysicalHash [|1;2|]) ||> notEqual
        (LanguagePrimitives.PhysicalHash [|2;1|], LanguagePrimitives.PhysicalHash [|1;2|]) ||> notEqual

    testCase "LanguagePrimitives.PhysicalHash with tuples works" <| fun () ->
        (LanguagePrimitives.PhysicalHash (1,2), LanguagePrimitives.PhysicalHash (1,2)) ||> notEqual
        (LanguagePrimitives.PhysicalHash (2,1), LanguagePrimitives.PhysicalHash (1,2)) ||> notEqual

    testCase "LanguagePrimitives.GenericComparison works" <| fun () ->
        LanguagePrimitives.GenericComparison 111 111 |> equal 0
        LanguagePrimitives.GenericComparison 222 333 |> equal -1
        LanguagePrimitives.GenericComparison 333 222 |> equal 1
        LanguagePrimitives.GenericComparison "1" "1" |> equal 0
        LanguagePrimitives.GenericComparison "2" "3" |> equal -1
        LanguagePrimitives.GenericComparison "3" "2" |> equal 1
        LanguagePrimitives.GenericComparison [1] [1] |> equal 0
        LanguagePrimitives.GenericComparison [2] [3] |> equal -1
        LanguagePrimitives.GenericComparison [3] [2] |> equal 1

    testCase "LanguagePrimitives.GenericEquality works" <| fun () ->
        LanguagePrimitives.GenericEquality 111 111 |> equal true
        LanguagePrimitives.GenericEquality 222 333 |> equal false
        LanguagePrimitives.GenericEquality "1" "1" |> equal true
        LanguagePrimitives.GenericEquality "2" "3" |> equal false
        LanguagePrimitives.GenericEquality [1] [1] |> equal true
        LanguagePrimitives.GenericEquality [2] [3] |> equal false
        // Use mutable values to prevent inlining
        let mutable ones = 111
        let mutable twos = 222
        let mutable threes = 333
        let mutable oneStr = "1"
        let mutable twoStr = "2"
        let mutable threeStr = "3"
        LanguagePrimitives.GenericEquality ones ones |> equal true
        LanguagePrimitives.GenericEquality twos threes |> equal false
        LanguagePrimitives.GenericEquality oneStr oneStr |> equal true
        LanguagePrimitives.GenericEquality twoStr threeStr |> equal false

    testCase "LanguagePrimitives.PhysicalEquality works" <| fun () ->
        LanguagePrimitives.PhysicalEquality "1" "1" |> equal true
        LanguagePrimitives.PhysicalEquality "2" "3" |> equal false
        LanguagePrimitives.PhysicalEquality [1] [1] |> equal false
        LanguagePrimitives.PhysicalEquality [2] [3] |> equal false
        // Use mutable values to prevent inlining
        let mutable oneStr = "1"
        let mutable twoStr = "2"
        let mutable threeStr = "3"
        LanguagePrimitives.PhysicalEquality oneStr oneStr |> equal true
        LanguagePrimitives.PhysicalEquality twoStr threeStr |> equal false

    testCase "LanguagePrimitives.SByteWithMeasure works" <| fun () ->
        let distance: sbyte<m> = LanguagePrimitives.SByteWithMeasure 1y
        distance |> equal 1y<m>

    testCase "LanguagePrimitives.Int16WithMeasure works" <| fun () ->
        let distance: int16<m> = LanguagePrimitives.Int16WithMeasure 1s
        distance |> equal 1s<m>

    testCase "LanguagePrimitives.Int32WithMeasure works" <| fun () ->
        let distance: int<m> = LanguagePrimitives.Int32WithMeasure 1
        distance |> equal 1<m>

    testCase "LanguagePrimitives.Int64WithMeasure works" <| fun () ->
        let distance: int64<m> = LanguagePrimitives.Int64WithMeasure 1L
        distance |> equal 1L<m>

    testCase "LanguagePrimitives.Float32WithMeasure works" <| fun () ->
        let distance: float32<m> = LanguagePrimitives.Float32WithMeasure 1.0f
        distance |> equal 1.0f<m>

    testCase "LanguagePrimitives.FloatWithMeasure works" <| fun () ->
        let distance: float<m> = LanguagePrimitives.FloatWithMeasure 1.0
        distance |> equal 1.0<m>

    testCase "LanguagePrimitives.DecimalWithMeasure works" <| fun () ->
        let distance: decimal<m> = LanguagePrimitives.DecimalWithMeasure 1.0m
        distance |> equal 1.0m<m>

    testCase "EqualityComparer.Create works" <| fun () ->
        let cmp = EqualityComparer<'T>.Create((<>), hash)
        cmp.Equals(1, 1) |> equal false
        cmp.Equals(1, 2) |> equal true

    testCase "EqualityComparer.Equals works" <| fun () ->
        genericEquals 1 1 |> equal true
        genericEquals 1 2 |> equal false
        genericEquals "1" "1" |> equal true
        genericEquals "1" "2" |> equal false

    testCase "EqualityComparer.GetHashCode works" <| fun () ->
        genericHash 1 |> equal ((1).GetHashCode())
        genericHash "1" |> equal ("1".GetHashCode())

    testCase "Comparer.Compare works" <| fun () ->
        genericCompare 1 1 |> equal 0
        genericCompare 1 2 |> equal -1
        genericCompare 2 1 |> equal 1

    testCase "Comparer.Create works" <| fun () ->
        let cmp = Comparer<'T>.Create(fun x y -> -(compare x y))
        cmp.Compare(1, 1) |> equal 0
        cmp.Compare(1, 2) |> equal 1
        cmp.Compare(2, 1) |> equal -1
    testCase "Records and unions of different types with the same shape are not equal" <| fun () ->
        let ra: ShapeRecordA = { sx = 1; sy = "a" }
        let rb: ShapeRecordB = { sx = 1; sy = "a" }
        (box ra).Equals(box rb) |> equal false
        (box ra).Equals(box { ra with sy = "a" }) |> equal true
        structuralEquals (box ra) (box rb) |> equal false
        structuralEquals (box ra) (box { ra with sy = "a" }) |> equal true
        (box (ShapeCaseA(1, "a"))).Equals(box (ShapeCaseA(1, "a"))) |> equal true
        structuralEquals (box (ShapeCaseA(1, "a"))) (box (ShapeCaseB(1, "a"))) |> equal false
        structuralEquals (box (ShapeCaseA(1, "a"))) (box (ShapeCaseA(1, "a"))) |> equal true

    testCase "Record with a field named constructor supports equality and comparison" <| fun () ->
        let r1 = { constructor = 1; name = "a" }
        let r2 = { constructor = 1; name = "a" }
        let r3 = { constructor = 2; name = "a" }
        equal true (r1 = r2)
        equal false (r1 = r3)
        equal 0 (compare r1 r2)
        equal -1 (compare r1 r3)
        equal 1 (compare r3 r1)
        equal (hash r1) (hash r2)

    testCase "Record comparison follows the field declaration order" <| fun () ->
        compare { zz = 1; aa = 2; mm = "b" } { zz = 2; aa = 1; mm = "a" } |> equal -1
        compare { zz = 2; aa = 1; mm = "a" } { zz = 1; aa = 2; mm = "b" } |> equal 1
        compare { zz = 1; aa = 2; mm = "a" } { zz = 1; aa = 1; mm = "b" } |> equal 1
        compare { zz = 1; aa = 1; mm = "a" } { zz = 1; aa = 1; mm = "b" } |> equal -1
        compare { zz = 1; aa = 1; mm = "a" } { zz = 1; aa = 1; mm = "a" } |> equal 0
        equal false ({ zz = 1; aa = 1; mm = "a" } = { zz = 1; aa = 1; mm = "b" })

    testCase "Equality of NaN inside structural values works" <| fun () ->
        equal false ({ f = nan; s = "a" } = { f = nan; s = "a" })
        equal false (FloatCase nan = FloatCase nan)
        equal false ((nan, 1) = (nan, 1))
        equal false ([| nan |] = [| nan |])
        equal false ([| box nan |] = [| box nan |])
        equal false (Some nan = Some nan)
        equal false (structuralEquals nan nan)
        equal false (structuralEquals (1, nan) (1, nan))

    testCase "Comparison of NaN inside structural values works" <| fun () ->
        compare { f = nan; s = "a" } { f = nan; s = "a" } |> equal 0
        compare { f = nan; s = "a" } { f = 1.; s = "a" } |> equal -1
        compare { f = 1.; s = "a" } { f = nan; s = "a" } |> equal 1
        compare (FloatCase nan) (FloatCase nan) |> equal 0
        compare (FloatCase nan) (FloatCase 1.) |> equal -1
        compare (FloatCase 1.) (FloatCase nan) |> equal 1
        compare (1, nan) (1, nan) |> equal 0
        compare (1, nan) (1, 2.) |> equal -1
        compare (1, 2.) (1, nan) |> equal 1
        compare [| nan |] [| nan |] |> equal 0
        compare [| nan |] [| 1. |] |> equal -1
        structuralCompare nan nan |> equal 0
        structuralCompare nan 1. |> equal -1
        structuralCompare 1. nan |> equal 1

    testCase "Negative zero equals zero inside structural values" <| fun () ->
        equal true ({ f = -0.0; s = "a" } = { f = 0.0; s = "a" })
        compare { f = -0.0; s = "a" } { f = 0.0; s = "a" } |> equal 0
        equal true (FloatCase -0.0 = FloatCase 0.0)
        compare (FloatCase -0.0) (FloatCase 0.0) |> equal 0
        equal true ((-0.0, 1) = (0.0, 1))
        compare (-0.0, 1) (0.0, 1) |> equal 0
        equal true ([| -0.0 |] = [| 0.0 |])
        structuralEquals -0.0 0.0 |> equal true
        structuralCompare -0.0 0.0 |> equal 0

    testCase "Structural equality of primitives works in generic code" <| fun () ->
        structuralEquals 1 2 |> equal false
        structuralEquals 1 1 |> equal true
        structuralEquals "a" "b" |> equal false
        structuralEquals "a" ("a" + "") |> equal true
        structuralEquals 'a' 'b' |> equal false
        structuralEquals true false |> equal false
        structuralEquals 1L 2L |> equal false
        structuralEquals 1L 1L |> equal true
        structuralEquals 1UL UInt64.MaxValue |> equal false
        structuralEquals 1I 2I |> equal false
        structuralEquals 12345678901234567890I 12345678901234567890I |> equal true
        structuralEquals 1.5M 2.5M |> equal false
        structuralEquals 3.5M 3.50M |> equal true
        structuralEquals 1.5 2.5 |> equal false
        structuralEquals (null: string) "a" |> equal false
        structuralEquals "a" null |> equal false
        structuralEquals (null: string) null |> equal true
        structuralEquals (box 1) (box 1L) |> equal false
        structuralEquals (box "1") (box 1) |> equal false
        structuralEquals (box 1) (box "1") |> equal false
        structuralEquals (box 1) (box [| 1 |]) |> equal false
        structuralEquals () () |> equal true
        structuralEquals (Some 1) None |> equal false
        structuralEquals None (Some 1) |> equal false
        structuralEquals (Some(None: int option)) None |> equal false
        structuralEquals (1, 3.5M, 2L, "a") (1, 3.50M, 2L, "a") |> equal true
        structuralEquals (1, 3.5M, 2L, "a") (1, 3.5M, 3L, "a") |> equal false

    testCase "Structural comparison of primitives works in generic code" <| fun () ->
        structuralCompare 1 2 |> equal -1
        structuralCompare 2 1 |> equal 1
        structuralCompare "a" "B" |> sign |> equal 1
        structuralCompare "B" "a" |> sign |> equal -1
        structuralCompare "ab" "a" |> sign |> equal 1
        structuralCompare "a" ("a" + "") |> equal 0
        structuralCompare (null: string) "a" |> sign |> equal -1
        structuralCompare "a" null |> sign |> equal 1
        structuralCompare 'a' 'b' |> sign |> equal -1
        structuralCompare 'b' 'a' |> sign |> equal 1
        structuralCompare true false |> equal 1
        structuralCompare false true |> equal -1
        structuralCompare 3L 5L |> equal -1
        structuralCompare UInt64.MaxValue 1UL |> equal 1
        structuralCompare 3I 5I |> equal -1
        structuralCompare 3.5M 3.50M |> equal 0
        structuralCompare 2M 3.5M |> equal -1
        structuralCompare -1y 1y |> sign |> equal -1
        structuralCompare 1uy 255uy |> sign |> equal -1
        structuralCompare infinity nan |> equal 1
        structuralCompare None (Some 1) |> equal -1
        structuralCompare (Some 1) None |> equal 1
        structuralCompare (Some(None: int option)) None |> equal 1
        structuralCompare () () |> equal 0
        structuralCompare ("a", 1) ("B", 1) |> sign |> equal 1
        structuralCompare (1, 3.5M, 2L) (1, 3.50M, 3L) |> equal -1
        structuralCompare [| 1; 2; 3 |] [| 5 |] |> equal 1
        structuralCompare [| 5 |] [| 1; 2; 3 |] |> equal -1
        structuralCompare [| 1uy; 2uy |] [| 1uy; 3uy |] |> sign |> equal -1

    testCase "Custom and reference equality are used inside tuples and arrays" <| fun () ->
        equal true ((String "A", 1) = (String "AA", 1))
        equal false ((String "A", 1) = (String "A", 1))
        equal true ([| String "A" |] = [| String "AA" |])
        compare (String "A", 1) (String "AA", 1) |> equal 0
        compare [| String "A" |] [| String "AA" |] |> equal 0
        let r1 = { a2 = 1; b2 = 2 }
        let r2 = { a2 = 1; b2 = 2 }
        equal true ((r1, 1) = (r1, 1))
        equal false ((r1, 1) = (r2, 1))
        equal true ([| r1 |] = [| r1 |])
        equal false ([| r1 |] = [| r2 |])
        equal true (Some r1 = Some r1)
        equal false (Some r1 = Some r2)

    testCase "Dates inside structural values are compared by value" <| fun () ->
        let d1 = DateTime(2020, 1, 2, 3, 4, 5, DateTimeKind.Utc)
        let d2 = DateTime(2020, 1, 2, 3, 4, 5, DateTimeKind.Utc)
        let o1 = DateTimeOffset(2020, 1, 2, 3, 0, 0, TimeSpan.FromHours 1.)
        let o2 = DateTimeOffset(2020, 1, 2, 2, 0, 0, TimeSpan.Zero)
        equal true ((d1, 1) = (d2, 1))
        equal false ((d1, 1) = (d2.AddSeconds 1., 1))
        compare (d1, 1) (d2, 1) |> equal 0
        compare (d1, 1) (d2.AddSeconds 1., 1) |> equal -1
        equal true ((o1, 1) = (o2, 1))
        compare (o1, 1) (o2, 1) |> equal 0
        compare (o1, 1) (o2.AddSeconds 1., 1) |> equal -1
        equal true ([| o1 |] = [| o2 |])
        equal true ({ date = d1; offset = o1 } = { date = d2; offset = o2 })
        equal false ({ date = d1; offset = o1 } = { date = d2; offset = o2.AddSeconds 1. })
        compare { date = d1; offset = o1 } { date = d2; offset = o2 } |> equal 0
        compare { date = d1.AddSeconds 1.; offset = o1 } { date = d2; offset = o2 } |> equal 1
        structuralEquals d1 d2 |> equal true
        structuralCompare o1 (o2.AddSeconds 1.) |> equal -1

    testCase "Exception equality works with several fields" <| fun () ->
        equal true (Ex2(1, "a") = Ex2(1, "a"))
        equal false (Ex2(1, "a") = Ex2(1, "b"))
        equal false (Ex2(2, "a") = Ex2(1, "a"))
        structuralEquals (box (Ex2(1, "a"))) (box (Ex 1)) |> equal false

    testCase "Records compare every primitive field" <| fun () ->
        let make () =
            { pb = false; pc = 'b'; ps = "b"; pi = 1; pu = 1uy; pl = 1L; pd = 1M; pg = 1I; pf = 1.f; pm = 1.<m>; pe = DayOfWeek.Monday }
        let r = make ()
        let greater =
            [ { r with pb = true }
              { r with pc = 'c' }
              { r with ps = "c" }
              { r with pi = 2 }
              { r with pu = 200uy }
              { r with pl = 9007199254740993L }
              { r with pd = 1.5M }
              { r with pg = 2I }
              { r with pf = 1.5f }
              { r with pm = 1.5<m> }
              { r with pe = DayOfWeek.Friday } ]
        equal true (r = make ())
        compare r (make ()) |> equal 0
        hash r |> equal (hash (make ()))
        genericEquals r (make ()) |> equal true
        genericCompare r (make ()) |> equal 0
        genericHash r |> equal (genericHash (make ()))
        for g in greater do
            equal false (r = g)
            equal true (r <> g)
            equal true (g = g)
            compare r g |> equal -1
            compare g r |> equal 1
            equal true (r < g)
            structuralEquals r g |> equal false
            structuralCompare g r |> equal 1
        equal false ({ r with pl = 9007199254740992L } = { r with pl = 9007199254740993L })
        compare { r with pb = true; pc = 'a' } { r with pc = 'c' } |> equal 1
        compare { r with pi = 2; pu = 0uy } { r with pu = 5uy } |> equal 1

    testCase "Unions compare the tag first and then the fields of the case" <| fun () ->
        let ordered =
            [ PNone
              PInt 1
              PInt 2
              PPair("a", 2.)
              PPair("b", 1.)
              PPair("b", 2.)
              PLong(1L, 2M)
              PLong(2L, 1M)
              PLong(2L, 1.5M)
              PBool(false, 'b')
              PBool(true, 'a')
              PBool(true, 'b')
              PRef({ a = 1; b = 2 }, None)
              PRef({ a = 1; b = 2 }, Some 1)
              PRef({ a = 1; b = 3 }, None)
              PNone2
              PInt2 1
              PInt2 2 ]
        let copy =
            [ PNone
              PInt 1
              PInt 2
              PPair("a", 2.)
              PPair("b", 1.)
              PPair("b", 2.)
              PLong(1L, 2M)
              PLong(2L, 1M)
              PLong(2L, 1.5M)
              PBool(false, 'b')
              PBool(true, 'a')
              PBool(true, 'b')
              PRef({ a = 1; b = 2 }, None)
              PRef({ a = 1; b = 2 }, Some 1)
              PRef({ a = 1; b = 3 }, None)
              PNone2
              PInt2 1
              PInt2 2 ]
        for i, a in List.indexed ordered do
            for j, b in List.indexed copy do
                equal (i = j) (a = b)
                compare a b |> sign |> equal (compare i j)
                structuralEquals a b |> equal (i = j)
                structuralCompare a b |> sign |> equal (compare i j)
                genericEquals a b |> equal (i = j)
                if i = j then
                    hash a |> equal (hash b)
                    genericHash a |> equal (genericHash b)
        List.sort (List.rev ordered) |> equal ordered
        structuralEquals (box (PInt 1)) (box (PInt2 1)) |> equal false
        structuralEquals (box (PInt 1)) (box 1) |> equal false

    testCase "Null strings inside records and unions support equality, comparison and hashing" <| fun () ->
        let r1: ShapeRecordA = { sx = 1; sy = null }
        let r2: ShapeRecordA = { sx = 1; sy = null }
        let r3: ShapeRecordA = { sx = 1; sy = "a" }
        equal true (r1 = r2)
        equal false (r1 = r3)
        equal false (r3 = r1)
        compare r1 r2 |> equal 0
        compare r1 r3 |> equal -1
        compare r3 r1 |> equal 1
        hash r1 |> equal (hash r2)
        equal true (PPair(null, 1.) = PPair(null, 1.))
        equal false (PPair(null, 1.) = PPair("a", 1.))
        compare (PPair(null, 1.)) (PPair(null, 1.)) |> equal 0
        compare (PPair(null, 1.)) (PPair("a", 1.)) |> equal -1
        compare (PPair("a", 1.)) (PPair(null, 1.)) |> equal 1
        hash (PPair(null, 1.)) |> equal (hash (PPair(null, 1.)))

    testCase "Hash of records and unions is consistent with equality" <| fun () ->
        hash { f = -0.0; s = "a" } |> equal (hash { f = 0.0; s = "a" })
        hash (FloatCase -0.0) |> equal (hash (FloatCase 0.0))
        hash (OtherCase("a", 1)) |> equal (hash (OtherCase("a", 1)))
        hash { a = 1; b = 2 } |> equal (hash { a = 1; b = 2 })
        hash { a = 1; b = 2 } = hash { a = 2; b = 1 } |> equal false
        hash (A 1) = hash (B 1) |> equal false
        hash (PInt 1) = hash (PInt 2) |> equal false
        hash (PPair("a", 1.)) = hash (PPair("b", 1.)) |> equal false
        let d = Dictionary<PrimUnion, int>()
        d.[PInt 1] <- 1
        d.[PPair("a", 1.)] <- 2
        d.[PNone] <- 3
        d.[PInt 1] <- 4
        d.Count |> equal 3
        d.[PInt 1] |> equal 4
        d.[PPair("a", 1.)] |> equal 2
        d.ContainsKey(PInt2 1) |> equal false
        let h = HashSet<FloatRecord>()
        h.Add { f = 1.; s = "a" } |> equal true
        h.Add { f = 1.; s = "a" } |> equal false
        h.Add { f = 1.; s = "b" } |> equal true
        h.Contains { f = 1.; s = "b" } |> equal true
        Set.ofList [ PInt 2; PNone; PInt 1; PInt 2 ] |> Set.toList |> equal [ PNone; PInt 1; PInt 2 ]
        Map.ofList [ { f = 2.; s = "a" }, 1; { f = 1.; s = "b" }, 2 ] |> Map.find { f = 1.; s = "b" } |> equal 2

    testCase "Generic records and unions support equality, comparison and hashing" <| fun () ->
        equal true ({ g = "a"; n = 1 } = { g = "a"; n = 1 })
        equal false ({ g = "a"; n = 1 } = { g = "b"; n = 1 })
        equal false ({ g = 1; n = 1 } = { g = 1; n = 2 })
        equal false ({ g = nan; n = 1 } = { g = nan; n = 1 })
        equal true ({ g = [ 1; 2 ]; n = 1 } = { g = [ 1; 2 ]; n = 1 })
        equal true ({ g = [| 1; 2 |]; n = 1 } = { g = [| 1; 2 |]; n = 1 })
        equal true ({ g = Some(1, "a"); n = 1 } = { g = Some(1, "a"); n = 1 })
        compare { g = "a"; n = 2 } { g = "b"; n = 1 } |> equal -1
        compare { g = nan; n = 1 } { g = nan; n = 1 } |> equal 0
        compare { g = (1, "b"); n = 1 } { g = (1, "a"); n = 1 } |> equal 1
        compare { g = { a = 1; b = 2 }; n = 1 } { g = { a = 1; b = 3 }; n = 0 } |> equal -1
        hash { g = [| 1; 2 |]; n = 1 } |> equal (hash { g = [| 1; 2 |]; n = 1 })
        hash { g = "a"; n = 1 } |> equal (hash { g = "a"; n = 1 })
        let t1 = GNode(GLeaf "a", GNode(GTagged(1, "b"), GLeaf "c"))
        let t2 = GNode(GLeaf "a", GNode(GTagged(1, "b"), GLeaf "c"))
        let t3 = GNode(GLeaf "a", GNode(GTagged(2, "b"), GLeaf "c"))
        equal true (t1 = t2)
        equal false (t1 = t3)
        compare t1 t2 |> equal 0
        compare t1 t3 |> equal -1
        compare t3 t1 |> equal 1
        hash t1 |> equal (hash t2)
        equal false (GLeaf nan = GLeaf nan)
        compare (GLeaf nan) (GLeaf 1.) |> equal -1
        compare (GTagged(1, 2.)) (GTagged(1, nan)) |> equal 1
        structuralCompare (GLeaf 5) (GTagged(1, 1)) |> sign |> equal -1

    testCase "Records with a type or field name that needs care in generated equality members work" <| fun () ->
        let o1: other = { other = 1; x = "a" }
        let o2: other = { other = 1; x = "a" }
        let o3: other = { other = 1; x = "b" }
        equal true (o1 = o2)
        equal false (o1 = o3)
        compare o1 o3 |> equal -1
        compare o3 o1 |> equal 1
        structuralEquals (box o1) (box { a = 1; b = 2 }) |> equal false
        hash o1 |> equal (hash o2)
        let s1 = { ``my field`` = 1; ``other-field`` = "a" }
        equal true (s1 = { ``my field`` = 1; ``other-field`` = "a" })
        equal false (s1 = { ``my field`` = 2; ``other-field`` = "a" })
        compare s1 { ``my field`` = 1; ``other-field`` = "b" } |> equal -1
        hash s1 |> equal (hash { ``my field`` = 1; ``other-field`` = "a" })

    testCase "Records compare every field of a non primitive type" <| fun () ->
        let make () =
            { arr = [| 1; 2 |]
              tup = (1, "a")
              lst = [ "a"; "b" ]
              opt = Some 1.
              inner = { a = 1; b = 2 }
              un = A 1
              date = DateTime(2020, 1, 2, 3, 4, 5, DateTimeKind.Utc)
              map = Map [ "a", 1 ] }
        let r = make ()
        let greater =
            [ { r with arr = [| 1; 3 |] }
              { r with tup = (1, "b") }
              { r with lst = [ "a"; "c" ] }
              { r with opt = Some 2. }
              { r with inner = { a = 1; b = 3 } }
              { r with un = B 0 }
              { r with date = r.date.AddSeconds 1. }
              { r with map = Map [ "a", 2 ] } ]
        equal true (r = make ())
        compare r (make ()) |> equal 0
        hash r |> equal (hash (make ()))
        for g in greater do
            equal false (r = g)
            compare r g |> sign |> equal -1
            compare g r |> sign |> equal 1
            structuralEquals r g |> equal false
        equal false ({ r with opt = None } = r)
        compare { r with opt = None } r |> equal -1
        equal false ({ r with opt = Some nan } = { r with opt = Some nan })

    testCase "Records with a field that has no comparison support equality and hashing" <| fun () ->
        let c = MyClass(1)
        equal true ({ cf = c; ck = 1 } = { cf = c; ck = 1 })
        equal false ({ cf = c; ck = 1 } = { cf = MyClass(1); ck = 1 })
        equal false ({ cf = c; ck = 1 } = { cf = c; ck = 2 })
        hash { cf = c; ck = 1 } |> equal (hash { cf = c; ck = 1 })

    testCase "Struct records and unions support equality, comparison and hashing" <| fun () ->
        equal true ({ sa = 1; sb = "a" } = { sa = 1; sb = "a" })
        equal false ({ sa = 1; sb = "a" } = { sa = 1; sb = "b" })
        compare { sa = 1; sb = "b" } { sa = 2; sb = "a" } |> equal -1
        hash { sa = 1; sb = "a" } |> equal (hash { sa = 1; sb = "a" })
        equal true (SU1 1 = SU1 1)
        equal false (SU1 1 = SU1 2)
        equal false (SU2 "a" = SU2 "b")
        structuralCompare (SU1 5) (SU2 "a") |> sign |> equal -1
        compare (SU2 "b") (SU2 "a") |> equal 1
        hash (SU2 "a") |> equal (hash (SU2 "a"))

    testCase "Custom equality and comparison of records and unions are kept" <| fun () ->
        equal true ({ fz = 1; fs = "a" } = { fz = 3; fs = "b" })
        equal false ({ fz = 1; fs = "a" } = { fz = 4; fs = "a" })
        hash { fz = 1; fs = "a" } |> equal 7
        equal true ({ rv = 1; rs = "a" } = { rv = 1; rs = "b" })
        equal false ({ rv = 1; rs = "a" } = { rv = 2; rs = "a" })
        compare { rv = 1; rs = "a" } { rv = 2; rs = "a" } |> equal 1
        compare { rv = 1; rs = "a" } { rv = 1; rs = "b" } |> equal 0
        hash { rv = 5; rs = "a" } |> equal 5
        List.sort [ { rv = 1; rs = "a" }; { rv = 3; rs = "a" }; { rv = 2; rs = "a" } ]
        |> List.map (fun r -> r.rv)
        |> equal [ 3; 2; 1 ]
        equal true (Rev(1, "a") = Rev(1, "a"))
        equal false (Rev(1, "a") = Rev(1, "b"))
        compare (Rev(1, "a")) (Rev(2, "a")) |> equal 1
        compare (Rev(1, "a")) (Rev(1, "b")) |> equal 0
        hash (Rev(1, "a")) |> equal (hash (Rev(1, "a")))
        equal true ({ nc = 1; ns = "a" } = { nc = 1; ns = "a" })
        equal false ({ nc = 1; ns = "a" } = { nc = 1; ns = "b" })
        hash { nc = 1; ns = "a" } |> equal (hash { nc = 1; ns = "a" })
        equal true (NoCmpCase(1, "a") = NoCmpCase(1, "a"))
        equal false (NoCmpCase(1, "a") = NoCmpCase(2, "a"))
        hash (NoCmpCase(1, "a")) |> equal (hash (NoCmpCase(1, "a")))

    testCase "Records with a char field that holds a default value support hashing and comparison" <| fun () ->
        let chars = [ DefaultHolder<char>().Value; defaultOf<char> (); (zeroCreate<char> 1).[0] ]
        for c in chars do
            let r = { dch = c; dn = 1 }
            hash r |> equal (hash { dch = c; dn = 1 })
            equal true (r = { dch = c; dn = 1 })
            compare r { dch = 'a'; dn = 1 } |> equal -1
            compare { dch = 'a'; dn = 1 } r |> equal 1
            HashSet<CharFieldRecord>([ r; { dch = c; dn = 1 } ]).Count |> equal 1
            List.distinct [ r; { dch = 'a'; dn = 1 }; { dch = c; dn = 1 } ] |> List.length |> equal 2
            let d = Dictionary<CharFieldRecord, int>()
            d.[r] <- 1
            d.ContainsKey { dch = c; dn = 1 } |> equal true
            List.sort [ { dch = 'a'; dn = 1 }; r ]
            |> List.map (fun x -> x.dch = 'a')
            |> equal [ false; true ]

    testCase "Records with a string field treat a missing environment variable as null" <| fun () ->
        let missing = Environment.GetEnvironmentVariable "__FABLE_NON_EXISTENT_VAR__"
        let r = { dst = missing; dm = 1 }
        let n = { dst = null; dm = 1 }
        equal true (r = n)
        equal true (n = r)
        r.Equals n |> equal true
        compare r n |> equal 0
        compare n r |> equal 0
        compare r { dst = "a"; dm = 1 } |> equal -1
        hash r |> equal (hash n)
        let d = Dictionary<StringFieldRecord, int>()
        d.[n] <- 1
        d.ContainsKey r |> equal true
        List.distinct [ n; r ] |> List.length |> equal 1
        HashSet<StringFieldRecord>([ n; r ]).Count |> equal 1

#if FABLE_COMPILER
    testCase "Records treat undefined and null as equal in bool and number fields" <| fun () ->
        let missing: obj = box (Environment.GetEnvironmentVariable "__FABLE_NON_EXISTENT_VAR__")
        let r = { dbo = unbox missing; dfl = unbox missing }
        let n = { dbo = unbox null; dfl = unbox null }
        equal true (r = n)
        equal true (n = r)
        compare r n |> equal 0
        hash r |> equal (hash n)
        List.distinct [ n; r ] |> List.length |> equal 1
#endif

    testCase "Hash of a record reads the fields before the hash of a field can change them" <| fun () ->
        let target = ref Unchecked.defaultof<MutableFieldRecord>
        let hook = HashHook(fun () -> target.Value.mc <- target.Value.mc + 1)
        target.Value <- { ma = 1; mh = hook; mc = 1 }
        let h = hash target.Value
        target.Value.mc |> equal 2
        h |> equal (hash { ma = 1; mh = HashHook(ignore); mc = 1 })

#if FABLE_COMPILER
    testCase "Hash of a record with a mutable field ignores a property that JS code adds" <| fun () ->
        let hook = HashHook(ignore)
        let r1 = { ma = 1; mh = hook; mc = 1 }
        let r2 = { ma = 1; mh = hook; mc = 1 }
        hash r1 |> equal (baseUnionHash r1)
        setJsProperty r2 "extra" 1
        equal true (r1 = r2)
        hash r1 |> equal (hash r2)
        HashSet<MutableFieldRecord>([ r1; r2 ]).Count |> equal 1
#endif

    testCase "Records with number-like field names compare the fields in declaration order" <| fun () ->
        compare { ``10`` = 1; ``9`` = 2 } { ``10`` = 2; ``9`` = 1 } |> equal -1
        compare { ``10`` = 2; ``9`` = 1 } { ``10`` = 1; ``9`` = 2 } |> equal 1
        compare { ``10`` = 1; ``9`` = 1 } { ``10`` = 1; ``9`` = 2 } |> equal -1
        equal true ({ ``10`` = 1; ``9`` = 2 } = { ``10`` = 1; ``9`` = 2 })
        equal false ({ ``10`` = 1; ``9`` = 2 } = { ``10`` = 2; ``9`` = 1 })
        hash { ``10`` = 1; ``9`` = 2 } |> equal (hash { ``10`` = 1; ``9`` = 2 })
        List.sort [ { ``10`` = 2; ``9`` = 1 }; { ``10`` = 1; ``9`` = 2 } ]
        |> List.map (fun r -> r.``10``)
        |> equal [ 1; 2 ]

    testCase "CompareTo and Equals of a record accept null" <| fun () ->
        let r: ShapeRecordA = { sx = 1; sy = "a" }
        (r :> System.IComparable).CompareTo(null) |> equal 1
        r.Equals(null) |> equal false

    testCase "CompareTo and Equals of a union accept null" <| fun () ->
        let u = PPair("a", 1.)
        (u :> System.IComparable).CompareTo(null) |> equal 1
        u.Equals(null) |> equal false
        (ShapeCaseA(1, "a") :> System.IComparable).CompareTo(null) |> equal 1
        (ShapeCaseA(1, "a")).Equals(null) |> equal false

    testCase "Unions with a field that holds a default value support equality and comparison" <| fun () ->
        let c = defaultOf<char> ()
        equal true (PBool(true, c) = PBool(true, c))
        compare (PBool(true, c)) (PBool(true, 'a')) |> equal -1
        compare (PBool(true, 'a')) (PBool(true, c)) |> equal 1
        hash (PBool(true, c)) |> equal (hash (PBool(true, c)))
        let i = defaultOf<int> ()
        equal true (PInt i = PInt i)
        compare (PInt i) (PInt 0) |> equal -(compare (PInt 0) (PInt i))
        compare (PInt i) (PInt 5) |> equal -1
        compare (PInt 5) (PInt i) |> equal 1
        let missing = Environment.GetEnvironmentVariable "__FABLE_NON_EXISTENT_VAR__"
        equal true (PPair(missing, 1.) = PPair(null, 1.))
        equal true (PPair(null, 1.) = PPair(missing, 1.))
        compare (PPair(missing, 1.)) (PPair(null, 1.)) |> equal 0
        compare (PPair(missing, 1.)) (PPair("a", 1.)) |> equal -1
        hash (PPair(missing, 1.)) |> equal (hash (PPair(null, 1.)))

// The TypeScript output of the default value of a struct union has type errors.
#if !FABLE_COMPILER_TYPESCRIPT
    testCase "Default values of a struct union support equality, comparison and hashing" <| fun () ->
        let d1 = Unchecked.defaultof<StructUnion>
        let d2 = (Array.zeroCreate<StructUnion> 1).[0]
        equal true (d1 = d2)
        compare d1 d2 |> equal 0
        hash d1 |> equal (hash d2)
        equal true ([| d1 |] = [| d2 |])
        List.distinct [ d1; d2; SU1 1 ] |> List.length |> equal 2
        let _, o1 = Dictionary<int, StructUnion>().TryGetValue 1
        equal true (o1 = d1)
        compare o1 d1 |> equal 0
        let r1 = Unchecked.defaultof<Result<int, string>>
        let r2 = Unchecked.defaultof<Result<int, string>>
        equal true (r1 = r2)
        compare r1 r2 |> equal 0
        hash r1 |> equal (hash r2)
#endif

    testCase "Multi-case unions of different types with the same shape are not equal" <| fun () ->
        structuralEquals (box (ShapeMultiA1(1, "a"))) (box (ShapeMultiB1(1, "a"))) |> equal false
        structuralEquals (box (ShapeMultiA2 1)) (box (ShapeMultiB2 1)) |> equal false
        structuralEquals (box (ShapeMultiA1(1, "a"))) (box (ShapeMultiA1(1, "a"))) |> equal true

#if FABLE_COMPILER
    testCase "CompareTo of unions of different types with the same shape returns -1" <| fun () ->
        (ShapeMultiA1(1, "a") :> IComparable).CompareTo(box (ShapeMultiB1(1, "a"))) |> equal -1
        (ShapeMultiB1(1, "a") :> IComparable).CompareTo(box (ShapeMultiA1(1, "a"))) |> equal -1
        (ShapeCaseA(1, "a") :> IComparable).CompareTo(box (ShapeCaseB(1, "a"))) |> equal -1
        (ShapeCaseB(1, "a") :> IComparable).CompareTo(box (ShapeCaseA(1, "a"))) |> equal -1

    testCase "Equals of a union called from JS accepts null" <| fun () ->
        let isEqualToNull (u: obj) : bool = u?Equals(null)
        isEqualToNull (PPair("a", 1.)) |> equal false
        isEqualToNull PNone |> equal false
        isEqualToNull (ShapeMultiA2 1) |> equal false
        isEqualToNull (ShapeCaseA(1, "a")) |> equal false

    testCase "Hash of a union is the hash of the base Union class" <| fun () ->
        let values: obj list =
            [ PNone
              PInt 5
              PPair("a", 1.5)
              PPair(null, 1.)
              PLong(5L, 1.5M)
              PBool(true, 'a')
              PRef(({ a = 1; b = 2 }: RTest), Some 2)
              PNone2
              PInt2 5
              ShapeCaseA(1, "a")
              ShapeMultiA2 1
              SU1 3
              SU2 "a"
              GNode(GLeaf "a", GTagged(1, "b"))
              FloatCase 1.5 ]

        for value in values do
            hash value |> equal (baseUnionHash value)
#endif

  ]
