module Fable.Tests.RecordTests

open Fable.Tests.Util
open Fable.Tests.UnionTypes
open Util.Testing

type Person = { Name: string; Age: int }
type Point = { X: float; Y: float }
type Nested = { Label: string; Location: Point }

type RecursiveRecord =
    { things : RecursiveRecord list }

type JSKiller =
   { ``for`` : float; ``class`` : float }

// Record with Erlang reserved words as field names
type ErlangKeywordRecord =
    { Receive: string; Case: int; Fun: bool }

type SpecialCharacterRecord =
    { ``s p a c e``: float
      ``s*y*m*b*o*l``: float }

type MutatingRecord =
    { uniqueA: int; uniqueB: int }

type CarInterior = { Seats: int }
type Car = { Interior: CarInterior }

type RecordA =
    { OptionalField : string option }

type CasingRecord =
    { firstName: string; FirstName: string }

type PersonWithMethods =
    { name: string; mutable luckyNumber: int }
    member x.LuckyDay = x.luckyNumber % 30
    member x.SignDoc str = str + " by " + x.name

type RecordWithProperty =
    { items: string list }
    member this.fullName = String.concat " - " this.items

type IntegrityRecord =
    { Level: string }

    override this.ToString() = this.Level

[<Struct>]
type StructRecordCopied = { T: float; S: string }

[<Struct>]
type StructRecordWithMutableField = { mutable MutableN: int; FixedN: int }

[<Struct>]
type StructRecordOrdered = { OrdA: int; OrdB: int; OrdC: int }

type ByRefClassRecord = { BcP: int; BcQ: int }

type ByRefClass =
    val mutable BkF: int
    val BkV: int
    new() = { BkF = 0; BkV = 3 }

let sumStructRecordByRef (r: byref<StructRecordOrdered>) = r.OrdA + r.OrdC

let copyStructRecordByRef (r: byref<StructRecordOrdered>) = { r with OrdB = 99 }

let sumClassRecordByRef (r: byref<ByRefClassRecord>) = r.BcP + r.BcQ

let setClassRecordOutRef (r: outref<ByRefClassRecord>) =
    r <- { BcP = 4; BcQ = 1 }
    r.BcP + r.BcQ

let sumClassByRef (r: byref<ByRefClass>) = r.BkF + r.BkV

let sumAnonymousStructRecordByRef (x: byref<struct {| AnX: int; AnY: int |}>) = x.AnX + x.AnY

let mutable moduleStructRecord = { T = 1.0; S = "a" }

[<Struct>]
type SpreadPoint = { SpX: int; SpY: int }

[<Struct>]
type SpreadPoint3 = { ...SpreadPoint; SpZ: int }

type SpreadPoint3Ref = { ...SpreadPoint; SpZ: int }

type SpreadZFirst = { SpZ: int; ...SpreadPoint }

let mutable spreadModuleMutable: SpreadPoint = { SpX = 1; SpY = 2 }

type SpreadCell() =
    let mutable s: SpreadPoint = { SpX = 1; SpY = 2 }
    member _.ExplicitFirst() : SpreadZFirst = { SpZ = (s <- { SpX = 7; SpY = 8 }; 3); ...s }

type SpreadImmutable(p: SpreadPoint) =
    let s: SpreadPoint = { SpX = 4; SpY = 5 }
    member _.Field() : SpreadZFirst = { SpZ = 6; ...s }
    member _.Param() : SpreadZFirst = { SpZ = 9; ...p }

[<Fact>]
let ``test simple record creation works`` () =
    let p = { Name = "Alice"; Age = 30 }
    equal "Alice" p.Name
    equal 30 p.Age

[<Fact>]
let ``test record update works`` () =
    let p = { Name = "Alice"; Age = 30 }
    let p2 = { p with Age = 31 }
    equal "Alice" p2.Name
    equal 31 p2.Age

[<Fact>]
let ``test record with float fields works`` () =
    let pt = { X = 1.0; Y = 2.5 }
    equal 1.0 pt.X
    equal 2.5 pt.Y

[<Fact>]
let ``test nested record works`` () =
    let n = { Label = "origin"; Location = { X = 0.0; Y = 0.0 } }
    equal "origin" n.Label
    equal 0.0 n.Location.X

[<Fact>]
let ``test record as function parameter works`` () =
    let getName (p: Person) = p.Name
    let alice = { Name = "Alice"; Age = 30 }
    equal "Alice" (getName alice)

[<Fact>]
let ``test anonymous record works`` () =
    let r = {| Name = "Bob"; Score = 100 |}
    equal "Bob" r.Name
    equal 100 r.Score

[<Fact>]
let ``test record structural equality works`` () =
    let p1 = { Name = "Alice"; Age = 30 }
    let p2 = { Name = "Alice"; Age = 30 }
    equal true (p1 = p2)

[<Fact>]
let ``test record structural inequality works`` () =
    let p1 = { Name = "Alice"; Age = 30 }
    let p2 = { Name = "Bob"; Age = 25 }
    equal true (p1 <> p2)

[<Fact>]
let ``test nested record equality works`` () =
    let n1 = { Label = "a"; Location = { X = 1.0; Y = 2.0 } }
    let n2 = { Label = "a"; Location = { X = 1.0; Y = 2.0 } }
    equal true (n1 = n2)

[<Fact>]
let ``test recursive record does not cause issues`` () =
    let r = { things = [ { things = [] } ] }
    equal r.things.Length 1

[<Fact>]
let ``test record expression constructors can be generated`` () =
    let x = { Name = "Alfonso"; Age = 7 }
    let y = { x with Age = 14 }
    equal "Alfonso" y.Name
    equal 14 y.Age

[<Fact>]
let ``test records with key reserved words are mapped correctly`` () =
    let x = { ``for`` = 1.0; ``class`` = 2.0 }
    equal 2. x.``class``

[<Fact>]
let ``test records with Erlang reserved word fields work`` () =
    let r = { Receive = "hello"; Case = 42; Fun = true }
    equal "hello" r.Receive
    equal 42 r.Case
    equal true r.Fun
    let r2 = { r with Receive = "world" }
    equal "world" r2.Receive
    equal 42 r2.Case

[<Fact>]
let ``test records with special characters are mapped correctly`` () =
    let x =
        { ``s p a c e`` = 1.0
          ``s*y*m*b*o*l`` = 2.0 }

    equal 1.0 x.``s p a c e``
    equal 2.0 x.``s*y*m*b*o*l``

[<Fact>]
let ``test mutating records work`` () =
    let x = { uniqueA = 10; uniqueB = 20 }
    equal 10 x.uniqueA
    equal 20 x.uniqueB
    let uniqueB' = -x.uniqueB
    let x' = { x with uniqueB = uniqueB' }
    equal 10 x.uniqueA
    equal 10 x'.uniqueA
    equal -20 x'.uniqueB
    let x'' = { x' with uniqueA = -10 }
    equal -10 x''.uniqueA
    equal -20 x''.uniqueB

[<Fact>]
let ``test record equality when it has optional field`` () =
    let a = { OptionalField = None }
    let b = { OptionalField = None }
    let c = { OptionalField = Some "test" }
    equal a b
    equal true (a = b)
    equal false (a = c)
    equal false (c = b)

[<Fact>]
let ``test record with both camel-case and pascal-case fields do not conflict`` () =
    let x = { firstName = "John"; FirstName = "Jane" }
    equal "John" x.firstName
    equal "Jane" x.FirstName

[<Fact>]
let ``test anonymous records work with functions`` () =
    let r = {| X = 5; Y = "Foo"; F = fun x y -> x + y |}
    r.F r.X 3 |> equal 8
    r.Y |> equal "Foo"

[<Fact>]
let ``test anonymous record equality works`` () =
    let x = {| Foo = "baz"; Bar = 23 |}
    let y = {| Foo = "baz"; Bar = 23 |}
    equal true (x = y)
    let z = {| Foo = "baz"; Bar = 14 |}
    equal false (x = z)

[<Fact>]
let ``test Record methods can be generated`` () =
    let x = { name = "Alfonso"; luckyNumber = 54 }
    equal 24 x.LuckyDay
    x.SignDoc "Hello World!"
    |> equal "Hello World! by Alfonso"

[<Fact>]
let ``test Record property access uses correct naming`` () =
    let x = { items = ["Hello"; "World"] }
    equal "Hello - World" x.fullName

[<Fact>]
let ``test record ToString override works`` () =
    let value: IntegrityRecord = { Level = "Untrusted" }
    value.ToString() |> equal "Untrusted"
    string value |> equal "Untrusted"

[<Fact>]
let ``test percent O uses record ToString override`` () =
    let value: IntegrityRecord = { Level = "Untrusted" }
    sprintf "%O" value |> equal "Untrusted"

[<Fact>]
let ``test ToString override can be called across files`` () =
    let value = IntegrityLevel.Trusted
    value.ToString() |> equal "Trusted"
    string value |> equal "Trusted"
    sprintf "%O" value |> equal "Trusted"

[<Fact>]
let ``test Anonymous records can have optional fields`` () =
    let add (o: {| bar: int option; zas: string option; foo: int option option |}) =
        let bar = o.bar |> Option.map string |> Option.defaultValue "-"
        let zas = defaultArg o.zas ""
        let foo = match o.foo with Some(Some i) -> string i | Some None -> "xx" | None -> "x"
        bar + zas + foo
    {| bar = Some 3; zas = Some "ooooo"; foo = Some None |} |> add |> equal "3oooooxx"
    {| bar = Some 22; zas = Some ""; foo = Some(Some 999) |} |> add |> equal "22999"
    {| bar = None; zas = None; foo = None |} |> add |> equal "-x"

[<Fact>]
let ``test Anonymous record execution order`` () =
    let mutable x = 2
    let record =
        {|
            C = (x <- x * 3; x)
            B = (x <- x + 5; x)
            A = (x <- x / 2; x)
        |}
    record.C |> equal 6
    record.B |> equal 11
    record.A |> equal 5

[<Fact>]
let ``test Record with list field works`` () =
    let r = { items = ["a"; "b"; "c"] }
    r.items.Length |> equal 3
    r.items.Head |> equal "a"

[<Fact>]
let ``test Updating nested record works`` () =
    let car = { Interior = { Seats = 4 } }
    let car2 = { car with Interior = { Seats = 5 } }
    car.Interior.Seats |> equal 4
    car2.Interior.Seats |> equal 5

// --- Record pattern matching ---

let recordPatternMatchFn = function
    | { Name = "Alice"; Age = x } -> x
    | _ -> -1

[<Fact>]
let ``test record pattern matching works`` () =
    let resA = recordPatternMatchFn { Name = "Alice"; Age = 30 }
    let resB = recordPatternMatchFn { Name = "Bob"; Age = 25 }
    resA |> equal 30
    resB |> equal -1

// --- Struct records ---

[<Struct>]
type StructRecord = {
    i: int
    s: string
}

let processStructByValue (s: StructRecord) =
    s, s.i + 1

[<Fact>]
let ``test Struct record works`` () =
    let r1 = { i = 1; s = "hello" }
    let r2 = { i = 1; s = "world" }
    let (sres1, ires1) = r1 |> processStructByValue
    let (sres2, ires2) = r1 |> processStructByValue
    let (sres3, ires3) = r2 |> processStructByValue
    ires2 |> equal 2
    sres3.s |> equal "world"

// --- Mutable record fields ---

type MutableIntRecord = {
    mutable MutValue: int
}

[<Fact>]
let ``test Records with value-type interior mutability`` () =
    let x = { MutValue = 1 }
    x.MutValue |> equal 1
    x.MutValue <- x.MutValue + 1
    x.MutValue |> equal 2
    x.MutValue <- x.MutValue + 1
    x.MutValue |> equal 3

type MutableRefRecord = {
    mutable MutRefValue: string
}

[<Fact>]
let ``test Records with ref-type interior mutability`` () =
    let x = { MutRefValue = "a" }
    x.MutRefValue |> equal "a"
    x.MutRefValue <- x.MutRefValue + "b"
    x.MutRefValue |> equal "ab"
    x.MutRefValue <- x.MutRefValue + "c"
    x.MutRefValue |> equal "abc"

[<Fact>]
let ``test copy-and-update of a let mutable struct record keeps the unchanged fields`` () =
    let mutable mark = { T = 1.0; S = "a" }
    let copies = ResizeArray()
    for i in 1..2 do
        mark <- { T = float i; S = "b" }
        copies.Add { mark with S = "c" }
    copies |> Seq.map (fun m -> m.T) |> List.ofSeq |> equal [ 1.0; 2.0 ]
    copies |> Seq.map (fun m -> m.S) |> List.ofSeq |> equal [ "c"; "c" ]

[<Fact>]
let ``test copy-and-update of a let mutable struct record with mutable fields keeps the unchanged fields`` () =
    let mutable p = { MutableN = 1; FixedN = 2 }
    p.MutableN <- 5
    let q = { p with FixedN = 9 }
    q.MutableN |> equal 5
    q.FixedN |> equal 9
    p.FixedN |> equal 2

[<Fact>]
let ``test copy-and-update of a module-level mutable struct record keeps the unchanged fields`` () =
    moduleStructRecord <- { moduleStructRecord with T = 7.0 }
    let copy = { moduleStructRecord with S = "b" }
    copy.T |> equal 7.0
    copy.S |> equal "b"
    moduleStructRecord.S |> equal "a"

[<Fact>]
let ``test field reads and copy-and-update through a byref struct record parameter work`` () =
    let mutable r = { OrdA = 1; OrdB = 2; OrdC = 3 }
    sumStructRecordByRef &r |> equal 4
    let x = copyStructRecordByRef &r
    (x.OrdA, x.OrdB, x.OrdC) |> equal (1, 99, 3)

[<Fact>]
let ``test field reads through a byref or outref to a reference type work`` () =
    let mutable c = { BcP = 1; BcQ = 2 }
    sumClassRecordByRef &c |> equal 3
    let mutable o = { BcP = 0; BcQ = 0 }
    setClassRecordOutRef &o |> equal 5
    let mutable k = ByRefClass()
    k.BkF <- 4
    sumClassByRef &k |> equal 7

[<Fact>]
let ``test copy-and-update of a let mutable anonymous struct record keeps the unchanged fields`` () =
    let mutable a = struct {| X = 1; Y = 2 |}
    let b = {| a with Y = 99 |}
    (b.X, b.Y) |> equal (1, 99)

[<Fact>]
let ``test field reads through a byref to an anonymous struct record work`` () =
    let mutable a = struct {| AnX = 1; AnY = 2 |}
    sumAnonymousStructRecordByRef &a |> equal 3

[<Fact>]
let ``test Field reads of an anonymous struct record array element work`` () =
    let sumFirst (xs: struct {| X: int; Y: int |} array) = xs.[0].X + xs.[0].Y
    sumFirst [| struct {| X = 1; Y = 2 |} |] |> equal 3

[<Fact>]
let ``test struct record spread into struct, reference and anonymous records works`` () =
    let p: SpreadPoint = { SpX = 1; SpY = 2 }
    let s: SpreadPoint3 = { ...p; SpZ = 3 }
    (s.SpX, s.SpY, s.SpZ) |> equal (1, 2, 3)
    let r: SpreadPoint3Ref = { ...p; SpZ = 3 }
    (r.SpX, r.SpY, r.SpZ) |> equal (1, 2, 3)
    let a = {| ...p; W = 0 |}
    (a.SpX, a.SpY, a.W) |> equal (1, 2, 0)
    let field = SpreadImmutable({ SpX = 7; SpY = 8 }).Field()
    (field.SpX, field.SpY, field.SpZ) |> equal (4, 5, 6)
    let param = SpreadImmutable({ SpX = 7; SpY = 8 }).Param()
    (param.SpX, param.SpY, param.SpZ) |> equal (7, 8, 9)

[<Fact>]
let ``test struct anonymous record spread works`` () =
    let st = struct {| X = 1; Y = 2 |}
    let a = struct {| ...st; Z = 3 |}
    (a.X, a.Y, a.Z) |> equal (1, 2, 3)

[<Fact>]
let ``test spread reads a mutable struct record after an explicit field replaces it`` () =
    let mutable m: SpreadPoint = { SpX = 1; SpY = 2 }
    let local: SpreadZFirst = { SpZ = (m <- { SpX = 7; SpY = 8 }; 3); ...m }
    (local.SpX, local.SpY, local.SpZ) |> equal (7, 8, 3)

    let mutable c: SpreadPoint = { SpX = 1; SpY = 2 }
    let spread () : SpreadZFirst = { SpZ = (c <- { SpX = 7; SpY = 8 }; 3); ...c }
    let captured = spread ()
    (captured.SpX, captured.SpY, captured.SpZ) |> equal (7, 8, 3)

    spreadModuleMutable <- { SpX = 1; SpY = 2 }
    let moduleLevel: SpreadZFirst = { SpZ = (spreadModuleMutable <- { SpX = 7; SpY = 8 }; 3); ...spreadModuleMutable }
    (moduleLevel.SpX, moduleLevel.SpY, moduleLevel.SpZ) |> equal (7, 8, 3)

    let classField = SpreadCell().ExplicitFirst()
    (classField.SpX, classField.SpY, classField.SpZ) |> equal (7, 8, 3)
