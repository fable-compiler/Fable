module Fable.Tests.Misc

#nowarn "40" //  warning FSHARP: This and other recursive references to the object(s) being defined will be checked for initialization-soundness at runtime through the use of a delayed reference.

open System
open Fable.Core
open Util
open Util.Testing
open Util2.Extensions

let [<Literal>] LITERAL_JSON = """{
    "widget": {
        "debug": true,
        "window": {
            "title": "Sample Konfabulator Widget",
            "name": "main_window",
            "width": 500,
            "height": 500
        },
        "image": {
            "src": "Images/Sun.png",
            "name": "sun1",
            "hOffset": 250,
            "vOffset": 250,
            "alignment": "center"
        },
        "text": {
            "data": "Click Here",
            "size": [{ "width": 36, "height": 40 }],
            "style": "bold",
            "name": "text1",
            "vOffset": 100,
            "alignment": "center",
            "onMouseUp": "sun1.opacity = (sun1.opacity / 100) * 90;"
        }
    }
}"""

let ANOTHER_JSON = """{
    "widget": {
        "debug": false,
        "text": {
            "data": "lots of",
            "size": [{"width": 5}, { "height": 80 }],
            "vOffset": 500
        }
    }
}"""

// We can have aliases with same name in same file #1662
module One =
    type Id = System.Guid

module Two =
    type Id = System.Guid

type Base() =
    let mutable x = 5
    member this.Mutate i = x <- x + i
    member _.Value = x

type MyTest(i) as myself =
    inherit Base()
    let mutable y = 12
    do myself.Mutate(i+2)
    do myself.Mutate2(i)
    member this.Mutate2 i = y <- y + i
    member _.Value2 = y
    member _.Foo() = myself.Value * 2

let log2 (a: string) (b: string) = String.Format("a = {0}, b = {1}", a, b)
let logItem1 = log2 "item1"
let logItem2 = log2 "item2"

type PartialFunctions() =
    member _.logItem1 = log2 "item1"
    member _.logItem2 = log2 "item2"

type MaybeBuilder() =
  member _.Bind(x,f) = Option.bind f x
  member _.Return v = Some v
  member _.ReturnFrom o = o
let maybe = MaybeBuilder()

let riskyOp x y =
  if x + y < 100 then Some(x+y) else None

let execMaybe a = maybe {
  let! b = riskyOp a (a+1)
  let! c = riskyOp b (b+1)
  return c
}

[<Measure>] type km           // Define the measure units
[<Measure>] type mi           // as simple types decorated
[<Measure>] type h            // with Measure attribute

[<Measure>] type Measure1
[<Measure>] type Measure2 = Measure1

type MeasureTest() =
    member _.Method(x: float<Measure2>) = x

// Can be used in a generic way
type Vector3D<[<Measure>] 'u> =
    { x: float<'u>; y: float<'u>; z: float<'u> }
    static member (+) (v1: Vector3D<'u>, v2: Vector3D<'u>) =
        { x = v1.x + v2.x; y = v1.y + v2.y; z = v1.z + v2.z }

type PointWithCounter(a: int, b: int) =
    // A variable i.
    let mutable i = 0
    // A let binding that uses a pattern.
    let (x, y) = (a, b)
    // A private function binding.
    let privateFunction x y = x * x + 2*y
    // A static let binding.
    static let mutable count = 0
    // A do binding.
    do count <- count + 1
    member this.Prop1 = x
    member this.Prop2 = y
    member this.CreatedCount = count
    member this.FunctionValue = privateFunction x y


let inline f x y = x + y

let inline sum x = fun y -> x + y

module FooModule =
    let mutable genericValueBackend = 0
    let inline genericValue<'T> = genericValueBackend <- genericValueBackend + 1; 5
    let add x y = x + y

    type FooInline() =
        member _.Bar = "Bar"
        member val Value = 0uy with get, set
        member inline self.Foo = "Foo" + self.Bar
        member inline self.Foofy(i) = String.replicate i self.Bar
        member inline this.PropertyInline
            with get() = this.Value
            and set(v: uint8) = this.Value <- v

type FooModule.FooInline with
    member inline self.Bar2 = "Bar" + self.Bar
    member inline self.FoofyPlus(i) = self.Foofy(i * 2)

let counter =
    let mutable i = 0
    fun () ->
        i <- i + 1
        i

type Type = {
    a : int
    b : int
    c : int
    d : int
    e : int
}
  with
    static member New(n) = {
        a = n
        b = n * 2
        c = n * 3
        d = n * 4
        e = counter()  // <== should only be called twice
      }

    member        this.Method  (v:bool) = { this with a = this.a * if v then 2 else 3 }
    member inline this.MethodI (v:bool) = { this with a = this.a * if v then 2 else 3 }
    member        this.Method  ()       = { this with a = this.a * 10 }
    member inline this.MethodI ()       = { this with a = this.a * 10 }

let f1 x y z = x + y + z
let f2 x = x + x

let f3 () = 5

type MyDelegate = Func<int>

let mutable myMutableField = 0

let f4 i = myMutableField <- i
let f5 () = myMutableField <- 5
let f6 i j = myMutableField <- i * j
let f7 i () = myMutableField <- i * 3

type DisposableFoo() =
    member _.Foo() = 5
    interface IDisposable with
        member _.Dispose () = ()

type DisposableBar(v: int ref) =
    do v.Value <- 10
    interface IDisposable with
        member _.Dispose () = v.Value <- 20

let createCellDiposable (cell: int ref) =
  cell.Value <- 10
  { new System.IDisposable with
      member x.Dispose() = cell.Value <- 20 }

let (|NonEmpty|_|) (s: string) =
    match s.Trim() with "" -> None | s -> Some s

type IFoo =
   abstract Bar: s: string * [<ParamArray>] rest: obj[] -> string

type IFoo2 =
    abstract Value: int with get, set
    abstract Test: int -> int
    abstract MakeFoo: unit -> IFoo

type Foo(i) =
    let mutable j = 5
    member x.Value = i + j
    member x.MakeFoo2() = {
        new IFoo2 with
        member x2.Value
            with get() = x.Value * 2
            and set(i) = j <- j + i
        member x2.Test(i) = x2.Value - i
        member x2.MakeFoo() = {
            new IFoo with
            member x3.Bar(s: string, [<ParamArray>] rest: obj[]) =
                sprintf "%s: %i %i %i" s x.Value x2.Value j
        }
    }

type IRenderer =
  abstract member doWork: unit -> string

type MyComponent(name) as self =
  let work i = sprintf "%s-%i" name i
  let create2 () = { new IRenderer with member _.doWork () = work 2 }
  let create3 = { new IRenderer with member _.doWork () = work 3 }
  let create4 = { new IRenderer with member _.doWork () = self.Work 4 }
  let create5() = { new IRenderer with member _.doWork () = self.Work 5 }
  member _.Work i = work i
  member _.works1 () = { new IRenderer with member _.doWork () = work 1 }
  member _.works2 () = create2()
  member _.works3 () = create3
  member _.works4 () = create4
  member _.works5 () = create5()

type IFoo3 =
   abstract Bar: int with get, set

type SomeClass(name: string) =
    member x.Name = name

type AnotherClass(value: int) =
    member x.Value = value

module NestedModule =
    type AnotherClass(value: int) =
        member x.Value = value + 5

type INum = abstract member Num: int
let inline makeNum f = { new INum with member _.Num = f() }

type MyTestClass(n) =
    let addOne x = x + 4
    let inner = makeNum (fun () -> addOne n)
    member _.GetNum() = inner.Num

type RecursiveType(subscribe) as self =
    let foo = 3
    let getNumber() = 3
    do subscribe (getNumber >> self.Add2)
    member _.Add2(i) = self.MultiplyFoo(i) + 2
    member _.MultiplyFoo(i) = i * foo

module Extensions =
    type IDisposable with
        static member Create(f) =
            { new IDisposable with
                member _.Dispose() = f() }

    type SomeClass with
        member x.FullName = sprintf "%s Smith" x.Name
        member x.NameTimes (i: int, j: int) = String.replicate (i + j) x.Name

    type AnotherClass with
        member x.FullName = sprintf "%i" x.Value
        member x.Overload(i: int) = i * 4
        member x.Overload(s: string) = s + s
        member x.Value2 = x.Value * 2

    type NestedModule.AnotherClass with
        member x.Value2 = x.Value * 4

    [<AbstractClass>]
    type ObjectExprBase (x: int ref) as this =
        do x.Value <- this.dup x.contents
        abstract member dup: int -> int

open Extensions

module StyleBuilderHelper =
    type StyleBuilderHelper = { TopOffset : int; BottomOffset : int }
    type DomBuilder = { ElementType : string; StyleBuilderHelper : StyleBuilderHelper }
    let test() =
        let helper = { TopOffset = 1; BottomOffset = 2 }
        let builder1 = { ElementType = "test"; StyleBuilderHelper = helper }
        let builder2 = { builder1 with StyleBuilderHelper =  { builder1.StyleBuilderHelper with BottomOffset = 3 } }
        match builder1, builder2 with
        | { StyleBuilderHelper = { BottomOffset = 2 } },
          { StyleBuilderHelper = { TopOffset = 1; BottomOffset = 3 } } -> true
        | _ -> false

module Mutable =
    let mutable prop = 10

module Same =
    let a = 5
    module Same =
        module Same =
            let a = 10
        let shouldEqual5 = a
        let shouldEqual10 = Same.a

        let private Same = 20
        let shouldEqual20 = Same
        let shouldEqual30 = let Same = 25 in Same + 5


let f8 a b = a + b
let mutable a = 10

module B =
  let c = a
  a <- a + 5
  let mutable a = 20
  let d = f8 2 2
  let f8 a b = a - b

  module D =
    let d = a
    a <- a + 5
    let e = f8 2 2

module Internal =
    let internal add x y = x + y

    type internal MyType =
        static member Subtract x y = x - y
        static member Add(?x: int, ?y: int) =
            let x = defaultArg x 20
            let y = defaultArg y 50
            x + y

type MyEnum =
    | One = 1
    | Two = 2

type MyTestRef = TestRef of bool ref

let delay (f: unit -> unit) = f

let mutable mutableValue = 0

let rec recursive1 = delay (fun () -> recursive2())
and recursive2 =
    mutableValue <- 5
    fun () -> mutableValue <- mutableValue * 2

let empty<'a> = [Unchecked.defaultof<'a>]

type IInterface =
  abstract member Member : thing1:string -> thing2:string -> string

type Eater =
    abstract Bite: unit -> int

type Taster =
    inherit Eater
    abstract Starter: float
    abstract Taste: quality: float * quantity: float -> int

let taste (com: Taster) qlty qty =
    com.Starter * qlty + qty |> int

module private MyPrivateModule =
    let private bar = "bar"
    let publicFoo() = sprintf "foo %s" bar
    type Concrete() =
        interface IInterface with
            member this.Member (thing1: string) (thing2: string) =
                sprintf "%s %s" thing2 thing1

module Trampoline =
    type Result<'a, 'b> =
        | Continue of 'a
        | Break of 'b
    let run func arg =
        let mutable state = arg
        let mutable result = None
        while result.IsNone do
            match func state with
            | Continue r -> state <- r
            | Break r -> result <- Some r
        result.Value

let setCellBuggy x: (int*int) option =
    Option.map (fun (x, y) -> max (x - 1) 0, y) x

let setCell x: (int*int) option =
    let max = max
    Option.map (fun (x, y) -> max (x - 1) 0, y) x

type Shape =
    | Circle of int
    | Square of int
    | Rectangle of int * int

type ValueType =
  struct
    val public X : int
  end

type MutableFoo =
    { mutable x: int }

let incByRef (a: int) (b: byref<int>) = b <- a + b
let addInRef (a: int) (b: inref<int>) = a + b
let setOutRef (a: int) (b: outref<int>) = b <- a

let mutable mutX = 3

open FSharp.UMX

[<Measure>] type customerId
[<Measure>] type orderId
[<Measure>] type kg

type Order =
    {
        id : string<orderId>
        customer : string<customerId>
        quantity : int<kg>
    }

let inline inlineLambdaWithAnonRecord callback =
    fun () -> {| A = 1 |} |> callback

let sideEffect() = ()

let inline inlineToString (f: 'T -> string): 'T -> string =
    let unused = f
    fun a -> $"{a}"

type MyIntDelegate = delegate of unit -> int

let get42 () = 42

let dtest1 (f: MyIntDelegate -> int) =
    f get42

let dtest2 (f: MyIntDelegate -> int) =
    let get43 () = 43
    f get43

let dInvoke (d: MyIntDelegate) =
    d.Invoke ()

type Union_TestUnionTag = Union_TestUnionTag of int

[<AttachMembers>]
type FooWithAttachedMembers () =
    member x.Bar = 42
    static member Foo = FooWithAttachedMembers()

[<Fact>]
let ``test Passing delegate works`` () = // #3862
    dtest1 dInvoke |> equal 42
    dtest2 dInvoke |> equal 43

[<Fact>]
let ``test Generic unit args work`` () = // #3584
    let to_str = inlineToString (fun (props: unit) -> "s")
    to_str () |> equal $"{()}"
    // sprintf "%A" () |> equal "()" // TODO:

[<Fact>]
let ``test lambdas returning member expression accessing JS object work`` () = // #2311
    let x = inlineLambdaWithAnonRecord (fun x -> x.A)
    x() |> equal 1

#if FABLE_COMPILER

[<Fact>]
let ``test can check compiler version with constant`` () =
    let mutable x = 0
    #if FABLE_COMPILER
    x <- x + 1
    #endif
    #if FABLE_COMPILER_3
    x <- x + 2
    #endif
    #if FABLE_COMPILER_4
    x <- x + 4
    #endif
    #if FABLE_COMPILER_PYTHON
    x <- x + 8
    #endif
    #if FABLE_COMPILER_JAVASCRIPT
    x <- x + 16
    #endif
    #if FABLE_COMPILER_5
    x <- x + 32
    #endif
    #if FABLE_COMPILER_6
    x <- x + 64
    #endif
    #if FABLE_COMPILER_7
    x <- x + 128
    #endif

    equal 73 x

[<Fact>]
let ``test Can check compiler version at runtime`` () =
    Compiler.majorMinorVersion >=  3.0 |> equal true
    Text.RegularExpressions.Regex.IsMatch(Compiler.version, @"^\d+\.\d+") |> equal true

[<Fact>]
let ``test Can access compiler options`` () =
    let canAccessOpts =
        match box Compiler.debugMode, box Compiler.typedArrays with
        | :? bool, :? bool -> true
        | _ -> false
    equal true canAccessOpts

[<Fact>]
let ``test Can access extension for generated files`` () =
    Compiler.extension.EndsWith(".py") |> equal true

[<Fact>]
let ``test Compiler target flags have correct value per target`` () =
    equal false Compiler.isJavaScript
    equal false Compiler.isTypeScript
    equal true Compiler.isPython
    equal false Compiler.isDart
    equal false Compiler.isRust
#if FABLE_COMPILER
    equal false Compiler.isDotnet
#else
    equal true Compiler.isDotnet
#endif
    equal false (Compiler.isJavaScript || Compiler.isTypeScript)

[<Fact>]
let ``test Compiler target flags eliminate dead branches`` () =
    let target =
        if Compiler.isJavaScript then "javascript"
        elif Compiler.isTypeScript then "typescript"
        elif Compiler.isPython then "python"
        else "dotnet"
    equal "python" target

#endif

[<Fact>]
let ``test Values of autogenerated functions are not replaced by optimizations`` () = // See #1583
    let model = Some (5, 5)
    let model1 = setCellBuggy model
    let model2 = setCell model
    model1 = model2 |> equal true

[<Fact>]
let ``test Assignment block as expression is optimized`` () =
    let foo x y = x - y
    let mutable x = 15
    let res = A.C.Helper.Add5(let mutable x = 2 in let mutable y = 3 in x + y)
    let test () =
        A.C.Helper.Add5(let mutable x = 4 in let mutable y = 3 in x + y)
        |> equal 12
    test()
    equal 10 res
    foo x 5 |> equal 10

[<Fact>]
let ``test Optimized assignment blocks inside try ... with work`` () =
    let res =
        try A.C.Helper.Add5(let mutable x = 2 in let mutable y = 3 in x + y)
        with _ -> 1
    equal 10 res

[<Fact>]
let ``test for .. downto works`` () = // See #411
    let mutable x = ""
    for i = 1 to 5 do
        x <- x + (string i)
    equal "12345" x
    let mutable y = ""
    for i = 5 downto 1 do
        y <- y + (string i)
    equal "54321" y

[<Fact>]
let ``test Self references in constructors work`` () = // See #124
    let t = MyTest(5)
    equal 12 t.Value
    equal 17 t.Value2

[<Fact>]
let ``test Using self identifier from class definition in members works`` () = // See #124
    let t = MyTest(5)
    t.Foo() |> equal 24

[<Fact>]
let ``test Module members from partial functions work`` () = // See #115
    logItem1 "item1" |> equal "a = item1, b = item1"

[<Fact>]
let ``test Class members from partial functions work`` () = // See #115
    let x = PartialFunctions()
    x.logItem1 "item1" |> equal "a = item1, b = item1"

[<Fact>]
let ``test Local values from partial functions work`` () = // See #115
    let logItem1 = log2 "item1"
    let logItem2 = log2 "item2"
    logItem1 "item1" |> equal "a = item1, b = item1"

[<Fact>]
let ``test Custom computation expressions work`` () =
    execMaybe 5 |> equal (Some 23)
    execMaybe 99 |> equal None

[<Fact>]
let ``test Units of measure work`` () =
    3<km/h> + 2<km/h> |> equal 5<km/h>

    let v1 = { x = 4.3<mi>; y = 5.<mi>; z = 2.8<mi> }
    let v2 = { x = 5.6<mi>; y = 3.8<mi>; z = 0.<mi> }
    let v3 = v1 + v2
    equal 8.8<mi> v3.y

[<Fact>]
let ``test Units of measure work with longs`` () =
    3L<km/h> + 2L<km/h> |> equal 5L<km/h>

[<Fact>]
let ``test Units of measure work with decimals`` () =
    3M<km/h> + 2M<km/h> |> equal 5M<km/h>

[<Fact>]
let ``test Abbreviated measures work`` () = // #2313
    let x = 5.<Measure1>
    let c = MeasureTest()
    c.Method(5.<Measure2>) |> equal x

[<Fact>]
let ``test FSharp.UMX works`` () =
    let lookupById (orders : Order list) (id : string<orderId>) =
        orders |> List.tryFind (fun o -> o.id = id)

    let order =
        {
            id = % "orderId"
            customer = % "customerId"
            quantity = % 42
        }

    // lookupById [] order.customer // compiler error
    let orders = [{ order with quantity = %50 }]
    lookupById orders order.id
    |> Option.map (fun o -> UMX.untag o.quantity)
    |> equal (Some 50)

[<Fact>]
let ``test FSharp.UMX: reflection info`` () =
    let fields = Reflection.FSharpType.GetRecordFields typeof<Order>
    fields.Length |> equal 3

[<Fact>]
let ``test Static constructors work`` () =
    let point1 = PointWithCounter(10, 52)
    sprintf "%d %d %d %d" (point1.Prop1) (point1.Prop2) (point1.CreatedCount) (point1.FunctionValue)
    |> equal "10 52 1 204"
    let point2 = PointWithCounter(20, 99)
    sprintf "%d %d %d %d" (point2.Prop1) (point2.Prop2) (point2.CreatedCount) (point2.FunctionValue)
    |> equal "20 99 2 598"

[<Fact>]
let ``test File with single type in namespace compiles`` () =
    equal SingleTypeInNamespace.Hello "Hello"

[<Fact>]
let ``test Type abbreviation in namespace compiles`` () = // See #140
    let h = Util2.H(5)
    equal "5" h.Value

[<Fact>]
let ``test Multiple namespaces in same file work`` () = // See #1218
    A.C.Helper.Add5(9) |> equal 14

[<Fact>]
let ``test Inline methods work`` () =
    f 2 3 |> equal 5

[<Fact>]
let ``test Inline methods with this argument work`` () = // See #638
    let x = FooModule.FooInline()
    x.Foo |> equal "FooBar"
    x.Foofy 4 |> equal "BarBarBarBar"

[<Fact>]
let ``test Inline properties work`` () =
    let x = FooModule.FooInline()
    x.PropertyInline <- 3uy
    x.PropertyInline |> equal 3uy

[<Fact>]
let ``test Inline extension methods with this argument work`` () = // See #638
    let x = FooModule.FooInline()
    x.Bar2 |> equal "BarBar"
    x.FoofyPlus 3 |> equal "BarBarBarBarBarBar"

[<Fact>]
let ``test Inline extension methods in other files can be found`` () = // See #1667
    "HOLA CARACOLA".StartsWith("hola") |> equal false
    "HOLA CARACOLA".StartsWithIgnoreCase("hola") |> equal true

[<Fact>]
let ``test Inline overloaded methods work`` () =
  let res1 = Type.New(5).Method(false).Method(true).Method()
  let res2 = Type.New(5).MethodI(false).MethodI(true).MethodI()
  equal res1.a res2.a
  counter() |> equal 3

[<Fact>]
let ``test Inline overloaded methods in other files work`` () =
  let res1 = MiscTestsHelper.Type.New(5).Method(false).Method(true).Method()
  let res2 = MiscTestsHelper.Type.New(5).MethodI(false).MethodI(true).MethodI()
  equal res1.a res2.a
  MiscTestsHelper.counter() |> equal 3

[<Fact>]
let ``test Inlined arguments with delayed resolution are only evaluated once`` () =
    let mutable x = 0
    let foo() =
        x <- x + 1
        10
    let f = sum (foo())
    f 20 |> f |> equal 40
    equal 1 x

[<Fact>]
let ``test Don't inline values that evaluate multiple times`` () =
    let li = [1;2;3;4]
    let res = List.map (FooModule.add FooModule.genericValue) li
    equal 1 FooModule.genericValueBackend
    equal [6;7;8;9] res

[<Fact>]
let ``test Calls to core lib from a subfolder work`` () =
    Util2.Helper.Format("{0} + {0} = {1}", 2, 4)
    |> equal "2 + 2 = 4"

[<Fact>]
let ``test Conversion to delegate works`` () =
    (System.Func<_,_,_,_> f1).Invoke(1,2,3) |> equal 6

    let f = f1
    (System.Func<_,_,_,_> f).Invoke(1,2,3) |> equal 6

    let del = System.Func<_,_,_,_>(fun x y z -> x + y + z)
    del.Invoke(1,2,3) |> equal 6

    (System.Func<_,_> f2).Invoke(2) |> equal 4

    // See #2400
    let func1 : Func<int> = Func<int>(fun () -> 8)
    func1.Invoke() |> equal 8

    let fn2 () = 9
    let func2 : Func<int> = Func<int>(fn2)
    func2.Invoke() |> equal 9

    let func2b = Func<unit, int>(fn2)
    func2b.Invoke() |> equal 9

    let fn2c () () = 9
    let func2c : Func<int> = Func<int>(fn2c())
    func2c.Invoke() |> equal 9

    let fn3 i = i + 4
    let func3 = Func<int, int>(fn3)
    func3.Invoke(7) |> equal 11

    let fn4 x y = x * y - 3
    let func4 = Func<int, int, int>(fn4)
    func4.Invoke(4, 6) |> equal 21

[<Fact>]
let ``test Conversion to Func<_> works`` () =
    (System.Func<_> f3).Invoke() |> equal 5
    let f = Func<_>(fun () -> 6)
    f.Invoke() |> equal 6

[<Fact>]
let ``test Conversion to aliased Func<_> works`` () =
    (MyDelegate f3).Invoke() |> equal 5
    let f = MyDelegate(fun () -> 6)
    f.Invoke() |> equal 6

[<Fact>]
let ``test Conversion to Action<_> works`` () =
    let f1' = Action<int>(fun i -> myMutableField <- i * 2)
    let f2' = Action<int>(f4)
    let f3' = Action<_>(f6 4)
    f1'.Invoke(1)
    equal 2 myMutableField
    f2'.Invoke(8)
    equal 8 myMutableField
    f3'.Invoke(10)
    equal 40 myMutableField

[<Fact>]
let ``test Multiple active pattern calls work`` () =
    match " Hello ", " Bye " with
    | NonEmpty "Hello", NonEmpty "Bye" -> true
    | _ -> false
    |> equal true

[<Fact>]
let ``test ParamArray in object expression works`` () =
   let o = { new IFoo with member x.Bar(s: string, [<ParamArray>] rest: obj[]) = String.Format(s, rest) }
   o.Bar("{0} + {0} = {1}", 2, 4)
   |> equal "2 + 2 = 4"

[<Fact>]
let ``test Object expression can reference enclosing type and self`` () = // See #158
    let f = Foo(5)
    let f2 = f.MakeFoo2()
    f2.Value <- 2
    f.Value |> equal 12
    f2.Test(2) |> equal 22

[<Fact>]
let ``test Nested object expressions work`` () = // See #158
    let f = Foo(5)
    let f2 = f.MakeFoo2()
    f2.MakeFoo().Bar("Numbers") |> equal "Numbers: 10 20 5"

[<Fact>]
let ``test References to enclosing type from object expression work`` () = // See #438
    MyComponent("TestA").works1().doWork() |> equal "TestA-1"
    MyComponent("TestB").works2().doWork() |> equal "TestB-2"
    MyComponent("TestC").works3().doWork() |> equal "TestC-3"
    MyComponent("TestD").works4().doWork() |> equal "TestD-4"
    MyComponent("TestE").works5().doWork() |> equal "TestE-5"

[<Fact>]
let ``test Properties in object expression work`` () =
    let mutable backend = 0
    let o = { new IFoo3 with member x.Bar with get() = backend and set(v) = backend <- v }
    o.Bar |> equal 0
    backend <- 5
    o.Bar |> equal 5
    o.Bar <- 10
    o.Bar |> equal 10

[<Fact>]
let ``test Object expression from class works`` () =
    let o = { new SomeClass("World") with member x.ToString() = sprintf "Hello %s" x.Name }
    // TODO: Type testing for object expressions?
    // match box o with
    // | :? SomeClass as c -> c.ToString()
    // | _ -> "Unknown"
    // |> equal "Hello World"
    o.ToString() |> equal "Hello World"

[<Fact>]
let ``test Inlined object expression doesn't change argument this context`` () = // See #1291
    let t = MyTestClass(42)
    t.GetNum() |> equal 46

[<Fact>]
let ``test Object expressions don't optimize members away`` () = // See #1434
    let o =
        { new Taster with
            member _.Starter = 5.5
            member this.Taste(quality, quantity) =
                taste this quality quantity
          interface Eater with
            member _.Bite() = 25
        }
    o.Taste(4., 6.) |> equal 28

[<Fact>]
let ``test Members are accessible in abstract class constructor inherited by object expr`` () = // See #2139
    let x = ref 5
    let obj = { new ObjectExprBase(x) with
                    override _.dup x = x * x }
    equal 25 x.contents

[<Fact>]
let ``test Composition with recursive `this` works`` () =
    let mutable x = 0
    RecursiveType(fun f -> x <- f()) |> ignore
    equal 11 x

[<Fact>]
let ``test Type extension static methods work`` () =
    let disposed = ref false
    let disp = IDisposable.Create(fun () -> disposed.Value <- true)
    disp.Dispose ()
    equal true disposed.Value

[<Fact>]
let ``test Type extension properties work`` () =
    let c = SomeClass("John")
    equal "John Smith" c.FullName

[<Fact>]
let ``test Type extension methods work`` () =
    let c = SomeClass("John")
    c.NameTimes(1,2) |> equal "JohnJohnJohn"

[<Fact>]
let ``test Type extension methods with same name work`` () =
    let c = AnotherClass(3)
    equal "3" c.FullName

[<Fact>]
let ``test Type extension overloads work`` () =
    let c = AnotherClass(3)
    c.Overload("3") |> equal "33"
    c.Overload(3) |> equal 12

[<Fact>]
let ``test Extending different types with same name and same method works`` () =
    AnotherClass(5).Value2 |> equal 10
    NestedModule.AnotherClass(5).Value2 |> equal 40

[<Fact>]
let ``test Module, members and properties with same name don't clash`` () =
    StyleBuilderHelper.test() |> equal true

[<Fact>]
let ``test Module mutable properties work`` () =
    equal 10 Mutable.prop
    Mutable.prop <- 5
    equal 5 Mutable.prop

[<Fact>]
let ``test Accessing members of parent module with same name works`` () =
    equal 5 Same.Same.shouldEqual5

[<Fact>]
let ``test Accessing members of child module with same name works`` () =
    equal 10 Same.Same.shouldEqual10

[<Fact>]
let ``test Accessing members with same name as module works`` () =
    equal 20 Same.Same.shouldEqual20

[<Fact>]
let ``test Naming values with same name as module works`` () =
    equal 30 Same.Same.shouldEqual30

[<Fact>]
let ``test Lowercase type name from another file works`` () =
    let s = Util2.shape (4)
    s.Size |> equal 4

[<Fact>]
let ``test Overloaded constructor on lowercase type from another file works`` () =
    // Exercises the `shape__ctor_Z<hash>` overload-suffix casing across files
    let s1 = Util2.shape (4)
    let s2 = Util2.shape ("abc")
    s1.Size |> equal 4
    s2.Size |> equal 3

[<AttachMembers>]
type Direction() =
    static member Up = Util2.Direction.Up

[<Fact>]
let ``test Type with same name as type from another file works`` () =
    Direction.Up |> equal Util2.Direction.Up

[<Fact>]
let ``test Can access nested recursive function with mangled name`` () =
    Util.Bar.nestedRecursive 3 |> equal 10

[<Fact>]
let ``test Can access non nested recursive function with mangled name`` () =
    Util.nonNestedRecursive "ja" |> equal "jajaja"

[<Fact>]
let ``test Module members don't conflict with JS names`` () =
    Util.Int32Array |> Array.sum |> equal 3

[<Fact>]
let ``test Modules don't conflict with JS names`` () =
    Util.Float64Array.Float64Array |> Array.sum |> equal 7.

[<Fact>]
let ``test Binding doesn't shadow top-level values`` () = // See #130
    equal 10 Util.B.c
    equal 20 Util.B.D.d

[<Fact>]
let ``test Binding doesn't shadow top-level values (TestFixture)`` () = // See #130
    equal 10 B.c
    equal 20 B.D.d

[<Fact>]
let ``test Binding doesn't shadow top-level functions`` () = // See #130
    equal 4 Util.B.d
    equal 0 Util.B.D.e

[<Fact>]
let ``test Binding doesn't shadow top-level functions (TestFixture)`` () = // See #130
    equal 4 B.d
    equal 0 B.D.e

[<Fact>]
let ``test Setting a top-level value doesn't alter values at same level`` () = // See #130
    equal 15 Util.a
    equal 25 Util.B.a

[<Fact>]
let ``test Setting a top-level value doesn't alter values at same level (TestFixture)`` () = // See #130
    equal 15 a
    equal 25 B.a

[<Fact>]
let ``test Internal members can be accessed from other modules`` () = // See #163
    Internal.add 3 2 |> equal 5

[<Fact>]
let ``test Internal types can be accessed from other modules`` () = // See #163
    Internal.MyType.Subtract 3 2 |> equal 1

[<Fact>]
let ``test Type of if-then-else expression is correctly determined when 'then' branch throws`` () =
    let f () =
        if false then failwith "error" else 7

    f () |> equal 7

[<Fact>]
let ``test Type of if-then-else expression is correctly determined when 'else' branch throws`` () =
    let f () =
        if true then 7 else failwith "error"

    f () |> equal 7

[<Fact>]
let ``test Type of try-with expression is correctly determined when 'try' block throws`` () =
    let f () =
        try failwith "error" with | _ -> 7

    f () |> equal 7

[<Fact>]
let ``test Type of try-with expression is correctly determined when exception handler throws`` () =
    let f () =
        try 7 with | _ -> failwith "error"

    f () |> equal 7

// Custom exception for testing specific exception type handling
exception MyCustomException of string

[<Fact>]
let ``test try-with catches specific exception type`` () =
    let f () =
        try
            raise (MyCustomException "test error")
            0
        with
        | :? MyCustomException as ex ->
            match ex.Data0 with
            | "test error" -> 42
            | _ -> -1

    f () |> equal 42

[<Fact>]
let ``test try-with catches multiple specific exception types`` () =
    let f exnType =
        try
            match exnType with
            | 1 -> raise (MyCustomException "custom")
            | 2 -> raise (ArgumentException "arg")
            | _ -> failwith "generic"
            0
        with
        | :? MyCustomException -> 1
        | :? ArgumentException -> 2
        | _ -> 3

    f 1 |> equal 1
    f 2 |> equal 2
    f 3 |> equal 3

[<Fact>]
let ``test try-with with unmatched exception type reraises`` () =
    let mutable caught = ""
    try
        try
            raise (ArgumentException "inner")
        with
        | :? MyCustomException -> caught <- "custom"
    with
    | :? ArgumentException -> caught <- "arg"
    | _ -> caught <- "other"

    caught |> equal "arg"

[<Fact>]
let ``test ArgumentException with message and inner exception works`` () =
    let inner = exn "the inner cause"
    let ex = System.ArgumentException("outer message", inner)
    ex.Message |> equal "outer message"
    ex.InnerException.Message |> equal "the inner cause"

[<Fact>]
let ``test Exception InnerException is null when not provided`` () =
    let ex = System.ArgumentException("no inner")
    isNull (box ex.InnerException) |> equal true

[<Fact>]
let ``test TimeoutException preserves message and empty InnerException`` () =
    let ex = TimeoutException("timeout message")
    ex.Message |> equal "timeout message"
    isNull (box ex.InnerException) |> equal true
    let caught =
        try
            raise ex
            false
        with
        | :? TimeoutException as caught -> obj.ReferenceEquals(ex, caught)
    caught |> equal true

[<Fact>]
let ``test exceptions sharing a Python base retain distinct dotnet types`` () =
    let caught =
        try
            raise (FormatException("bad format"))
            "not caught"
        with
        | :? ArgumentException -> "argument"
        | :? FormatException as ex -> ex.Message
    caught |> equal "bad format"

#if FABLE_COMPILER
module private PythonExceptionBases =
    open Fable.Core.PyInterop

    let valueError: obj = import "ValueError" "builtins"
    let indexError: obj = import "IndexError" "builtins"
    let runtimeError: obj = import "RuntimeError" "builtins"
    let zeroDivisionError: obj = import "ZeroDivisionError" "builtins"
    let overflowError: obj = import "OverflowError" "builtins"
    let notImplementedError: obj = import "NotImplementedError" "builtins"
    let memoryError: obj = import "MemoryError" "builtins"
    let timeoutError: obj = import "TimeoutError" "builtins"
    let exceptionBase: obj = import "ExceptionBase" "fable_library.exception_bases"
    let legacyExceptionBase: obj = import "ExceptionBase" "fable_library.types"
    let timeoutReflection: Func<System.Type> = import "TimeoutException_reflection" "fable_library.system"
    let argumentNullReflection: Func<System.Type> = import "ArgumentNullException_reflection" "fable_library.system"

    [<Global("TimeoutError")>]
    type TimeoutError() = inherit Exception()

module private LegacyLibraryExports =
    open Fable.Core.PyInterop

    let comparerCreate: Func<Func<int, int, int>, System.Collections.Generic.IComparer<int>> =
        import "Comparer_1_Create_47C913C" "fable_library.system_collections_generic"

    let equalityComparerCreate: Func<Func<int, int, bool>, Func<int, int>, System.Collections.Generic.IEqualityComparer<int>> =
        import "EqualityComparer_1_Create_Z6EE254AB" "fable_library.system_collections_generic"

[<Fact>]
let ``test Comparer.Create exports used by older compilers still work`` () =
    let comparer = LegacyLibraryExports.comparerCreate.Invoke(Func<int, int, int>(fun x y -> compare y x))
    comparer.Compare(1, 2) |> equal 1

    let equalityComparer =
        LegacyLibraryExports.equalityComparerCreate.Invoke(Func<int, int, bool>(fun x y -> x <> y), Func<int, int>(fun x -> x + 1))

    equalityComparer.Equals(1, 1) |> equal false
    equalityComparer.GetHashCode(1) |> equal 2

[<Fact>]
let ``test Python ExceptionBase compatibility import preserves class identity`` () =
    obj.ReferenceEquals(PythonExceptionBases.exceptionBase, PythonExceptionBases.legacyExceptionBase) |> equal true

[<Fact>]
let ``test dotnet exceptions also match their Python exception bases`` () =
    let mappings: (exn * obj) list = [
        ArgumentException("message"), PythonExceptionBases.valueError
        ArgumentNullException("parameter", "message"), PythonExceptionBases.valueError
        ArgumentOutOfRangeException("parameter", "message"), PythonExceptionBases.valueError
        FormatException("message"), PythonExceptionBases.valueError
        IndexOutOfRangeException("message"), PythonExceptionBases.indexError
        InvalidOperationException("message"), PythonExceptionBases.runtimeError
        DivideByZeroException("message"), PythonExceptionBases.zeroDivisionError
        OverflowException("message"), PythonExceptionBases.overflowError
        NotImplementedException("message"), PythonExceptionBases.notImplementedError
        OutOfMemoryException("message"), PythonExceptionBases.memoryError
        TimeoutException("message"), PythonExceptionBases.timeoutError
    ]
    for ex, pythonBase in mappings do
        Fable.Core.PyInterop.pyInstanceof ex pythonBase |> equal true
        Fable.Core.PyInterop.pyInstanceof ex PythonExceptionBases.exceptionBase |> equal true
        ex.Message.Contains("message") |> equal true

[<Fact>]
let ``test Python TimeoutError handler catches dotnet TimeoutException`` () =
    let ex = TimeoutException("timeout message")
    let caught =
        try
            raise ex
            false
        with
        | :? PythonExceptionBases.TimeoutError as caught -> obj.ReferenceEquals(ex, caught)
    caught |> equal true

[<Fact>]
let ``test Python exception reflection preserves dotnet ancestry`` () =
    let timeoutType = PythonExceptionBases.timeoutReflection.Invoke()
    timeoutType.IsSubclassOf(typeof<Exception>) |> equal true
    let argumentNullType = PythonExceptionBases.argumentNullReflection.Invoke()
    argumentNullType.IsSubclassOf(typeof<ArgumentException>) |> equal true
    argumentNullType.IsSubclassOf(typeof<Exception>) |> equal true
#endif

[<Fact>]
let ``test use doesn't return on finally clause`` () = // See #211
    let foo() =
        use c = new DisposableFoo()
        c.Foo()
    foo() |> equal 5

[<Fact>]
let ``test use calls Dispose at the end of the scope`` () =
    let cell = ref 0
    let res =
        use c = new DisposableBar(cell)
        cell.Value
    res |> equal 10
    cell.Value |> equal 20

[<Fact>]
let ``test use calls Dispose (of an object expression) at the end of the scope`` () =
    let cell = ref 0
    let res =
        use c = createCellDiposable cell
        cell.Value
    res |> equal 10
    cell.Value |> equal 20

[<Fact>]
let ``test Unchecked.defaultof works`` () =
    Unchecked.defaultof<int> |> equal 0
    Unchecked.defaultof<int64> |> equal 0L
    Unchecked.defaultof<bigint> |> equal 0I
    Unchecked.defaultof<decimal> |> equal 0M
    Unchecked.defaultof<char> |> equal '\u0000'
    Unchecked.defaultof<DateTime> |> equal DateTime.MinValue
    Unchecked.defaultof<TimeSpan> |> equal (TimeSpan.FromMilliseconds 0.)
    Unchecked.defaultof<bool> |> equal false
    Unchecked.defaultof<string> |> equal null
    Unchecked.defaultof<Guid> |> equal Guid.Empty
    let x = ValueType()
    Unchecked.defaultof<ValueType> |> equal x
    x.X |> equal 0

[<Fact>]
let ``test Unchecked.defaultof works with tuples`` () = // See #2491
    // TODO: Non-struct tuples
    // let y: (int*int) = Unchecked.defaultof<_>
    // equal null (box y)
    let x: struct (int*int) = Unchecked.defaultof<_>
    equal (struct (0, 0)) x

[<Fact>]
let ``test nullArgCheck don't throw exception if argument is not null`` () =
    let expected = "hello"
    let value = nullArgCheck "arg1" expected
    equal expected value

[<Fact>]
let ``test nullArgCheck throws exception if argument is null`` () =
    throwsError "Value cannot be null. (Parameter 'str')" (fun () ->
        nullArgCheck "str" null
    )

[<Fact>]
let ``test invalidArg formats the message like .NET`` () =
    throwsError "This is invalid (Parameter 'arg')" (fun () ->
        invalidArg "arg" "This is invalid"
    )

[<Fact>]
let ``test invalidArg raises ArgumentException`` () =
    let caught =
        try
            invalidArg "arg" "This is invalid"
        with
        | :? System.ArgumentException as e -> e.Message
        | e -> "Unexpected exception: " + e.Message
    caught |> equal "This is invalid (Parameter 'arg')"

let private paramName (f: unit -> unit) =
    try
        f ()
        "no exception"
    with :? System.ArgumentException as e -> e.ParamName

[<Fact>]
let ``test ArgumentException.ParamName works`` () =
    paramName (fun () -> invalidArg "x" "m") |> equal "x"
    paramName (fun () -> nullArg "x") |> equal "x"
    System.ArgumentException("m", "x").ParamName |> equal "x"
    System.ArgumentException("m").ParamName |> isNull |> equal true
    System.ArgumentException().ParamName |> isNull |> equal true
    System.ArgumentException("m", exn "i").ParamName |> isNull |> equal true
    System.ArgumentException("m", "x", exn "i").ParamName |> equal "x"
    System.ArgumentNullException("x").ParamName |> equal "x"
    System.ArgumentNullException("x", "m").ParamName |> equal "x"
    System.ArgumentNullException().ParamName |> isNull |> equal true
    System.ArgumentOutOfRangeException("x").ParamName |> equal "x"
    System.ArgumentOutOfRangeException("x", "m").ParamName |> equal "x"
    System.ArgumentOutOfRangeException().ParamName |> isNull |> equal true

[<Fact>]
let ``test ArgumentException.ParamName of FSharp.Core errors works`` () =
    paramName (fun () -> List.head ([]: int list) |> ignore) |> equal "list"
    paramName (fun () -> List.take -1 [ 1 ] |> ignore) |> equal "count"
    paramName (fun () -> List.reduce (+) ([]: int list) |> ignore) |> equal "list"

[<Fact>]
let ``test ObjectDisposedException works`` () =
    let disposed = ObjectDisposedException("Mailbox")
    equal "Cannot access a disposed object.\nObject name: 'Mailbox'." (disposed.Message.Replace("\r", ""))
    equal "Mailbox" disposed.ObjectName
    equal "Custom\nObject name: 'Mailbox'." (ObjectDisposedException("Mailbox", "Custom").Message.Replace("\r", ""))
    let caught =
        try raise disposed
        with
        | :? ObjectDisposedException as e -> e.ObjectName
        | _ -> ""
    equal "Mailbox" caught
    let isInvalidOperation =
        try raise disposed
        with
        | :? InvalidOperationException -> true
        | _ -> false
    equal true isInvalidOperation

[<Fact>]
let ``test ObjectDisposedException with an inner exception works`` () =
    let inner = Exception("inner")
    let disposed = ObjectDisposedException("msg", inner)
    equal "msg" disposed.Message
    equal "inner" disposed.InnerException.Message
    equal true (isNull (ObjectDisposedException("x").InnerException))

[<Fact>]
let ``test ObjectDisposedException with a null message works`` () =
    let disposed = ObjectDisposedException("x", (null: string))
    equal "Cannot access a disposed object.\nObject name: 'x'." (disposed.Message.Replace("\r", ""))
    equal "x" disposed.ObjectName
    equal "Cannot access a disposed object." (ObjectDisposedException((null: string), Exception("inner")).Message)

[<Fact>]
let ``test ObjectDisposedException.ObjectName is never null`` () =
    let nullName = ObjectDisposedException(null: string)
    equal "Cannot access a disposed object." nullName.Message
    equal "" nullName.ObjectName
    let nullNameWithMessage = ObjectDisposedException(null, "msg")
    equal "msg" nullNameWithMessage.Message
    equal "" nullNameWithMessage.ObjectName
    equal "" (ObjectDisposedException("msg", Exception("inner")).ObjectName)
    equal "" (ObjectDisposedException("").ObjectName)

[<Fact>]
let ``test invalidOp raises InvalidOperationException`` () =
    let caught =
        try
            invalidOp "This is invalid"
        with
        | :? System.InvalidOperationException as e -> e.Message
        | e -> "Unexpected exception: " + e.Message
    caught |> equal "This is invalid"

# nowarn "26" //  This rule will never be matched (code 26)

[<Fact>]
let ``test Pattern matching optimization works (switch statement)`` () =
    let mutable x = ""
    let i = 4
    match i with
    | 1 -> x <- "1"
    | 2 -> x <- "2"
    | 3 | 4 -> x <- "3" // Multiple cases are allowed
    // | 5 | 6 as j -> x <- string j // This prevents the optimization
    | 4 -> x <- "4" // Unreachable cases are removed
    | _ -> x <- "?"
    equal "3" x

    match "Bye" with
    | "Hi" -> x <- "Bye"
    | "Bye" -> let h = "Hi" in x <- sprintf "%s there!" h
    | _ -> x <- "?"
    equal "Hi there!" x

    // Pattern matching with Int64/UInt64 is not converted to switch
    match 2L with
    | 1L -> x <- "1L"
    | 2L -> x <- "2L"
    | _ -> x <- "?"
    equal "2L" x

    // Pattern matching with boolean is not converted to switch
    match false with
    | true -> x <- "True"
    | false -> x <- "False"
    equal "False" x

    match MyEnum.One with
    | MyEnum.One -> x <- "One"
    | MyEnum.Two -> x <- "Two"
    | _ -> failwith "never"
    equal "One" x

[<Fact>]
let ``test Pattern matching optimization works (switch expression)`` () =
    let i = 4
    match i with
    | 1 -> "1"
    | 2 -> "2"
    | 3 | 4 -> "3"
    | _ -> "?"
    |> equal "3"

    match "Bye" with
    | "Hi" -> "Bye"
    | "Bye" -> let h = "Hi" in sprintf "%s there!" h
    | _ -> "?"
    |> equal "Hi there!"

    match MyEnum.One with
    | MyEnum.One -> "One"
    | MyEnum.Two -> "Two"
    | _ -> failwith "never"
    |> equal "One"

[<Fact>]
let ``test Pattern matching with same result for last pattern and wildcard works`` () = // #2357
    let x = 10
    let y =
        match x with
        | 1
        | 2
        | 3
        | 4
        | _ ->
            sideEffect()
            5
    equal 5 y

[<Fact>]
let ``test FSharpRef can be used in properties`` () = // See #521
    let r = ref false
    let x = TestRef r
    r.Value <- true
    match x with TestRef r2 -> r2.Value
    |> equal true

[<Fact>]
let ``test Recursive values work`` () = // See #237
    mutableValue |> equal 5
    recursive1()
    mutableValue |> equal 10

[<Fact>]
let ``test Module generic methods without arguments work`` () =
    let li = empty<string>
    Seq.length li |> equal 1

[<Fact>]
let ``test Public members of private modules can be accessed`` () = // See #696
    MyPrivateModule.publicFoo() |> equal "foo bar"

[<Fact>]
let ``test Public types of private modules can be accessed`` () = // See #841
    let thing = MyPrivateModule.Concrete() :> IInterface
    thing.Member "World" "Hello" |> equal "Hello World"

(*
[<Fact>]
let ``test Types declared in signature file work`` () = // See #754
    let t = Spaces.TRec.Create("haha", "hoho")
    t.Value |> equal "hahahoho"

[<Fact>]
let ``test Primary constructor of types from signature files work`` () = // See #571
    Spaces.Test(true).Status |> equal true
    Spaces.Test(false).Status |> equal false

[<Fact>]
let ``test Two types with same name in different folders work`` () = // See #781
    tempet.SayA.hello "Albert"
    |> equal "Hello Albert from SayA"
    tempet.SayB.hello "Albert"
    |> equal "Hello Albert from SayB"
*)

[<Fact>]
let ``test While with isNone doesn't hang with Some ()`` () =
    Trampoline.run (fun _ -> Trampoline.Break "hello") () |> ignore
    Trampoline.run (fun _ -> Trampoline.Break 42) () |> ignore
    Trampoline.run (fun _ -> Trampoline.Break ()) () |> ignore

[<Fact>]
let ``test Removing optional arguments not in tail position works`` () =
    Internal.MyType.Add(y=6) |> equal 26

[<Fact>]
let ``test Ignore shouldn't return value`` () = // See #1360
    let producer () = 7
    equal (box ()) (box(ignore(producer())))

[<Fact>]
let ``test Can import files specified via globbing patterns`` () = // See #1942
    Glob.hello "Albert"
    |> equal "Hello Albert from Glob"

[<Fact>]
let ``test Mutable variables can be passed by reference`` () =
    let a = 1
    let mutable b = 2
    incByRef a &b
    b |> equal 3
    addInRef a &b |> equal 4
    b |> equal 3
    setOutRef a &b
    b |> equal 1

[<Fact>]
let ``test Public mutable variables can be passed by reference`` () =
    let a = 1
    mutX <- 2
    incByRef a &mutX
    mutX |> equal 3
    addInRef a &mutX |> equal 4
    mutX |> equal 3
    setOutRef a &mutX
    mutX |> equal 1

[<Fact>]
let ``test Mutable fields can be passed by reference`` () =
    let a = 1
    let foo: MutableFoo = { x = 2 }
    incByRef a &foo.x
    foo.x |> equal 3
    addInRef a &foo.x |> equal 4
    foo.x |> equal 3
    setOutRef a &foo.x
    foo.x |> equal 1

[<Fact>]
let ``test Assigning to unit works`` () =
    let mutable value = 2
    let inline doit x (f: 'A -> 'T) =
        let mutable r = Unchecked.defaultof<_>
        r <- f x
        r

    doit "a" (fun a -> a + "b")
    |> equal "ab"

    doit 2 (fun x -> value <- value + x)
    value |> equal 4

type InliningMutationTest(l: int, r: int) =
    let mutable left = 0

    let call() =
        left <- l
        r

    member _.Run() =
        let right = call()
        left + right

let ``inlineData PR #2683`` =  [3, 2, 5; 5, 10, 15; 10, 20, 30]

[<Fact>]
let ``test Mutating variables is not postponed (functions) `` () =
    let runCase (l: int) (r: int) (expect: int) =
        let mutable left = 0
        let call() =
            left <- l
            r

        let run() =
            let right = call()
            left + right

        run() |> equal expect

    for (l, r, ``l + r``) in ``inlineData PR #2683`` do
        runCase l r ``l + r``

[<Fact>]
let ``test Mutating variables is not postponed (classes) `` () =
    let runCase (l: int) (r: int) (expect: int) =
        InliningMutationTest(l, r).Run() |> equal expect
        InliningMutationTest(l, r).Run() |> equal expect

    for (l, r, ``l + r``) in ``inlineData PR #2683`` do
        runCase l r ``l + r``

#nowarn "3370" // The use of 'incr' from the F# library is deprecated.
[<Fact>]
let ``test incr and decr works`` () =
    let value = ref 42
    let f x =
        incr x
        x.Value

    let g x =
        decr x
        x.Value


    f value |> equal 43
    g value |> equal 42

[<Fact>]
let ``test Records are hashable`` () =
    let key1 = {a = 1; b = 2; c = 3; d = 4; e = 5}
    let key2 = {a = 5; b = 4; c = 3; d = 2; e = 1}
    let map =
        Map.empty
        |> Map.add key1 10
        |> Map.add key2 20

    map.[key1] |> equal 10
    map.[key2] |> equal 20

let ``test Accessing union tags `` () =
    sprintf "%A" (Union_TestUnionTag 1) |> equal "Union_TestUnionTag 1"

type Type1 = { t1: string }

[<Fact>]
let ``test conditional expressions`` () = // See #2782
    let test (u2: U2<string, Type1>) =
        match u2 with
        | U2.Case1 s -> s
        | U2.Case2 s when s.t1 <> "" -> s.t1
        | _ -> ""

    test (U2.Case1 "x") |> equal "x"

type Æøå =
    | Union1 of string

[<Fact>]
let ``test unicode chars in identifiers are preserved`` () =
    let x = typeof<Æøå>.FullName
    x.Replace("+", ".") |> equal "Fable.Tests.Misc.Æøå"

[<Fact>]
let ``test System.Diagnostics.Stopwatch.Frequency works`` () =
    let x = System.Diagnostics.Stopwatch.Frequency
    x > 1000000L |> equal true

[<Fact>]
let ``test System.Diagnostics.Stopwatch.GetTimestamp works`` () =
    let freq = double System.Diagnostics.Stopwatch.Frequency
    let start = System.Diagnostics.Stopwatch.GetTimestamp()
    System.Threading.Thread.Sleep(10)
    let stop = System.Diagnostics.Stopwatch.GetTimestamp()
    let elapsedMs = (double (stop - start)) * 1000.0 / freq
    elapsedMs > 0 |> equal true

[<Fact>]
let ``test Stopwatch accumulates while running and after restart`` () =
    let sw = System.Diagnostics.Stopwatch()
    box sw :? System.Diagnostics.Stopwatch |> equal true
    sw.IsRunning |> equal false
    sw.ElapsedMilliseconds |> equal 0L
    sw.Start()
    sw.Start()
    System.Threading.Thread.Sleep(20)
    (sw.ElapsedMilliseconds > 0L) |> equal true
    (sw.Elapsed.TotalMilliseconds > 0.0) |> equal true
    let elapsedTicks = sw.ElapsedTicks
    (elapsedTicks > 0L) |> equal true
    sw.Stop()
    sw.Stop()
    let stopped = sw.ElapsedTicks
    (stopped >= elapsedTicks) |> equal true
    sw.Start()
    System.Threading.Thread.Sleep(20)
    sw.Stop()
    (sw.ElapsedTicks > stopped) |> equal true
    sw.Restart()
    sw.IsRunning |> equal true
    (sw.ElapsedTicks < stopped) |> equal true
    sw.Reset()
    sw.IsRunning |> equal false
    sw.ElapsedTicks |> equal 0L

[<Fact>]
let ``test Stopwatch timestamp units and elapsed time agree`` () =
    System.Diagnostics.Stopwatch.IsHighResolution |> equal true
    let frequency = System.Diagnostics.Stopwatch.Frequency
    let start = System.Diagnostics.Stopwatch.GetTimestamp()
    System.Threading.Thread.Sleep(20)
    let stop = System.Diagnostics.Stopwatch.GetTimestamp()
    let elapsed = System.Diagnostics.Stopwatch.GetElapsedTime(start, stop)
    (elapsed.TotalMilliseconds >= 10.0) |> equal true
    (System.Diagnostics.Stopwatch.GetElapsedTime(start).Ticks >= elapsed.Ticks) |> equal true
    let calculatedMilliseconds = float (stop - start) * 1000.0 / float frequency
    (abs (calculatedMilliseconds - elapsed.TotalMilliseconds) < 1.0) |> equal true

[<Fact>]
let ``test Module mutable values work`` () =
    Util.mutableValue <- 3
    Util.mutableValue |> equal 3
    Util.getValueTimes2() |> equal 6
    Util.Nested.getOuterValueTimes4() |> equal 12

[<Fact>]
let ``test Nested module mutable values work`` () =
    Util.Nested.nestedMutableValue <- "C"
    Util.Nested.nestedMutableValue |> equal "C"
    Util.Nested.getValueTimes2() |> equal "CC"
    Util.getNestedValueTimes3() |> equal "CCC"

[<Fact>]
let ``test Module mutable option values work`` () =
    Util.mutableValueOpt <- Some 3
    Util.mutableValueOpt.Value |> equal 3
    Util.mutableValueOpt <- None
    Util.mutableValueOpt.IsNone |> equal true

[<Fact>]
let ``test attached static getters works`` () =
    let result = FooWithAttachedMembers.Foo.Bar
    result |> equal 42

// Test class for static properties regression test
[<AttachMembers>]
type StaticPropertiesTestClass() =
    // Static backing field must come before members
    static let mutable backingField = "BackingValue"

    // Auto-properties with different types - these caused the backing field scoping issue
    static member val IntProperty: int = 42 with get, set
    static member val StringProperty: string = "DefaultValue" with get, set
    static member val BoolProperty: bool = true with get, set
    static member val FloatProperty: float = 3.14 with get, set

    // Explicit static property with custom logic
    static member ExplicitProperty
        with get() = 100
        and set(value) =
            if value < 0 then failwith "Value must be positive"

    // Mixed explicit property with backing storage - this also had scoping issues
    static member CustomProperty
        with get() = backingField
        and set(value: string) = backingField <- value.ToUpper()

    // Read-only explicit property
    static member ReadOnlyProperty
        with get() = "ReadOnlyValue"

[<Fact>]
let ``test static properties work correctly`` () =
    // Test auto-properties (these had the backing field scoping bug)
    StaticPropertiesTestClass.IntProperty |> equal 42
    StaticPropertiesTestClass.StringProperty |> equal "DefaultValue"
    StaticPropertiesTestClass.BoolProperty |> equal true
    StaticPropertiesTestClass.FloatProperty |> equal 3.14

    // Test setting auto-properties
    StaticPropertiesTestClass.IntProperty <- 123
    StaticPropertiesTestClass.StringProperty <- "NewValue"
    StaticPropertiesTestClass.BoolProperty <- false

    // Verify changes
    StaticPropertiesTestClass.IntProperty |> equal 123
    StaticPropertiesTestClass.StringProperty |> equal "NewValue"
    StaticPropertiesTestClass.BoolProperty |> equal false

    // Test explicit property
    StaticPropertiesTestClass.ExplicitProperty |> equal 100

    // Test custom property with backing field - this also had scoping issues
    StaticPropertiesTestClass.CustomProperty |> equal "BackingValue"
    StaticPropertiesTestClass.CustomProperty <- "lowercase"
    StaticPropertiesTestClass.CustomProperty |> equal "LOWERCASE"

    // Test read-only explicit property
    StaticPropertiesTestClass.ReadOnlyProperty |> equal "ReadOnlyValue"

[<Fact>]
let ``test exception variable captured in deferred zero-arg closure`` () =
    // Regression: Python deletes the `except ... as name` variable at the end of the
    // except block. A closure that captures it and is called *after* the block would
    // get a NameError. Fix: copy to `name_` inside the block and rename references.
    let getMsg =
        try
            failwith "boom"
            fun () -> "no error"
        with ex ->
            fun () -> ex.Message  // captured, called after block exits
    getMsg () |> equal "boom"

[<Fact>]
let ``test exception variable captured in deferred single-arg closure`` () =
    // Same fix, but the closure takes an argument (mirrors the AsyncRx `defer` pattern:
    // `with ex -> ofAsyncWorker (fun obv _ -> obv.OnErrorAsync ex)`).
    let sub =
        try
            failwith "boom"
            (fun (_: int) -> "no error")
        with ex ->
            (fun (_: int) -> ex.Message)  // lambda-with-arg captures ex
    sub 42 |> equal "boom"

[<Fact>]
let ``test lock is reentrant and returns the body value`` () =
    let key = obj()
    lock key (fun () -> lock key (fun () -> 42)) |> equal 42

[<Fact>]
let ``test lock releases after a body exception`` () =
    let key = obj()
    let mutable error = ""
    try
        lock key (fun () -> failwith "body")
    with ex ->
        error <- ex.Message
    equal "body" error
    lock key (fun () -> 42) |> equal 42

#if FABLE_COMPILER
module private LockRuntime =
    open Fable.Core.PyInterop

    type Threads =
        abstract trace: string array
        abstract errors: string array
        abstract first_entered: bool
        abstract second_attempted: bool
        abstract second_blocked: bool
        abstract threads_finished: bool
        abstract record: string -> unit
        abstract wait_release: unit -> bool
        abstract run: Action * Action -> unit

    type Storage =
        abstract stable: bool
        abstract count: int

    let makeThreads: Func<Threads> = import "make_threads" "./py/lock_runtime.py"
    let makeStorage: Func<Storage> = import "make_storage" "./py/lock_runtime.py"
    let makeKey: Func<obj> = import "make_key" "./py/lock_runtime.py"
    let makeCollidingKeys: Func<obj array> = import "make_colliding_keys" "./py/lock_runtime.py"

[<Fact>]
let ``test real threads share a lock and release after an exception`` () =
    let key = LockRuntime.makeKey.Invoke()
    let threads = LockRuntime.makeThreads.Invoke()
    let mutable error = ""
    let first = Action(fun () ->
        try
            lock key (fun () ->
                threads.record "first-enter"
                threads.wait_release() |> equal true
                threads.record "first-exit"
                failwith "body")
        with ex ->
            error <- ex.Message)
    let second = Action(fun () ->
        lock key (fun () -> threads.record "second-enter")
        threads.record "second-exit")
    threads.run(first, second)
    equal true threads.first_entered
    equal true threads.second_attempted
    equal true threads.second_blocked
    equal true threads.threads_finished
    equal [||] threads.errors
    equal [| "first-enter"; "first-exit"; "second-enter"; "second-exit" |] threads.trace
    equal "body" error
    lock key (fun () -> 42) |> equal 42

[<Fact>]
let ``test independent objects do not share a lock`` () =
    let keys = LockRuntime.makeCollidingKeys.Invoke()
    let threads = LockRuntime.makeThreads.Invoke()
    let first = Action(fun () ->
        lock keys.[0] (fun () ->
            threads.record "first-enter"
            threads.wait_release() |> equal true
            threads.record "first-exit"))
    let second = Action(fun () ->
        lock keys.[1] (fun () -> threads.record "second-enter")
        threads.record "second-exit")
    threads.run(first, second)
    equal true threads.first_entered
    equal true threads.second_attempted
    equal false threads.second_blocked
    equal true threads.threads_finished
    equal [||] threads.errors
    equal 4 threads.trace.Length

[<Fact>]
let ``test lock storage releases idle entries across new objects`` () =
    let iterations = 2048
    let storage = LockRuntime.makeStorage.Invoke()
    let before = storage.count
    lock (LockRuntime.makeKey.Invoke()) (fun () -> equal (before + 1) storage.count)
    for _ in 1 .. iterations do
        lock (LockRuntime.makeKey.Invoke()) (fun () -> 1) |> equal 1
    equal true storage.stable
    equal before storage.count

[<Fact>]
let ``test lock storage releases idle entries after exceptions`` () =
    let storage = LockRuntime.makeStorage.Invoke()
    let before = storage.count
    try
        lock (LockRuntime.makeKey.Invoke()) (fun () -> failwith "body")
    with _ -> ()
    equal before storage.count
#endif

[<Fact>]
let ``test A read of another file's mutable value is not moved past side effects`` () = // See #5156
    let before = MiscTestsHelper.trackedCalls
    MiscTestsHelper.track 1 |> ignore
    MiscTestsHelper.trackedCalls - before |> equal 1

[<Fact>]
let ``test Environment.ProcessorCount is at least 1`` () =
    System.Environment.ProcessorCount >= 1 |> equal true

[<Fact>]
let ``test Unchecked.withNull works`` () =
    Unchecked.withNull "a" |> equal "a"
