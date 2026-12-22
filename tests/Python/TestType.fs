module Fable.Tests.TypeTests

#nowarn "3535"

open System
open System.Runtime.InteropServices
open Fable.Core
open Util.Testing

// Check if custom attributes can be created
type MyAttribute() =
    inherit System.Attribute()

type ITest =
    interface
    end

type ITest2 =
    interface
    end

type ITest3 =
    abstract Add2: int * int -> int

type ITest4 =
    inherit ITest3
    abstract Add: int * int -> int

type TypeTest(s: string) =
    member _.Value = s
    interface ITest

type Type2Test(s: string) =
    member _.Value = s
    interface ITest

type Type3Test() =
    member _.Value = "Hi"
    interface ITest

type Type4Test() =
    inherit Type3Test()
    member _.Value2 = "Bye"
    interface ITest2

type Type5Test(greeting: string) =
    member _.Value = greeting
    member _.Overload(x) = x + x
    member _.Overload(x, y) = x + y

type Type8Test(?greeting) =
    member _.Value = defaultArg greeting "Hi"

type Type9Test() =
    inherit Type8Test()
    let foo = Type8Test("Hello")
    member _.Greet(name) = foo.Value + " " + name

type Type10BaseTest() =
    interface ITest4 with
        member _.Add2(x, y) = x - y
        member _.Add(x, y) = x + y

type Type10ChildTest() =
    inherit Type10BaseTest()

type RenderState =
    { Now: int
      Players: Map<int, string>
      Map: string }

type T4 = Type4Test

type Type6Test(x: int) =
    let mutable i = x
    member val Value1 = i with get, set
    member _.Value2 = i + i

    member _.Value3
        with get () = i * i
        and set (v) = i <- v

type Type7Test(a1, a2, a3) =
    let arr = [| a1; a2; a3 |]

    member _.Value
        with get (i) = arr.[i]
        and set (i) (v) = arr.[i] <- v

[<Fable.Core.AttachMembers>]
type TypeAttachedTest(a1, a2, a3) =
    let arr = [| a1; a2; a3 |]
    member _.Value1
        with get () = arr.[1]
        and set (v) = arr.[1] <- v
    member _.Value
        with get (i) = arr.[i]
        and set (i) (v) = arr.[i] <- v
    member _.Item
        with get (i) = arr.[i]
        and set (i) (v) = arr.[i] <- v

type ITestProps =
    abstract Value1: float with get, set
    abstract Value: int -> float with get, set
    abstract Item: int -> float with get, set

type PropsTest(arr: float[]) =
    interface ITestProps with
        member _.Value1
            with get () = arr.[1]
            and set (v) = arr.[1] <- v
        member _.Value
            with get (i) = arr.[i]
            and set (i) (v) = arr.[i] <- v
        member _.Item
            with get (i) = arr.[i]
            and set (i) (v) = arr.[i] <- v

type A =
    { thing: int }
    member x.show() = string x.thing
    static member show(x: A) = "Static: " + (string x.thing)

type B =
    { label: string }
    member x.show() = x.label
    static member show(x: B) = "Static: " + x.label

let inline show< ^T when ^T: (member show: unit -> string)> (x: ^T) : string = (^T: (member show: unit -> string) (x))

let inline showStatic< ^T when ^T: (static member show: ^T -> string)> (x: ^T) : string =
    (^T: (static member show: ^T -> string) (x))

[<AllowNullLiteral>]
type Serializable(?i: int) =
    let mutable deserialized = false
    let mutable publicValue = 1
    let mutable privateValue = defaultArg i 0

    member x.PublicValue
        with get () = publicValue
        and set (i) =
            deserialized <- true
            publicValue <- i

    override x.ToString() =
        sprintf "Public: %i - Private: %i - Deserialized: %b" publicValue privateValue deserialized

type SecondaryCons(x: int) =
    new() = SecondaryCons(5)
    member _.Value = x

// type SecondaryConsChild() =
//     inherit SecondaryCons()

type MultipleCons(x: int, y: int) =
    new() = MultipleCons(2, 3)
    new(x: int) = MultipleCons(x, 4)
    member _.Value = x + y

[<AbstractClass>]
type AbstractClassWithDefaults() =
    abstract MethodWithDefault: unit -> string
    default x.MethodWithDefault() = "Hello "

    abstract MustImplement: unit -> string

    member x.CallMethodWithDefault() =
        x.MethodWithDefault() + x.MustImplement()

type ConcreteClass() =
    inherit AbstractClassWithDefaults()
    override x.MustImplement() = "World!!"

type ConcreteClass2() =
    inherit AbstractClassWithDefaults()
    override x.MethodWithDefault() = "Hi "
    override x.MustImplement() = "World!!"

[<AbstractClass>]
type AbstractClass3() =
    abstract MyProp: int with get, set

type ConcreteClass3() =
    inherit AbstractClass3()
    let mutable v = 5

    override _.MyProp
        with get () = v
        and set (v2) = v <- v + v2

type ISomeInterface =
    abstract OnlyGetProp: int
    abstract OnlyProp: int
    abstract Sender: int with get, set

type XISomeInterface() =
    let mutable i = 0

    interface ISomeInterface with
        member x.OnlyGetProp = 0
        member x.OnlyProp = 3

        member x.Sender
            with get () = i
            and set i' = i <- i'

type IFoo =
    abstract Foo: unit -> string
    abstract Bar: string
    abstract MySetter: int with get, set

let mangleFoo (x: IFoo) = x.Foo()

type FooImplementor(i: int) =
    let mutable mut1 = 0
    let mutable mut2 = 5
    new() = FooImplementor(1)

    member x.Foo() = String.replicate i "foo"
    member x.Bar = "he"

    member x.MySetter
        with get () = mut1
        and set (v) = mut1 <- v + 2

    interface IFoo with
        member x.Foo() = x.Foo() + "bar"
        member x.Bar = x.Bar + "ho"

        member x.MySetter
            with get () = mut1 + mut2
            and set (v) = mut2 <- v + 3

type FooImplementorChild() =
    inherit FooImplementor(3)

[<AbstractClass>]
type AbstractFoo() =
    abstract member Foo2: unit -> string

    interface IFoo with
        member this.Foo() = this.Foo2() + "FOO"
        member x.Bar = ""

        member x.MySetter
            with get () = 0
            and set (v) = ()

type ChildFoo() =
    inherit AbstractFoo()
    override this.Foo2() = "BAR"

type BaseClass(x: int) =
    abstract member Init: unit -> int
    default _.Init() = x
    abstract member Prop: string
    default _.Prop = "base"

type ExtendedClass() =
    inherit BaseClass(5)
    override _.Init() = base.Init() + 2
    override _.Prop = base.Prop + "-extension"

type BaseClass2() =
    let field = 1
    member _.A() = field

type ExtendedClass2() =
    inherit BaseClass2()
    member _.A() = 2
    member _.B() = base.A()

type Employee =
    { name: string
      age: float
      location: Location }

and Location =
    { name: string
      mutable employees: Employee list }

[<Struct>]
type ValueType<'T> =
    new(v) = { value = v }
    val value: 'T
    member x.Value = x.value

[<Struct>]
type ValueType1<'T>(value: 'T) =
    member x.Value = value

[<Struct>]
type ValueType2(i: int, j: int) =
    member x.Value = i + j

type ValueType3 =
    struct
        val mutable public X: int
    end

[<Struct>]
type ValueTypeR =
    val mutable X: float
    new(x: float) = { X = x }
    member this.IsEmpty() = this.X < 0.0
    override this.ToString() = $"{this.X}"

[<Struct>]
type StructUnion = Value of string

type Point2D =
    struct
        val X: float
        val Y: float
        new(xy: float) = { X = xy; Y = xy }
    end

exception MyEx of int * string

type MyEx2(f: float) =
    inherit exn(sprintf "Code: %i" (int f))
    member _.Code = f

let failureMessage (error: exn) =
    match error with
    | Failure message -> Some message
    | _ -> None

type ThisContextInConstructor(v) =
    let f () = v
    member val Value = f

type DowncastTest(value: int) =
    member _.Value = value

    interface System.IDisposable with
        member _.Dispose() = ()

[<Class>]
type TypeWithClassAttribute =
    val Pos: int
    new(pos) = { Pos = pos }

// -------------------------------------------------------------
// Issue #1975: https://github.com/fable-compiler/Fable/issues/1975
// In previous version of Fable, using type with parameterized units of measure was causing an endless loops in the compiler

type TypeWithParameterizedUnitMeasureTest<[<Measure>] 't> =
    private
    | TypeWithParameterizedUnitMeasureTestType of float<'t>

    member this.Value =
        match this with
        | TypeWithParameterizedUnitMeasureTestType value -> value

let makeTypeWithParameterizedUnitMeasureTestType (value: float<_>) : TypeWithParameterizedUnitMeasureTest<_> =
    TypeWithParameterizedUnitMeasureTestType value

open FSharp.Data.UnitSystems.SI.UnitSymbols

type TypeWithParameterizedUnitMeasureTest_Test =
    { Field: TypeWithParameterizedUnitMeasureTest<m> }

// -------------------------------------------------------------

// Tested ported from https://github.com/fable-compiler/Fable/pull/1336/files
type TypeWithDefaultValueTest() =
    [<DefaultValue>]
    val mutable IntValue: int

    [<DefaultValue>]
    val mutable StringValue: string

    [<DefaultValue>]
    val mutable ObjValue: System.Collections.Generic.Dictionary<string, string>

type ClassWithDefaultValueInstanceFields =
    val X: int
    [<DefaultValue>]
    val mutable D: int
    [<DefaultValue>]
    val mutable S: string
    val Y: string
    new(x, y) = { X = x; Y = y }

[<Struct>]
type StructWithDefaultValueInstanceField =
    val X: int
    [<DefaultValue(false)>]
    val mutable D: int
    val Y: string
    new(x, y) = { X = x; Y = y }

type ClassWithDefaultValueStaticAndInstanceFields =
    [<DefaultValue>]
    static val mutable private count: int
    val X: int
    [<DefaultValue>]
    val mutable D: int
    val Y: int
    new(x, y) = { X = x; Y = y }
    static member Count
        with get () = ClassWithDefaultValueStaticAndInstanceFields.count
        and set v = ClassWithDefaultValueStaticAndInstanceFields.count <- v

[<Struct>]
type NestedStruct =
    val A: float
    val B: bool
    new(a, b) = { A = a; B = b }

[<Struct>]
type TopLevelStruct =
    val A: float
    val B: NestedStruct
    new(a, b) = { A = a; B = b }

type Default1 = int

type Distinct1 =
    // Overloads only distinguished by generic constrain work, see #1908
    static member inline Distinct1(x: ^``Collection<'T>``, _impl: Default1) : '``Collection<'T>`` =
        (^``Collection<'T>``: (static member Distinct1: _ -> _) x)

    static member inline Distinct1(_: ^t when ^t: null and ^t: struct, _mthd: Default1) = id //must

    // Overloads only distinguished by struct tuple work, see #2417
    static member OfList(_elements: list<'K * 'V>) = ()
    static member OfList(_elements: list<struct ('K * 'V)>) = ()

type DelegateOverloads =
    static member Apply(f: int -> int, x: int) = f x
    static member Apply(f: System.Func<int, int>, x: int) = f.Invoke x + 100
    static member Apply(f: int -> int -> int, x: int) = f x x
    static member Apply(f: System.Func<int, int, int>, x: int) = f.Invoke(x, x) + 100
    static member Apply(f: System.Action<int>, x: int) =
        f.Invoke x
        x + 200

type NestedDelegateOverloads =
    static member C(f: System.Func<int, int> -> int) = "fn:" + string (f (System.Func<int, int>(fun x -> x + 1)))
    static member C(f: System.Func<int, int, int>) = "del:" + string (f.Invoke(1, 2))

type GenericNestedDelegateOverloads<'T> =
    static member C(f: System.Func<'T, 'T> -> 'T, x: 'T) = f (System.Func<'T, 'T>(id))
    static member C(f: System.Func<'T, 'T, 'T>, x: 'T) = f.Invoke(x, x)

type ConstrainedDelegateOverloads =
    static member N<'U when 'U: comparison and 'U: null>(f: System.Func<'U, int>) = "one"
    static member N<'A, 'B when 'A: comparison and 'B: null>(f: System.Func<'A, 'B, int>) = "two"

let inline applyDelegateOverload< ^T, ^F when ^T: (static member Apply: ^F * int -> int)> (f: ^F) (x: int) =
    (^T: (static member Apply: ^F * int -> int) (f, x))

type ReturnTypeInject =
    [<AllowOverloadOnReturnType>] static member Pure(value: 'T) : 'T list = [ value ]
    [<AllowOverloadOnReturnType>] static member Pure(value: 'T) : 'T option = Some value

type ReturnTypeConverter(factor: int) =
    [<AllowOverloadOnReturnType>] member _.Get(x: int) : int = x * factor
    [<AllowOverloadOnReturnType>] member _.Get(x: int) : string = string (x * factor) + "s"
    [<AllowOverloadOnReturnType>] member _.NoArg() : int = factor
    [<AllowOverloadOnReturnType>] member _.NoArg() : string = "f" + string factor

type ReturnTypeBox<'T>(value: 'T) =
    [<AllowOverloadOnReturnType>] member _.Unwrap(other: 'T) : 'T list = [ value; other ]
    [<AllowOverloadOnReturnType>] member _.Unwrap(_other: 'T) : 'T option = Some value

type ReturnTypeMixed() =
    [<AllowOverloadOnReturnType>] member _.N(i: int) : string = "n" + string i
    [<AllowOverloadOnReturnType>] member _.N(i: int) : int = i + 10
    member _.N(i: int, s: string) : string = s + "n" + string i

type ReturnTypeGen =
    [<AllowOverloadOnReturnType>] static member Wrap(x: 'T) : 'T list = [ x ]
    [<AllowOverloadOnReturnType>] static member Wrap(_x: 'T) : 'U list = []

type ReturnTypeGenBox<'A>(a: 'A) =
    [<AllowOverloadOnReturnType>] member _.Pair(x: 'T) : ('A * 'T) list = [ (a, x) ]
    [<AllowOverloadOnReturnType>] member _.Pair(_x: 'T) : ('A * 'U) list = []

[<AutoOpen>]
module ReturnTypeExtensions =
    type System.String with
        [<AllowOverloadOnReturnType>] member this.Append(a: int) : int = this.Length + a
        [<AllowOverloadOnReturnType>] member this.Append(a: int) : string = this + string a

type ReturnTypeScale =
    [<AllowOverloadOnReturnType>] static member private Apply(x: int) : int = x * 100
    [<AllowOverloadOnReturnType>] static member Apply(x: int) : string = "p" + string (ReturnTypeScale.Apply(x): int)

type ReturnTypeSwappedGenerics =
    [<AllowOverloadOnReturnType>] static member private Pick<'A, 'B>(x: obj, _y: obj) : 'A = unbox<'A> x
    [<AllowOverloadOnReturnType>] static member Pick<'B, 'A>(_x: obj, y: obj) : 'A = unbox<'A> y
    static member First() : int = ReturnTypeSwappedGenerics.Pick<int, string>(box 1, box "s")

type ReturnTypeDelegates =
    [<AllowOverloadOnReturnType>] static member Make(x: int) : System.Func<int, int> = System.Func<int, int>(fun y -> x * y)
    [<AllowOverloadOnReturnType>] static member Make(x: int) : System.Func<int, string> = System.Func<int, string>(fun y -> string (x - y))

[<Mangle>]
type IReturnTypeReader =
    [<AllowOverloadOnReturnType>] abstract Read: key: string -> int
    [<AllowOverloadOnReturnType>] abstract Read: key: string -> string

type ReturnTypeReader() =
    interface IReturnTypeReader with
        member _.Read(key: string) : int = key.Length
        member _.Read(key: string) : string = key + key

[<Mangle>]
type IReturnTypeUnitReader =
    [<AllowOverloadOnReturnType>] abstract Get: unit -> int
    [<AllowOverloadOnReturnType>] abstract Get: unit -> string

type ReturnTypeUnitReader() =
    interface IReturnTypeUnitReader with
        member _.Get() : int = 1
        member _.Get() : string = "one"

[<Mangle>]
type IReturnTypeMixed =
    [<AllowOverloadOnReturnType>] abstract M: int -> string
    [<AllowOverloadOnReturnType>] abstract M: int -> int
    abstract M: int * string -> string

type ReturnTypeMixedImpl() =
    interface IReturnTypeMixed with
        member _.M(i: int) : string = "str" + string i
        member _.M(i: int) : int = i + 1
        member _.M(i: int, s: string) : string = s + string i

[<AbstractClass>]
type ReturnTypeParser() =
    [<AllowOverloadOnReturnType>] abstract Parse: s: string -> int
    [<AllowOverloadOnReturnType>] abstract Parse: text: string -> bool

type ReturnTypeDerivedParser() =
    inherit ReturnTypeParser()
    [<AllowOverloadOnReturnType>] override _.Parse(s: string) : int = s.Length
    [<AllowOverloadOnReturnType>] override _.Parse(text: string) : bool = text = "true"

[<AbstractClass>]
type ReturnTypeGenericSource<'T>() =
    [<AllowOverloadOnReturnType>] abstract Get: i: int -> 'T list
    [<AllowOverloadOnReturnType>] abstract Get: i: int -> 'T option

type ReturnTypeStringSource() =
    inherit ReturnTypeGenericSource<string>()
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : string list = [ string i ]
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : string option = Some(string i)

[<AbstractClass>]
type ReturnTypeShape() =
    [<AllowOverloadOnReturnType>] abstract Area: unit -> int
    [<AllowOverloadOnReturnType>] abstract Area: unit -> string

type ReturnTypeSquare(side: int) =
    inherit ReturnTypeShape()
    [<AllowOverloadOnReturnType>] override _.Area() : int = side * side
    [<AllowOverloadOnReturnType>] override _.Area() : string = "sq" + string side

[<AbstractClass>]
type ReturnTypeGenMaker() =
    [<AllowOverloadOnReturnType>] abstract Make: x: 'T -> 'T list
    [<AllowOverloadOnReturnType>] abstract Make: x: 'T -> 'U list

type ReturnTypeListMaker() =
    inherit ReturnTypeGenMaker()
    [<AllowOverloadOnReturnType>] override _.Make(x: 'X) : 'X list = [ x; x ]
    [<AllowOverloadOnReturnType>] override _.Make(_x: 'X) : 'Y list = []

type ReturnTypeGenericBase<'T>(value: 'T) =
    [<AllowOverloadOnReturnType>] abstract Get: int -> 'T
    [<AllowOverloadOnReturnType>] default _.Get(_i: int) : 'T = value
    [<AllowOverloadOnReturnType>] abstract Get: int -> 'T list
    [<AllowOverloadOnReturnType>] default _.Get(_i: int) : 'T list = [ value ]

type ReturnTypeIntMiddle() =
    inherit ReturnTypeGenericBase<int>(7)
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int = i + 1
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int list = [ i; i ]

type ReturnTypeIntLeaf() =
    inherit ReturnTypeIntMiddle()
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int list = (base.Get(i): int list) @ [ 99 ]
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int = (base.Get(i): int) * 100

[<AbstractClass>]
type ReturnTypeSlotBase() =
    [<AllowOverloadOnReturnType>] abstract Get: int -> int
    [<AllowOverloadOnReturnType>] default _.Get(i: int) : int = i

type ReturnTypeSlotMiddle() =
    inherit ReturnTypeSlotBase()
    [<AllowOverloadOnReturnType>] abstract Get: int -> string
    [<AllowOverloadOnReturnType>] default _.Get(i: int) : string = "a1-" + string i
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int = i * 10

type ReturnTypeSlotLeaf() =
    inherit ReturnTypeSlotMiddle()
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int = (base.Get(i): int) + 1
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : string = (base.Get(i): string) + "!"

[<AbstractClass>]
type ReturnTypeGenSlotBase<'T>(v: 'T) =
    [<AllowOverloadOnReturnType>] abstract Get: int -> 'T
    [<AllowOverloadOnReturnType>] default _.Get(_i: int) : 'T = v

type ReturnTypeGenSlotMiddle<'T>(v: 'T) =
    inherit ReturnTypeGenSlotBase<string>("gb")
    [<AllowOverloadOnReturnType>] abstract Get: int -> 'T
    [<AllowOverloadOnReturnType>] default _.Get(_i: int) : 'T = v
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : string = (base.Get(i): string) + "-gm"

type ReturnTypeGenSlotLeaf() =
    inherit ReturnTypeGenSlotMiddle<int>(42)
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : int = (base.Get(i): int) + 1
    [<AllowOverloadOnReturnType>] override _.Get(i: int) : string = (base.Get(i): string) + "!"

type InfoA = { Foo: string }

type InfoB = { InfoA: InfoA; Bar: string }

[<AbstractClass>]
type InfoAClass(info: InfoA) =
    abstract WithInfo: InfoA -> InfoAClass
    member _.Foo = info.Foo
    member this.WithFoo foo = this.WithInfo({ info with Foo = foo })

type InfoBClass(info: InfoB) =
    inherit InfoAClass(info.InfoA)

    override this.WithInfo(infoA) =
        InfoBClass({ info with InfoA = infoA }) :> InfoAClass

type FooInterface =
    abstract Foo: string with get, set
    abstract DoSomething: f: (float -> float -> float) * v: float -> float
    abstract Item: int -> char with get, set
    abstract Sum: [<ParamArray>] items: string [] -> string

[<Fable.Core.Mangle>]
type BarInterface =
    abstract Bar: string with get, set
    abstract DoSomething: f: (float -> float -> float) * v: float -> float
    abstract Item: int -> char with get, set
    abstract Item: char -> bool with get
    abstract Sum: [<ParamArray>] items: string [] -> string

[<AbstractClass>]
type FooAbstractClass(x: float) =
    member _.Value = x
    member _.DoSomething(x, y) = x * y
    abstract DoSomething: float -> float

type FooClass(x) =
    inherit FooAbstractClass(5.)
    let mutable x = x
    override this.DoSomething(x) = this.DoSomething(x, this.Value)

    static member ChangeChar(s: string, i: int, c: char) =
        s.ToCharArray()
        |> Array.mapi (fun i2 c2 -> if i = i2 then c else c2)
        |> String

    interface FooInterface with
        member _.Foo
            with get () = x
            and set (y) = x <- y

        member this.DoSomething(f, x) =
            let f = f x
            let x = f 2.
            let y = f 8.
            this.DoSomething(x + y)

        member _.Item
            with get (i) = x.[i]
            and set i c = x <- FooClass.ChangeChar(x, i, c)

        member _.Sum(items) =
            Array.reduce (fun x y -> x + y + x + y) items

[<AbstractClass>]
type BarAbstractClass(x: float) =
    member _.Value = x
    member _.DoSomething(x, y) = x ** y
    abstract DoSomething: float -> float

type BarClass(x) =
    inherit BarAbstractClass(10.)
    let mutable x = x
    override this.DoSomething(x) = this.DoSomething(x, this.Value)

    interface BarInterface with
        member _.Bar
            with get () = x
            and set (y) = x <- y

        member this.DoSomething(f, x) =
            let f = f x
            let x = f 4.5
            let y = f 7.
            this.DoSomething(x - y)

        member _.Item
            with get (i) = x.[i]
            and set i c = x <- FooClass.ChangeChar(x, i + 1, c)

        member _.Item
            with get (c) = x.ToCharArray() |> Array.exists ((=) c)

        member _.Sum(items) =
            Array.reduce (fun x y -> x + x + y + y) items

type Interface2 =
    abstract Value: int
    abstract Add: unit -> int

type Interface1 =
    abstract Create: int -> Interface2

type MixedThese(x: int) =
    member _.Value = x

    interface Interface1 with
        member this1.Create(y: int) =
            { new Interface2 with
                member _.Value = y
                member this2.Add() = this1.Value + this2.Value }

let areEqual (x: obj) (y: obj) = x = y

type MyUnion1 =
    | Foo of int * int
    | Bar of float
    | Baz

type MyUnion2 =
    | Foo of int * int
    override _.ToString() = "ffff"

type MyRecord1 = { Foo: int; Bar: string }
type MyRecord2 = { Foo: int; Bar: string }

type SubclassTest1() =
    class
    end

type SubclassTest2() =
    inherit SubclassTest1()

type SubclassTest3() =
    inherit SubclassTest2()

[<Measure>]
type a

[<Measure>]
type b

[<Measure>]
type c = a * b

[<Measure>]
type d = a / b

type MeasureTest<[<Measure>] 'T> = { X: float<'T> }
type MeasureTestGen<[<Measure>] 'T, 'V> = { X: float<'T>; Y: 'V }

type MeasureTest1_ = { Y: MeasureTestGen<a, int> }
type MeasureTest1 = { Y: MeasureTest<a * b> }
type MeasureTest2 = { Y: float<c> }
type MeasureTest3 = { Y: MeasureTest<a / b> }
type MeasureTest4 = { Y: float<d> }

// Check that types with product measures compile, see #2532
type MeasureTest5 = { Y: MeasureTest<c> }
type MeasureTest6 = { Y: MeasureTest<d> }

type EnumFoo =
    | Foo = 0
    | Bar = 1

[<AbstractClass>]
type MangledAbstractClass1() =
    class
    end

[<AbstractClass>]
type MangledAbstractClass2(v: int) =
    inherit MangledAbstractClass1()
    abstract MyMethod: int -> int
    default _.MyMethod(x: int) = x * v

[<AbstractClass>]
type MangledAbstractClass3(v) =
    inherit MangledAbstractClass2(v + 3)

[<AbstractClass>]
type MangledAbstractClass4(v) =
    inherit MangledAbstractClass3(v + 4)
    override _.MyMethod(x: int) = base.MyMethod(x) - v

[<AbstractClass>]
type MangledAbstractClass5(v) =
    inherit MangledAbstractClass4(v + 5)
    override _.MyMethod(x: int) = base.MyMethod(x) + v + 7

[<AbstractClass>]
type AbstractClassWithResizeArrayProp() =
    abstract Warnings: ResizeArray<string> with get

type ConcreteClass1() =
    inherit MangledAbstractClass5(2)

// Generic abstract class with members - regression test for Python name-mangling
// where abstract stubs and overrides produced mismatched names for generic arities.
[<AbstractClass>]
type GenericAbstractRunner<'A, 'B>() =
    abstract Encode: 'A -> string
    abstract Decode: string -> 'A
    abstract MapAToB: 'A -> 'B
    abstract SomeProp: int with get

type ConcreteGenericRunner() =
    inherit GenericAbstractRunner<int, string>()
    override _.Encode(a: int) = string a
    override _.Decode(s: string) = int s
    override _.MapAToB(a: int) = string a
    override _.SomeProp = 42

// See #3895 - super call in multi-level generic class hierarchy used wrong mangled name
type IGenericAttach3895<'C> =
    abstract Attach: 'C -> unit

[<AbstractClass>]
type GenericAttachBase3895<'C>(log: ResizeArray<string>) =
    abstract Attach: 'C -> unit
    default _.Attach(_owner: 'C) = log.Add("Base")

    interface IGenericAttach3895<'C> with
        member this.Attach(owner: 'C) = this.Attach(owner)

type GenericAttachMid3895<'Container>(log: ResizeArray<string>) =
    inherit GenericAttachBase3895<'Container>(log)
    override this.Attach(owner) =
        base.Attach(owner)
        log.Add("Mid")

type GenericAttachLeaf3895(log: ResizeArray<string>) =
    inherit GenericAttachMid3895<string>(log)
    override this.Attach(owner) =
        base.Attach(owner)
        log.Add("Leaf")

type IndexedProps(v: int) =
    let mutable v = v
    member _.Item with get (v2: int) = v + v2 and set v2 (s: string) = v <- v2 + int s
    member _.Item with get (v2: float) = float v + v2 / 2.

[<Interface>]
type ITesting =
    static member Testing x = x

type IOne =
    static abstract member GetSum: int * int -> int
    static abstract member GetOne: unit -> int
    static abstract member Two: int

type IAddable<'T when 'T :> IAddable<'T>> =
    static abstract (+): 'T * 'T -> 'T

type IOneChild =
    inherit IOne

type I32() =
    interface IOneChild

    interface IOne with
        static member GetSum(x, y) = x + y
        static member GetOne() = 1
        static member Two = 2

type Num =
    { V: int }

    interface IAddable<Num> with
        static member (+)(a: Num, b: Num) = { V = a.V + b.V }

let inline getSum<'T when 'T :> IOne>() = 'T.GetSum(1, 2)
let inline getOne<'T when 'T :> IOne>() = 'T.GetOne()
let inline getTwo<'T when 'T :> IOne>() = 'T.Two
let inline add<'T when 'T :> IAddable<'T>> (a: 'T) (b: 'T) = a + b
let inline getOneOfChild<'T when 'T :> IOneChild>() = 'T.GetOne()
let inline addAndGetOne<'T, 'U when 'T :> IAddable<'T> and 'U :> IOne> (a: 'T) (b: 'T) = a + b, 'U.GetOne()

[<AttachMembersAttribute>]
type MyOptionalClass(?arg1: float, ?arg2: string, ?arg3: int) =
    member val P1 = defaultArg arg1 1.0
    member val P2 = defaultArg arg2 "1"
    member val P3 = defaultArg arg3 1

type VeryOptionalInterface =
    abstract Bar: int option
    abstract Baz: bool option
    abstract Bax: float option
    abstract Wrapped: unit option
    abstract Foo: string option with get, set
    abstract Fn: (int -> int -> int) option
    abstract Fn2: (int -> int -> int)

type VeryOptionalClass () =
    let mutable foo = "ab"
    interface VeryOptionalInterface with
        member _.Bar = Some 3
        member _.Baz = None
        member _.Wrapped = Some ()
        member _.Bax =
            let mutable h = ["6"] |> List.tryHead
            h |> Option.map float
        member _.Foo
            with get() = Some foo
            and set(v) = foo <- match v with Some v -> foo + v | None -> foo
        member _.Fn = Some (+)
        member _.Fn2 = (*)

type StaticClass =
    [<NamedParams>]
    static member NamedParams(foo: string, ?bar: int) = int foo + (defaultArg bar -3)
    [<NamedParams>]
    static member NamedParams(?name : string, ?age: int) =
        let name = defaultArg name "John"
        let age = defaultArg age 30
        $"%s{name} is %d{age} years old"
    static member FSharpOptionalParam(?value: bool) = defaultArg value true
    static member FSharpOptionalParam2(?value: unit) = Option.isSome value
    static member DefaultParam([<Optional; DefaultParameterValue(true)>] value: bool) = value
    static member DefaultParam2([<Optional>] value: Nullable<int>) = if value.HasValue then value.Value + 2 else 3
    static member DefaultNullParam([<Optional; DefaultParameterValue(null:obj)>] x: obj) = x
    static member inline InlineAdd(x: int, ?y: int) = x + (defaultArg y 2)

type Model = unit

let update (model: Model) =
    model, ()

[<Fact>]
let ``test Unit arguments work`` () =
    update () |> equal ((), ())

[<Fact>]
let ``test Optional arguments work`` () =
    let x = MyOptionalClass(?arg2 = Some "2")
    (x.P1, x.P2, x.P3) |> equal (1.0, "2", 1)
    let y = MyOptionalClass(2.0)
    (y.P1, y.P2, y.P3) |> equal (2.0, "1", 1)
    let z = MyOptionalClass(?arg3 = Some 2)
    (z.P1, z.P2, z.P3) |> equal (1.0, "1", 2)

[<Fact>]
let ``test Can implement interface optional properties`` () =
    let veryOptionalValue = VeryOptionalClass() :> VeryOptionalInterface
    veryOptionalValue.Bar |> equal (Some 3)
    veryOptionalValue.Baz |> Option.isSome |> equal false
    veryOptionalValue.Wrapped |> Option.isSome |> equal true
    veryOptionalValue.Bax |> equal (Some 6.)
    veryOptionalValue.Foo <- Some "z"
    veryOptionalValue.Foo |> equal (Some "abz")
    veryOptionalValue.Foo <- None
    veryOptionalValue.Foo |> equal (Some "abz")
    let fn = veryOptionalValue.Fn
    let fn2 = veryOptionalValue.Fn2
    let f1 = fn |> Option.map (fun f -> f 6 9) |> Option.defaultValue -3
    let f2 = match fn with Some f -> f 1 8 | None -> -5
    f1 + f2 - fn2 9 3 |> equal -3

[<Fact>]
let ``test Can implement interface optional properties with object expression`` () =
    let veryOptionalValue =
        let mutable foo = "ab"
        { new VeryOptionalInterface with
            member _.Bar = Some 3
            member _.Baz = None
            member _.Wrapped = Some ()
            member _.Bax = ["6"] |> List.tryHead |> Option.map float
            member _.Foo
                with get() = Some foo
                and set(v) = foo <- match v with Some v -> foo + v | None -> foo
            member _.Fn = Some (+)
            member _.Fn2 = (*)
        }

    veryOptionalValue.Bar |> equal (Some 3)
    veryOptionalValue.Baz |> Option.isSome |> equal false
    veryOptionalValue.Wrapped |> Option.isSome |> equal true
    veryOptionalValue.Bax |> equal (Some 6.)
    veryOptionalValue.Foo <- Some "z"
    veryOptionalValue.Foo |> equal (Some "abz")
    veryOptionalValue.Foo <- None
    veryOptionalValue.Foo |> equal (Some "abz")
    let fn = veryOptionalValue.Fn
    let fn2 = veryOptionalValue.Fn2
    let f1 = fn |> Option.map (fun f -> f 6 9) |> Option.defaultValue -3
    let f2 = match fn with Some f -> f 1 8 | None -> -5
    f1 + f2 - fn2 9 3 |> equal -3

[<Fact>]
let ``test Optional named params work`` () =
    StaticClass.NamedParams(foo="5", bar=4) |> equal 9
    StaticClass.NamedParams(foo="3", ?bar=Some 4) |> equal 7
    StaticClass.NamedParams(foo="14") |> equal 11
    StaticClass.NamedParams() |> equal "John is 30 years old"

[<Fact>]
let ``test Mutable function bindings accept replacement callbacks`` () =
    let mutable callback = fun (initial: int) -> initial + 1
    let replace (replacement: int -> int) = callback <- replacement
    callback 3 |> equal 4
    replace (fun differentName -> differentName * 2)
    callback 3 |> equal 6

[<Fact>]
let ``test F# optional param works`` () =
    let mutable f1 = fun (v: bool) ->
        StaticClass.FSharpOptionalParam(value=v)
    let mutable f2 = fun (v: bool option) ->
        StaticClass.FSharpOptionalParam(?value=v)
    StaticClass.FSharpOptionalParam() |> equal true
    StaticClass.FSharpOptionalParam(true) |> equal true
    StaticClass.FSharpOptionalParam(false) |> equal false
    StaticClass.FSharpOptionalParam(?value=None) |> equal true
    StaticClass.FSharpOptionalParam(?value=Some true) |> equal true
    StaticClass.FSharpOptionalParam(?value=Some false) |> equal false
    f1 true |> equal true
    f1 false |> equal false
    None |> f2 |> equal true
    Some false |> f2 |> equal false
    Some true |> f2 |> equal true

[<Fact>]
let ``test F# optional param works with no-wrappable options`` () =
    let mutable f1 = fun (v: unit) ->
        StaticClass.FSharpOptionalParam2(value=v)
    let mutable f2 = fun (v: unit option) ->
        StaticClass.FSharpOptionalParam2(?value=v)
    StaticClass.FSharpOptionalParam2() |> equal false
    StaticClass.FSharpOptionalParam2(()) |> equal true
    StaticClass.FSharpOptionalParam2(?value=None) |> equal false
    StaticClass.FSharpOptionalParam2(?value=Some ()) |> equal true
    f1 () |> equal true
    None |> f2 |> equal false
    Some () |> f2 |> equal true

[<Fact>]
let ``test DefaultParameterValue works`` () =
    StaticClass.DefaultParam() |> equal true
    StaticClass.DefaultParam(true) |> equal true
    StaticClass.DefaultParam(false) |> equal false

    StaticClass.DefaultParam2(5) |> equal 7
    StaticClass.DefaultParam2(Nullable()) |> equal 3
    StaticClass.DefaultParam2() |> equal 3

[<Fact>]
let ``test DefaultParameterValue works with null`` () = // See #3326
    StaticClass.DefaultNullParam() |> isNull |> equal true
    StaticClass.DefaultNullParam(5) |> isNull |> equal false

[<Fact>]
let ``test Inlined methods can have optional arguments`` () =
    StaticClass.InlineAdd(2, 3) |> equal 5
    StaticClass.InlineAdd(5) |> equal 7

// TODO: This test produces different results in Fable and .NET
// See Fable.Transforms.FSharp2Fable.TypeHelpers.makeTypeGenArgs
// [<Fact>]
//let ``test Reflection for types with measures work`` () =
//     Reflection.FSharpType.GetRecordFields(typeof<MeasureTest1_>)
//     |> Array.item 0
//     |> fun fi -> fi.PropertyType.GetGenericArguments().Length
//     |> equal 1

[<Fact>]
let ``test Indexed properties work`` () =
    let f = IndexedProps(5)
    f[4] |> equal 9
    f[3] <- "6"
    f[4] |> equal 13
    f[4.] |> equal 11

[<Fact>]
let ``test Static interface members work`` () =
    let a = ITesting.Testing 5
    a |> equal 5

[<Fact>]
let ``test Static interface calls work`` () =
    getOne<I32>() |> equal 1
    getTwo<I32>() |> equal 2
    getSum<I32>() |> equal 3
    add { V = 1 } { V = 2 } |> equal { V = 3 }
    getOneOfChild<I32>() |> equal 1
    addAndGetOne<Num, I32> { V = 1 } { V = 2 } |> equal ({ V = 3 }, 1)

[<Fact>]
let ``test Types can instantiate their parent in the constructor`` () =
    let t = Type9Test()
    t.Greet("Maxime") |> equal "Hello Maxime"

[<Fact>]
let ``test Type testing`` () =
    let x = TypeTest "test" :> obj
    let y = Type2Test "test" :> obj
    x :? TypeTest |> equal true
    x :? Type2Test |> equal false
    y :? TypeTest |> equal false
    y :? Type2Test |> equal true

[<Fact>]
let ``test Type testing in pattern matching`` () =
    let x = TypeTest "test" :> obj

    match x with
    | :? TypeTest as x -> x.Value
    | _ -> "FAIL"
    |> equal "test"

    match x with
    | :? Type2Test as x -> x.Value
    | _ -> "FAIL"
    |> equal "FAIL"

// TODO: Should we make interface testing work in Fable 2?
// [<Fact>]
//let ``test Children inherits parent interfaces`` () =
//     let t4 = TestType4() |> box
//     t4 :? ITest |> equal true

// [<Fact>]
//let ``test Interface testing`` () =
//     let x = Union1 "test" :> obj
//     let y = Union2 "test" :> obj
//     x :? ITest |> equal true
//     x :? ITest2 |> equal false
//     y :? ITest |> equal true
//     y :? ITest2 |> equal false

// [<Fact>]
//let ``test Interface testing in pattern matching`` () =
//     let x = Union2 "test" :> obj
//     match x with | :? ITest -> true | _ -> false
//     |> equal true
//     match x with | :? ITest2 -> true | _ -> false
//     |> equal false

[<Fact>]
let ``test Type testing with PY primitive types works`` () =
    let test (o: obj) =
        match o with
        | :? string -> "string"
        | :? float -> "number"
        | :? bool -> "boolean"
        | :? unit -> "unit"
        | :? System.Text.RegularExpressions.Regex -> "RegExp"
        | :? (int [])
        | :? (string []) -> "Array"
        | _ -> "unknown"

    "A" :> obj |> test |> equal "string"
    3. :> obj |> test |> equal "number"
    false :> obj |> test |> equal "boolean"
    () :> obj |> test |> equal "unit"
    // Workaround to make sure Fable is passing the argument
    let a = () :> obj in
    test a |> equal "unit"

    System.Text.RegularExpressions.Regex(".") :> obj
    |> test
    |> equal "RegExp"

    [| "A" |] :> obj |> test |> equal "Array"
    [| 1; 2 |] :> obj |> test |> equal "Array"

[<Fact>]
let ``test Type test with Date`` () =
    let isDate (x: obj) =
        match x with
        | :? DateTime -> true
        | _ -> false

    DateTime.Now |> box |> isDate |> equal true
    box 5 |> isDate |> equal false

[<Fact>]
let ``test Type test with Long`` () =
    let isLong (x: obj) =
        match x with
        | :? int64 -> true
        | _ -> false
    box 5L |> isLong |> equal true
    box 50 |> isLong |> equal false

[<Fact>]
let ``test Type test with BigInt`` () =
    let isBigInt (x: obj) =
        match x with
        | :? bigint -> true
        | _ -> false

    box 5I |> isBigInt |> equal true
#if !FABLE_COMPILER_PYTHON
    // Python represents both bigint and int32 as the built-in `int`, which is already
    // arbitrary precision, so a boxed int32 cannot be told apart from a bigint at
    // runtime. JS only avoids this because it has a native `bigint` primitive.
    box 50 |> isBigInt |> equal false
#endif

[<Fact>]
let ``test Property names don't clash with built-in JS objects`` () = // See #168
    let gameState =
        { Now = 1
          Map = "dungeon"
          Players = Map.empty }

    gameState.Players.ContainsKey(1) |> equal false

[<Fact>]
let ``test Overloads work`` () =
    let t = Type5Test("")
    t.Overload(2) |> equal 4
    t.Overload(2, 3) |> equal 5

[<Fact>]
let ``test Overloads distinguished by function or delegate work`` () =
    let inc: int -> int = fun x -> x + 1
    let add: int -> int -> int = fun x y -> x + y
    applyDelegateOverload<DelegateOverloads, int -> int> inc 1 |> equal 2
    DelegateOverloads.Apply(System.Func<int, int>(fun x -> x + 1), 1) |> equal 102
    applyDelegateOverload<DelegateOverloads, int -> int -> int> add 1 |> equal 2
    DelegateOverloads.Apply(System.Func<int, int, int>(fun x y -> x + y), 1) |> equal 102
    DelegateOverloads.Apply(System.Action<int>(ignore), 1) |> equal 201

[<Fact>]
let ``test Overloads distinguished by nested delegate work`` () =
    let fn: System.Func<int, int> -> int = fun g -> g.Invoke 1
    NestedDelegateOverloads.C(fn) |> equal "fn:2"
    NestedDelegateOverloads.C(System.Func<int, int, int>(fun x y -> x + y)) |> equal "del:3"
    let fnG: System.Func<int, int> -> int = fun g -> g.Invoke 5
    GenericNestedDelegateOverloads<int>.C(fnG, 1) |> equal 5
    GenericNestedDelegateOverloads<int>.C(System.Func<int, int, int>(fun x y -> x + y), 4) |> equal 8

[<Fact>]
let ``test Overloads distinguished by constrained delegate generics work`` () =
    ConstrainedDelegateOverloads.N(System.Func<string, int>(fun _ -> 1)) |> equal "one"
    ConstrainedDelegateOverloads.N(System.Func<int, string, int>(fun x _ -> x)) |> equal "two"

[<Fact>]
let ``test Static members can be overloaded on return type`` () =
    (ReturnTypeInject.Pure "ready": string list) |> equal [ "ready" ]
    (ReturnTypeInject.Pure "ready": string option) |> equal (Some "ready")

[<Fact>]
let ``test Instance members can be overloaded on return type`` () =
    let converter = ReturnTypeConverter(3)
    (converter.Get 2: int) |> equal 6
    (converter.Get 2: string) |> equal "6s"

[<Fact>]
let ``test Members without arguments can be overloaded on return type`` () =
    let converter = ReturnTypeConverter(3)
    (converter.NoArg(): int) |> equal 3
    (converter.NoArg(): string) |> equal "f3"

[<Fact>]
let ``test Members of generic types can be overloaded on return type`` () =
    let box = ReturnTypeBox(5)
    (box.Unwrap 6: int list) |> equal [ 5; 6 ]
    (box.Unwrap 6: int option) |> equal (Some 5)

[<Fact>]
let ``test Extension members can be overloaded on return type`` () =
    ("ab".Append 2: int) |> equal 4
    ("ab".Append 2: string) |> equal "ab2"

[<Fact>]
let ``test Return type overloads do not collide with overloads having one more parameter`` () =
    let mixed = ReturnTypeMixed()
    (mixed.N 1: string) |> equal "n1"
    (mixed.N 1: int) |> equal 11
    mixed.N(1, "a") |> equal "an1"

[<Fact>]
let ``test Return types using different method generic parameters can be overloaded`` () =
    (ReturnTypeGen.Wrap<int> 1: int list) |> equal [ 1 ]
    (ReturnTypeGen.Wrap 1: string list) |> equal []
    let box = ReturnTypeGenBox("a")
    (box.Pair<int> 1: (string * int) list) |> equal [ ("a", 1) ]
    (box.Pair 1: (string * bool) list) |> equal []

[<Fact>]
let ``test A private return type overload does not hide a public one with the same parameters`` () =
    (ReturnTypeScale.Apply 3: string) |> equal "p300"

[<Fact>]
let ``test Return type overloads with generic parameters in a different order are different members`` () =
    (ReturnTypeSwappedGenerics.Pick<int, string>(box 1, box "s"): string) |> equal "s"
    ReturnTypeSwappedGenerics.First() |> equal 1

[<Fact>]
let ``test Delegate return types with different signatures can be overloaded`` () =
    let toInt: System.Func<int, int> = ReturnTypeDelegates.Make 3
    let toString: System.Func<int, string> = ReturnTypeDelegates.Make 3
    toInt.Invoke 4 |> equal 12
    toString.Invoke 4 |> equal "-1"

[<Fact>]
let ``test Mangled interface members can be overloaded on return type`` () =
    let reader = ReturnTypeReader() :> IReturnTypeReader
    (reader.Read "abc": int) |> equal 3
    (reader.Read "abc": string) |> equal "abcabc"

[<Fact>]
let ``test Interface members with a unit argument can be overloaded on return type`` () =
    let reader = ReturnTypeUnitReader() :> IReturnTypeUnitReader
    (reader.Get(): int) |> equal 1
    (reader.Get(): string) |> equal "one"

    let reader =
        { new IReturnTypeUnitReader with
            member _.Get() : int = 2
            member _.Get() : string = "two"
        }

    (reader.Get(): int) |> equal 2
    (reader.Get(): string) |> equal "two"

[<Fact>]
let ``test Interface return type overloads do not collide with overloads having one more parameter`` () =
    let mixed = ReturnTypeMixedImpl() :> IReturnTypeMixed
    (mixed.M 1: string) |> equal "str1"
    (mixed.M 1: int) |> equal 2
    mixed.M(1, "a") |> equal "a1"

[<Fact>]
let ``test Abstract members can be overloaded on return type`` () =
    let parser: ReturnTypeParser = ReturnTypeDerivedParser()
    (parser.Parse "true": int) |> equal 4
    (parser.Parse "true": bool) |> equal true

[<Fact>]
let ``test Object expressions can implement members overloaded on return type`` () =
    let parser =
        { new ReturnTypeParser() with
            [<AllowOverloadOnReturnType>] member _.Parse(s: string) : int = 7
            [<AllowOverloadOnReturnType>] member _.Parse(text: string) : bool = false
        }

    (parser.Parse "true": int) |> equal 7
    (parser.Parse "true": bool) |> equal false

[<Fact>]
let ``test Abstract members of generic types can be overloaded on return type`` () =
    let source = ReturnTypeStringSource()
    (source.Get 1: string list) |> equal [ "1" ]
    ((source :> ReturnTypeGenericSource<string>).Get 1: string option) |> equal (Some "1")

[<Fact>]
let ``test Abstract members with a unit argument can be overloaded on return type`` () =
    let shape = ReturnTypeSquare(3) :> ReturnTypeShape
    (shape.Area(): int) |> equal 9
    (shape.Area(): string) |> equal "sq3"

[<Fact>]
let ``test Abstract return types using different method generic parameters can be overloaded`` () =
    let maker: ReturnTypeGenMaker = ReturnTypeListMaker()
    (maker.Make<string> "s": string list) |> equal [ "s"; "s" ]
    (maker.Make "s": bool list) |> equal []

[<Fact>]
let ``test Base calls pick the overload by return type through an instantiated generic base`` () =
    let leaf = ReturnTypeIntLeaf()
    (leaf.Get 5: int list) |> equal [ 5; 5; 99 ]
    (leaf.Get 5: int) |> equal 600

[<Fact>]
let ``test Base calls pick the overload by return type when an intermediate class adds one`` () =
    let leaf = ReturnTypeSlotLeaf()
    (leaf.Get 3: string) |> equal "a1-3!"
    ((leaf :> ReturnTypeSlotBase).Get 3: int) |> equal 31

[<Fact>]
let ``test Base calls pick the slot of the called member when generic parameter names coincide`` () =
    let leaf = ReturnTypeGenSlotLeaf()
    ((leaf :> ReturnTypeGenSlotBase<string>).Get 1: string) |> equal "gb-gm!"
    ((leaf :> ReturnTypeGenSlotMiddle<int>).Get 1: int) |> equal 43

[<Fact>]
let ``test Type abbreviation works`` () =
    let t = T4()
    t.Value2 |> equal "Bye"

[<Fact>]
let ``test Getter and Setter work`` () =
    let t = Type6Test(5)
    t.Value1 |> equal 5
    t.Value2 |> equal 10
    t.Value3 |> equal 25
    t.Value3 <- 10
    t.Value1 |> equal 5
    t.Value2 |> equal 20
    t.Value3 |> equal 100
    t.Value1 <- 20
    t.Value1 |> equal 20
    t.Value2 |> equal 20
    t.Value3 |> equal 100

[<Fact>]
let ``test Getter and Setter with indexer work`` () =
    let t = Type7Test(1, 2, 3)
    t.Value(1) |> equal 2
    t.Value(2) |> equal 3
    t.Value(1) <- 5
    t.Value(1) |> equal 5
    t.Value(2) |> equal 3

[<Fact>]
let ``test Attached Getters Setters and Indexers work`` () =
    let t = TypeAttachedTest(1, 2, 3)
    t.Value1 |> equal 2
    t.Value1 <- 22
    t.Value1 |> equal 22
    t.Value(0) |> equal 1
    t.Value(0) <- 11
    t.Value(0) |> equal 11
    t.[2] |> equal 3
    t.[2] <- 33
    t.[2] |> equal 33

[<Fact>]
let ``test Interface Getters Setters and Indexers work`` () =
    let t = PropsTest([| 1; 2; 3 |]) :> ITestProps
    t.Value1 |> equal 2
    t.Value1 <- 22
    t.Value1 |> equal 22
    t.Value(0) |> equal 1
    t.Value(0) <- 11
    t.Value(0) |> equal 11
    t.[2] |> equal 3
    t.[2] <- 33
    t.[2] |> equal 33

[<Fact>]
let ``test Statically resolved instance calls work`` () =
    let a = { thing = 5 }
    let b = { label = "five" }
    show a |> equal "5"
    show b |> equal "five"

[<Fact>]
let ``test Statically resolved static calls work`` () =
    let a = { thing = 5 }
    let b = { label = "five" }
    showStatic a |> equal "Static: 5"
    showStatic b |> equal "Static: five"

[<Fact>]
let ``test Guid.NewGuid works`` () =
    let g1 = Guid.NewGuid()
    let g2 = Guid.NewGuid()
    g1 = g2 |> equal false
    let s1 = string g1
    equal 36 s1.Length

    Text.RegularExpressions.Regex.IsMatch(s1, "^[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}$")
    |> equal true

    let g3 = Guid.Parse s1
    g1 = g3 |> equal true

[<Fact>]
let ``test Guid.Empty works`` () =
    let g1 = Guid.Empty

    string g1
    |> equal "00000000-0000-0000-0000-000000000000"

[<Fact>]
let ``test Guid.ToString works`` () =
    let g1 = Guid.Parse "dec42487-c02b-42a6-9a10-0263a5a7fdf1"

    string g1
    |> equal "dec42487-c02b-42a6-9a10-0263a5a7fdf1"

[<Fact>]
let ``test lazy works`` () =
    let mutable snitch = 0

    let lazyVal =
        lazy
            (snitch <- snitch + 1
             5)

    equal 0 snitch
    equal 5 lazyVal.Value
    equal 1 snitch
    lazyVal.Force() |> equal 5
    equal 1 snitch

[<Fact>]
let ``test Lazy.CreateFromValue works`` () =
    let mutable snitch = 0

    let lazyVal =
        Lazy<_>.CreateFromValue
            (snitch <- snitch + 1
             5)

    equal 1 snitch
    equal 5 lazyVal.Value
    equal 1 snitch

[<Fact>]
let ``test lazy.IsValueCreated works`` () =
    let mutable snitch = 0

    let lazyVal =
        Lazy<_>.Create
            (fun () ->
                snitch <- snitch + 1
                5)

    equal 0 snitch
    equal false lazyVal.IsValueCreated
    equal 5 lazyVal.Value
    equal true lazyVal.IsValueCreated
    lazyVal.Force() |> equal 5
    equal true lazyVal.IsValueCreated

[<Fact>]
let ``test Lazy constructor works`` () =
    let items = Lazy<string list>(fun () -> [ "a"; "b"; "c" ])

    let search e =
        items.Value |> List.tryFind (fun m -> m = e)

    search "b" |> equal (Some "b")
    search "d" |> equal None

[<Fact>]
let ``test Secondary constructors work`` () =
    let s1 = SecondaryCons(3)
    let s2 = SecondaryCons()
    equal 3 s1.Value
    equal 5 s2.Value

// [<Fact>]
//let ``test Inheriting from secondary constructors works`` () =
//     let s = SecondaryConsChild()
//     equal 5 s.Value

[<Fact>]
let ``test Multiple constructors work`` () =
    let m1 = MultipleCons()
    let m2 = MultipleCons(5)
    let m3 = MultipleCons(7, 7)
    equal 5 m1.Value
    equal 9 m2.Value
    equal 14 m3.Value

[<Fact>]
let ``test Abstract methods with default work`` () = // See #505
    let x = ConcreteClass()
    x.MethodWithDefault() |> equal "Hello "
    x.MustImplement() |> equal "World!!"
    x.CallMethodWithDefault() |> equal "Hello World!!"
    let x = ConcreteClass2()
    x.CallMethodWithDefault() |> equal "Hi World!!"

[<Fact>]
let ``test Abstract properties with getters and setters work`` () =
    let x = ConcreteClass3() :> AbstractClass3
    x.MyProp <- 2
    equal 7 x.MyProp

[<Fact>]
let ``test Interface setters don't conflict`` () = // See #505
    let x = XISomeInterface() :> ISomeInterface
    x.Sender |> equal 0
    x.Sender <- 5
    x.Sender |> equal 5

[<Fact>]
let ``test A type can overload an interface method`` () =
    let foo = FooImplementor()
    foo.Foo() |> equal "foo"
    (foo :> IFoo).Foo() |> equal "foobar"
    mangleFoo foo |> equal "foobar"

[<Fact>]
let ``test A child can be casted to parent's interface`` () =
    let foo = FooImplementorChild()
    foo.Foo() |> equal "foofoofoo"
    (foo :> IFoo).Foo() |> equal "foofoofoobar"
    mangleFoo foo |> equal "foofoofoobar"

[<Fact>]
let ``test A type can overload an interface getter`` () =
    let foo = FooImplementor()
    foo.Bar |> equal "he"
    (foo :> IFoo).Bar |> equal "heho"

[<Fact>]
let ``test A type can overload an interface setter`` () =
    let foo = FooImplementor()
    foo.MySetter <- 7
    foo.MySetter |> equal 9
    (foo :> IFoo).MySetter <- 7
    (foo :> IFoo).MySetter |> equal 19

// TODO: Interface and abstract methods with same name clash
[<Fact>]
let ``test A type overloading an interface method can be inherited`` () =
    let foo = ChildFoo() :> AbstractFoo
    foo.Foo2() |> equal "BAR"
    (foo :> IFoo).Foo() |> equal "BARFOO"
    mangleFoo foo |> equal "BARFOO"

[<Fact>]
let ``test Interface casting round-trip`` () = // See #1452
    let d = new DowncastTest(3) :> System.IDisposable
    let t = d :?> DowncastTest
    t.Value |> equal 3

    equal 3
    <| match d with
       | :? DowncastTest as t2 -> t2.Value
       | _ -> 5

[<Fact>]
let ``test Calling default implementation of base members don't cause infinite recursion`` () = // See #701
    let x = ExtendedClass()
    x.Init() |> equal 7
    (x :> BaseClass).Init() |> equal 7

[<Fact>]
let ``test Calling default implementation of base properties don't cause infinite recursion`` () = // See #701
    let x = ExtendedClass()
    x.Prop |> equal "base-extension"
    (x :> BaseClass).Prop |> equal "base-extension"

[<Fact>]
let ``test Calling base members works`` () = // See #1464
    let bar = ExtendedClass2()
    bar.B() |> equal 1

[<Fact>]
let ``test Circular dependencies work`` () = // See #569
    let location = { name = "NY"; employees = [] }

    let alice =
        { name = "Alice"
          age = 20.0
          location = location }

    location.name |> equal "NY"
    alice.age |> equal 20.

[<Fact>]
let ``test Value Type records work`` () = // See #568
    let foo1 = ValueType<_>("foo")
    let foo2 = ValueType<_>("foo")
    foo1.Value |> equal "foo"
    foo1.value |> equal "foo"
    foo1 = foo2 |> equal true

[<Fact>]
let ``test Value Type unions work`` () =
    let du1 = StructUnion.Value "du"
    let du2 = StructUnion.Value "du"
    du1 = du2 |> equal true

[<Fact>]
let ``test Value Type tuples work`` () =
    let tu1 = struct ("a", "b")
    let tu2 = struct ("a", "b")
    tu1 = tu2 |> equal true

[<Fact>]
let ``test Value Types work`` () =
    let bar1 = ValueType1("bar")
    let bar2 = ValueType1("bar")
    bar1.Value |> equal "bar"
    bar1 = bar2 |> equal true

[<Fact>]
let ``test Other Value Types work`` () =
    let test2 = ValueType2(3, 4)
    test2.Value |> equal 7
    let p = Point2D(2.)
    p.Y |> equal 2.

[<Fact>]
let ``test struct without explicit ctor works`` () =
    let t1 = ValueType3(X = 10)
    t1.X |> equal 10
    let mutable t2 = ValueType3()
    t2.X |> equal 0
    t1 |> notEqual t2
    (compare t1 t2) |> equal 1
    t2.X <- 10
    t1 |> equal t2

    (compare t1 t2) |> equal 0

[<Fact>]
let ``test Struct with mutable fields works`` () =
    let x = ValueTypeR(-10.0)
    x.X |> equal -10.0
    x.IsEmpty() |> equal true

[<Fact>]
let ``test Custom F# exceptions work`` () =
    try
        MyEx(4, "ERROR") |> raise
    with
    | MyEx (4, msg) as e -> (box e :? Exception, msg + "!!")
    | MyEx (_, msg) as e -> (box e :? Exception, msg + "??")
    | ex -> (false, "unknown")
    |> equal (true, "ERROR!!")

[<Fact>]
let ``test Custom exceptions work`` () =
    try
        MyEx2(5.5) |> raise
    with
    | :? MyEx2 as ex -> (box ex :? Exception, ex.Message, ex.Code)
    | ex -> (false, "unknown", 0.)
    |> equal (true, "Code: 5", 5.5)

[<Fact>]
let ``test Failure pattern matches exceptions of type System.Exception`` () =
    (try failwith "plain" with e -> e) |> failureMessage |> equal (Some "plain")
    (try failwithf "format %d" 1 with e -> e) |> failureMessage |> equal (Some "format 1")
    Failure "ctor" |> failureMessage |> equal (Some "ctor")
    Exception "direct" |> failureMessage |> equal (Some "direct")

[<Fact>]
let ``test Failure pattern doesn't match other exception types`` () =
    MyEx(4, "custom") |> failureMessage |> equal None
    ArgumentException "bad" |> failureMessage |> equal None
    InvalidOperationException "nope" |> failureMessage |> equal None
    MyEx2(5.5) |> failureMessage |> equal None
    (try invalidOp "op" with e -> e) |> failureMessage |> equal None

[<Fact>]
let ``test Failure pattern doesn't match KeyNotFoundException`` () =
    let classify (f: unit -> unit) =
        try
            f ()
            "no exception"
        with
        | Failure _ -> "Failure"
        | :? System.Collections.Generic.KeyNotFoundException -> "KeyNotFoundException"
        | _ -> "other"

    classify (fun () -> Map.empty<int, int> |> Map.find 1 |> ignore) |> equal "KeyNotFoundException"
    classify (fun () -> Seq.empty<int> |> Seq.find (fun x -> x = 1) |> ignore) |> equal "KeyNotFoundException"
    classify (fun () -> List.empty<int> |> List.find (fun x -> x = 1) |> ignore) |> equal "KeyNotFoundException"
    classify (fun () -> System.Collections.Generic.Dictionary<int, int>().[1] |> ignore) |> equal "KeyNotFoundException"
    classify (fun () -> raise (System.Collections.Generic.KeyNotFoundException "boom")) |> equal "KeyNotFoundException"

[<Fact>]
let ``test KeyNotFoundException message works`` () =
    let message (f: unit -> unit) =
        try
            f ()
            "no exception"
        with
        | :? System.Collections.Generic.KeyNotFoundException as e -> e.Message
        | _ -> "other"

    message (fun () -> raise (System.Collections.Generic.KeyNotFoundException "boom")) |> equal "boom"
    message (fun () -> raise (System.Collections.Generic.KeyNotFoundException())) |> equal "The given key was not present in the dictionary."
    message (fun () -> Map.empty<int, int> |> Map.find 1 |> ignore) |> equal "The given key was not present in the dictionary."
    message (fun () -> System.Collections.Generic.Dictionary<int, int>().[1] |> ignore) |> equal "The given key '1' was not present in the dictionary."

[<Fact>]
let ``test reraise works`` () =
    try
        try
            Exception("Will I be reraised?") |> raise
        with
        | _ ->
            try
                reraise ()
            with
            | _ -> reraise ()

        "foo"
    with
    | ex -> ex.Message
    |> equal "Will I be reraised?"

[<Fact>]
let ``test This context is not lost in closures within implicit constructor`` () = // See #1444
    ThisContextInConstructor(7).Value() |> equal 7

[<Fact>]
let ``test Type can be casted to an interface implemented by parent`` () =
    let c = Type10ChildTest()
    let f1 = c :> ITest4
    let f2 = c :> ITest3
    f1.Add(4, 5) |> equal 9
    f1.Add2(4, 5) |> equal -1
    f2.Add2(4, 5) |> equal -1

[<Fact>]
let ``test ClassAttribute works`` () = // See #573
    let t1 = TypeWithClassAttribute(8)
    t1.Pos |> equal 8

[<Fact>]
let ``test Issue #1975: Compile type with parameterized units of measure as generic`` () =
    let a = makeTypeWithParameterizedUnitMeasureTestType 2.
    equal 2. a.Value

// Test ported from https://github.com/fable-compiler/Fable/pull/1336/files
//    [<Fact>]
//let ``test default value attributes works`` () =
//        let withDefaultValue = TypeWithDefaultValueTest()
//
//        withDefaultValue.IntValue |> equal Unchecked.defaultof<int>
//        withDefaultValue.IntValue |> equal 0
//
//        withDefaultValue.StringValue |> equal Unchecked.defaultof<string>
//        withDefaultValue.StringValue |> equal null
//
//        withDefaultValue.ObjValue |> equal Unchecked.defaultof<System.Collections.Generic.Dictionary<string, string>>
//        withDefaultValue.ObjValue |> equal null

[<Fact>]
let ``test Private fields don't conflict with parent classes`` () = // See #2070
    let a1 = InfoBClass({ InfoA = { Foo = "foo" }; Bar = "bar" }) :> InfoAClass
    let a2 = a1.WithFoo("foo2")
    a1.Foo |> equal "foo"
    a2.Foo |> equal "foo2"

(* TODO
// See #2084
[<Fact>]
let ``test Non-mangled interfaces work with object expressions`` () =
    let mutable foo = "Foo"

    let foo =
        { new FooInterface with
            member _.Foo = foo

            member _.Foo
                with set x = foo <- x

            member _.DoSomething(f, x) = let f = f 1. in f x * f 0.2

            member _.Item
                with get (i) = foo.[i]

            member _.Item
                with set i c = foo <- FooClass.ChangeChar(foo, i - 1, c)

            member _.Sum(items) = Array.reduce (+) items }

    let addPlus2 x y = x + y + 2.
    let multiplyTwice x y = x * y * y

    foo.[3] <- 'W'

    foo.Foo <-
        foo.Foo
        + foo
            .DoSomething(addPlus2, 3.)
            .ToString("F2")
            .Replace(",", ".")
        + foo.[2].ToString()

    foo.Foo <- foo.Foo + foo.Sum("a", "bc", "d")

    foo.Foo |> equal "FoW19.20Wabcd"
// See #2084
[<Fact>]
let ``test Mangled interfaces work with object expressions`` () =
    let mutable bar = "Bar"

    let bar =
        { new BarInterface with
            member _.Bar = bar

            member _.Bar
                with set x = bar <- x

            member _.DoSomething(f, x) = let f = f 4.3 in f x + f x

            member _.Item
                with get (i) = bar.[i]

            member _.Item
                with set _ c = bar <- FooClass.ChangeChar(bar, 0, c)

            member _.Item
                with get (c) = bar.ToCharArray() |> Array.exists ((=) c)

            member _.Sum(items) = Array.rev items |> Array.reduce (+) }

    let addPlus2 x y = x + y + 2.
    let multiplyTwice x y = x * y * y

    bar.[3] <- 'Z'

    bar.Bar <-
        bar.Bar
        + bar
            .DoSomething(multiplyTwice, 3.)
            .ToString("F2")
            .Replace(",", ".")
        + bar.[2].ToString()
        + (sprintf "%b%b" bar.['B'] bar.['x'])

    bar.Bar <- bar.Bar + bar.Sum("a", "bc", "d")

    bar.Bar |> equal "Zar77.40rfalsefalsedbca"
*)

// See #2084
[<Fact>]
let ``test Non-mangled interfaces work with classes`` () =
    let addPlus2 x y = x + y + 2.
    let multiplyTwice x y = x * y * y
    let foo2 = FooClass("Foo") :> FooInterface
    foo2.[0] <- 'W'

    foo2.Foo <-
        foo2.Foo
        + foo2
            .DoSomething(multiplyTwice, 3.)
            .ToString("F2")
            .Replace(',', '.')
        + foo2.[2].ToString()

    foo2.Foo <- foo2.Foo + foo2.Sum("a", "bc", "d")
    foo2.Foo |> equal "Woo1020.00oabcabcdabcabcd"

// See #2084
[<Fact>]
let ``test Mangled interfaces work with classes`` () =
    let addPlus2 x y = x + y + 2.
    let multiplyTwice x y = x * y * y
    let bar2 = BarClass("Bar") :> BarInterface
    bar2.[0] <- 'Z'

    bar2.Bar <-
        bar2.Bar
        + bar2
            .DoSomething(addPlus2, 3.)
            .ToString("F2")
            .Replace(",", ".")
        + bar2.[2].ToString()
        + (sprintf "%b%b" bar2.['B'] bar2.['x'])

    bar2.Bar <- bar2.Bar + bar2.Sum("a", "bc", "d")

    bar2.Bar
    |> equal "BZr9536.74rtruefalseaabcbcaabcbcdd"

[<Fact>]
let ``test Multiple `this` references work in nested attached members`` () =
    (MixedThese(2) :> Interface1).Create(3).Add()
    |> equal 5

[<Fact>]
let ``test Two unions of different type with same shape are not equal`` () =
    areEqual (MyUnion1.Foo(1, 2)) (MyUnion2.Foo(1, 2))
    |> equal false

    areEqual (MyUnion1.Foo(1, 2)) (MyUnion1.Foo(1, 2))
    |> equal true

[<Fact>]
let ``test Two records of different type with same shape are not equal`` () =
    areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord2.Foo = 2; Bar = "oh" }
    |> equal false

    areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord1.Foo = 2; Bar = "oh" }
    |> equal true

[<Fact>]
let ``test IsSubclassOf checks whole hierarchy`` () =
    typeof<SubclassTest2>.IsSubclassOf (typeof<SubclassTest1>)
    |> equal true

    typeof<SubclassTest3>.IsSubclassOf (typeof<SubclassTest1>)
    |> equal true

[<Fact>]
let ``test IsInstanceOfType works with class types`` () =
    let s1, s2 = SubclassTest1(), SubclassTest2()
    typeof<obj>.IsInstanceOfType (s1) |> equal true

    typeof<SubclassTest1>.IsInstanceOfType (s1)
    |> equal true

    typeof<SubclassTest2>.IsInstanceOfType (s1)
    |> equal false

    typeof<SubclassTest3>.IsInstanceOfType (s1)
    |> equal false

    typeof<SubclassTest1>.IsInstanceOfType (s2)
    |> equal true

    typeof<SubclassTest2>.IsInstanceOfType (s2)
    |> equal true

    typeof<SubclassTest3>.IsInstanceOfType (s2)
    |> equal false

[<Fact>]
let ``test IsInstanceOfType works with nominal records`` () =
    typeof<MyRecord1>.IsInstanceOfType ({ MyRecord1.Foo = 2; Bar = "oh" })
    |> equal true

    typeof<obj>.IsInstanceOfType ({ MyRecord1.Foo = 2; Bar = "oh" })
    |> equal true

    typeof<MyRecord2>.IsInstanceOfType ({ MyRecord1.Foo = 2; Bar = "oh" })
    |> equal false

[<Fact>]
let ``test IsInstanceOfType works with nominal unions`` () =
    typeof<MyUnion1>.IsInstanceOfType (MyUnion1.Foo(1, 2))
    |> equal true

    typeof<obj>.IsInstanceOfType (MyUnion1.Foo(1, 2))
    |> equal true

    typeof<MyUnion2>.IsInstanceOfType (MyUnion1.Foo(1, 2))
    |> equal false

// Expected to always return true for any numeric type, just like :? operator
[<Fact>]
let ``test IsInstanceOfType works with enums`` () =
    typeof<EnumFoo>.IsInstanceOfType (EnumFoo.Foo)
    |> equal true

    typeof<EnumFoo>.IsInstanceOfType (EnumFoo.Bar)
    |> equal true

    typeof<obj>.IsInstanceOfType (EnumFoo.Bar)
    |> equal true

// Expected to always return true for any function and function type, just like :? operator
[<Fact>]
let ``test IsInstanceOfType works with functions`` () =
    typeof<unit -> unit>.IsInstanceOfType (fun () -> ())
    |> equal true

    typeof<obj>.IsInstanceOfType (fun () -> ())
    |> equal true
    //typeof<unit -> int>.IsInstanceOfType(fun () -> ()) |> equal false
    typeof<string -> int>.IsInstanceOfType (String.length)
    |> equal true

    typeof<obj>.IsInstanceOfType (String.length)
    |> equal true
//typeof<int -> int>.IsInstanceOfType(String.length) |> equal false

[<Fact>]
let ``test IsInstanceOfType works with primitives`` () =
    typeof<string>.IsInstanceOfType ("hello")
    |> equal true

    typeof<obj>.IsInstanceOfType ("hello")
    |> equal true

    typeof<string>.IsInstanceOfType (5) |> equal false
    typeof<int>.IsInstanceOfType (5) |> equal true
    typeof<obj>.IsInstanceOfType (5) |> equal true

    typeof<int>.IsInstanceOfType ("hello")
    |> equal false

#if FABLE_COMPILER
[<Fact>]
let ``test Choice with arity 3+ is represented correctly`` () = // See #2485
    Choice2Of3 55
    |> Fable.Core.Reflection.getCaseName
    |> equal "Choice2Of3"

    Choice3Of3 55
    |> Fable.Core.Reflection.getCaseName
    |> equal "Choice3Of3"
#endif

[<Fact>]
let ``test Can call the base version of a mangled abstract method that was declared above in the hierarchy`` () =
    let c = ConcreteClass1()
    c.MyMethod(4) |> equal 58

[<Fact>]
let ``test Type test uint8`` () =
    let isUInt8 (x: obj) =
        match x with
        | :? byte -> true
        | _ -> false

    box 5uy |> isUInt8 |> equal true
    box 5 |> isUInt8 |> equal false

[<Fact>]
let ``test Type test int8`` () =
    let isInt8 (x: obj) =
        match x with
        | :? sbyte -> true
        | _ -> false

    box 5y |> isInt8 |> equal true
    box 5 |> isInt8 |> equal false

[<Fact>]
let ``test Type test uint16`` () =
    let isUInt16 (x: obj) =
        match x with
        | :? uint16 -> true
        | _ -> false

    box 5us |> isUInt16 |> equal true
    box 5 |> isUInt16 |> equal false

[<Fact>]
let ``test Type test int16`` () =
    let isInt16 (x: obj) =
        match x with
        | :? int16 -> true
        | _ -> false

    box 5s |> isInt16 |> equal true
    box 5 |> isInt16 |> equal false

[<Fact>]
let ``test Type test uint32`` () =
    let isUInt32 (x: obj) =
        match x with
        | :? uint32 -> true
        | _ -> false

    box 5u |> isUInt32 |> equal true
    box 5 |> isUInt32 |> equal false

[<Fact>]
let ``test Type test int32`` () =
    let isInt32 (x: obj) =
        match x with
        | :? int32 -> true
        | _ -> false

    box 5 |> isInt32 |> equal true
    box 5L |> isInt32 |> equal false

[<Fact>]
let ``test Type test uint64`` () =
    let isUInt64 (x: obj) =
        match x with
        | :? uint64 -> true
        | _ -> false

    box 5UL |> isUInt64 |> equal true
    box 5 |> isUInt64 |> equal false

[<Fact>]
let ``test Type test int64`` () =
    let isInt64 (x: obj) =
        match x with
        | :? int64 -> true
        | _ -> false

    box 5L |> isInt64 |> equal true
    box 5 |> isInt64 |> equal false

[<Fact>]
let ``test Type test float32`` () =
    let isFloat32 (x: obj) =
        match x with
        | :? float32 -> true
        | _ -> false

    box 5.f |> isFloat32 |> equal true
    box 5. |> isFloat32 |> equal false

[<Fact>]
let ``test Type test float64`` () =
    let isFloat64 (x: obj) =
        match x with
        | :? float -> true
        | _ -> false

    box 5. |> isFloat64 |> equal true
    box 5.f |> isFloat64 |> equal false

[<Fact>]
let ``test Type test decimal`` () =
    let isDecimal (x: obj) =
        match x with
        | :? decimal -> true
        | _ -> false

    box 5M |> isDecimal |> equal true
    box 5 |> isDecimal |> equal false

// Test types for generic parameter static member resolution
type TestTypeA =
    static member GetValue() = "A"
    static member Combine(x: int, y: int) = x + y + 100

type TestTypeB =
    static member GetValue() = "B"
    static member Combine(x: int, y: int) = x + y + 200

type TestTypeC =
    static member GetValue() = "C"
    static member Combine(x: int, y: int) = x + y + 300

// Inline functions for testing multiple generic parameters with static member constraints
let inline getTwoValues<'a, 'b when 'a: (static member GetValue: unit -> string)
                               and 'b: (static member GetValue: unit -> string)> () =
    'a.GetValue(), 'b.GetValue()

let inline getThreeValues<'a, 'b, 'c when 'a: (static member GetValue: unit -> string)
                                     and 'b: (static member GetValue: unit -> string)
                                     and 'c: (static member GetValue: unit -> string)> () =
    'a.GetValue(), 'b.GetValue(), 'c.GetValue()

let inline getValuesAndCombine<'a, 'b when 'a: (static member GetValue: unit -> string)
                                       and 'a: (static member Combine: int * int -> int)
                                       and 'b: (static member GetValue: unit -> string)
                                       and 'b: (static member Combine: int * int -> int)> x y =
    let aVal = 'a.GetValue()
    let bVal = 'b.GetValue()
    let aCombined = 'a.Combine(x, y)
    let bCombined = 'b.Combine(x, y)
    (aVal, aCombined), (bVal, bCombined)

let inline getReversed<'x, 'y when 'x: (static member GetValue: unit -> string)
                              and 'y: (static member GetValue: unit -> string)> () =
    'y.GetValue(), 'x.GetValue()

let inline innerGet<'t when 't: (static member GetValue: unit -> string)> () =
    't.GetValue()

let inline outerGet<'a, 'b when 'a: (static member GetValue: unit -> string)
                            and 'b: (static member GetValue: unit -> string)> () =
    innerGet<'a>(), innerGet<'b>()

[<Fact>]
let ``test Inline function with two generic parameters resolves static members correctly`` () =
    let result = getTwoValues<TestTypeA, TestTypeB>()
    result |> equal ("A", "B")

[<Fact>]
let ``test Inline function with three generic parameters resolves static members correctly`` () =
    let result = getThreeValues<TestTypeA, TestTypeB, TestTypeC>()
    result |> equal ("A", "B", "C")

[<Fact>]
let ``test Inline function with multiple constraints per type parameter works`` () =
    let result = getValuesAndCombine<TestTypeA, TestTypeB> 10 20
    result |> equal (("A", 130), ("B", 230))

[<Fact>]
let ``test Inline function with reversed type parameter order works`` () =
    let result = getReversed<TestTypeA, TestTypeB>()
    result |> equal ("B", "A")

[<Fact>]
let ``test Nested inline functions resolve generic parameters correctly`` () =
    let result = outerGet<TestTypeA, TestTypeB>()
    result |> equal ("A", "B")

[<Fact>]
let ``test Different type parameter combinations work correctly`` () =
    let result1 = getTwoValues<TestTypeB, TestTypeA>()
    result1 |> equal ("B", "A")

    let result2 = getTwoValues<TestTypeC, TestTypeA>()
    result2 |> equal ("C", "A")

    let result3 = getTwoValues<TestTypeB, TestTypeC>()
    result3 |> equal ("B", "C")

[<Fact>]
let ``test Instance DefaultValue fields are skipped by explicit constructors`` () =
    let c = ClassWithDefaultValueInstanceFields(1, "y")
    c.X |> equal 1
    c.D |> equal 0
    c.S |> equal null
    c.Y |> equal "y"
    c.D <- 5
    c.S <- "s"
    c.D |> equal 5
    c.S |> equal "s"

    let mutable s = StructWithDefaultValueInstanceField(2, "z")
    s.X |> equal 2
    s.D |> equal 0
    s.Y |> equal "z"
    s.D <- 6
    s.D |> equal 6

[<Fact>]
let ``test Explicit constructors skip static fields next to DefaultValue fields`` () =
    let c = ClassWithDefaultValueStaticAndInstanceFields(1, 2)
    ClassWithDefaultValueStaticAndInstanceFields.Count <- 4
    c.X |> equal 1
    c.D |> equal 0
    c.Y |> equal 2
    ClassWithDefaultValueStaticAndInstanceFields.Count |> equal 4

[<Fact>]
let ``test Unchecked.defaultof works for fields on structs`` () =
    let top = TopLevelStruct()
    top.A |> equal 0
    top.B.A |> equal 0
    top.B.B |> equal false

[<Fact>]
let ``test Generic abstract class can be instantiated through derived class`` () =
    let runner = ConcreteGenericRunner() :> GenericAbstractRunner<int, string>
    runner.Encode 7 |> equal "7"
    runner.Decode "42" |> equal 42
    runner.MapAToB 3 |> equal "3"
    runner.SomeProp |> equal 42

[<Fact>]
let ``test Abstract class property backed by captured variable in object expression works`` () =
    let warnings = ResizeArray<string>()

    let reader =
        { new AbstractClassWithResizeArrayProp() with
            member __.Warnings = warnings
        }

    reader.Warnings.Add("Warning 1")
    reader.Warnings.Add("Warning 2")

    reader.Warnings.Count |> equal 2

// See #3895 - super call in generic class hierarchy was using wrong mangled name
[<Fact>]
let ``test Super call works correctly in multi-level generic class hierarchy`` () =
    let log = ResizeArray<string>()
    let obj = GenericAttachLeaf3895(log)
    obj.Attach("hello")
    // Each override delegates to base before logging, so the chain unwinds Base -> Mid -> Leaf
    log |> List.ofSeq |> equal [ "Base"; "Mid"; "Leaf" ]

type ValClassBase =
    val Id: int
    val Label: string
    new (id: int) = { Id = id * 10; Label = "base" }
    member this.Describe() = this.Label + ":" + string this.Id

type ValClassChild =
    inherit ValClassBase
    val Extra: float
    new (id: int, extra: float) = { inherit ValClassBase(id); Extra = extra }

type ValClassGrandChild =
    inherit ValClassChild
    val Flag: bool
    new (id: int, extra: float, flag: bool) =
        let doubled = id * 2
        { inherit ValClassChild(doubled, extra); Flag = flag }

let mutable valClassBaseCalls = 0

type ValClassCounting =
    val N: int
    new (n: int) =
        valClassBaseCalls <- valClassBaseCalls + 1
        { N = n }

type ValClassCountingChild =
    inherit ValClassCounting
    val M: int
    new (n: int, m: int) = { inherit ValClassCounting(n); M = m }

type ValClassDefaultBase =
    val Tag: string
    new () = { Tag = "default" }

type ValClassDefaultChild =
    inherit ValClassDefaultBase
    val Value: int
    new (value: int) = { inherit ValClassDefaultBase(); Value = value }

[<Fact>]
let ``test explicit constructor calls the base constructor`` () =
    let child = ValClassChild(3, 1.5)
    child.Id |> equal 30
    child.Label |> equal "base"
    child.Extra |> equal 1.5
    child.Describe() |> equal "base:30"
    (child :> ValClassBase).Id |> equal 30
    (box child :? ValClassBase) |> equal true

[<Fact>]
let ``test explicit constructors chain through several levels`` () =
    let g = ValClassGrandChild(2, 0.5, true)
    g.Id |> equal 40
    g.Label |> equal "base"
    g.Extra |> equal 0.5
    g.Flag |> equal true
    g.Describe() |> equal "base:40"

[<Fact>]
let ``test explicit constructor runs the base constructor once`` () =
    valClassBaseCalls <- 0
    let c = ValClassCountingChild(5, 6)
    valClassBaseCalls |> equal 1
    c.N |> equal 5
    c.M |> equal 6

[<Fact>]
let ``test explicit constructor calls a parameterless base constructor`` () =
    let c = ValClassDefaultChild(9)
    c.Tag |> equal "default"
    c.Value |> equal 9

type ValClassGenericBase<'T> =
    val Value: 'T
    new (v: 'T) = { Value = v }

type ValClassIntBox =
    inherit ValClassGenericBase<int>
    val Tag: string
    new (v: int, t: string) = { inherit ValClassGenericBase<int>(v); Tag = t }

type ValClassPairBox<'U> =
    inherit ValClassGenericBase<'U * 'U>
    val Count: int
    new (a: 'U, b: 'U) = { inherit ValClassGenericBase<'U * 'U>((a, b)); Count = 2 }

[<Fact>]
let ``test explicit constructor resolves the generic arguments of the base class`` () =
    let intBox = ValClassIntBox(5, "x")
    intBox.Value |> equal 5
    intBox.Tag |> equal "x"
    let pairBox = ValClassPairBox("a", "b")
    pairBox.Value |> equal ("a", "b")
    pairBox.Count |> equal 2

let mutable valClassThenCalls = 0

type ValClassThen =
    val mutable Value: int
    new () = { Value = 1 } then valClassThenCalls <- valClassThenCalls + 1

[<AllowNullLiteral>]
type ValClassSequenceInit =
    val Next: ValClassSequenceInit
    val Id: int
    val Boxed: obj
    new (id: int) = { Next = null; Id = id; Boxed = null }
    new (a: int, b: int) = { Next = (ValClassSequenceInit(a); ValClassSequenceInit(b)); Id = 0; Boxed = box (do ValClassSequenceInit(a)) }
    new (a: int, b: int, c: int) as self = { Next = (ValClassSequenceInit(a); ValClassSequenceInit(b)); Id = c; Boxed = box (do ValClassSequenceInit(a)) } then self.Next.Id |> ignore

type ValClassSelf =
    val mutable Name: string
    val mutable Count: int
    new (name: string) as self = { Name = name; Count = 0 } then self.Count <- self.Name.Length
    new () as self = ValClassSelf("ab") then self.Count <- self.Count * 10

type ValClassSelfOutOfOrder =
    val Z: int
    val mutable W: int
    new () as self = { W = 2; Z = 3 } then self.W <- self.W + self.Z

let valClassSelfSaved = ResizeArray<obj>()

type ValClassSelfSaved =
    val Id: int
    new (id: int) as self = { Id = id } then valClassSelfSaved.Add(box self)
    new () as self = ValClassSelfSaved(1) then valClassSelfSaved.Add(box self)

type SelfPrimaryBase(x: int) as this =
    let mutable touched = 0
    do this.Touch()
    new () = SelfPrimaryBase(1)
    member _.X = x
    member _.Touched = touched
    member _.Touch() = touched <- touched + 1

type SelfPrimaryChild() =
    inherit SelfPrimaryBase(2)

[<Fact>]
let ``test explicit constructor returns the object after its then block`` () =
    let before = valClassThenCalls
    let c = ValClassThen()
    c.Value |> equal 1
    valClassThenCalls - before |> equal 1

[<Fact>]
let ``test explicit constructor keeps sequences of its own constructor calls in field values`` () =
    let c = ValClassSequenceInit(5, 6)
    c.Next.Id |> equal 6
    isNull c.Boxed |> equal true
    let d = ValClassSequenceInit(5, 6, 7)
    (d.Next.Id, d.Id, isNull d.Boxed) |> equal (6, 7, true)

[<Fact>]
let ``test explicit constructor with a self identifier works`` () = // See #5166
    let a = ValClassSelf("abc")
    a.Name |> equal "abc"
    a.Count |> equal 3
    let b = ValClassSelf()
    b.Name |> equal "ab"
    b.Count |> equal 20
    let c = ValClassSelfOutOfOrder()
    (c.Z, c.W) |> equal (3, 5)

[<Fact>]
let ``test primary constructor with a self identifier works with a secondary constructor`` () =
    let a = SelfPrimaryBase()
    (a.X, a.Touched) |> equal (1, 1)
    let b = SelfPrimaryChild()
    (b.X, b.Touched) |> equal (2, 1)

[<Fact>]
let ``test explicit constructor self identifier is the created object`` () =
    valClassSelfSaved.Clear()
    let a = ValClassSelfSaved(5)
    obj.ReferenceEquals(valClassSelfSaved.[0], a) |> equal true
    let b = ValClassSelfSaved()
    valClassSelfSaved.Count |> equal 3
    obj.ReferenceEquals(valClassSelfSaved.[1], b) |> equal true
    obj.ReferenceEquals(valClassSelfSaved.[2], b) |> equal true
