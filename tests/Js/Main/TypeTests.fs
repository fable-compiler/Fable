module Fable.Tests.TypeTests

#nowarn "3535"

open System
open System.Runtime.InteropServices
open Fable.Core
open Util.Testing

// Check if custom attributes can be created
type MyAttribute() =
    inherit System.Attribute()

type ITest = interface end
type ITest2 = interface end

type ITest3 =
    abstract Add2: int * int -> int

type ITest4 =
    inherit ITest3
    abstract Add: int * int -> int

type TestType(s: string) =
    member _.Value = s
    interface ITest

type TestType2(s: string) =
    member _.Value = s
    interface ITest

type TestType3() =
    member _.Value = "Hi"
    interface ITest

type TestType4() =
    inherit TestType3()
    member _.Value2 = "Bye"
    interface ITest2

type TestType5(greeting: string) =
    member _.Value = greeting
    member _.Overload(x) = x + x
    member _.Overload(x, y) = x + y

type TestType8(?greeting) =
    member _.Value = defaultArg greeting "Hi"

type TestType9() =
    inherit TestType8()
    let foo = TestType8("Hello")
    member _.Greet(name) = foo.Value + " " + name

type TestType10Base() =
    interface ITest4 with
        member _.Add2(x, y) = x - y
        member _.Add(x, y) = x + y

type TestType10Child() =
    inherit TestType10Base()

type RenderState =
    { Now : int
      Players : Map<int, string>
      Map : string }

type T4 = TestType4

type TestType6(x: int) =
    let mutable i = x
    member val Value1 = i with get, set
    member _.Value2 = i + i
    member _.Value3 with get() = i * i and set(v) = i <- v

type TestType7(a1, a2, a3) =
    let arr = [|a1; a2; a3|]
    member _.Value with get(i) = arr.[i] and set(i) (v) = arr.[i] <- v

[<Fable.Core.AttachMembers>]
type TestTypeAttached(a1, a2, a3) =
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

type TestProps(arr: float[]) =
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

type A  = { thing: int } with
    member x.show() = string x.thing
    static member show (x: A) = "Static: " + (string x.thing)

type B  = { label: string } with
    member x.show() = x.label
    static member show (x: B) = "Static: " + x.label

let inline show< ^T when ^T : (member show : unit -> string)> (x:^T) : string =
   (^T : (member show : unit -> string) (x))

let inline showStatic< ^T when ^T : (static member show : ^T -> string)> (x:^T) : string =
   (^T : (static member show : ^T -> string) (x))

[<AllowNullLiteral>]
type Serializable(?i: int) =
    let mutable deserialized = false
    let mutable publicValue = 1
    let mutable privateValue = defaultArg i 0
    member x.PublicValue
        with get() = publicValue
        and set(i) = deserialized <- true; publicValue <- i
    override x.ToString() =
        sprintf "Public: %i - Private: %i - Deserialized: %b"
                publicValue privateValue deserialized

type SecondaryCons(x: int) =
    new () = SecondaryCons(5)
    member _.Value = x

// type SecondaryConsChild() =
//     inherit SecondaryCons()

type MultipleCons(x: int, y: int) =
    new () = MultipleCons(2,3)
    new (x:int) = MultipleCons(x,4)
    member _.Value = x + y

#if !FABLE_COMPILER_TYPESCRIPT
[<AbstractClass>]
type AbstractClassWithDefaults () =
    abstract MethodWithDefault : unit -> string
    default x.MethodWithDefault () = "Hello "

    abstract MustImplement: unit -> string

    member x.CallMethodWithDefault () =
        x.MethodWithDefault() + x.MustImplement()

type ConcreteClass () =
    inherit AbstractClassWithDefaults()
    override x.MustImplement () = "World!!"

type ConcreteClass2 () =
    inherit AbstractClassWithDefaults()
    override x.MethodWithDefault () = "Hi "
    override x.MustImplement () = "World!!"
#endif

[<AbstractClass>]
type AbstractClass3() =
    abstract MyProp: int with get, set

type ConcreteClass3() =
    inherit AbstractClass3()
    let mutable v = 5
    override _.MyProp with get() = v and set(v2) = v <- v + v2

type ISomeInterface =
    abstract OnlyGetProp: int with get
    abstract OnlyProp: int
    abstract Sender : int with get, set

type XISomeInterface () =
    let mutable i = 0
    interface ISomeInterface with
        member x.OnlyGetProp
            with get () = 0
        member x.OnlyProp = 3
        member x.Sender
            with get () = i
            and set i' = i <- i'

type IFoo =
    abstract Foo: unit -> string
    abstract Bar: string
    abstract MySetter: int with get, set

let mangleFoo(x: IFoo) = x.Foo()

type FooImplementor(i: int) =
    let mutable mut1 = 0
    let mutable mut2 = 5
    new () = FooImplementor(1)

    member x.Foo() = String.replicate i "foo"
    member x.Bar = "he"
    member x.MySetter with get() = mut1 and set(v) = mut1 <- v + 2

    interface IFoo with
        member x.Foo() = x.Foo() + "bar"
        member x.Bar = x.Bar + "ho"
        member x.MySetter with get() = mut1 + mut2 and set(v) = mut2 <- v + 3

type FooImplementorChild() =
    inherit FooImplementor(3)

[<AbstractClass>]
type AbstractFoo() =
    abstract member Foo2: unit -> string
    interface IFoo with
        member this.Foo() = this.Foo2() + "FOO"
        member x.Bar = ""
        member x.MySetter with get() = 0 and set(v) = ()

type ChildFoo() =
    inherit AbstractFoo()
    override this.Foo2() = "BAR"

type BaseClass (x: int) =
    abstract member Init: unit -> int
    default _.Init () = x
    abstract member Prop: string
    default _.Prop = "base"

type ExtendedClass () =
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

type Employee = { name: string; age: float; location: Location }
and Location = { name: string; mutable employees: Employee list }

[<Struct>]
type ValueType<'T> =
    new (v) = { value = v }
    val value : 'T
    member x.Value = x.value

[<Struct>]
type ValueType1<'T>(value: 'T) =
    member x.Value = value

[<Struct>]
type ValueType2(i: int, j: int) =
    member x.Value = i + j

#if !FABLE_COMPILER_TYPESCRIPT
type ValueType3 =
  struct
    val mutable public X : int
  end
#endif

[<Struct>]
type ValueTypeR =
    val mutable X: float
    new(x: float) = { X = x }
    member this.IsEmpty() = this.X < 0.0
    override this.ToString() = $"{this.X}"

[<Struct>]
type StructUnion = Value of string

[<Struct>]
type SimpleRecord =
    { A: string; B: string }
    member this.WithA(a: string) =
        let this = this
        { this with A = a }

type Point2D =
   struct
      val X: float
      val Y: float
      new(xy: float) = { X = xy; Y = xy }
   end

exception MyEx of int*string

type MyEx2(f: float) =
  inherit exn(sprintf "Code: %i" (int f))
  member _.Code = f

type MessageOverrideEx() =
    inherit exn("base")
    override _.Message = "override"

type MessageFromBaseEx(msg: string, inner: exn) =
    inherit exn(msg, inner)
    override _.Message = base.Message + " (" + base.InnerException.Message + ")"
    member _.BaseMessage = base.Message
    member _.BaseInnerException = base.InnerException

type MessageFromParentEx() =
    inherit MessageFromBaseEx("child", exn "inner")

exception MessageOverrideFsEx of string
    with override this.Message = "F# " + this.Data0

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
    val Pos : int
    new (pos) = { Pos=pos }

// -------------------------------------------------------------
// Issue #1975: https://github.com/fable-compiler/Fable/issues/1975
// In previous version of Fable, using type with parameterized units of measure was causing an endless loops in the compiler

type TestTypeWithParameterizedUnitMeasure<[<Measure>] 't> =
    private | TestTypeWithParameterizedUnitMeasureType of float<'t>

    member this.Value =
        match this with
        | TestTypeWithParameterizedUnitMeasureType value -> value

let makeTestTypeWithParameterizedUnitMeasureType (value: float<_>) : TestTypeWithParameterizedUnitMeasure<_> =
    TestTypeWithParameterizedUnitMeasureType value

open FSharp.Data.UnitSystems.SI.UnitSymbols

type Test_TestTypeWithParameterizedUnitMeasure = {
    Field: TestTypeWithParameterizedUnitMeasure<m>
}

// -------------------------------------------------------------

// Test ported from https://github.com/fable-compiler/Fable/pull/1336/files
// type TestTypeWithDefaultValue() =
//     [<DefaultValue>] val mutable IntValue: int
//     [<DefaultValue>] val mutable StringValue: string
//     [<DefaultValue>] val mutable ObjValue: System.Collections.Generic.Dictionary<string, string>

[<AllowNullLiteral>]
type MyUser =
    class end

// See #2739: static [<DefaultValue>] fields must be zero-initialized in JS/TS
type ClassWithDefaultValueStaticFields() =

    [<DefaultValue>]
    static val mutable private int: int
    [<DefaultValue>]
    static val mutable private bool: bool
    [<DefaultValue>]
    static val mutable private string: string
    [<DefaultValue>]
    static val mutable private guid: Guid
    [<DefaultValue>]
    static val mutable private char: char

    [<DefaultValue>]
    static val mutable private dateTime: DateTime

    [<DefaultValue>]
    static val mutable private timeOnly : TimeOnly
    [<DefaultValue>]
    static val mutable private dateOnly : DateOnly
    [<DefaultValue>]
    static val mutable private dateTimeOffset : DateTimeOffset
    [<DefaultValue>]
    static val mutable private int8 : int8
    [<DefaultValue>]
    static val mutable private uInt8 : uint8
    [<DefaultValue>]
    static val mutable private int16 : Int16
    [<DefaultValue>]
    static val mutable private uInt16 : UInt16
    [<DefaultValue>]
    static val mutable private int32 : Int32
    [<DefaultValue>]
    static val mutable private uInt32 : UInt32
    [<DefaultValue>]
    static val mutable private int64 : Int64
    [<DefaultValue>]
    static val mutable private uInt64 : UInt64
    [<DefaultValue>]
    static val mutable private bigInt : bigint
    [<DefaultValue>]
    static val mutable private nativeInt : nativeint
    [<DefaultValue>]
    static val mutable private uNativeInt : unativeint
    [<DefaultValue>]
    static val mutable private float32 : float32
    [<DefaultValue>]
    static val mutable private float64 : float
    [<DefaultValue>]
    static val mutable private decimal : Decimal

    [<DefaultValue>]
    static val mutable private timeSpan: TimeSpan
    [<DefaultValue>]
    static val mutable private allowNullLiteralClass: MyUser
    [<DefaultValue>]
    static val mutable private nullableInt: Nullable<int>
    [<DefaultValue>]
    static val mutable private tuple2: TimeSpan * DateTime
    [<DefaultValue>]
    static val mutable private structTuple2: struct (TimeSpan * DateTime)

    static member IncrCount() =
        ClassWithDefaultValueStaticFields.int <- ClassWithDefaultValueStaticFields.int + 1
        ClassWithDefaultValueStaticFields.int

    static member Int = ClassWithDefaultValueStaticFields.int
    static member Bool = ClassWithDefaultValueStaticFields.bool
    static member String = ClassWithDefaultValueStaticFields.string
    static member Guid = ClassWithDefaultValueStaticFields.guid
    static member Char = ClassWithDefaultValueStaticFields.char
    static member TimeSpan = ClassWithDefaultValueStaticFields.timeSpan
    static member AllowNullLiteralClass = ClassWithDefaultValueStaticFields.allowNullLiteralClass
    static member NullableInt = ClassWithDefaultValueStaticFields.nullableInt
    static member Tuple2 = ClassWithDefaultValueStaticFields.tuple2
    static member DateTime = ClassWithDefaultValueStaticFields.dateTime
    static member TimeOnly = ClassWithDefaultValueStaticFields.timeOnly
    static member DateOnly = ClassWithDefaultValueStaticFields.dateOnly
    static member DateTimeOffset = ClassWithDefaultValueStaticFields.dateTimeOffset
    static member Int8 = ClassWithDefaultValueStaticFields.int8
    static member UInt8 = ClassWithDefaultValueStaticFields.uInt8
    static member Int16 = ClassWithDefaultValueStaticFields.int16
    static member UInt16 = ClassWithDefaultValueStaticFields.uInt16
    static member Int32 = ClassWithDefaultValueStaticFields.int32
    static member UInt32 = ClassWithDefaultValueStaticFields.uInt32
    static member Int64 = ClassWithDefaultValueStaticFields.int64
    static member UInt64 = ClassWithDefaultValueStaticFields.uInt64
    static member BigInt = ClassWithDefaultValueStaticFields.bigInt
    static member NativeInt = ClassWithDefaultValueStaticFields.nativeInt
    static member UNativeInt = ClassWithDefaultValueStaticFields.uNativeInt
    static member Float32 = ClassWithDefaultValueStaticFields.float32
    static member Float64 = ClassWithDefaultValueStaticFields.float64
    static member Decimal = ClassWithDefaultValueStaticFields.decimal
    static member StructTuple2 = ClassWithDefaultValueStaticFields.structTuple2

type ClassWithDefaultValueInstanceFields =
    val X: int
    [<DefaultValue>] val mutable D: int
    [<DefaultValue>] val mutable S: string
    val Y: string
    new (x, y) = { X = x; Y = y }

[<Struct>]
type StructWithDefaultValueInstanceField =
    val X: int
    [<DefaultValue(false)>] val mutable D: int
    val Y: string
    new (x, y) = { X = x; Y = y }

type ClassWithDefaultValueStaticAndInstanceFields =
    [<DefaultValue>] static val mutable private count: int
    val X: int
    [<DefaultValue>] val mutable D: int
    val Y: int
    new (x, y) = { X = x; Y = y }
    static member Count with get () = ClassWithDefaultValueStaticAndInstanceFields.count and set v = ClassWithDefaultValueStaticAndInstanceFields.count <- v

type ClassWithDefaultValueFunctionField =
    val F: int -> int -> int
    [<DefaultValue>] val mutable G: int -> int -> int
    new (f) = { F = f }

[<Struct>]
type NestedStruct =

    val A : float
    val B : bool

    new (a, b) = { A = a; B = b }

[<Struct>]
type TopLevelStruct =

    val A : float
    val B : NestedStruct

    new (a, b) = { A = a; B = b }

type Default1 = int

type Distinct1 =
    // Overloads only distinguished by generic constrain work, see #1908
    static member inline Distinct1 (x: ^``Collection<'T>``, _impl: Default1) = (^``Collection<'T>`` : (static member Distinct1 : _->_) x) : '``Collection<'T>``
    static member inline Distinct1 (_: ^t when ^t : null and ^t : struct, _mthd: Default1) = id //must

    // Overloads only distinguished by struct tuple work, see #2417
    static member OfList(_elements: list<'K * 'V>) = ()
    static member OfList(_elements: list<struct('K * 'V)>) = ()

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

type FlexibleOverloads() =
    member _.For(xs: 'a list, f: 'a -> 'b list) : 'b list = xs |> List.collect f
    member _.For(xs: #seq<'a>, f: 'a -> unit) : int =
        let mutable count = 0
        for x in xs do
            f x
            count <- count + 1
        count

type InfoA = {
    Foo: string
}

type InfoB = {
    InfoA: InfoA
    Bar: string
}

[<Mangle>]
type IUpperMangledInterface =
    abstract Upper: string -> string
    abstract Ping: unit -> string
    abstract Value: string with get, set
    abstract ReadOnlyValue: string with get
    abstract SetterOnlyValue: string with set

type UpperMangledClass() =
    let mutable innerValue = ""

    interface IUpperMangledInterface with
        member _.Upper s = s.ToUpper()
        member _.Ping() = "pong"

        member _.Value
            with get () = innerValue
            and set v = innerValue <- v

        member _.ReadOnlyValue = innerValue
        member _.SetterOnlyValue
            with set v = innerValue <- v

[<Mangle>]
type IGenericMangledInterface<'T> =
    abstract Upper: string -> string
    abstract Ping: unit -> string
    abstract Value: 'T with get, set
    abstract ReadOnlyValue: string with get
    abstract SetterOnlyValue: 'T with set

type GenericMangledClass() =
    let mutable innerValue = ""

    interface IGenericMangledInterface<string> with
        member _.Upper s = s.ToUpper()
        member _.Ping() = "pong"

        member _.Value
            with get () = innerValue
            and set v = innerValue <- v

        member _.ReadOnlyValue = innerValue

        member _.SetterOnlyValue
            with set v = innerValue <- v

[<AbstractClass>]
type InfoAClass(info: InfoA) =
    abstract WithInfo: InfoA -> InfoAClass
    member _.Foo = info.Foo
    member this.WithFoo foo =
        this.WithInfo({ info with Foo = foo })

type InfoBClass(info: InfoB) =
    inherit InfoAClass(info.InfoA)
    override this.WithInfo(infoA) =
        InfoBClass({ info with InfoA = infoA }) :> InfoAClass

type FooInterface =
    abstract Foo: string with get, set
    abstract DoSomething: f: (float -> float -> float) * v: float -> float
    abstract Item: int -> char with get, set
    abstract Sum: [<ParamArray>] items: string[] -> string

[<Mangle>]
type BarInterface =
    abstract Bar: string with get, set
    abstract DoSomething: f: (float -> float -> float) * v: float -> float
    abstract Item: int -> char with get, set
    abstract Item: char -> bool with get
    abstract Sum: [<ParamArray>] items: string[] -> string

[<AbstractClass>]
type FooAbstractClass(x: float) =
    member _.Value = x
    member _.DoSomething(x, y) = x * y
    abstract DoSomething: float -> float

type FooClass(x) =
    inherit FooAbstractClass(5.)
    let mutable x = x
    override this.DoSomething(x) =
        this.DoSomething(x, this.Value)
    static member ChangeChar(s: string, i: int, c: char) =
        s.ToCharArray() |> Array.mapi (fun i2 c2 -> if i = i2 then c else c2) |> String
    interface FooInterface with
        member _.Foo with get() = x and set(y) = x <- y
        member this.DoSomething(f, x) =
            let f = f x
            let x = f 2.
            let y = f 8.
            this.DoSomething(x + y)
        member _.Item with get(i) = x.[i] and set i c = x <- FooClass.ChangeChar(x, i, c)
        member _.Sum(items) = Array.reduce (fun x y -> x + y + x + y) items

[<AbstractClass>]
type BarAbstractClass(x: float) =
    member _.Value = x
    member _.DoSomething(x, y) = x ** y
    abstract DoSomething: float -> float

type BarClass(x) =
    inherit BarAbstractClass(10.)
    let mutable x = x
    override this.DoSomething(x) =
        this.DoSomething(x, this.Value)
    interface BarInterface with
        member _.Bar with get() = x and set(y) = x <- y
        member this.DoSomething(f, x) =
            let f = f x
            let x = f 4.5
            let y = f 7.
            this.DoSomething(x - y)
        member _.Item with get(i) = x.[i] and set i c = x <- FooClass.ChangeChar(x, i + 1, c)
        member _.Item with get(c) = x.ToCharArray() |> Array.exists ((=) c)
        member _.Sum(items) = Array.reduce (fun x y -> x + x + y + y) items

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

type MyUnion1 = Foo of int * int | Bar of float | Baz
type MyUnion2 = Foo of int * int
    with override _.ToString() = "ffff"

type MyRecord1 = { Foo: int; Bar: string }
type MyRecord2 = { Foo: int; Bar: string }

type SubclassTest1() = class end
type SubclassTest2() = inherit SubclassTest1()
type SubclassTest3() = inherit SubclassTest2()

[<Measure>] type a
[<Measure>] type b
[<Measure>] type c = a * b
[<Measure>] type d = a / b

type MeasureTest<[<Measure>] 'T> = { X: float<'T> }
type MeasureTestGen<[<Measure>] 'T, 'V> = { X: float<'T>; Y: 'V }

type MeasureTest1_ = { Y: MeasureTestGen<a, int> }
type MeasureTest1 = { Y: MeasureTest<a*b> }
type MeasureTest2 = { Y: float<c> }
type MeasureTest3 = { Y: MeasureTest<a/b> }
type MeasureTest4 = { Y: float<d> }

// Check that types with product measures compile, see #2532
type MeasureTest5 = { Y: MeasureTest<c> }
type MeasureTest6 = { Y: MeasureTest<d> }

type EnumFoo =
  | Foo = 0
  | Bar = 1

[<AbstractClass>]
type MangledAbstractClass1() =
    class end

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

type IGenericMethodHelpers<'JsonValue> =
    abstract encodeString: string -> 'JsonValue

type IGenericMethodEncodable =
    abstract member Encode<'JsonValue> : helpers: IGenericMethodHelpers<'JsonValue> -> 'JsonValue

// Class implementation that names the method's type parameter ('json) differently
// from the interface ('JsonValue)
type GenericMethodEncodableClass() =
    interface IGenericMethodEncodable with
        member _.Encode<'json>(helpers: IGenericMethodHelpers<'json>) = helpers.encodeString "x"

type IGenericMethodBox<'T> =
    abstract Get: unit -> 'T

// The lambda inside `Get` references the outer generic parameter 'item (via the
// captured `value`); it must not redeclare and shadow it.
let mapGenericMethodBox<'item> (value: 'item) : IGenericMethodBox<'item seq> =
    { new IGenericMethodBox<'item seq> with
        member _.Get() : 'item seq = Seq.map (fun (x: 'item) -> value) [ value ]
    }

type ConcreteClass1() =
    inherit MangledAbstractClass5(2)

// See #3895 - super call with generic class hierarchy uses wrong overload hash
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

type TypeWithByRefMember() =
    static member DoubleIntByRef (x: byref<int>) : unit = x <- 2 * x

let inline doubleIntByRef (x: ^a) (input: int) : int =
    let mutable value = input
    (^a: (static member DoubleIntByRef: byref<int> -> unit) &value)
    value

let byrefFunc(n: byref<int>) =
    n <- n + n

let inline callWithByrefCreatedFromByrefInlined(n: byref<int>) =
    let f = &n
    byrefFunc &f

let inline inlinedFunc(n: 't[]) =
    n.Length

let genericByrefFunc(n: byref<'t[]>) =
    inlinedFunc n

[<Fable.Core.AttachMembers>]
type GenericClassWithStaticMember<'T>() =
    static member Length(xs: 'T list) = xs.Length

[<Fable.Core.AttachMembers>]
type GenericClassWithLetBinding<'TKey, 'TItem when 'TKey: comparison>(maker: 'TKey -> 'TItem) =
    let mutable cache = Map.empty
    let makeForKey key =
        let v = maker key
        cache <- cache.Add(key, v)
        v
    member _.Get(key: 'TKey) : 'TItem =
        cache.TryFind key |> Option.defaultWith (fun () -> makeForKey key)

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

type LazyTree<'a> = LazyNode of 'a * LazyTree<'a> list

let describeLazy (x: Lazy<'a>) : string = string (x.Force())

let walkLazyTree (tree: LazyTree<Lazy<'a>>) : string =
    let rec loop (LazyNode(root, xs)) =
        match xs with
        | [] -> describeLazy root
        | x :: _ -> loop x

    loop tree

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

let tests =
  testList "Types" [

    testCase "Unit arguments work" <| fun () ->
        update () |> equal ((), ())

    testCase "Optional arguments work" <| fun () ->
        let x = MyOptionalClass(?arg2 = Some "2")
        (x.P1, x.P2, x.P3) |> equal (1.0, "2", 1)
        let y = MyOptionalClass(2.0)
        (y.P1, y.P2, y.P3) |> equal (2.0, "1", 1)
        let z = MyOptionalClass(?arg3 = Some 2)
        (z.P1, z.P2, z.P3) |> equal (1.0, "1", 2)

    testCase "Can implement interface optional properties" <| fun () ->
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

    testCase "Can implement interface optional properties with object expression" <| fun () ->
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

    testCase "Optional named params work" <| fun () ->
        StaticClass.NamedParams(foo="5", bar=4) |> equal 9
        StaticClass.NamedParams(foo="3", ?bar=Some 4) |> equal 7
        StaticClass.NamedParams(foo="14") |> equal 11
        StaticClass.NamedParams() |> equal "John is 30 years old"

    testCase "F# optional param works" <| fun () ->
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

    testCase "F# optional param works with no-wrappable options" <| fun () ->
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

    testCase "DefaultParameterValue works" <| fun () ->
        StaticClass.DefaultParam() |> equal true
        StaticClass.DefaultParam(true) |> equal true
        StaticClass.DefaultParam(false) |> equal false

        StaticClass.DefaultParam2(5) |> equal 7
        StaticClass.DefaultParam2(Nullable()) |> equal 3
        StaticClass.DefaultParam2() |> equal 3

    testCase "DefaultParameterValue works with null" <| fun () -> // See #3326
        StaticClass.DefaultNullParam() |> isNull |> equal true
        StaticClass.DefaultNullParam(5) |> isNull |> equal false

    testCase "Inlined methods can have optional arguments" <| fun () ->
        StaticClass.InlineAdd(2, 3) |> equal 5
        StaticClass.InlineAdd(5) |> equal 7

    // TODO: This test produces different results in Fable and .NET
    // See Fable.Transforms.FSharp2Fable.TypeHelpers.makeTypeGenArgs
    // testCase "Reflection for types with measures work" <| fun () ->
    //     Reflection.FSharpType.GetRecordFields(typeof<MeasureTest1_>)
    //     |> Array.item 0
    //     |> fun fi -> fi.PropertyType.GetGenericArguments().Length
    //     |> equal 1

    testCase "Indexed properties work" <| fun () ->
        let f = IndexedProps(5)
        f[4] |> equal 9
        f[3] <- "6"
        f[4] |> equal 13
        f[4.] |> equal 11

    testCase "Static interface members work" <| fun () ->
        let a = ITesting.Testing 5
        a |> equal 5

    testCase "Static interface calls work" <| fun () ->
        getOne<I32>() |> equal 1
        getTwo<I32>() |> equal 2
        getSum<I32>() |> equal 3
        add { V = 1 } { V = 2 } |> equal { V = 3 }
        getOneOfChild<I32>() |> equal 1
        addAndGetOne<Num, I32> { V = 1 } { V = 2 } |> equal ({ V = 3 }, 1)

    testCase "Types can instantiate their parent in the constructor" <| fun () ->
        let t = TestType9()
        t.Greet("Maxime") |> equal "Hello Maxime"

    testCase "Type testing" <| fun () ->
        let x = TestType "test" :> obj
        let y = TestType2 "test" :> obj
        x :? TestType |> equal true
        x :? TestType2 |> equal false
        y :? TestType |> equal false
        y :? TestType2 |> equal true

    testCase "Type testing in pattern matching" <| fun () ->
        let x = TestType "test" :> obj
        match x with
        | :? TestType as x -> x.Value
        | _ -> "FAIL"
        |> equal "test"
        match x with
        | :? TestType2 as x -> x.Value
        | _ -> "FAIL"
        |> equal "FAIL"

    // TODO: Should we make interface testing work in Fable 2?
    // testCase "Children inherits parent interfaces" <| fun () ->
    //     let t4 = TestType4() |> box
    //     t4 :? ITest |> equal true

    // testCase "Interface testing" <| fun () ->
    //     let x = Union1 "test" :> obj
    //     let y = Union2 "test" :> obj
    //     x :? ITest |> equal true
    //     x :? ITest2 |> equal false
    //     y :? ITest |> equal true
    //     y :? ITest2 |> equal false

    // testCase "Interface testing in pattern matching" <| fun () ->
    //     let x = Union2 "test" :> obj
    //     match x with | :? ITest -> true | _ -> false
    //     |> equal true
    //     match x with | :? ITest2 -> true | _ -> false
    //     |> equal false

    testCase "Type testing with JS primitive types works" <| fun () ->
        let test (o: obj) =
            match o with
            | :? string -> "string"
            | :? float -> "number"
            | :? bool -> "boolean"
            | :? unit -> "unit"
            | :? System.Text.RegularExpressions.Regex -> "RegExp"
            | :? (int[]) | :? (string[]) -> "Array"
            | _ -> "unknown"
        "A" :> obj |> test |> equal "string"
        3. :> obj |> test |> equal "number"
        false :> obj |> test |> equal "boolean"
        () :> obj |> test |> equal "unit"
        // Workaround to make sure Fable is passing the argument
        let a = () :> obj in test a |> equal "unit"
        System.Text.RegularExpressions.Regex(".") :> obj |> test |> equal "RegExp"
        [|"A"|] :> obj |> test |> equal "Array"
        [|1;2|] :> obj |> test |> equal "Array"

    testCase "Type test with Date" <| fun () ->
        let isDate (x: obj) =
            match x with
            | :? DateTime -> true
            | _ -> false
        DateTime.Now |> box |> isDate |> equal true
        box 5 |> isDate |> equal false

    testCase "Type test with Long" <| fun () ->
        let isLong (x: obj) =
            match x with
            | :? int64 -> true
            | _ -> false
        box 5L |> isLong |> equal true
        box 50 |> isLong |> equal false

    testCase "Type test with BigInt" <| fun () ->
        let isBigInt (x: obj) =
            match x with
            | :? bigint -> true
            | _ -> false
        box 5I |> isBigInt |> equal true
        box 50 |> isBigInt |> equal false

    testCase "Property names don't clash with built-in JS objects" <| fun () -> // See #168
        let gameState = {
            Now = 1
            Map = "dungeon"
            Players = Map.empty
        }
        gameState.Players.ContainsKey(1) |> equal false

    testCase "Overloads work" <| fun () ->
        let t = TestType5("")
        t.Overload(2) |> equal 4
        t.Overload(2, 3) |> equal 5

    testCase "Overloads distinguished by a flexible type work" <| fun () ->
        let t = FlexibleOverloads()
        t.For([1; 2], fun i -> [i; i * 10]) |> equal [1; 10; 2; 20]
        let mutable sum = 0
        t.For([|1; 2; 3|], fun i -> sum <- sum + i) |> equal 3
        sum |> equal 6

    testCase "Overloads distinguished by function or delegate work" <| fun () ->
        let inc: int -> int = fun x -> x + 1
        let add: int -> int -> int = fun x y -> x + y
        applyDelegateOverload<DelegateOverloads, int -> int> inc 1 |> equal 2
        DelegateOverloads.Apply(System.Func<int, int>(fun x -> x + 1), 1) |> equal 102
        applyDelegateOverload<DelegateOverloads, int -> int -> int> add 1 |> equal 2
        DelegateOverloads.Apply(System.Func<int, int, int>(fun x y -> x + y), 1) |> equal 102
        DelegateOverloads.Apply(System.Action<int>(ignore), 1) |> equal 201

    testCase "Overloads distinguished by nested delegate work" <| fun () ->
        let fn: System.Func<int, int> -> int = fun g -> g.Invoke 1
        NestedDelegateOverloads.C(fn) |> equal "fn:2"
        NestedDelegateOverloads.C(System.Func<int, int, int>(fun x y -> x + y)) |> equal "del:3"
        let fnG: System.Func<int, int> -> int = fun g -> g.Invoke 5
        GenericNestedDelegateOverloads<int>.C(fnG, 1) |> equal 5
        GenericNestedDelegateOverloads<int>.C(System.Func<int, int, int>(fun x y -> x + y), 4) |> equal 8

    testCase "Overloads distinguished by constrained delegate generics work" <| fun () ->
        ConstrainedDelegateOverloads.N(System.Func<string, int>(fun _ -> 1)) |> equal "one"
        ConstrainedDelegateOverloads.N(System.Func<int, string, int>(fun x _ -> x)) |> equal "two"

    testCase "Static members can be overloaded on return type" <| fun () ->
        (ReturnTypeInject.Pure "ready": string list) |> equal [ "ready" ]
        (ReturnTypeInject.Pure "ready": string option) |> equal (Some "ready")

    testCase "Instance members can be overloaded on return type" <| fun () ->
        let converter = ReturnTypeConverter(3)
        (converter.Get 2: int) |> equal 6
        (converter.Get 2: string) |> equal "6s"

    testCase "Members without arguments can be overloaded on return type" <| fun () ->
        let converter = ReturnTypeConverter(3)
        (converter.NoArg(): int) |> equal 3
        (converter.NoArg(): string) |> equal "f3"

    testCase "Members of generic types can be overloaded on return type" <| fun () ->
        let box = ReturnTypeBox(5)
        (box.Unwrap 6: int list) |> equal [ 5; 6 ]
        (box.Unwrap 6: int option) |> equal (Some 5)

    testCase "Extension members can be overloaded on return type" <| fun () ->
        ("ab".Append 2: int) |> equal 4
        ("ab".Append 2: string) |> equal "ab2"

    testCase "Return type overloads do not collide with overloads having one more parameter" <| fun () ->
        let mixed = ReturnTypeMixed()
        (mixed.N 1: string) |> equal "n1"
        (mixed.N 1: int) |> equal 11
        mixed.N(1, "a") |> equal "an1"

    testCase "Return types using different method generic parameters can be overloaded" <| fun () ->
        (ReturnTypeGen.Wrap<int> 1: int list) |> equal [ 1 ]
        (ReturnTypeGen.Wrap 1: string list) |> equal []
        let box = ReturnTypeGenBox("a")
        (box.Pair<int> 1: (string * int) list) |> equal [ ("a", 1) ]
        (box.Pair 1: (string * bool) list) |> equal []

    testCase "A private return type overload does not hide a public one with the same parameters" <| fun () ->
        (ReturnTypeScale.Apply 3: string) |> equal "p300"

    testCase "Return type overloads with generic parameters in a different order are different members" <| fun () ->
        (ReturnTypeSwappedGenerics.Pick<int, string>(box 1, box "s"): string) |> equal "s"
        ReturnTypeSwappedGenerics.First() |> equal 1

    testCase "Delegate return types with different signatures can be overloaded" <| fun () ->
        let toInt: System.Func<int, int> = ReturnTypeDelegates.Make 3
        let toString: System.Func<int, string> = ReturnTypeDelegates.Make 3
        toInt.Invoke 4 |> equal 12
        toString.Invoke 4 |> equal "-1"

    testCase "Mangled interface members can be overloaded on return type" <| fun () ->
        let reader = ReturnTypeReader() :> IReturnTypeReader
        (reader.Read "abc": int) |> equal 3
        (reader.Read "abc": string) |> equal "abcabc"

    testCase "Interface members with a unit argument can be overloaded on return type" <| fun () ->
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

    testCase "Interface return type overloads do not collide with overloads having one more parameter" <| fun () ->
        let mixed = ReturnTypeMixedImpl() :> IReturnTypeMixed
        (mixed.M 1: string) |> equal "str1"
        (mixed.M 1: int) |> equal 2
        mixed.M(1, "a") |> equal "a1"

    testCase "Abstract members can be overloaded on return type" <| fun () ->
        let parser: ReturnTypeParser = ReturnTypeDerivedParser()
        (parser.Parse "true": int) |> equal 4
        (parser.Parse "true": bool) |> equal true

    testCase "Object expressions can implement members overloaded on return type" <| fun () ->
        let parser =
            { new ReturnTypeParser() with
                [<AllowOverloadOnReturnType>] member _.Parse(s: string) : int = 7
                [<AllowOverloadOnReturnType>] member _.Parse(text: string) : bool = false
            }

        (parser.Parse "true": int) |> equal 7
        (parser.Parse "true": bool) |> equal false

    testCase "Abstract members of generic types can be overloaded on return type" <| fun () ->
        let source = ReturnTypeStringSource()
        (source.Get 1: string list) |> equal [ "1" ]
        ((source :> ReturnTypeGenericSource<string>).Get 1: string option) |> equal (Some "1")

    testCase "Abstract members with a unit argument can be overloaded on return type" <| fun () ->
        let shape = ReturnTypeSquare(3) :> ReturnTypeShape
        (shape.Area(): int) |> equal 9
        (shape.Area(): string) |> equal "sq3"

    testCase "Abstract return types using different method generic parameters can be overloaded" <| fun () ->
        let maker: ReturnTypeGenMaker = ReturnTypeListMaker()
        (maker.Make<string> "s": string list) |> equal [ "s"; "s" ]
        (maker.Make "s": bool list) |> equal []

    testCase "Base calls pick the overload by return type through an instantiated generic base" <| fun () ->
        let leaf = ReturnTypeIntLeaf()
        (leaf.Get 5: int list) |> equal [ 5; 5; 99 ]
        (leaf.Get 5: int) |> equal 600

    testCase "Base calls pick the overload by return type when an intermediate class adds one" <| fun () ->
        let leaf = ReturnTypeSlotLeaf()
        (leaf.Get 3: string) |> equal "a1-3!"
        ((leaf :> ReturnTypeSlotBase).Get 3: int) |> equal 31

    testCase "Base calls pick the slot of the called member when generic parameter names coincide" <| fun () ->
        let leaf = ReturnTypeGenSlotLeaf()
        ((leaf :> ReturnTypeGenSlotBase<string>).Get 1: string) |> equal "gb-gm!"
        ((leaf :> ReturnTypeGenSlotMiddle<int>).Get 1: int) |> equal 43

    testCase "Type abbreviation works" <| fun () ->
        let t = T4()
        t.Value2 |> equal "Bye"

    testCase "Getter and Setter work" <| fun () ->
        let t = TestType6(5)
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

    testCase "Getter and Setter with indexer work" <| fun () ->
        let t = TestType7(1, 2, 3)
        t.Value(1) |> equal 2
        t.Value(2) |> equal 3
        t.Value(1) <- 5
        t.Value(1) |> equal 5
        t.Value(2) |> equal 3

    testCase "Attached Getters Setters and Indexers work" <| fun () ->
        let t = TestTypeAttached(1, 2, 3)
        t.Value1 |> equal 2
        t.Value1 <- 22
        t.Value1 |> equal 22
        t.Value(0) |> equal 1
        t.Value(0) <- 11
        t.Value(0) |> equal 11
        t[2] |> equal 3
        t[2] <- 33
        t[2] |> equal 33

    testCase "Interface Getters Setters and Indexers work" <| fun () ->
        let t = TestProps([| 1; 2; 3 |]) :> ITestProps
        t.Value1 |> equal 2
        t.Value1 <- 22
        t.Value1 |> equal 22
        t.Value(0) |> equal 1
        t.Value(0) <- 11
        t.Value(0) |> equal 11
        t[2] |> equal 3
        t[2] <- 33
        t[2] |> equal 33

    testCase "Statically resolved instance calls work" <| fun () ->
        let a = { thing = 5 }
        let b = { label = "five" }
        show a |> equal "5"
        show b |> equal "five"

    testCase "Statically resolved static calls work" <| fun () ->
        let a = { thing = 5 }
        let b = { label = "five" }
        showStatic a |> equal "Static: 5"
        showStatic b |> equal "Static: five"

    testCase "Guid.NewGuid works" <| fun () ->
        let g1 = Guid.NewGuid()
        let g2 = Guid.NewGuid()
        g1 = g2 |> equal false
        let s1 = string g1
        equal 36 s1.Length
        Text.RegularExpressions.Regex.IsMatch(
            s1, "^[a-f0-9]{8}(?:-[a-f0-9]{4}){3}-[a-f0-9]{12}$")
        |> equal true
        let g3 = Guid.Parse s1
        g1 = g3 |> equal true

    testCase "Guid.CreateVersion7 works" <| fun () ->
        let g1 = Guid.CreateVersion7()
        let g2 = Guid.CreateVersion7()
        g1 = g2 |> equal false
        let s1 = string g1
        equal 36 s1.Length
        // Check version nibble is '7'
        equal '7' s1[14]
        // Check variant nibble is 8, 9, a, or b
        let variantChar = s1[19]
        (variantChar = '8' || variantChar = '9' || variantChar = 'a' || variantChar = 'b') |> equal true

    testCase "Guid.CreateVersion7 with DateTimeOffset works" <| fun () ->
        let dto = DateTimeOffset(2024, 1, 1, 0, 0, 0, TimeSpan.Zero)
        let g1 = Guid.CreateVersion7(dto)
        let g2 = Guid.CreateVersion7(dto)
        g1 = g2 |> equal false
        let s1 = string g1
        equal 36 s1.Length
        equal '7' s1[14]
        let variantChar = s1[19]
        (variantChar = '8' || variantChar = '9' || variantChar = 'a' || variantChar = 'b') |> equal true

    testCase "Guid.CreateVersion7 is monotonic" <| fun () ->
        [1 .. 100]
        |> List.map (fun ms -> DateTimeOffset(2024, 1, 1, 0, 0, 0, ms, TimeSpan.Zero))
        |> List.map (fun dto -> Guid.CreateVersion7(dto))
        |> List.pairwise
        |> List.iter (fun (g1, g2) -> g1 < g2 |> equal true)

    testCase "Guid.Empty works" <| fun () ->
        let g1 = Guid.Empty
        string g1 |> equal "00000000-0000-0000-0000-000000000000"

    testCase "Guid.ToString works" <| fun () ->
        let g1 = Guid.Parse "dec42487-c02b-42a6-9a10-0263a5a7fdf1"
        string g1 |> equal "dec42487-c02b-42a6-9a10-0263a5a7fdf1"

    testCase "lazy works" <| fun () ->
        let mutable snitch = 0
        let lazyVal =
            lazy
                snitch <- snitch + 1
                5
        equal 0 snitch
        equal 5 lazyVal.Value
        equal 1 snitch
        lazyVal.Force() |> equal 5
        equal 1 snitch

    testCase "Lazy.CreateFromValue works" <| fun () ->
        let mutable snitch = 0
        let lazyVal =
            Lazy<_>.CreateFromValue(
                snitch <- snitch + 1
                5)
        equal 1 snitch
        equal 5 lazyVal.Value
        equal 1 snitch

    testCase "lazy.IsValueCreated works" <| fun () ->
        let mutable snitch = 0
        let lazyVal =
            Lazy<_>.Create(fun () ->
                snitch <- snitch + 1
                5)
        equal 0 snitch
        equal false lazyVal.IsValueCreated
        equal 5 lazyVal.Value
        equal true lazyVal.IsValueCreated
        lazyVal.Force() |> equal 5
        equal true lazyVal.IsValueCreated

    testCase "Lazy constructor works" <| fun () ->
        let items = Lazy<string list>(fun () -> ["a";"b";"c"])
        let search e = items.Value |> List.tryFind (fun m -> m = e)
        search "b" |> equal (Some "b")
        search "d" |> equal None

    testCase "Local function generic over a Lazy subtype constraint works" <| fun () ->
        LazyNode(lazy 5, [LazyNode(lazy 7, [])]) |> walkLazyTree |> equal "7"
        LazyNode(lazy 5, []) |> walkLazyTree |> equal "5"

    testCase "Secondary constructors work" <| fun () ->
        let s1 = SecondaryCons(3)
        let s2 = SecondaryCons()
        equal 3 s1.Value
        equal 5 s2.Value

    // testCase "Inheriting from secondary constructors works" <| fun () ->
    //     let s = SecondaryConsChild()
    //     equal 5 s.Value

    testCase "Multiple constructors work" <| fun () ->
        let m1 = MultipleCons()
        let m2 = MultipleCons(5)
        let m3 = MultipleCons(7,7)
        equal 5 m1.Value
        equal 9 m2.Value
        equal 14 m3.Value

#if !FABLE_COMPILER_TYPESCRIPT
    testCase "Abstract methods with default work" <| fun () -> // See #505
        let x = ConcreteClass()
        x.MethodWithDefault() |> equal "Hello "
        x.MustImplement() |> equal "World!!"
        x.CallMethodWithDefault() |> equal "Hello World!!"
        let x = ConcreteClass2()
        x.CallMethodWithDefault() |> equal "Hi World!!"

    testCase "Abstract properties with getters and setters work" <| fun () ->
        let x = ConcreteClass3() :> AbstractClass3
        x.MyProp <- 2
        equal 7 x.MyProp
#endif

    testCase "Interface setters don't conflict" <| fun () -> // See #505
        let x = XISomeInterface () :> ISomeInterface
        x.Sender |> equal 0
        x.Sender <- 5
        x.Sender |> equal 5

    testCase "A type can overload an interface method" <| fun () ->
        let foo = FooImplementor()
        foo.Foo() |> equal "foo"
        (foo :> IFoo).Foo() |> equal "foobar"
        mangleFoo foo |> equal "foobar"

    testCase "A child can be casted to parent's interface" <| fun () ->
        let foo = FooImplementorChild()
        foo.Foo() |> equal "foofoofoo"
        (foo :> IFoo).Foo() |> equal "foofoofoobar"
        mangleFoo foo |> equal "foofoofoobar"

    testCase "A type can overload an interface getter" <| fun () ->
        let foo = FooImplementor()
        foo.Bar |> equal "he"
        (foo :> IFoo).Bar |> equal "heho"

    testCase "A type can overload an interface setter" <| fun () ->
        let foo = FooImplementor()
        foo.MySetter <- 7
        foo.MySetter |> equal 9
        (foo :> IFoo).MySetter <- 7
        (foo :> IFoo).MySetter |> equal 19

    // TODO: Interface and abstract methods with same name clash
    testCase "A type overloading an interface method can be inherited" <| fun () ->
        let foo = ChildFoo() :> AbstractFoo
        foo.Foo2() |> equal "BAR"
        (foo :> IFoo).Foo() |> equal "BARFOO"
        mangleFoo foo |> equal "BARFOO"

    testCase "Interface casting round-trip" <| fun () -> // See #1452
        let d = new DowncastTest(3) :> System.IDisposable
        let t = d :?> DowncastTest
        t.Value |> equal 3
        equal 3 <|
            match d with
            | :? DowncastTest as t2 -> t2.Value
            | _ -> 5

    testCase "Calling default implementation of base members don't cause infinite recursion" <| fun () -> // See #701
        let x = ExtendedClass()
        x.Init() |> equal 7
        (x :> BaseClass).Init() |> equal 7

    testCase "Calling default implementation of base properties don't cause infinite recursion" <| fun () -> // See #701
        let x = ExtendedClass()
        x.Prop |> equal "base-extension"
        (x :> BaseClass).Prop |> equal "base-extension"

    testCase "Calling base members works" <| fun () -> // See #1464
        let bar = ExtendedClass2()
        bar.B() |> equal 1

    testCase "Circular dependencies work" <| fun () -> // See #569
        let location = { name="NY"; employees=[] }
        let alice = { name="Alice"; age=20.0; location=location  }
        location.name |> equal "NY"
        alice.age |> equal 20.

    testCase "Value Type records work" <| fun () -> // See #568
        let foo1 = ValueType<_>("foo")
        let foo2 = ValueType<_>("foo")
        foo1.Value |> equal "foo"
        foo1.value |> equal "foo"
        foo1 = foo2 |> equal true

    testCase "Value Type unions work" <| fun () ->
        let du1 = StructUnion.Value "du"
        let du2 = StructUnion.Value "du"
        du1 = du2 |> equal true

    testCase "Value Type tuples work" <| fun () ->
        let tu1 = struct ("a","b")
        let tu2 = struct ("a","b")
        tu1 = tu2 |> equal true

    testCase "Value Types work" <| fun () ->
        let bar1 = ValueType1("bar")
        let bar2 = ValueType1("bar")
        bar1.Value |> equal "bar"
        bar1 = bar2 |> equal true

    testCase "Other Value Types work" <| fun () ->
        let test2 = ValueType2(3, 4)
        test2.Value |> equal 7
        let p = Point2D(2.)
        p.Y |> equal 2.

#if !FABLE_COMPILER_TYPESCRIPT
    testCase "struct without explicit ctor works" <| fun () ->
        let t1 = ValueType3(X=10)
        t1.X |> equal 10
        let mutable t2 = ValueType3()
        t2.X |> equal 0
        t1 |> notEqual t2
        (compare t1 t2) |> equal 1
        t2.X <- 10
        t1 |> equal t2
        (compare t1 t2) |> equal 0
#endif

    testCase "Struct with mutable fields works" <| fun () ->
        let x = ValueTypeR(-10.0)
        x.X |> equal -10.0
        x.IsEmpty() |> equal true

    testCase "copying struct records works" <| fun () -> // See #3371
        let simple : SimpleRecord = { A = ""; B = "B" }
        let simpleRecord = { simple with A = "A" }
        simpleRecord.A |> equal "A"
        simpleRecord.B |> equal "B"
        simple.A |> equal ""
        simple.B |> equal "B"

    testCase "copy-update expression on this in struct member works" <| fun () -> // See #3828
        let r : SimpleRecord = { A = "hello"; B = "world" }
        let r2 = r.WithA("foo")
        r2.A |> equal "foo"
        r2.B |> equal "world"

    testCase "Custom F# exceptions work" <| fun () ->
        try
            MyEx(4,"ERROR") |> raise
        with
        | MyEx(4, msg) as e -> (box e :? Exception, msg + "!!")
        | MyEx(_, msg) as e -> (box e :? Exception, msg + "??")
        | ex -> (false, "unknown")
        |> equal (true, "ERROR!!")

    testCase "Custom exceptions work" <| fun () ->
        try
            MyEx2(5.5) |> raise
        with
        | :? MyEx2 as ex -> (box ex :? Exception, ex.Message, ex.Code)
        | ex -> (false, "unknown", 0.)
        |> equal (true, "Code: 5", 5.5)

    testCase "Overridden exception Message works" <| fun () -> // See #5470
        let e = MessageOverrideEx()
        e.Message |> equal "override"
        (e :> exn).Message |> equal "override"
        (try raise e with ex -> ex.Message) |> equal "override"
        (e :> exn).ToString().Contains("override") |> equal true
        MessageFromBaseEx("outer", exn "inner").Message |> equal "outer (inner)"
        (MessageFromParentEx() :> exn).Message |> equal "child (inner)"
        (try raise (MessageOverrideFsEx "error") with ex -> ex.Message) |> equal "F# error"
        (MessageOverrideFsEx "error").ToString().Contains("F# error") |> equal true
        (string (MessageOverrideFsEx "error")).Contains("F# error") |> equal true

    testCase "base exception properties can be read outside overrides" <| fun () ->
        let e = MessageFromBaseEx("outer", exn "inner")
        e.BaseMessage |> equal "outer"
        e.BaseInnerException.Message |> equal "inner"

    testCase "Failure pattern matches exceptions of type System.Exception" <| fun () ->
        (try failwith "plain" with e -> e) |> failureMessage |> equal (Some "plain")
        (try failwithf "format %d" 1 with e -> e) |> failureMessage |> equal (Some "format 1")
        Failure "ctor" |> failureMessage |> equal (Some "ctor")
        Exception "direct" |> failureMessage |> equal (Some "direct")

    testCase "Failure pattern doesn't match other exception types" <| fun () ->
        MyEx(4, "custom") |> failureMessage |> equal None
        ArgumentException "bad" |> failureMessage |> equal None
        InvalidOperationException "nope" |> failureMessage |> equal None
        MyEx2(5.5) |> failureMessage |> equal None
        (try invalidOp "op" with e -> e) |> failureMessage |> equal None

#if FABLE_COMPILER
    testCase "Failure pattern matches a native Error but not its subclasses" <| fun () ->
        let error: exn = try JsInterop.emitJsExpr () "(() => { throw new Error('native'); })()" with e -> e
        let typeError: exn = try JsInterop.emitJsExpr () "(() => { throw new TypeError('type'); })()" with e -> e
        error |> failureMessage |> equal (Some "native")
        typeError |> failureMessage |> equal None
#endif

    testCase "Exception ToString contains the message" <| fun () -> // See #4197
        let msg =
            try
                failwith "test message"
                ""
            with ex -> ex.ToString()

        msg.Contains("test message") |> equal true

    testCase "reraise works" <| fun () ->
        try
            try
                Exception("Will I be reraised?") |> raise
            with _ ->
                try
                    reraise()
                with _ -> reraise()
            "foo"
        with ex -> ex.Message
        |> equal "Will I be reraised?"

    testCase "ArgumentException with message and inner exception works" <| fun () ->
        let inner = exn "the inner cause"
        let ex = System.ArgumentException("outer message", inner)
        ex.Message |> equal "outer message"
        ex.InnerException.Message |> equal "the inner cause"

    testCase "This context is not lost in closures within implicit constructor" <| fun () -> // See #1444
        ThisContextInConstructor(7).Value() |> equal 7

    testCase "Type can be casted to an interface implemented by parent" <| fun () ->
        let c = TestType10Child()
        let f1 = c :> ITest4
        let f2 = c :> ITest3
        f1.Add(4, 5) |> equal 9
        f1.Add2(4, 5) |> equal -1
        f2.Add2(4, 5) |> equal -1

    testCase "ClassAttribute works" <| fun () -> // See #573
        let t1 = TypeWithClassAttribute(8)
        t1.Pos |> equal 8

    testCase "Issue #1975: Compile type with parameterized units of measure as generic" <| fun () ->
        let a = makeTestTypeWithParameterizedUnitMeasureType 2.
        equal 2. a.Value

    // Test ported from https://github.com/fable-compiler/Fable/pull/1336/files
//    testCase "default value attributes works" <| fun _ ->
//        let withDefaultValue = TestTypeWithDefaultValue()
//
//        withDefaultValue.IntValue |> equal Unchecked.defaultof<int>
//        withDefaultValue.IntValue |> equal 0
//
//        withDefaultValue.StringValue |> equal Unchecked.defaultof<string>
//        withDefaultValue.StringValue |> equal null
//
//        withDefaultValue.ObjValue |> equal Unchecked.defaultof<System.Collections.Generic.Dictionary<string, string>>
//        withDefaultValue.ObjValue |> equal null

// #if !FABLE_COMPILER_TYPESCRIPT
    testCase "Private fields don't conflict with parent classes" <| fun _ -> // See #2070
        let a1 = InfoBClass({ InfoA = { Foo = "foo" }; Bar = "bar" }) :> InfoAClass
        let a2 = a1.WithFoo("foo2")
        a1.Foo |> equal "foo"
        a2.Foo |> equal "foo2"

    // See #2084
    testCase "Non-mangled interfaces work with object expressions" <| fun _ ->
        let mutable foo = "Foo"
        let foo = { new FooInterface with
                        member _.Foo with get() = foo and set x = foo <- x
                        member _.DoSomething(f, x) = let f = f 1. in f x * f 0.2
                        member _.Item with get(i) = foo.[i] and set i c = foo <- FooClass.ChangeChar(foo, i - 1, c)
                        member _.Sum(items) = Array.reduce (+) items }

        let addPlus2 x y = x + y + 2.
        let multiplyTwice x y = x * y * y

        foo.[3] <- 'W'
        foo.Foo <- foo.Foo + foo.DoSomething(addPlus2, 3.).ToString("F2").Replace(",", ".") + foo.[2].ToString()
        foo.Foo <- foo.Foo + foo.Sum("a", "bc", "d")

        foo.Foo |> equal "FoW19.20Wabcd"

    // See #2084
    testCase "Mangled interfaces work with object expressions" <| fun _ ->
        let mutable bar = "Bar"
        let bar = { new BarInterface with
                        member _.Bar with get() = bar and set x = bar <- x
                        member _.DoSomething(f, x) = let f = f 4.3 in f x + f x
                        member _.Item with get(i) = bar.[i] and set _ c = bar <- FooClass.ChangeChar(bar, 0, c)
                        member _.Item with get(c) = bar.ToCharArray() |> Array.exists ((=) c)
                        member _.Sum(items) = Array.rev items |> Array.reduce (+)  }

        let addPlus2 x y = x + y + 2.
        let multiplyTwice x y = x * y * y

        bar.[3] <- 'Z'
        bar.Bar <- bar.Bar + bar.DoSomething(multiplyTwice, 3.).ToString("F2").Replace(",", ".") + bar.[2].ToString() + (sprintf "%b%b" bar.['B'] bar.['x'])
        bar.Bar <- bar.Bar + bar.Sum("a", "bc", "d")

        bar.Bar |> equal "Zar77.40rfalsefalsedbca"

    // See #2084
    testCase "Non-mangled interfaces work with classes" <| fun _ ->
        let addPlus2 x y = x + y + 2.
        let multiplyTwice x y = x * y * y
        let foo2 = FooClass("Foo") :> FooInterface
        foo2.[0] <- 'W'
        foo2.Foo <- foo2.Foo + foo2.DoSomething(multiplyTwice, 3.).ToString("F2").Replace(',', '.') + foo2.[2].ToString()
        foo2.Foo <- foo2.Foo + foo2.Sum("a", "bc", "d")
        foo2.Foo |> equal "Woo1020.00oabcabcdabcabcd"

    // See #2084
    testCase "Mangled interfaces work with classes" <| fun _ ->
        let addPlus2 x y = x + y + 2.
        let multiplyTwice x y = x * y * y
        let bar2 = BarClass("Bar") :> BarInterface
        bar2.[0] <- 'Z'
        bar2.Bar <- bar2.Bar + bar2.DoSomething(addPlus2, 3.).ToString("F2").Replace(",", ".") + bar2.[2].ToString() + (sprintf "%b%b" bar2.['B'] bar2.['x'])
        bar2.Bar <- bar2.Bar + bar2.Sum("a", "bc", "d")
        bar2.Bar |> equal "BZr9536.74rtruefalseaabcbcaabcbcdd"
// #endif

    testCase "Multiple `this` references work in nested attached members" <| fun _ ->
        (MixedThese(2) :> Interface1).Create(3).Add() |> equal 5

    testCase "Generic static member on generic attached class re-declares type param" <| fun () ->
        GenericClassWithStaticMember<int>.Length([1; 2; 3]) |> equal 3

    testCase "Generic attached class with let-binding helper does not shadow class type params" <| fun () ->
        let src = GenericClassWithLetBinding<string, int>(fun k -> k.Length)
        src.Get("hello") |> equal 5
        src.Get("hi") |> equal 2

    testCase "Two unions of different type with same shape are not equal" <| fun () ->
        areEqual (MyUnion1.Foo(1,2)) (MyUnion2.Foo(1,2)) |> equal false
        areEqual (MyUnion1.Foo(1,2)) (MyUnion1.Foo(1,2)) |> equal true

    testCase "Two records of different type with same shape are not equal" <| fun () ->
        areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord2.Foo = 2; Bar = "oh" } |> equal false
        areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord1.Foo = 2; Bar = "oh" } |> equal true

    testCase "IsSubclassOf checks whole hierarchy" <| fun () ->
        typeof<SubclassTest2>.IsSubclassOf(typeof<SubclassTest1>) |> equal true
        typeof<SubclassTest3>.IsSubclassOf(typeof<SubclassTest1>) |> equal true

    testCase "IsSubclassOf returns true for System.Object" <| fun () ->
        typeof<SubclassTest2>.IsSubclassOf(typeof<obj>) |> equal true
        typeof<string>.IsSubclassOf(typeof<obj>) |> equal true
        typeof<int>.IsSubclassOf(typeof<obj>) |> equal true
        typeof<unit -> unit>.IsSubclassOf(typeof<obj>) |> equal true

    testCase "IsInstanceOfType works with class types" <| fun () ->
        let s1, s2 = SubclassTest1(), SubclassTest2()
        typeof<obj>.IsInstanceOfType(s1) |> equal true
        typeof<SubclassTest1>.IsInstanceOfType(s1) |> equal true
        typeof<SubclassTest2>.IsInstanceOfType(s1) |> equal false
        typeof<SubclassTest3>.IsInstanceOfType(s1) |> equal false
        typeof<SubclassTest1>.IsInstanceOfType(s2) |> equal true
        typeof<SubclassTest2>.IsInstanceOfType(s2) |> equal true
        typeof<SubclassTest3>.IsInstanceOfType(s2) |> equal false

    testCase "IsInstanceOfType works with nominal records" <| fun () ->
        typeof<MyRecord1>.IsInstanceOfType({ MyRecord1.Foo = 2; Bar = "oh" }) |> equal true
        typeof<obj>.IsInstanceOfType({ MyRecord1.Foo = 2; Bar = "oh" }) |> equal true
        typeof<MyRecord2>.IsInstanceOfType({ MyRecord1.Foo = 2; Bar = "oh" }) |> equal false

    testCase "IsInstanceOfType works with nominal unions" <| fun () ->
        typeof<MyUnion1>.IsInstanceOfType(MyUnion1.Foo(1,2)) |> equal true
        typeof<obj>.IsInstanceOfType(MyUnion1.Foo(1,2)) |> equal true
        typeof<MyUnion2>.IsInstanceOfType(MyUnion1.Foo(1,2)) |> equal false

    // Expected to always return true for any numeric type, just like :? operator
    testCase "IsInstanceOfType works with enums" <| fun () ->
        typeof<EnumFoo>.IsInstanceOfType(EnumFoo.Foo) |> equal true
        typeof<EnumFoo>.IsInstanceOfType(EnumFoo.Bar) |> equal true
        typeof<obj>.IsInstanceOfType(EnumFoo.Bar) |> equal true

    // Expected to always return true for any function and function type, just like :? operator
    testCase "IsInstanceOfType works with functions" <| fun () ->
        typeof<unit -> unit>.IsInstanceOfType(fun () -> ()) |> equal true
        typeof<obj>.IsInstanceOfType(fun () -> ()) |> equal true
        //typeof<unit -> int>.IsInstanceOfType(fun () -> ()) |> equal false
        typeof<string -> int>.IsInstanceOfType(String.length) |> equal true
        typeof<obj>.IsInstanceOfType(String.length) |> equal true
        //typeof<int -> int>.IsInstanceOfType(String.length) |> equal false

    testCase "IsInstanceOfType works with primitives" <| fun () ->
        typeof<string>.IsInstanceOfType("hello") |> equal true
        typeof<obj>.IsInstanceOfType("hello") |> equal true
        typeof<string>.IsInstanceOfType(5) |> equal false
        typeof<int>.IsInstanceOfType(5) |> equal true
        typeof<obj>.IsInstanceOfType(5) |> equal true
        typeof<int>.IsInstanceOfType("hello") |> equal false

#if FABLE_COMPILER
    testCase "Choice with arity 3+ is represented correctly" <| fun () -> // See #2485
        Choice2Of3 55 |> Fable.Core.Reflection.getCaseName |> equal "Choice2Of3"
        Choice3Of3 55 |> Fable.Core.Reflection.getCaseName |> equal "Choice3Of3"
#endif

    testCase "Can call the base version of a mangled abstract method that was declared above in the hierarchy" <| fun () ->
        let c = ConcreteClass1()
        c.MyMethod(4) |> equal 58

    // See #3895 - super call in generic class hierarchy was using wrong mangled name
    testCase "Super call works correctly in multi-level generic class hierarchy" <| fun () ->
        let log = ResizeArray<string>()
        let obj = GenericAttachLeaf3895(log)
        obj.Attach("hello")
        // Each override delegates to base before logging, so the chain unwinds Base -> Mid -> Leaf
        log |> List.ofSeq |> equal [ "Base"; "Mid"; "Leaf" ]

    // See #3328
    testCase "SRTP works with byref" <| fun () ->
      let result = doubleIntByRef (TypeWithByRefMember()) 7
      result |> equal 14

    // See #3328
    testCase "inline byref works" <| fun () ->
        let mutable an_int = 22
        callWithByrefCreatedFromByrefInlined &an_int
        an_int |> equal 44

    // See #3328
    testCase "inline byref works (with separate binding for reference)" <| fun () ->
        let mutable an_int = 33
        let intRef = &an_int
        ignore intRef
        callWithByrefCreatedFromByrefInlined &intRef
        an_int |> equal 66

    testCase "inline with generic byref works" <| fun () ->
        let mutable arr = [| 1; 2; 3 |]
        let result = genericByrefFunc &arr
        result |> equal 3

    testCase "mangled method on interface works"
    <| fun () ->
        let upper = UpperMangledClass()
        (upper :> IUpperMangledInterface).Upper("hello") |> equal "HELLO"
        (upper :> IUpperMangledInterface).Ping() |> equal "pong"
        (upper :> IUpperMangledInterface).Value |> equal ""
        (upper :> IUpperMangledInterface).Value <- "value"
        (upper :> IUpperMangledInterface).Value |> equal "value"
        (upper :> IUpperMangledInterface).ReadOnlyValue |> equal "value"
        (upper :> IUpperMangledInterface).SetterOnlyValue <- "setter only value"
        (upper :> IUpperMangledInterface).Value |> equal "setter only value"

    testCase "mangled method on generic interface works"
    <| fun () ->
        let upper = GenericMangledClass()
        (upper :> IGenericMangledInterface<string>).Upper("hello") |> equal "HELLO"
        (upper :> IGenericMangledInterface<string>).Ping() |> equal "pong"
        (upper :> IGenericMangledInterface<string>).Value |> equal ""
        (upper :> IGenericMangledInterface<string>).Value <- "value"
        (upper :> IGenericMangledInterface<string>).Value |> equal "value"
        (upper :> IGenericMangledInterface<string>).ReadOnlyValue |> equal "value"
        (upper :> IGenericMangledInterface<string>).SetterOnlyValue <- "setter only value"
        (upper :> IGenericMangledInterface<string>).Value |> equal "setter only value"

    // Test for generic type parameter static member resolution in inline functions
    // https://github.com/fable-compiler/Fable/issues/4093
    testCase "Inline function with two generic parameters resolves static members correctly" <| fun () ->
        let result = getTwoValues<TestTypeA, TestTypeB>()
        result |> equal ("A", "B")

    testCase "Inline function with three generic parameters resolves static members correctly" <| fun () ->
        let result = getThreeValues<TestTypeA, TestTypeB, TestTypeC>()
        result |> equal ("A", "B", "C")

    testCase "Inline function with multiple constraints per type parameter works" <| fun () ->
        let result = getValuesAndCombine<TestTypeA, TestTypeB> 10 20
        result |> equal (("A", 130), ("B", 230))

    testCase "Inline function with reversed type parameter order works" <| fun () ->
        let result = getReversed<TestTypeA, TestTypeB>()
        result |> equal ("B", "A")

    testCase "Nested inline functions resolve generic parameters correctly" <| fun () ->
        let result = outerGet<TestTypeA, TestTypeB>()
        result |> equal ("A", "B")

    testCase "Different type parameter combinations work correctly" <| fun () ->
        let result1 = getTwoValues<TestTypeB, TestTypeA>()
        result1 |> equal ("B", "A")

        let result2 = getTwoValues<TestTypeC, TestTypeA>()
        result2 |> equal ("C", "A")

        let result3 = getTwoValues<TestTypeB, TestTypeC>()
        result3 |> equal ("B", "C")

    // See https://github.com/fable-compiler/Fable/issues/2739
    testCase "Static [<DefaultValue>] fields are zero-initialized" <| fun () ->
        ClassWithDefaultValueStaticFields.Int |> equal 0
        ClassWithDefaultValueStaticFields.Bool |> equal false
        ClassWithDefaultValueStaticFields.String |> equal null
        ClassWithDefaultValueStaticFields.Guid |> equal Guid.Empty
        ClassWithDefaultValueStaticFields.Char |> equal '\000'
        ClassWithDefaultValueStaticFields.TimeSpan |> equal TimeSpan.Zero
        ClassWithDefaultValueStaticFields.TimeOnly |> equal TimeOnly.MinValue
        ClassWithDefaultValueStaticFields.DateOnly |> equal DateOnly.MinValue
        ClassWithDefaultValueStaticFields.DateTime |> equal DateTime.MinValue
        ClassWithDefaultValueStaticFields.DateTimeOffset |> equal DateTimeOffset.MinValue
        ClassWithDefaultValueStaticFields.Int8 |> equal 0y
        ClassWithDefaultValueStaticFields.UInt8 |> equal 0uy
        ClassWithDefaultValueStaticFields.Int16 |> equal 0s
        ClassWithDefaultValueStaticFields.UInt16 |> equal 0us
        ClassWithDefaultValueStaticFields.Int32 |> equal 0
        ClassWithDefaultValueStaticFields.UInt32 |> equal 0u
        ClassWithDefaultValueStaticFields.Int64 |> equal 0L
        ClassWithDefaultValueStaticFields.UInt64 |> equal 0UL
        ClassWithDefaultValueStaticFields.BigInt |> equal 0I
        ClassWithDefaultValueStaticFields.NativeInt |> equal 0n
        ClassWithDefaultValueStaticFields.UNativeInt |> equal 0un
        ClassWithDefaultValueStaticFields.Float32 |> equal 0.f
        ClassWithDefaultValueStaticFields.Float64 |> equal 0.
        ClassWithDefaultValueStaticFields.Decimal |> equal 0M

        ClassWithDefaultValueStaticFields.IncrCount() |> equal 1

    testCase "Instance [<DefaultValue>] fields are skipped by explicit constructors" <| fun () ->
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

    testCase "Explicit constructors skip static fields next to DefaultValue fields" <| fun () ->
        let c = ClassWithDefaultValueStaticAndInstanceFields(1, 2)
        ClassWithDefaultValueStaticAndInstanceFields.Count <- 4
        c.X |> equal 1
        c.D |> equal 0
        c.Y |> equal 2
        ClassWithDefaultValueStaticAndInstanceFields.Count |> equal 4

    testCase "Function-typed DefaultValue fields are null" <| fun () ->
        let c = ClassWithDefaultValueFunctionField(fun a b -> a + b)
        isNull (box c.G) |> equal true
        c.F 2 3 |> equal 5
        c.G <- fun a b -> a * b
        c.G 2 3 |> equal 6

    testCase "Unchecked.defaultof works for fields on structs" <| fun () ->
        let top = TopLevelStruct()
        top.A |> equal 0
        top.B.A |> equal 0
        top.B.B |> equal false

    testCase "Abstract class property backed by captured variable in object expression works" <| fun () ->
        let warnings = ResizeArray<string>()

        let reader =
            { new AbstractClassWithResizeArrayProp() with
                member __.Warnings = warnings
            }

        reader.Warnings.Add("Warning 1")
        reader.Warnings.Add("Warning 2")

        reader.Warnings.Count |> equal 2

    testCase "Object expression implementing a generic interface method works" <| fun () ->
        let helpers =
            { new IGenericMethodHelpers<string> with
                member _.encodeString v = "S:" + v
            }

        let encodable =
            { new IGenericMethodEncodable with
                member _.Encode(helpers) = helpers.encodeString "x"
            }

        encodable.Encode(helpers) |> equal "S:x"

    testCase "Class implementing a generic interface method with a renamed type parameter works" <| fun () ->
        let helpers =
            { new IGenericMethodHelpers<string> with
                member _.encodeString v = "S:" + v
            }

        let encodable = GenericMethodEncodableClass() :> IGenericMethodEncodable
        encodable.Encode(helpers) |> equal "S:x"

    testCase "Nested lambda does not shadow an outer generic type parameter" <| fun () ->
        let box = mapGenericMethodBox 42
        box.Get() |> List.ofSeq |> equal [ 42 ]

    testCase "Explicit constructor calls the base constructor" <| fun () ->
        let child = ValClassChild(3, 1.5)
        child.Id |> equal 30
        child.Label |> equal "base"
        child.Extra |> equal 1.5
        child.Describe() |> equal "base:30"
        (child :> ValClassBase).Id |> equal 30
        (box child :? ValClassBase) |> equal true

    testCase "Explicit constructors chain through several levels" <| fun () ->
        let g = ValClassGrandChild(2, 0.5, true)
        g.Id |> equal 40
        g.Label |> equal "base"
        g.Extra |> equal 0.5
        g.Flag |> equal true
        g.Describe() |> equal "base:40"

    testCase "Explicit constructor runs the base constructor once" <| fun () ->
        valClassBaseCalls <- 0
        let c = ValClassCountingChild(5, 6)
        valClassBaseCalls |> equal 1
        c.N |> equal 5
        c.M |> equal 6

    testCase "Explicit constructor calls a parameterless base constructor" <| fun () ->
        let c = ValClassDefaultChild(9)
        c.Tag |> equal "default"
        c.Value |> equal 9

    testCase "Explicit constructor resolves the generic arguments of the base class" <| fun () ->
        let intBox = ValClassIntBox(5, "x")
        intBox.Value |> equal 5
        intBox.Tag |> equal "x"
        let pairBox = ValClassPairBox("a", "b")
        pairBox.Value |> equal ("a", "b")
        pairBox.Count |> equal 2

    testCase "Explicit constructor returns the object after its then block" <| fun () ->
        let before = valClassThenCalls
        let c = ValClassThen()
        c.Value |> equal 1
        valClassThenCalls - before |> equal 1

    testCase "Explicit constructor keeps sequences of its own constructor calls in field values" <| fun () ->
        let c = ValClassSequenceInit(5, 6)
        c.Next.Id |> equal 6
        isNull c.Boxed |> equal true
        let d = ValClassSequenceInit(5, 6, 7)
        (d.Next.Id, d.Id, isNull d.Boxed) |> equal (6, 7, true)

    testCase "Explicit constructor with a self identifier works" <| fun () -> // See #5166
        let a = ValClassSelf("abc")
        a.Name |> equal "abc"
        a.Count |> equal 3
        let b = ValClassSelf()
        b.Name |> equal "ab"
        b.Count |> equal 20
        let c = ValClassSelfOutOfOrder()
        (c.Z, c.W) |> equal (3, 5)

    testCase "Primary constructor with a self identifier works with a secondary constructor" <| fun () ->
        let a = SelfPrimaryBase()
        (a.X, a.Touched) |> equal (1, 1)
        let b = SelfPrimaryChild()
        (b.X, b.Touched) |> equal (2, 1)

    testCase "Explicit constructor self identifier is the created object" <| fun () ->
        valClassSelfSaved.Clear()
        let a = ValClassSelfSaved(5)
        obj.ReferenceEquals(valClassSelfSaved.[0], a) |> equal true
        let b = ValClassSelfSaved()
        valClassSelfSaved.Count |> equal 3
        obj.ReferenceEquals(valClassSelfSaved.[1], b) |> equal true
        obj.ReferenceEquals(valClassSelfSaved.[2], b) |> equal true
  ]
