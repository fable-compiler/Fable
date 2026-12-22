module Fable.Tests.TypeTests

#nowarn "3535"

open System
open Util.Testing
open Xunit

type Type5Test(greeting: string) =
    member _.Value = greeting
    member _.Overload(x: int) = x + x
    member _.Overload(x: int, y: int) = x + y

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

[<Fable.Core.Mangle>]
type IReturnTypeReader =
    [<AllowOverloadOnReturnType>] abstract Read: key: string -> int
    [<AllowOverloadOnReturnType>] abstract Read: key: string -> string

type ReturnTypeReader() =
    interface IReturnTypeReader with
        member _.Read(key: string) : int = key.Length
        member _.Read(key: string) : string = key + key

[<Fable.Core.Mangle>]
type IReturnTypeUnitReader =
    [<AllowOverloadOnReturnType>] abstract Get: unit -> int
    [<AllowOverloadOnReturnType>] abstract Get: unit -> string

type ReturnTypeUnitReader() =
    interface IReturnTypeUnitReader with
        member _.Get() : int = 1
        member _.Get() : string = "one"

[<Fable.Core.Mangle>]
type IReturnTypeMixed =
    [<AllowOverloadOnReturnType>] abstract M: int -> string
    [<AllowOverloadOnReturnType>] abstract M: int -> int
    abstract M: int * string -> string

type ReturnTypeMixedImpl() =
    interface IReturnTypeMixed with
        member _.M(i: int) : string = "str" + string i
        member _.M(i: int) : int = i + 1
        member _.M(i: int, s: string) : string = s + string i

// Calls to abstract class members do not compile on Beam
#if !FABLE_COMPILER_BEAM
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
#endif

type Type6Test(x: int) =
    let mutable i = x
    member _.Value2 = i + i

    member _.Value3
        with get () = i * i
        and set (v) = i <- v

type SecondaryCons(x: int) =
    new() = SecondaryCons(5)
    member _.Value = x

type MultipleCons(x: int, y: int) =
    new() = MultipleCons(2, 3)
    new(x: int) = MultipleCons(x, 4)
    member _.Value = x + y

type ThisContextInConstructor(v) =
    member _.GetValue() = v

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

exception MyEx of int * string

type MyEx2(f: float) =
    inherit exn(sprintf "Code: %i" (int f))
    member _.Code = f

type OptionalArgClass(?arg1: float, ?arg2: string, ?arg3: int) =
    member _.P1 = defaultArg arg1 1.0
    member _.P2 = defaultArg arg2 "1"
    member _.P3 = defaultArg arg3 1

// Type abbreviation
type SimpleType3() =
    member _.Value = "Hi"

type SimpleType4() =
    inherit SimpleType3()
    member _.Value2 = "Bye"

type ST4 = SimpleType4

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

// TODO: Abstract class properties — abstract dispatch not yet supported in Beam
// [<AbstractClass>]
// type AbstractClass3() =
//     abstract MyProp: int with get, set
//
// type ConcreteClass3() =
//     inherit AbstractClass3()
//     let mutable v = 5
//     override _.MyProp with get() = v and set(v2) = v <- v + v2

// TODO: base.Member() calls not yet supported in Beam —
// the compiler generates function names that don't exist
// type BaseWithDefaults (x: int) =
//     abstract member Init: unit -> int
//     default _.Init () = x
//     abstract member Prop: string
//     default _.Prop = "base"
//
// type ExtendingDefaults () =
//     inherit BaseWithDefaults(5)
//     override _.Init() = base.Init() + 2
//     override _.Prop = base.Prop + "-extension"
//
// type BaseWithField() =
//     let field = 1
//     member _.A() = field
//
// type ExtendedWithBase() =
//     inherit BaseWithField()
//     member _.A() = 2
//     member _.B() = base.A()

// TODO: Struct without explicit ctor — default constructor returns undefined in Beam
// type ValueType3 =
//   struct
//     val mutable public X : int
//   end

[<Fact>]
let ``test class constructor and property getter work`` () =
    let t = Type5Test("hello")
    equal "hello" t.Value

[<Fact>]
let ``test overloads distinguished by function or delegate work`` () =
    let inc: int -> int = fun x -> x + 1
    let add: int -> int -> int = fun x y -> x + y
    applyDelegateOverload<DelegateOverloads, int -> int> inc 1 |> equal 2
    DelegateOverloads.Apply(System.Func<int, int>(fun x -> x + 1), 1) |> equal 102
    applyDelegateOverload<DelegateOverloads, int -> int -> int> add 1 |> equal 2
    DelegateOverloads.Apply(System.Func<int, int, int>(fun x y -> x + y), 1) |> equal 102
    DelegateOverloads.Apply(System.Action<int>(ignore), 1) |> equal 201

[<Fact>]
let ``test overloads distinguished by nested delegate work`` () =
    let fn: System.Func<int, int> -> int = fun g -> g.Invoke 1
    NestedDelegateOverloads.C(fn) |> equal "fn:2"
    NestedDelegateOverloads.C(System.Func<int, int, int>(fun x y -> x + y)) |> equal "del:3"
    let fnG: System.Func<int, int> -> int = fun g -> g.Invoke 5
    GenericNestedDelegateOverloads<int>.C(fnG, 1) |> equal 5
    GenericNestedDelegateOverloads<int>.C(System.Func<int, int, int>(fun x y -> x + y), 4) |> equal 8

[<Fact>]
let ``test overloads distinguished by constrained delegate generics work`` () =
    ConstrainedDelegateOverloads.N(System.Func<string, int>(fun _ -> 1)) |> equal "one"
    ConstrainedDelegateOverloads.N(System.Func<int, string, int>(fun x _ -> x)) |> equal "two"

[<Fact>]
let ``test static members can be overloaded on return type`` () =
    (ReturnTypeInject.Pure "ready": string list) |> equal [ "ready" ]
    (ReturnTypeInject.Pure "ready": string option) |> equal (Some "ready")

[<Fact>]
let ``test instance members can be overloaded on return type`` () =
    let converter = ReturnTypeConverter(3)
    (converter.Get 2: int) |> equal 6
    (converter.Get 2: string) |> equal "6s"

[<Fact>]
let ``test members without arguments can be overloaded on return type`` () =
    let converter = ReturnTypeConverter(3)
    (converter.NoArg(): int) |> equal 3
    (converter.NoArg(): string) |> equal "f3"

[<Fact>]
let ``test members of generic types can be overloaded on return type`` () =
    let box = ReturnTypeBox(5)
    (box.Unwrap 6: int list) |> equal [ 5; 6 ]
    (box.Unwrap 6: int option) |> equal (Some 5)

[<Fact>]
let ``test extension members can be overloaded on return type`` () =
    ("ab".Append 2: int) |> equal 4
    ("ab".Append 2: string) |> equal "ab2"

[<Fact>]
let ``test return type overloads do not collide with overloads having one more parameter`` () =
    let mixed = ReturnTypeMixed()
    (mixed.N 1: string) |> equal "n1"
    (mixed.N 1: int) |> equal 11
    mixed.N(1, "a") |> equal "an1"

[<Fact>]
let ``test return types using different method generic parameters can be overloaded`` () =
    (ReturnTypeGen.Wrap<int> 1: int list) |> equal [ 1 ]
    (ReturnTypeGen.Wrap 1: string list) |> equal []
    let box = ReturnTypeGenBox("a")
    (box.Pair<int> 1: (string * int) list) |> equal [ ("a", 1) ]
    (box.Pair 1: (string * bool) list) |> equal []

[<Fact>]
let ``test a private return type overload does not hide a public one with the same parameters`` () =
    (ReturnTypeScale.Apply 3: string) |> equal "p300"

[<Fact>]
let ``test return type overloads with generic parameters in a different order are different members`` () =
    (ReturnTypeSwappedGenerics.Pick<int, string>(box 1, box "s"): string) |> equal "s"
    ReturnTypeSwappedGenerics.First() |> equal 1

[<Fact>]
let ``test delegate return types with different signatures can be overloaded`` () =
    let toInt: System.Func<int, int> = ReturnTypeDelegates.Make 3
    let toString: System.Func<int, string> = ReturnTypeDelegates.Make 3
    toInt.Invoke 4 |> equal 12
    toString.Invoke 4 |> equal "-1"

[<Fact>]
let ``test mangled interface members can be overloaded on return type`` () =
    let reader = ReturnTypeReader() :> IReturnTypeReader
    (reader.Read "abc": int) |> equal 3
    (reader.Read "abc": string) |> equal "abcabc"

[<Fact>]
let ``test interface members with a unit argument can be overloaded on return type`` () =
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
let ``test interface return type overloads do not collide with overloads having one more parameter`` () =
    let mixed = ReturnTypeMixedImpl() :> IReturnTypeMixed
    (mixed.M 1: string) |> equal "str1"
    (mixed.M 1: int) |> equal 2
    mixed.M(1, "a") |> equal "a1"

// Calls to abstract class members do not compile on Beam
#if !FABLE_COMPILER_BEAM
[<Fact>]
let ``test abstract members can be overloaded on return type`` () =
    let parser: ReturnTypeParser = ReturnTypeDerivedParser()
    (parser.Parse "true": int) |> equal 4
    (parser.Parse "true": bool) |> equal true

[<Fact>]
let ``test object expressions can implement members overloaded on return type`` () =
    let parser =
        { new ReturnTypeParser() with
            [<AllowOverloadOnReturnType>] member _.Parse(s: string) : int = 7
            [<AllowOverloadOnReturnType>] member _.Parse(text: string) : bool = false
        }

    (parser.Parse "true": int) |> equal 7
    (parser.Parse "true": bool) |> equal false

[<Fact>]
let ``test abstract members of generic types can be overloaded on return type`` () =
    let source = ReturnTypeStringSource()
    (source.Get 1: string list) |> equal [ "1" ]
    ((source :> ReturnTypeGenericSource<string>).Get 1: string option) |> equal (Some "1")

[<Fact>]
let ``test abstract members with a unit argument can be overloaded on return type`` () =
    let shape = ReturnTypeSquare(3) :> ReturnTypeShape
    (shape.Area(): int) |> equal 9
    (shape.Area(): string) |> equal "sq3"

[<Fact>]
let ``test abstract return types using different method generic parameters can be overloaded`` () =
    let maker: ReturnTypeGenMaker = ReturnTypeListMaker()
    (maker.Make<string> "s": string list) |> equal [ "s"; "s" ]
    (maker.Make "s": bool list) |> equal []

[<Fact>]
let ``test base calls pick the overload by return type through an instantiated generic base`` () =
    let leaf = ReturnTypeIntLeaf()
    (leaf.Get 5: int list) |> equal [ 5; 5; 99 ]
    (leaf.Get 5: int) |> equal 600

[<Fact>]
let ``test base calls pick the overload by return type when an intermediate class adds one`` () =
    let leaf = ReturnTypeSlotLeaf()
    (leaf.Get 3: string) |> equal "a1-3!"
    ((leaf :> ReturnTypeSlotBase).Get 3: int) |> equal 31

[<Fact>]
let ``test base calls pick the slot of the called member when generic parameter names coincide`` () =
    let leaf = ReturnTypeGenSlotLeaf()
    ((leaf :> ReturnTypeGenSlotBase<string>).Get 1: string) |> equal "gb-gm!"
    ((leaf :> ReturnTypeGenSlotMiddle<int>).Get 1: int) |> equal 43
#endif

[<Fact>]
let ``test class method overload with one arg works`` () =
    let t = Type5Test("")
    equal 4 (t.Overload(2))

[<Fact>]
let ``test class method overload with two args works`` () =
    let t = Type5Test("")
    equal 5 (t.Overload(2, 3))

[<Fact>]
let ``test class mutable field getter works`` () =
    let t = Type6Test(5)
    equal 10 t.Value2

[<Fact>]
let ``test class mutable field getter and setter work`` () =
    let t = Type6Test(5)
    equal 25 t.Value3
    t.Value3 <- 10
    equal 20 t.Value2
    equal 100 t.Value3

[<Fact>]
let ``test secondary constructor works`` () =
    let s1 = SecondaryCons(3)
    let s2 = SecondaryCons()
    equal 3 s1.Value
    equal 5 s2.Value

[<Fact>]
let ``test multiple constructors work`` () =
    let m1 = MultipleCons()
    let m2 = MultipleCons(5)
    let m3 = MultipleCons(7, 7)
    equal 5 m1.Value
    equal 9 m2.Value
    equal 14 m3.Value

[<Fact>]
let ``test closure in constructor captures value`` () =
    ThisContextInConstructor(7).GetValue() |> equal 7

// Object expression tests

type IGreeter =
    abstract Greet: string -> string

type IAdder =
    abstract Add: int -> int -> int

type IValueHolder =
    abstract Value: int

[<Fact>]
let ``test object expression with single method works`` () =
    let greeter = { new IGreeter with member _.Greet(name) = "Hello, " + name }
    equal "Hello, World" (greeter.Greet("World"))

[<Fact>]
let ``test object expression with curried method works`` () =
    let adder = { new IAdder with member _.Add x y = x + y }
    equal 7 (adder.Add 3 4)

[<Fact>]
let ``test object expression with property getter works`` () =
    let holder = { new IValueHolder with member _.Value = 42 }
    equal 42 holder.Value

[<Fact>]
let ``test object expression passed as function argument works`` () =
    let greet (g: IGreeter) name = g.Greet(name)
    let greeter = { new IGreeter with member _.Greet(name) = "Hi, " + name }
    equal "Hi, Bob" (greet greeter "Bob")

[<Fact>]
let ``test object expression captures closure values`` () =
    let prefix = "Dear"
    let greeter = { new IGreeter with member _.Greet(name) = prefix + " " + name }
    equal "Dear Alice" (greeter.Greet("Alice"))

// Class implementing interface tests

type MyGreeter(prefix: string) =
    interface IGreeter with
        member _.Greet(name) = prefix + ", " + name

type MyAdder(offset: int) =
    interface IAdder with
        member _.Add x y = x + y + offset

type MyValueHolder(v: int) =
    interface IValueHolder with
        member _.Value = v

type ICounter =
    abstract Count: int
    abstract Increment: unit -> int

type SimpleCounter(start: int) =
    let mutable count = start
    interface ICounter with
        member _.Count = count
        member _.Increment() =
            count <- count + 1
            count

type IDescribable =
    abstract Describe: unit -> string

type DescribableImpl(name: string) =
    member _.Describe() = name
    interface IDescribable with
        member x.Describe() = x.Describe() + " (described)"

type ILabeled =
    abstract Label: string

type LabeledImpl(s: string) =
    member _.Label = s
    interface ILabeled with
        member x.Label = x.Label + " (labeled)"

type IReadOnlyProps =
    abstract OnlyGet: int
    abstract OnlyProp: int

type ReadOnlyPropsImpl() =
    interface IReadOnlyProps with
        member _.OnlyGet = 0
        member _.OnlyProp = 3

type IConfigurable =
    abstract Configure: (int -> int) -> int

type ConfigurableImpl(baseValue: int) =
    interface IConfigurable with
        member _.Configure(transform) = transform baseValue

type IApplicator =
    abstract Apply: (string -> string -> string) -> string -> string -> string

type ApplicatorImpl() =
    interface IApplicator with
        member _.Apply(combiner) (a) (b) = combiner a b

type ClassWithFnParam(transform: int -> int) =
    member _.Run(x: int) = transform x

type Employee2 = { empName: string; empAge: float; empLocation: Location2 }
and Location2 = { locName: string; mutable locEmployees: Employee2 list }

type SameCheckRecord = { SCFoo: int; SCBar: string }

type SameCheckUnion =
    | UCFoo of int * int
    | UCBar of float
    | UCBaz

[<Fact>]
let ``test class implementing interface method works`` () =
    let greeter = MyGreeter("Hello") :> IGreeter
    equal "Hello, World" (greeter.Greet("World"))

[<Fact>]
let ``test class implementing interface property works`` () =
    let holder = MyValueHolder(42) :> IValueHolder
    equal 42 holder.Value

[<Fact>]
let ``test class implementing interface with curried method works`` () =
    let adder = MyAdder(0) :> IAdder
    equal 7 (adder.Add 3 4)

[<Fact>]
let ``test class with offset implementing interface works`` () =
    let adder = MyAdder(10) :> IAdder
    equal 17 (adder.Add 3 4)

[<Fact>]
let ``test class instance passed to function expecting interface works`` () =
    let greet (g: IGreeter) name = g.Greet(name)
    let greeter = MyGreeter("Hey")
    equal "Hey, Bob" (greet greeter "Bob")

[<Fact>]
let ``test multiple classes implementing same interface work`` () =
    let g1 = MyGreeter("Hi") :> IGreeter
    let g2 = { new IGreeter with member _.Greet(name) = "Yo, " + name }
    equal "Hi, X" (g1.Greet("X"))
    equal "Yo, X" (g2.Greet("X"))

[<Fact>]
let ``test class implementing interface with closure capture works`` () =
    let makeGreeter prefix = MyGreeter(prefix) :> IGreeter
    let g = makeGreeter "Dear"
    equal "Dear, Alice" (g.Greet("Alice"))

[<Fact>]
let ``test class implementing interface method with mutable state works`` () =
    let counter = SimpleCounter(0) :> ICounter
    let r1 = counter.Increment()
    let r2 = counter.Increment()
    let r3 = counter.Increment()
    equal 1 r1
    equal 2 r2
    equal 3 r3

[<Fact>]
let ``test a type can overload an interface method`` () =
    let obj = DescribableImpl("hello")
    equal "hello" (obj.Describe())
    equal "hello (described)" ((obj :> IDescribable).Describe())

[<Fact>]
let ``test a type can overload an interface getter`` () =
    let obj = LabeledImpl("hi")
    equal "hi" (obj.Label)
    equal "hi (labeled)" ((obj :> ILabeled).Label)

[<Fact>]
let ``test class implementing read-only interface properties works`` () =
    let obj = ReadOnlyPropsImpl() :> IReadOnlyProps
    equal 0 obj.OnlyGet
    equal 3 obj.OnlyProp

[<Fact>]
let ``test interface method that takes function parameter and calls it works`` () =
    let cfg = ConfigurableImpl(10) :> IConfigurable
    cfg.Configure(fun x -> x * 2) |> equal 20
    cfg.Configure(fun x -> x + 5) |> equal 15

[<Fact>]
let ``test interface method with multi-arg function parameter works`` () =
    let app = ApplicatorImpl() :> IApplicator
    app.Apply (fun a b -> a + " " + b) "hello" "world" |> equal "hello world"

[<Fact>]
let ``test class constructor with function parameter works`` () =
    let obj = ClassWithFnParam(fun x -> x * 3)
    obj.Run(7) |> equal 21

// Basic language feature tests

[<Fact>]
let ``test unit arguments work`` () =
    let update () = ((), ())
    update () |> equal ((), ())

// TODO: Mutable record fields use maps:put which returns a new map in Erlang,
// but the original binding is not updated (Erlang maps are immutable).
// Needs process dictionary approach for mutable record fields.
// [<Fact>]
// let ``test circular record dependencies work`` () =
//     let loc = { locName = "NYC"; locEmployees = [] }
//     let emp = { empName = "Joe"; empAge = 30.0; empLocation = loc }
//     loc.locEmployees <- [ emp ]
//     equal "Joe" loc.locEmployees.Head.empName
//     equal "NYC" emp.empLocation.locName

[<Fact>]
let ``test records of same type with same values are equal`` () =
    let r1 = { SCFoo = 2; SCBar = "oh" }
    let r2 = { SCFoo = 2; SCBar = "oh" }
    equal true (r1 = r2)

[<Fact>]
let ``test records of same type with different values are not equal`` () =
    let r1 = { SCFoo = 2; SCBar = "oh" }
    let r2 = { SCFoo = 3; SCBar = "oh" }
    equal true (r1 <> r2)

[<Fact>]
let ``test unions of same type with same values are equal`` () =
    let u1 = UCFoo(1, 2)
    let u2 = UCFoo(1, 2)
    equal true (u1 = u2)

// Type testing tests

[<Fact>]
let ``test type test string works`` () =
    let test (o: obj) =
        match o with
        | :? string -> true
        | _ -> false
    box "hello" |> test |> equal true
    box 5 |> test |> equal false

[<Fact>]
let ``test type test int works`` () =
    let test (o: obj) =
        match o with
        | :? int -> true
        | _ -> false
    box 5 |> test |> equal true
    box "hello" |> test |> equal false

[<Fact>]
let ``test type test float works`` () =
    let test (o: obj) =
        match o with
        | :? float -> true
        | _ -> false
    box 3.14 |> test |> equal true
    box 5 |> test |> equal false

[<Fact>]
let ``test type test bool works`` () =
    let test (o: obj) =
        match o with
        | :? bool -> true
        | _ -> false
    box true |> test |> equal true
    box "true" |> test |> equal false

[<Fact>]
let ``test type test with pattern binding works`` () =
    let test (o: obj) =
        match o with
        | :? string as s -> "string:" + s
        | :? int as i -> "int:" + string i
        | _ -> "other"
    box "hello" |> test |> equal "string:hello"
    box 42 |> test |> equal "int:42"

[<Fact>]
let ``test type test multiple types works`` () =
    let classify (o: obj) =
        match o with
        | :? string -> "string"
        | :? int -> "int"
        | :? float -> "float"
        | :? bool -> "bool"
        | _ -> "unknown"
    box "hi" |> classify |> equal "string"
    box 1 |> classify |> equal "int"
    box 2.5 |> classify |> equal "float"
    box false |> classify |> equal "bool"

[<Fact>]
let ``test type test list works`` () =
    let test (o: obj) =
        match o with
        | :? list<int> -> true
        | _ -> false
    box [ 1; 2; 3 ] |> test |> equal true
    box "hello" |> test |> equal false

[<Fact>]
let ``test box and unbox roundtrip works`` () =
    let x = 42
    let boxed: obj = box x
    let unboxed: int = unbox boxed
    equal 42 unboxed

[<Fact>]
let ``test box and unbox string works`` () =
    let s = "hello"
    let boxed: obj = box s
    let unboxed: string = unbox boxed
    equal "hello" unboxed

[<Fact>]
let ``test unions of same type different cases are not equal`` () =
    let u1 = UCFoo(1, 2)
    let u2 = UCBar(1.0)
    equal true (u1 <> u2)

[<Fact>]
let ``test unions of same type different values are not equal`` () =
    let u1 = UCFoo(1, 2)
    let u2 = UCFoo(3, 4)
    equal true (u1 <> u2)

[<Fact>]
let ``test box and unbox bool works`` () =
    let b = true
    let boxed: obj = box b
    let unboxed: bool = unbox boxed
    equal true unboxed

[<Fact>]
let ``test box and unbox tuple works`` () =
    let t = (1, "a")
    let boxed: obj = box t
    let unboxed: int * string = unbox boxed
    equal (1, "a") unboxed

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

// --- Type test with specific types ---

// TODO: Erlang has a single integer type, so :? int64 and :? bigint can't
// distinguish from :? int. These type tests are not feasible in Beam.
// [<Fact>]
// let ``test Type test with Long`` () =
//     let isLong (x: obj) =
//         match x with
//         | :? int64 -> true
//         | _ -> false
//     box 5L |> isLong |> equal true
//     box 50 |> isLong |> equal false
//
// [<Fact>]
// let ``test Type test with BigInt`` () =
//     let isBigInt (x: obj) =
//         match x with
//         | :? bigint -> true
//         | _ -> false
//     box 5I |> isBigInt |> equal true
//     box 50 |> isBigInt |> equal false

// --- Same shape, different types ---

type MyUnion1 =
    | Foo1 of int * int
    | Bar1 of float
    | Baz1

type MyUnion2 =
    | Foo2 of int * int
    override _.ToString() = "ffff"

type MyRecord1 = { Foo: int; Bar: string }
type MyRecord2 = { Foo2R: int; Bar2R: string }

let areEqual (x: obj) (y: obj) = x = y

// TODO: Different types with same shape comparison requires runtime type info
// [<Fact>]
// let ``test Two unions of different type with same shape are not equal`` () =
//     areEqual (Foo1(1, 2)) (Foo2(1, 2))
//     |> equal false
//     areEqual (Foo1(1, 2)) (Foo1(1, 2))
//     |> equal true

// TODO: Different types with same shape comparison requires runtime type info
// [<Fact>]
// let ``test Two records of different type with same shape are not equal`` () =
//     areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord2.Foo2R = 2; Bar2R = "oh" }
//     |> equal false
//     areEqual { MyRecord1.Foo = 2; Bar = "oh" } { MyRecord1.Foo = 2; Bar = "oh" }
//     |> equal true

// TODO: Downcasting from interface to class, type tests on records/unions/interfaces,
// and typeof comparison require runtime type information not available in Erlang.
// TypeCast is erased, so :?> only works for simple casts (e.g., obj to concrete type via box/unbox).

[<Fact>]
let ``test Value Type records work`` () =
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
    c.X |> equal 1
    c.D |> equal 0
    c.Y |> equal 2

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

type BaseClass(x: int) =
    member _.BaseValue = x
    member _.Greet(name: string) = sprintf "Hello %s from %d" name x

type DerivedClass(x: int, y: int) =
    inherit BaseClass(x)
    member _.DerivedValue = y
    member this.Sum = this.BaseValue + y

[<Fact>]
let ``test Base class field access works`` () =
    let d = DerivedClass(10, 20)
    d.BaseValue |> equal 10
    d.DerivedValue |> equal 20
    d.Sum |> equal 30

[<Fact>]
let ``test Base class method call works`` () =
    let d = DerivedClass(42, 0)
    d.Greet("World") |> equal "Hello World from 42"

// --- Tests ported from Rust TypeTests ---

[<Fact>]
let ``test Optional arguments work`` () =
    let x = OptionalArgClass(?arg2 = Some "2")
    (x.P1, x.P2, x.P3) |> equal (1.0, "2", 1)

[<Fact>]
let ``test Type abbreviation works`` () =
    let t = ST4()
    t.Value2 |> equal "Bye"

// TODO: Abstract class properties, base.Member() calls, and member hiding
// with base. access not yet supported in Beam.
// [<Fact>]
// let ``test Abstract properties with getters and setters work`` () = ...
// [<Fact>]
// let ``test Calling default implementation of base members works`` () = ...
// [<Fact>]
// let ``test Calling default implementation of base properties works`` () = ...
// [<Fact>]
// let ``test Calling base members works`` () = ...

// TODO: Struct without explicit ctor — default constructor returns undefined in Beam
// [<Fact>]
// let ``test struct without explicit ctor works`` () =
//     let t1 = ValueType3(X=10)
//     t1.X |> equal 10
//     let mutable t2 = ValueType3()
//     t2.X |> equal 0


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
let ``test Static interface calls work`` () =
    getOne<I32>() |> equal 1
    getTwo<I32>() |> equal 2
    getSum<I32>() |> equal 3
    add { V = 1 } { V = 2 } |> equal { V = 3 }
    getOneOfChild<I32>() |> equal 1
    addAndGetOne<Num, I32> { V = 1 } { V = 2 } |> equal ({ V = 3 }, 1)
