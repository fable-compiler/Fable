module Fable.Tests.Reflection

open Util.Testing
open FSharp.Data.UnitSystems.SI.UnitSymbols

#if !OPTIMIZE_FCS

type MyDelegate = delegate of int * float -> string
type MyGenDelegate<'a,'b> = delegate of 'b * string -> 'a

// I can declare a type with delegate fields (both C# and F# style). See #1698
type WithDelegates =
    { Del1: MyDelegate
      Del2: MyGenDelegate<int,string>
      Del3: System.Func<int, float, string>
      Del4: System.Func<float>
      Del5: System.Action
      Del6: System.Action<int>
      Del7: System.Action<int, string> }

type TestType =
    | Union1 of string

type TestType2 =
    | Union2 of string

type TestType3 = class end
type TestType4 = class end
type TestType5 = class end

type GenericRecord<'A,'B> = { a: 'A; b: 'B }

type MyEnum =
    | Foo = 1y
    | Bar = 5y
    | Baz = 8y

type MyInterface<'T> =
     abstract Value: 'T

type MyClass() =
    class end

type MyClass2() =
    class end

type MyClass3<'T>(v) =
    interface MyInterface<'T> with
        member _.Value = v

type MyClass<'T1, 'T2>(v1: 'T1, v2: 'T2) =
    inherit MyClass()
    member _.Value1 = v1
    member _.Value2 = v2

[<AbstractClass>]
type SelfBase<'Inheritor when 'Inheritor :> SelfBase<'Inheritor>>() =
    member _.Dummy() = 1

type SelfInheritor() =
    inherit SelfBase<SelfInheritor>()

[<AbstractClass>]
type PairBase<'Other>() =
    member _.Dummy() = 2

type PairPing() =
    inherit PairBase<PairPong>()

and PairPong() =
    inherit PairBase<PairPing>()

let genericTests = [
  testCase "typedefof works" <| fun () ->
    let tdef1 = typedefof<int list>
    let tdef2 = typedefof<string list>
    equal tdef1 tdef2

  testCase "IsGenericType works" <| fun () ->
    typeof<int list>.IsGenericType |> equal true
    typeof<TestType>.IsGenericType |> equal false
    let t1 = typeof<int list>
    let t2 = typeof<TestType>
    let t3 = typeof<string>
    t1.IsGenericType |> equal true
    t2.IsGenericType |> equal false
    t3.IsGenericType |> equal false

  testCase "GetGenericTypeDefinition works" <| fun () ->
    let tdef1 = typedefof<int list>
    let tdef2 = typeof<int list>.GetGenericTypeDefinition()
    let t = typeof<int list>
    let tdef3 = t.GetGenericTypeDefinition()
    equal tdef1 tdef2
    equal tdef1 tdef3
    tdef1 = typeof<int list> |> equal false

  testCase "Comparing generic types works" <| fun () ->
    let t1 = typeof<GenericRecord<string, TestType>>
    let t2 = typeof<GenericRecord<string, TestType>>
    let t3 = typeof<GenericRecord<string, int>>
    t1 = t2 |> equal true
    t1 = t3 |> equal false
]

let inline getName<'t> = function
    | "namespace" -> typedefof<'t>.Namespace
    | "name" -> typedefof<'t>.Name
    | _ -> typedefof<'t>.FullName

let inline getName2 (d:'t) = function
    | "namespace" -> typeof<'t>.Namespace
    | "name" -> typeof<'t>.Name
    | _ -> typeof<'t>.FullName

let getName3 (t:System.Type) = function
    | "namespace" -> t.Namespace
    | "name" -> t.Name
    | _ -> t.FullName

// Fable 2 cannot check types unknown at compile time
// let getName4 (o:obj) = function
//     | "namespace" -> o.GetType().Namespace
//     | "name" -> o.GetType().Name
//     | _ -> o.GetType().FullName

type Firm = { name: string }

let normalize (x: string) =
    #if FABLE_COMPILER
    x
    #else
    x.Replace("+",".")
    #endif

let inline fullname<'T> () = typeof<'T>.FullName |> normalize
// let inline create<'T when 'T:(new : unit -> 'T)> () = new 'T()
let inline create2<'T> (args: obj[]) =
    System.Activator.CreateInstance(typeof<'T>, args) :?> 'T

type R =
  | A of int
  | B of string

type Service<'a> = {
    GetRecord: int -> int64 -> Async<'a>
}
with
    static member inline RouteBuilder _ m =
        let name = typeof<'a>.Name
        sprintf "/api/%s/%s" name m

let typeNameTests = [
  testCase "Type Namespace" <| fun () ->
    let x = typeof<TestType>.Namespace
    #if FABLE_COMPILER
    equal "Fable.Tests.Reflection" x
    #else
    equal "Fable.Tests" x
    #endif

  testCase "Type FullName" <| fun () ->
    let x = typeof<TestType>.FullName
    x |> normalize |> equal "Fable.Tests.Reflection.TestType"

  testCase "Type Name" <| fun () ->
    let x = typeof<TestType>.Name
    equal "TestType" x

  // See https://github.com/fable-compiler/repl/issues/152
  testCase "Type Name of generic argument in inlined function" <| fun () ->
    Service<R>.RouteBuilder "" "Add" |> equal "/api/R/Add"

  testCase "Get fullname of generic types with inline function" <| fun () ->
    fullname<TestType3>() |> equal "Fable.Tests.Reflection.TestType3"
    fullname<TestType4>() |> equal "Fable.Tests.Reflection.TestType4"

  // See https://github.com/thoth-org/Thoth.Json/issues/123
  testCase "FullName of complex array types is printed correctly " <| fun () ->
      let fullName1 = typeof<(string * int)[]>.FullName
      let fullName2 = typeof<(string * float)[]>.FullName
      let fullName3 = typeof<string[]>.FullName
      let fullName4 = typeof<string[][]>.FullName

      let t1 = typeof<(string * int)[]>
      let t2 = typeof<(string * float)[]>
      let t3 = typeof<string[]>
      let t4 = typeof<string[][]>

      equal fullName1 t1.FullName
      equal fullName2 t2.FullName
      equal fullName3 t3.FullName
      equal fullName4 t4.FullName

      t1.FullName = t2.FullName |> equal false
      t1.FullName = t3.FullName |> equal false
      t2.FullName = t3.FullName |> equal false
      t3.FullName = t4.FullName |> equal false

  testCase "Name of complex array types is printed correctly " <| fun () ->
      let name1 = typeof<(string * int)[]>.Name
      let name2 = typeof<(string * float)[]>.Name
      let name3 = typeof<string[]>.Name
      let name4 = typeof<string[][]>.Name

      let t1 = typeof<(string * int)[]>
      let t2 = typeof<(string * float)[]>
      let t3 = typeof<string[]>
      let t4 = typeof<string[][]>

      equal name1 t1.Name
      equal name2 t2.Name
      equal name3 t3.Name
      equal name4 t4.Name

      t1.Name = t2.Name |> equal true
      t1.Name = t3.Name |> equal false
      t2.Name = t3.Name |> equal false
      t3.Name = t4.Name |> equal false

  testCase "Namespace of complex array types is printed correctly " <| fun () ->
      let namespace1 = typeof<(string * int)[]>.Namespace
      let namespace2 = typeof<(string * float)[]>.Namespace
      let namespace3 = typeof<string[]>.Namespace

      let t1 = typeof<(string * int)[]>
      let t2 = typeof<(string * float)[]>
      let t3 = typeof<string[]>

      equal namespace1 t1.Namespace
      equal namespace2 t2.Namespace
      equal namespace3 t3.Namespace

      t1.Namespace = t2.Namespace |> equal true
      t1.Namespace = t3.Namespace |> equal true
      t2.Namespace = t3.Namespace |> equal true

//   testCase "Create new generic objects with inline function" <| fun () ->
//     create<TestType3>().Value |> equal "Hi"
//     create<TestType4>().Value2 |> equal "Bye"
//     // create<TestType5>() // Doesn't compile

//   testCase "Create new generic objects with System.Activator" <| fun () ->
//     (create2<TestType3> [||]).Value |> equal "Hi"
//     (create2<TestType4> [||]).Value2 |> equal "Bye"
//     (create2<TestType5> [|"Yo"|]).Value |> equal "Yo"

  testCase "Create primitive types with System.Activator" <| fun () ->
    create2<obj> [||] |> notEqual Unchecked.defaultof<obj> // It should not be null
    // Value types should zero-init
    create2<char> [||] |> equal Unchecked.defaultof<char>
    create2<bool> [||] |> equal Unchecked.defaultof<bool>
    create2<int8> [||] |> equal Unchecked.defaultof<int8>
    create2<uint8> [||] |> equal Unchecked.defaultof<uint8>
    create2<int16> [||] |> equal Unchecked.defaultof<int16>
    create2<uint16> [||] |> equal Unchecked.defaultof<uint16>
    create2<int32> [||] |> equal Unchecked.defaultof<int32>
    create2<uint32> [||] |> equal Unchecked.defaultof<uint32>
    create2<int64> [||] |> equal Unchecked.defaultof<int64>
    create2<uint64> [||] |> equal Unchecked.defaultof<uint64>
    create2<single> [||] |> equal Unchecked.defaultof<single>
    create2<double> [||] |> equal Unchecked.defaultof<double>
    create2<decimal> [||] |> equal Unchecked.defaultof<decimal>
    // TODO: Fix Unchecked.defaultof<MyEnum> to be 0
    create2<MyEnum> [||] |> equal (LanguagePrimitives.EnumOfValue 0y)

  testCase "Type name is accessible" <| fun () ->
    let x = { name = "" }
    getName<Firm> "name" |> equal "Firm"
    getName2 x "name" |> equal "Firm"
    getName3 typedefof<Firm> "name" |> equal "Firm"
    // getName4 x "name" |> equal "Firm"

  testCase "Type namespace is accessible" <| fun () ->
    let test (x: string) =
        x.StartsWith("Fable.Tests") |> equal true
    let x = { name = "" }
    getName<Firm> "namespace" |> test
    getName2 x "namespace" |> test
    getName3 typedefof<Firm> "namespace" |> test
    // getName4 x "namespace" |> test

  testCase "Type full name is accessible" <| fun () ->
    let test (x: string) =
        x.Replace("+", ".") |> equal "Fable.Tests.Reflection.Firm"
    let x = { name = "" }
    getName<Firm> "fullname" |> test
    getName2 x "fullname" |> test
    getName3 typedefof<Firm> "fullname" |> test
    // getName4 x "fullname" |> test
]

// FSharpType and FSharpValue reflection tests
open FSharp.Reflection

exception TestException of String: string * Int: int

let flip f b a = f a b

type TestRecord = {
    String: string
    Int: int
}

type WideUnion =
    | WideCase of int * int option * int * int * string * string option
    | NarrowCase of int

type TestUnion =
    | StringCase of SomeString: string * string
    | IntCase of SomeInt: int

type SingleCaseUnion =
  SingleCaseUnion of string * anotherString: string

type RecordF = { F : int -> string }

type AsyncRecord = {
  asyncProp : Async<string>
}

type MyList<'T> =
| Nil
| Cons of 'T * MyList<'T>

let inline create<'T when 'T: (new: unit->'T)> () = new 'T()

type A() = member _.Value = 5

type B() = member _.Value = 10

type AnonRec1 = {| name: string; child: {| name: string |} |}
type AnonRec2 = {| numbers: int list |}

let inline anonRecordFullName<'T> () = typeof<{| A: 'T |}>.FullName
let inline anonRecordName<'T> () = typeof<{| A: 'T |}>.Name
let runtimeType (t: System.Type) = if System.DateTime.Now.Year > 1900 then t else null
[<Measure>] type anonRecordMeasure

type RecordGetValueType = {
    Firstname : string
    Age : int
}

let reflectionTests = [
  testCase "Reflection: Array" <| fun () ->
    let arType = typeof<int[]>
    let liType = typeof<int list>
    equal true arType.IsArray
    equal false liType.IsArray
    let elType = arType.GetElementType()
    typeof<int> = elType |> equal true
    typeof<bool> = elType |> equal false
    liType.GetElementType() |> equal null

  // TODO!!!
//   testCase "FSharp.Reflection: Exception" <| fun () ->
//     let typ = typeof<TestException>
//     let ex = TestException("a", 1)
//     let exTypeFields = FSharpType.GetExceptionFields typ
//     let exValueFields = FSharpValue.GetExceptionFields(ex)

//     let expectedExFields =
//         [|
//             "String", box "a"
//             "Int", box 1
//         |]

//     let exFields =
//         exTypeFields
//         |> Array.map (fun field -> field.Name)
//         |> flip Array.zip exValueFields

//     let isExceptionRepresentation = FSharpType.IsExceptionRepresentation typ
//     let matchExFields = exFields = expectedExFields

//     let all = isExceptionRepresentation && matchExFields
//     all |> equal true

  testCase "FSharp.Reflection: Record" <| fun () ->
    let typ = typeof<TestRecord>
    let record = { String = "a"; Int = 1 }
    let recordTypeFields = FSharpType.GetRecordFields typ
    let recordValueFields = FSharpValue.GetRecordFields record

    let expectedRecordFields =
        [|
            "String", box "a"
            "Int", box 1
        |]

    let recordFields =
        recordTypeFields
        |> Array.map (fun field -> field.Name)
        |> flip Array.zip recordValueFields

    let isRecord = FSharpType.IsRecord typ
    let matchRecordFields = recordFields = expectedRecordFields
    let matchIndividualRecordFields =
        Array.zip recordTypeFields recordValueFields
        |> Array.forall (fun (info, value) ->
            FSharpValue.GetRecordField(record, info) = value
        )
    let canMakeSameRecord =
        unbox<TestRecord> (FSharpValue.MakeRecord(typ, recordValueFields)) = record

    let all = isRecord && matchRecordFields && matchIndividualRecordFields && canMakeSameRecord
    all |> equal true

  testCase "FSharpValue.GetRecordFields with anonymous record returns all fields including None" <| fun () ->
    let fields = FSharpValue.GetRecordFields {| a = 3; b = (None: int option); c = Some 89 |}
    fields.Length |> equal 3
    fields.[0] |> equal (box 3)
    fields.[1] |> equal (box None)
    fields.[2] |> equal (box (Some 89))

  testCase "Reflection functions accept allowAccessToPrivateRepresentation" <| fun () ->
    let recordType = typeof<TestRecord>
    let record = { String = "a"; Int = 1 }

    FSharpType.GetRecordFields(recordType, allowAccessToPrivateRepresentation = true).Length |> equal 2

    let values = FSharpValue.GetRecordFields(record, allowAccessToPrivateRepresentation = true)
    let rebuilt =
        FSharpValue.MakeRecord(recordType, values, allowAccessToPrivateRepresentation = true) :?> TestRecord
    rebuilt |> equal record

    let unionType = typeof<TestUnion>
    let intCase = FSharpType.GetUnionCases(unionType).[1]
    let u = FSharpValue.MakeUnion(intCase, [| box 5 |], allowAccessToPrivateRepresentation = true) :?> TestUnion
    let info, fields = FSharpValue.GetUnionFields(u, unionType, allowAccessToPrivateRepresentation = true)
    info.Name |> equal "IntCase"
    fields.[0] |> equal (box 5)

  testCase "PropertyInfo.GetValue works" <| fun () ->
    let value: obj = { Firstname = "Maxime"; Age = 12 } :> obj

    let theType: System.Type = typeof<RecordGetValueType>

    // now we want to print out the fields
    let fieldNameToValue: Map<string, obj> =
        match theType with
        | t when FSharpType.IsRecord t ->
            FSharpType.GetRecordFields(t)
            |> Seq.fold
                (fun acc field ->
                    let fieldValue = field.GetValue value
                    acc.Add (field.Name, fieldValue)
                )
                Map.empty
        | _ -> Map.empty

    let expected = "map [(Age, 12); (Firstname, Maxime)]"

    equal expected (sprintf "%O" fieldNameToValue)

  testCase "Comparing anonymous record types works" <| fun () ->
      let x = {| numbers = [3; 4] |}
      typeof<AnonRec1> = typeof<AnonRec2> |> equal false
      typeof<AnonRec1> = typeof<AnonRec1> |> equal true
      typeof<AnonRec2> = x.GetType() |> equal true
      let generic = typeof<Result<AnonRec2, string>>
      generic = typeof<Result<AnonRec1, string>> |> equal false
      generic = typeof<Result<{| numbers: int list |}, string>> |> equal true

  testCase "Anonymous record types have a distinct name per shape" <| fun () ->
      let outer = {| A = {| B = "content" |} |}.GetType()
      let inner = (FSharpType.GetRecordFields outer).[0].PropertyType
      System.String.IsNullOrEmpty outer.FullName |> equal false
      System.String.IsNullOrEmpty inner.FullName |> equal false
      outer.FullName = inner.FullName |> equal false
      inner.FullName = typeof<{| B: string |}>.FullName |> equal true
      inner.Name = typeof<{| B: string |}>.Name |> equal true

      let intA = typeof<{| a: int |}>
      System.String.IsNullOrEmpty intA.Name |> equal false
      System.String.IsNullOrEmpty (string intA) |> equal false
      intA.FullName = typeof<{| a: string |}>.FullName |> equal false
      intA.FullName = typeof<{| b: int |}>.FullName |> equal false
      intA.FullName = typeof<{| a: int; b: int |}>.FullName |> equal false
      intA.Name = typeof<{| b: int |}>.Name |> equal false
      intA.FullName.StartsWith(intA.Name, System.StringComparison.Ordinal) |> equal true

      typeof<{| a: int |}[]>.FullName = intA.FullName + "[]" |> equal true
      typeof<{| a: int |}[]>.Name = intA.Name + "[]" |> equal true
      typeof<{| a: int |} list>.FullName = typeof<{| a: string |} list>.FullName |> equal false
      typeof<{| a: int |} list>.FullName.Contains(intA.Name) |> equal true
      typeof<{| a: int |} list>.Name = typeof<int list>.Name |> equal true

      let commaFirst = typeof<{| ``a,b``: int; c: int |}>
      let commaLast = typeof<{| a: int; ``b,c``: int |}>
      commaFirst.FullName = commaLast.FullName |> equal false
      commaFirst.Name = commaLast.Name |> equal false
      typeof<{| ``a>`1``: int |}>.Name = typeof<{| a: int |}>.Name |> equal false

      let structA = typeof<struct {| A: int |}>
      let refA = typeof<{| A: int |}>
      structA = refA |> equal false
      structA.Name = refA.Name |> equal false
      structA.FullName = refA.FullName |> equal false

      let structValue = struct {| A = 1 |}
      structValue.GetType() = structA |> equal true
      structValue.GetType().Name = structA.Name |> equal true

      anonRecordFullName<int> () = refA.FullName |> equal true
      anonRecordFullName<int> () = anonRecordFullName<string> () |> equal false
      anonRecordName<int> () = anonRecordName<string> () |> equal true
      anonRecordName<int> () = refA.Name |> equal true

  testCase "Anonymous record generic type definition keeps the record shape" <| fun () ->
      let definition = (runtimeType typeof<{| A: int |}>).GetGenericTypeDefinition()
      FSharpType.IsRecord definition |> equal true
      FSharpType.GetRecordFields definition |> Array.map (fun f -> f.Name) |> equal [| "A" |]
      definition = typeof<{| A: int |}>.GetGenericTypeDefinition() |> equal true
      definition.FullName = typeof<{| A: int |}>.GetGenericTypeDefinition().FullName |> equal true
      definition = (runtimeType typeof<{| A: string |}>).GetGenericTypeDefinition() |> equal true
      typeof<{| A: int |}>.GetGenericTypeDefinition() = typeof<{| A: string |}>.GetGenericTypeDefinition() |> equal true
      definition = runtimeType typeof<{| A: int |}> |> equal false
      typeof<{| A: int |}>.GetGenericTypeDefinition() = typeof<{| A: int |}> |> equal false
      definition.Name = typeof<{| A: int |}>.Name |> equal true

      let stringA = definition.MakeGenericType([| typeof<string> |])
      FSharpType.IsRecord stringA |> equal true
      stringA = typeof<{| A: string |}> |> equal true
      stringA.FullName = typeof<{| A: string |}>.FullName |> equal true
      (FSharpType.GetRecordFields stringA).[0].PropertyType = typeof<string> |> equal true
      FSharpValue.MakeRecord(stringA, [| box "s" |]) |> unbox<{| A: string |}> |> equal {| A = "s" |}

  testCase "Anonymous record type names are not split at dots" <| fun () ->
      let dotted = runtimeType typeof<{| ``a.b``: int |}>
      dotted.Name = typeof<{| ``a.b``: int |}>.Name |> equal true
      System.String.IsNullOrEmpty dotted.Namespace |> equal true
      dotted.GetGenericTypeDefinition().Name = dotted.Name |> equal true
      System.String.IsNullOrEmpty (dotted.GetGenericTypeDefinition().Namespace) |> equal true

      let intArray = runtimeType typeof<{| a: int |}[]>
      intArray.Name = typeof<{| a: int |}>.Name + "[]" |> equal true
      System.String.IsNullOrEmpty intArray.Namespace |> equal true
      intArray.FullName = typeof<{| a: int |}[]>.FullName |> equal true
      intArray.FullName = (runtimeType typeof<{| a: string |}[]>).FullName |> equal false
      let dottedArray = runtimeType typeof<{| ``a.b``: int |}[]>
      dottedArray.Name = dotted.Name + "[]" |> equal true
      System.String.IsNullOrEmpty dottedArray.Namespace |> equal true

  testCase "Anonymous record type names ignore units of measure" <| fun () ->
      typeof<{| A: int<anonRecordMeasure> |}>.FullName = typeof<{| A: int |}>.FullName |> equal true
      (runtimeType typeof<{| A: int<anonRecordMeasure> |}>).FullName = typeof<{| A: int |}>.FullName |> equal true
      typeof<int<anonRecordMeasure>>.FullName |> equal "System.Int32"
      typeof<float<anonRecordMeasure>>.FullName |> equal "System.Double"

  testCase "FSharp.Reflection: Anonymous Record" <| fun () ->
    let typ = typeof<{| String: string; Int: int |}>
    let record = {| String = "a"; Int = 1 |}
    let recordTypeFields = FSharpType.GetRecordFields typ
    let recordValueFields = FSharpValue.GetRecordFields record

    let expectedRecordFields = // Alphabetical order
        [| "Int", box 1
           "String", box "a" |]

    let recordFields =
        recordTypeFields
        |> Array.map (fun field -> field.Name)
        |> flip Array.zip recordValueFields

    FSharpType.IsRecord typ |> equal true
    recordFields |> equal expectedRecordFields

    Array.zip recordTypeFields recordValueFields
    |> Array.forall (fun (info, value) ->
        FSharpValue.GetRecordField(record, info) = value)
    |> equal true

    FSharpValue.MakeRecord(typ, recordValueFields)
    |> unbox<{| String: string; Int: int |}>
    |> equal record

  testCase "FSharp.Reflection Functions" <| fun () ->
    let recordType = typeof<RecordF>
    let fields = FSharpType.GetRecordFields recordType
    let funcProperty = Array.head fields
    let funcType = funcProperty.PropertyType
    let domain, range = FSharpType.GetFunctionElements funcType
    equal domain typeof<int>
    equal range typeof<string>
    equal true (FSharpType.IsFunction funcType)

  testCase "FSharp.Reflection: Tuple" <| fun () ->
    let typ = typeof<string * int>
    let tuple = "a", 1
    let tupleTypeFields = FSharpType.GetTupleElements typ
    let tupleValueFields = FSharpValue.GetTupleFields tuple

    let expectedTupleFields =
        [|
            typeof<string>, box "a"
            typeof<int>, box 1
        |]

    let tupleFields = Array.zip tupleTypeFields tupleValueFields

    let isTuple = FSharpType.IsTuple typ
    let matchTupleFields = tupleFields = expectedTupleFields
    let matchIndividualTupleFields =
        tupleValueFields
        |> Array.mapi (fun i value -> i, value)
        |> Array.forall (fun (i, value) ->
            FSharpValue.GetTupleField(tuple, i) = value
        )
    let canMakeSameTuple =
        unbox<string * int> (FSharpValue.MakeTuple(tupleValueFields, typ)) = tuple

    let all = isTuple && matchTupleFields && matchIndividualTupleFields && canMakeSameTuple
    all |> equal true

  testCase "FSharp.Reflection: Array of tuples is not classified as a tuple" <| fun () ->
    let typ = typeof<(string * int * int)[]>
    equal true typ.IsArray
    FSharpType.IsTuple typ |> equal false

  testCase "FSharp.Reflection: MakeTupleType" <| fun () ->
    let t = FSharpType.MakeTupleType [|typeof<float>; typeof<string>; typeof<int[]>|]
    FSharpValue.MakeTuple([|5.; "foo"; [|2;3|]|], t)
    |> unbox<float * string * int[]>
    |> equal (5., "foo", [|2;3|])

    let real = typeof<float * string * int[]>
    let generated = FSharpType.MakeTupleType [|typeof<float>; typeof<string>; typeof<int[]>|]
    equal real generated

  testCase "FSharp.Reflection: Union" <| fun () ->
    let typ = typeof<TestUnion>
    let unionCase1 = StringCase("a", "b")
    let unionCase2 = IntCase 1
    let unionTypeFields = FSharpType.GetUnionCases typ
    unionTypeFields |> Array.map (fun x -> x.Name) |> equal [| "StringCase"; "IntCase" |]
    let unionCase1Info, unionCase1ValueFields = FSharpValue.GetUnionFields(unionCase1, typ)
    let unionCase2Info, unionCase2ValueFields = FSharpValue.GetUnionFields(unionCase2, typ)
    let unionCaseInfos = [| unionCase1Info; unionCase2Info |]
    let unionCaseValueFields = [| unionCase1ValueFields; unionCase2ValueFields |]

    let expectedUnionCase1Fields = 0, "StringCase", [| typeof<string>; typeof<string> |], [| "SomeString"; "Item2" |], [| box "a"; box "b" |]
    let expectedUnionCase2Fields = 1, "IntCase", [| typeof<int> |], [| "SomeInt" |], [| box 1 |]
    let expectedUnionFields = [| expectedUnionCase1Fields; expectedUnionCase2Fields |]

    let unionFields =
        Array.zip unionCaseInfos unionCaseValueFields
        |> Array.map (fun (info, values) ->
            let types =
                info.GetFields()
                |> Array.map (fun field -> field.PropertyType)
            let names =
                info.GetFields()
                |> Array.map (fun field -> field.Name)
            info.Tag, info.Name, types, names, values)

    let canMakeSameUnionCases =
        unbox<TestUnion> (FSharpValue.MakeUnion(unionCase1Info, unionCase1ValueFields)) = unionCase1
        && unbox<TestUnion> (FSharpValue.MakeUnion(unionCase2Info, unionCase2ValueFields)) = unionCase2

    FSharpType.IsUnion typ |> equal true
    unionFields |> equal expectedUnionFields
    canMakeSameUnionCases |> equal true

  testCase "FSharp.Reflection: Single-Case Union" <| fun () ->
    let typ = typeof<SingleCaseUnion>
    let unionCase1 = SingleCaseUnion("a", "b")
    let unionTypeFields = FSharpType.GetUnionCases typ
    unionTypeFields |> Array.map (fun x -> x.Name) |> equal [| "SingleCaseUnion" |]
    let unionCase1Info, unionCase1ValueFields = FSharpValue.GetUnionFields(unionCase1, typ)
    let unionCaseInfos = [| unionCase1Info |]
    let unionCaseValueFields = [| unionCase1ValueFields |]

    let expectedUnionCase1Fields = 0, "SingleCaseUnion", [| typeof<string>; typeof<string> |], [| "Item1"; "anotherString" |], [| box "a"; box "b" |]
    let expectedUnionFields = [| expectedUnionCase1Fields |]

    let unionFields =
        Array.zip unionCaseInfos unionCaseValueFields
        |> Array.map (fun (info, values) ->
            let types =
                info.GetFields()
                |> Array.map (fun field -> field.PropertyType)
            let names =
                info.GetFields()
                |> Array.map (fun field -> field.Name)
            info.Tag, info.Name, types, names, values)

    let builtUnion = FSharpValue.MakeUnion(unionCase1Info, unionCase1ValueFields) :?> SingleCaseUnion

    FSharpType.IsUnion typ |> equal true
    unionFields |> equal expectedUnionFields
    builtUnion = unionCase1 |> equal true
    builtUnion = SingleCaseUnion("c", "d") |> equal false

  testCase "FSharp.Reflection: Result" <| fun () ->
    let typ = typeof<Result<int,string>>
    let ucis = FSharpType.GetUnionCases typ
    FSharpValue.MakeUnion(ucis.[0], [|box 5|]) |> equal (box (Result<_,string>.Ok 5))
    FSharpValue.MakeUnion(ucis.[1], [|box "foo"|]) |> equal (box (Result<int,_>.Error "foo"))

  // See https://github.com/fable-compiler/Fable/issues/4082
  testCase "FSharp.Reflection: Option is a union type" <| fun () ->
    let typ = typeof<int option>
    FSharpType.IsUnion(typ) |> equal true
    let ucis = FSharpType.GetUnionCases(typ)
    ucis.Length |> equal 2
    ucis.[0].Name |> equal "None"
    ucis.[1].Name |> equal "Some"
    FSharpValue.MakeUnion(ucis.[0], [||]) |> equal (box (None: int option))
    FSharpValue.MakeUnion(ucis.[1], [|box 42|]) |> equal (box (Some 42))
    let noneCase, noneFields = FSharpValue.GetUnionFields(box (None: int option), typ)
    noneCase.Name |> equal "None"
    noneFields.Length |> equal 0
    let someCase, someFields = FSharpValue.GetUnionFields(box (Some 42), typ)
    someCase.Name |> equal "Some"
    someFields.Length |> equal 1
    someFields.[0] |> equal (box 42)

  testCase "FSharp.Reflection: List is a union type" <| fun () ->
    let typ = typeof<int list>
    FSharpType.IsUnion(typ) |> equal true
    let ucis = FSharpType.GetUnionCases(typ)
    ucis.Length |> equal 2
    ucis.[0].Name |> equal "Empty"
    ucis.[1].Name |> equal "Cons"

  testCase "FSharp.Reflection: Option round-trips through Some(None) and Some(Some x)" <| fun () ->
    let typ = typeof<int option option>
    let ucis = FSharpType.GetUnionCases(typ)
    let someCase, someFields = FSharpValue.GetUnionFields(box (Some (None: int option)), typ)
    someCase.Name |> equal "Some"
    someFields.[0] |> equal (box (None: int option))
    let someCase2, someFields2 = FSharpValue.GetUnionFields(box (Some (Some 42)), typ)
    someCase2.Name |> equal "Some"
    someFields2.[0] |> equal (box (Some 42))
    FSharpValue.MakeUnion(ucis.[1], [|box (None: int option)|]) |> equal (box (Some (None: int option)))
    FSharpValue.MakeUnion(ucis.[1], [|box (Some 42)|]) |> equal (box (Some (Some 42)))

  testCase "FSharp.Reflection: Union with more than four fields" <| fun _ ->
    let value = WideCase(1, None, 3, 4, "e", None)
    let info, fields = FSharpValue.GetUnionFields(value, typeof<WideUnion>)
    fields.Length |> equal 6
    FSharpValue.MakeUnion(info, fields) |> unbox<WideUnion> |> equal value

  testCase "FSharp.Reflection: The array of union fields is a copy" <| fun _ ->
    let case = FSharpType.GetUnionCases(typeof<TestUnion>).[0]
    let values = [| box "a"; box "b" |]
    let union = FSharpValue.MakeUnion(case, values) |> unbox<TestUnion>
    values.[0] <- box "c"
    union |> equal (StringCase("a", "b"))
    let _, fields = FSharpValue.GetUnionFields(union, typeof<TestUnion>)
    fields.[1] <- box "d"
    union |> equal (StringCase("a", "b"))

  testCase "FSharp.Reflection: Choice" <| fun () ->
    let typ = typeof<Choice<int,string>>
    let ucis = FSharpType.GetUnionCases typ
    FSharpValue.MakeUnion(ucis.[0], [|box 5|]) |> equal (box (Choice<_,string>.Choice1Of2 5))
    FSharpValue.MakeUnion(ucis.[1], [|box "foo"|]) |> equal (box (Choice<int,_>.Choice2Of2 "foo"))

    let typ = typeof<Choice<float,string list,float>>
    let ucis = FSharpType.GetUnionCases typ
    FSharpValue.MakeUnion(ucis.[0], [|box -0.3|]) |> equal (box (Choice<_,string list,float>.Choice1Of3 -0.3))
    FSharpValue.MakeUnion(ucis.[1], [|box ["foo";"bar"]|]) |> equal (box (Choice<float,_,float>.Choice2Of3 ["foo";"bar"]))
    FSharpValue.MakeUnion(ucis.[2], [|box 3.5|]) |> equal (box (Choice<float,string list,_>.Choice3Of3 3.5))
    FSharpValue.MakeUnion(ucis.[2], [|box 3.5|]) |> (=) (box (Choice<float,string list,_>.Choice1Of3 3.5)) |> equal false

  // See reflection part of https://github.com/fable-compiler/Fable/issues/3586
  testCase "FSharp.Reflection: ignored args should not cause typescript error" <| fun () ->
    let typ = typeof<SingleCaseUnion>
    // In the typescript library, these functions only take 1 parameter
    ignore <| FSharpType.GetUnionCases(typ, allowAccessToPrivateRepresentation = true)
    ignore <| FSharpType.IsUnion(typ, allowAccessToPrivateRepresentation = true)
    ignore <| FSharpType.IsRecord(typ, allowAccessToPrivateRepresentation = true)
    ignore <| FSharpType.GetUnionCases(typ, System.Reflection.BindingFlags.Default)
    ignore <| FSharpType.IsUnion(typ, System.Reflection.BindingFlags.Default)
    ignore <| FSharpType.IsRecord(typ, System.Reflection.BindingFlags.Default)
    ()

  testCase "Type.GenericTypeArguments works" <| fun () ->
    let recordType = typeof<AsyncRecord>
    let asyncProp = FSharpType.GetRecordFields recordType |> Array.head
    asyncProp.PropertyType.GenericTypeArguments |> Array.head |> equal typeof<string>

  testCase "Recursive types work" <| fun () ->
    let cons =
        FSharpType.GetUnionCases(typeof<MyList<int>>)
        |> Array.find (fun x -> x.Name = "Cons")
    let fieldTypes = cons.GetFields()
    fieldTypes.[0].PropertyType.FullName |> equal typeof<int>.FullName
    fieldTypes.[1].PropertyType.GetGenericTypeDefinition().FullName |> equal typedefof<MyList<obj>>.FullName

  testCase "Calling constructor of generic type in inline functions works" <| fun () ->
    let a = create<A>()
    let b = create<B>()
    a.Value |> equal 5
    b.Value |> equal 10

  // See https://github.com/Microsoft/visualfsharp/issues/5992
  testCase "Generic numbers type info doesn't get into runtime" <| fun () ->
    let value = 0.7833263478179128134089M
    value.GetType().FullName |> equal "System.Decimal"

  // See https://github.com/thoth-org/Thoth.Json/issues/74
  testCase "Reflection info of int64/decimal with units of measure works" <| fun () ->
    typeof< int64 > = typeof< int64<m> > |> equal true
    typeof< decimal > = typeof< decimal<m> > |> equal true

  testCase "Reflection works with enums" <| fun () ->
      typeof<MyEnum>.IsEnum |> equal true
      typeof<int>.IsEnum |> equal false
      let t = typeof<MyEnum>
      t.IsEnum |> equal true
      t.GetEnumUnderlyingType() |> equal typeof<sbyte>
      System.Enum.GetUnderlyingType(t) |> equal typeof<sbyte>

  testCase "Can create generic classes at runtime" <| fun () ->
    let t = typedefof<MyClass<obj, obj>>
    let t = t.MakeGenericType(typeof<int>, typeof<string>)
    let x = System.Activator.CreateInstance(t, 123, "abc")
    x :? MyClass |> equal true
    x :? MyClass2 |> equal false
    let x = x :?> MyClass<int, string>
    x.Value1 |> equal 123
    x.Value2 |> equal "abc"

  testCase "IsSubclassOf works" <| fun () ->
    let t1 = typeof<MyClass>
    let t2 = typeof<MyClass<obj, obj>>
    let t3 = typeof<MyClass2>
    t3.IsSubclassOf(t1) |> equal false
    t2.IsSubclassOf(t1) |> equal true
    t1.IsSubclassOf(t2) |> equal false

  testCase "GetType works when a generic base takes the class itself" <| fun () -> // See #3607
    let t = SelfInheritor().GetType()
    t.Name |> equal "SelfInheritor"
    t = typeof<SelfInheritor> |> equal true
    t.IsSubclassOf(typeof<SelfBase<SelfInheritor>>) |> equal true
    SelfInheritor().Dummy() |> equal 1
    let ping = PairPing().GetType()
    ping.Name |> equal "PairPing"
    ping.IsSubclassOf(typeof<PairBase<PairPong>>) |> equal true
    PairPong().GetType().IsSubclassOf(typeof<PairBase<PairPing>>) |> equal true

  testCase ".GetInterface works when types are know at compile time" <| fun () -> // #2321
    let t = typeof<MyClass3<int>>.GetInterface("MyInterface`1")
    t.GetGenericArguments().[0] = typeof<int> |> equal true
    t.GetGenericArguments().[0] = typeof<string> |> equal false
    typeof<MyClass3<int>>.GetInterface("myInterface`1") |> isNull |> equal true
    typeof<MyClass3<int>>.GetInterface("myInterface`1", true) |> isNull |> equal false
    typeof<MyClass2>.GetInterface("MyInterface`1") |> isNull |> equal true

  testCase "GetType and typeof return the same Type instance for primitive types" <| fun () ->
    let inline getTypeGeneric (x: 'T) =
      x.GetType()

    obj.ReferenceEquals(getTypeGeneric 2, typeof<int>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2, typeof<uint32>) |> equal false
    obj.ReferenceEquals(getTypeGeneric 2u, typeof<uint32>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2uy, typeof<byte>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2s, typeof<int16>) |> equal true

    obj.ReferenceEquals(getTypeGeneric([| 2 |]).GetElementType(), typeof<int>) |> equal true
    obj.ReferenceEquals(getTypeGeneric([| 2 |]).GetElementType(), typeof<uint32>) |> equal false
]

#if FABLE_COMPILER
open Fable.Core
open Fable.Core.Reflection

type R1 = { x: int }
type R2 = { y: int }

type Maybe<'t> =
    | Just of 't
    | Nothing

type RecWithGenDU<'t> = { Other: 't; Value : Maybe<string> }
type GenericTestRecord<'t> = { Other: 't; Value : Maybe<string> }

// helper class to extract the name of a type argument
type Types() =
    static member inline getNameOf<'t> () : string =
        typeof<'t>.Name

    static member inline get<'t> () : System.Type =
        typeof<'t>

type MyUnion20 =
    | Union20_A
    | Union20_B of int * string

type MyRecord20 =
    { FieldA: int
      FieldB: string }

type ReactiveNode<'T>(value: 'T) =
    member _.Value = value

[<Struct; Erase>]
type ErasedView<'T> =
    | ErasedView of node: ReactiveNode<'T>

type ModelWithErasedField = { Item: ErasedView<int> }

type DuWithErasedField =
    | Wrapped of ErasedView<int>
    | Empty

let fableTests = [
    testCase "Recursively reading generic arguments of nested generic types works" <| fun () ->
        let typeInfo = Types.get<Maybe<Maybe<int>>>()

        // recursively reads the generic arguments
        let rec getGenericArgs (typeDef: System.Type) : string list =
            [ yield typeDef.Name
              for genericTypeArg in typeDef.GetGenericArguments() do
                yield! getGenericArgs genericTypeArg ]

        getGenericArgs typeInfo
        |> equal ["Maybe`1"; "Maybe`1"; "Int32"]

    testCase "Name can be extracted from RecWithGenDU" <| fun () ->
        let name = Types.getNameOf<Maybe<list<RecWithGenDU<string>>>>()
        equal false (name = "")

    testCase "Name can be extracted from GenericTestRecord" <| fun () ->
        let name = Types.getNameOf<Maybe<list<GenericTestRecord<string>>>>()
        equal false (name = "")

    testCase "Can check unions and records without type" <| fun () ->
        let x = box Union20_A
        let y = box { FieldA = 5; FieldB = "foo" }
        isUnion x |> equal true
        isRecord x |> equal false
        isUnion y |> equal false
        isRecord y |> equal true

    testCase "Can get union values without type" <| fun () ->
        let x = box Union20_A
        let y = Union20_B(5, "foo") |> box
        getCaseTag x |> equal 0
        getCaseTag y |> equal 1
        getCaseName x |> equal "Union20_A"
        getCaseName y |> equal "Union20_B"
        getCaseFields x |> equal [||]
        getCaseFields y |> equal [|5; "foo"|]

    testCase "Reflection works for a record with an erased generic union field" <| fun () ->
        // The record's generated reflection must resolve the erased union's generic
        // parameter; ErasedView<int> erases to (and reflects as) ReactiveNode<int>.
        let typ = typeof<ModelWithErasedField>
        FSharpType.IsRecord typ |> equal true
        let fields = FSharpType.GetRecordFields typ
        fields.Length |> equal 1
        fields.[0].PropertyType.GetGenericArguments().[0] |> equal typeof<int>
        // Reading the field back confirms the runtime value is the erased node itself.
        let model = { Item = ErasedView(ReactiveNode 42) }
        (FSharpValue.GetRecordFields model |> Array.head :?> ReactiveNode<int>).Value |> equal 42

    testCase "Reflection works for a union with an erased generic union field" <| fun () ->
        // Same fix as records: a union case field reflection must resolve the
        // erased union's generic parameter.
        let typ = typeof<DuWithErasedField>
        let case = (FSharpType.GetUnionCases typ).[0]
        case.GetFields().[0].PropertyType.GetGenericArguments().[0] |> equal typeof<int>
        let value = Wrapped(ErasedView(ReactiveNode 7))
        let _, fields = FSharpValue.GetUnionFields(value, typ)
        (fields.[0] :?> ReactiveNode<int>).Value |> equal 7
]

#else
let fableTests = []
#endif

let genericTypeNamesTests =
    testList "Naming generic types"
      [  ]

let tests =
    testList "Reflection tests" (
        genericTests
        @ typeNameTests
        @ reflectionTests
        @ fableTests
    )

#else // OPTIMIZE_FCS
let tests = testList "Reflection tests" []
#endif
