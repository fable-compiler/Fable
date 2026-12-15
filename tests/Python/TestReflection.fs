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

type MyType =
    | Union1 of string

type MyType2 =
    | Union2 of string

type MyType3 = class end
type MyType4 = class end
type MyType5 = class end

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

type MyRecord = {
    String: string
    Int: int
}

[<Fact>]
let ``test typedefof works`` () =
    let tdef1 = typedefof<int list>
    let tdef2 = typedefof<string list>
    equal tdef1 tdef2

[<Fact>]
let ``test IsGenericType works`` () =
    typeof<int list>.IsGenericType |> equal true
    typeof<MyType>.IsGenericType |> equal false
    let t1 = typeof<int list>
    let t2 = typeof<MyType>
    let t3 = typeof<string>
    t1.IsGenericType |> equal true
    t2.IsGenericType |> equal false
    t3.IsGenericType |> equal false

[<Fact>]
let ``test GetGenericTypeDefinition works`` () =
    let tdef1 = typedefof<int list>
    let tdef2 = typeof<int list>.GetGenericTypeDefinition()
    let t = typeof<int list>
    let tdef3 = t.GetGenericTypeDefinition()
    equal tdef1 tdef2
    equal tdef1 tdef3
    tdef1 = typeof<int list> |> equal false

[<Fact>]
let ``test Comparing generic types works`` () =
    let t1 = typeof<GenericRecord<string, MyType>>
    let t2 = typeof<GenericRecord<string, MyType>>
    let t3 = typeof<GenericRecord<string, int>>
    t1 = t2 |> equal true
    t1 = t3 |> equal false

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

type Firm = { name: string }

let normalize (x: string) =
    #if FABLE_COMPILER
    x
    #else
    x.Replace("+",".")
    #endif
let inline fullname<'T> () = typeof<'T>.FullName |> normalize

[<Fact>]
let ``test Type Namespace`` () =
    let x = typeof<MyType>.Namespace
    #if FABLE_COMPILER
    equal "Fable.Tests.Reflection" x
    #else
    equal "Fable.Tests" x
    #endif

[<Fact>]
let ``test Type FullName`` () =
    let x = typeof<MyType>.FullName
    x |> normalize |> equal "Fable.Tests.Reflection.MyType"

[<Fact>]
let ``test Type Name`` () =
    let x = typeof<MyType>.Name
    equal "MyType" x


[<Fact>]
let ``test Get fullname of generic types with inline function`` () =
    fullname<MyType3>() |> equal "Fable.Tests.Reflection.MyType3"
    fullname<MyType4>() |> equal "Fable.Tests.Reflection.MyType4"


[<Fact>]
let ``test Type name is accessible`` () =
    let x = { name = "" }
    getName<Firm> "name" |> equal "Firm"
    getName2 x "name" |> equal "Firm"
    getName3 typedefof<Firm> "name" |> equal "Firm"
    // getName4 x "name" |> equal "Firm"

[<Fact>]
let ``test Type namespace is accessible`` () =
    let test (x: string) =
        x.StartsWith("Fable.Tests") |> equal true
    let x = { name = "" }
    getName<Firm> "namespace" |> test
    getName2 x "namespace" |> test
    getName3 typedefof<Firm> "namespace" |> test
    // getName4 x "namespace" |> test

[<Fact>]
let ``test Type full name is accessible`` () =
    let test (x: string) =
        x.Replace("+", ".") |> equal "Fable.Tests.Reflection.Firm"
    let x = { name = "" }
    getName<Firm> "fullname" |> test
    getName2 x "fullname" |> test
    getName3 typedefof<Firm> "fullname" |> test
    // getName4 x "fullname" |> test

// FSharpType and FSharpValue reflection tests
open FSharp.Reflection

exception MyException of String: string * Int: int

let flip f b a = f a b

type MyUnion =
    | StringCase of SomeString: string * string
    | IntCase of SomeInt: int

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

[<Fact>]
let ``test Reflection Array`` () =
    let arType = typeof<int[]>
    let liType = typeof<int list>
    equal true arType.IsArray
    equal false liType.IsArray
    let elType = arType.GetElementType()
    typeof<int> = elType |> equal true
    typeof<bool> = elType |> equal false
    liType.GetElementType() |> equal null

[<Fact>]
let ``test reflection functions accept allowAccessToPrivateRepresentation`` () =
    let recordType = typeof<MyRecord>
    let record = { String = "a"; Int = 1 }

    FSharpType.IsRecord(recordType, allowAccessToPrivateRepresentation = true) |> equal true
    FSharpType.GetRecordFields(recordType, allowAccessToPrivateRepresentation = true).Length |> equal 2

    let values = FSharpValue.GetRecordFields(record, allowAccessToPrivateRepresentation = true)
    let rebuilt =
        FSharpValue.MakeRecord(recordType, values, allowAccessToPrivateRepresentation = true) :?> MyRecord
    rebuilt |> equal record

    let unionType = typeof<MyUnion>
    FSharpType.IsUnion(unionType, allowAccessToPrivateRepresentation = true) |> equal true
    let intCase = FSharpType.GetUnionCases(unionType, allowAccessToPrivateRepresentation = true).[1]
    let u = FSharpValue.MakeUnion(intCase, [| box 5 |], allowAccessToPrivateRepresentation = true) :?> MyUnion
    let info, fields = FSharpValue.GetUnionFields(u, unionType, allowAccessToPrivateRepresentation = true)
    info.Name |> equal "IntCase"
    fields.[0] |> equal (box 5)

// Reflection reports the pristine F# field names on every backend (Python keeps the snake_case
// runtime slots but records the original name in the reflection TypeInfo), so these no longer
// need a FABLE_COMPILER fork — the assertions match .NET.
[<Fact>]
let ``test FSharp.Reflection Record`` () =
    let typ = typeof<MyRecord>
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
        unbox<MyRecord> (FSharpValue.MakeRecord(typ, recordValueFields)) = record

    let all = isRecord && matchRecordFields && matchIndividualRecordFields && canMakeSameRecord
    all |> equal true

// Multi-word PascalCase and acronym fields: reflection must report the original F# names
// byte-identical to .NET/JS even though the Python runtime slots are snake_cased
// (first_name / httpstatus / id). Reading each field by its reflected PropertyInfo must still
// resolve the mangled slot.
type MangledFieldsRecord = { FirstName: string; HTTPStatus: int; ID: int }

[<Fact>]
let ``test Record reflection keeps original F# field names`` () =
    let typ = typeof<MangledFieldsRecord>
    let record = { FirstName = "a"; HTTPStatus = 200; ID = 7 }
    let fields = FSharpType.GetRecordFields typ

    fields |> Array.map (fun f -> f.Name)
    |> equal [| "FirstName"; "HTTPStatus"; "ID" |]

    // The reflected PropertyInfo still reads the (snake_cased) runtime slot.
    fields |> Array.map (fun f -> f.GetValue record)
    |> equal [| box "a"; box 200; box 7 |]

    unbox<MangledFieldsRecord> (FSharpValue.MakeRecord(typ, [| box "b"; box 404; box 9 |]))
    |> equal { FirstName = "b"; HTTPStatus = 404; ID = 9 }

type Int64FieldsRecord = { Unsigned: uint64; Signed: int64 }

let typeFullName (t: System.Type) = t.FullName
let sameType (a: System.Type) (b: System.Type) = a = b

[<Fact>]
let ``test uint64 and int64 types are distinct at runtime`` () =
    let fields = FSharpType.GetRecordFields typeof<Int64FieldsRecord>
    fields.[0].PropertyType.FullName |> equal "System.UInt64"
    typeFullName typeof<uint64> |> equal "System.UInt64"
    sameType typeof<uint64> typeof<int64> |> equal false

[<Fact>]
let ``test FullName of Int128, UInt128 and Half types`` () =
    typeFullName typeof<System.Int128> |> equal "System.Int128"
    typeFullName typeof<System.UInt128> |> equal "System.UInt128"
    typeFullName typeof<System.Half> |> equal "System.Half"
    typeof<System.Half>.IsInstanceOfType(box Unchecked.defaultof<System.Half>) |> equal true

[<Fact>]
let ``test PropertyInfo.GetValue works`` () =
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

[<Fact>]
let ``test Comparing anonymous record types works`` () =
  let x = {| numbers = [3; 4] |}
  typeof<AnonRec1> = typeof<AnonRec2> |> equal false
  typeof<AnonRec1> = typeof<AnonRec1> |> equal true
  typeof<AnonRec2> = x.GetType() |> equal true
  let generic = typeof<Result<AnonRec2, string>>
  generic = typeof<Result<AnonRec1, string>> |> equal false
  generic = typeof<Result<{| numbers: int list |}, string>> |> equal true


[<Fact>]
let ``test Anonymous record types have a distinct name per shape`` () =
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

[<Fact>]
let ``test Anonymous record generic type definition keeps the record shape`` () =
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

[<Fact>]
let ``test Anonymous record type names are not split at dots`` () =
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

[<Fact>]
let ``test Run-time FullName of array types keeps the element type arguments`` () =
  let intListArray = runtimeType typeof<int list[]>
  intListArray.FullName = typeof<int list[]>.FullName |> equal true
  intListArray.FullName = (runtimeType typeof<string list[]>).FullName |> equal false
  (runtimeType typeof<int[][]>).FullName = typeof<int[][]>.FullName |> equal true

[<Fact>]
let ``test Anonymous record type names ignore units of measure`` () =
  typeof<{| A: int<anonRecordMeasure> |}>.FullName = typeof<{| A: int |}>.FullName |> equal true
  (runtimeType typeof<{| A: int<anonRecordMeasure> |}>).FullName = typeof<{| A: int |}>.FullName |> equal true
  typeof<int<anonRecordMeasure>>.FullName |> equal "System.Int32"
  typeof<float<anonRecordMeasure>>.FullName |> equal "System.Double"

[<Fact>]
let ``test FSharp.Reflection: Anonymous Record`` () =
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

[<Fact>]
let ``test FSharp.Reflection Functions`` () =
    let recordType = typeof<RecordF>
    let fields = FSharpType.GetRecordFields recordType
    let funcProperty = Array.head fields
    let funcType = funcProperty.PropertyType
    let domain, range = FSharpType.GetFunctionElements funcType
    equal domain typeof<int>
    equal range typeof<string>
    equal true (FSharpType.IsFunction funcType)

[<Fact>]
let ``test FSharp.Reflection: Tuple`` () =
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

[<Fact>]
let ``test FSharp.Reflection: Array of tuples is not classified as a tuple`` () =
    let typ = typeof<(string * int * int)[]>
    equal true typ.IsArray
    FSharpType.IsTuple typ |> equal false

[<Fact>]
let ``test FSharp.Reflection: MakeTupleType`` () =
    let t = FSharpType.MakeTupleType [|typeof<float>; typeof<string>; typeof<int[]>|]
    FSharpValue.MakeTuple([|5.; "foo"; [|2;3|]|], t)
    |> unbox<float * string * int[]>
    |> equal (5., "foo", [|2;3|])

    let real = typeof<float * string * int[]>
    let generated = FSharpType.MakeTupleType [|typeof<float>; typeof<string>; typeof<int[]>|]
    equal real generated

[<Fact>]
let ``test FSharp.Reflection Union`` () =
    let typ = typeof<MyUnion>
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
        unbox<MyUnion> (FSharpValue.MakeUnion(unionCase1Info, unionCase1ValueFields)) = unionCase1
        && unbox<MyUnion> (FSharpValue.MakeUnion(unionCase2Info, unionCase2ValueFields)) = unionCase2

    FSharpType.IsUnion typ |> equal true
    unionFields |> equal expectedUnionFields
    canMakeSameUnionCases |> equal true


[<Fact>]
let ``test FSharp.Reflection: Result`` () =
    let typ = typeof<Result<int,string>>
    let ucis = FSharpType.GetUnionCases typ
    FSharpValue.MakeUnion(ucis.[0], [|box 5|]) |> equal (box (Result<_,string>.Ok 5))
    FSharpValue.MakeUnion(ucis.[1], [|box "foo"|]) |> equal (box (Result<int,_>.Error "foo"))

// See https://github.com/fable-compiler/Fable/issues/4082
[<Fact>]
let ``test FSharp.Reflection: Option is a union type`` () =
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

[<Fact>]
let ``test FSharp.Reflection: Option round-trips through Some(None) and Some(Some x)`` () =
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

[<Fact>]
let ``test FSharp.Reflection: Choice`` () =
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

[<Fact>]
let ``test Type.GenericTypeArguments works`` () =
    let recordType = typeof<AsyncRecord>
    let asyncProp = FSharpType.GetRecordFields recordType |> Array.head
    asyncProp.PropertyType.GenericTypeArguments |> Array.head |> equal typeof<string>

[<Fact>]
let ``test Recursive types work`` () =
    let cons =
        FSharpType.GetUnionCases(typeof<MyList<int>>)
        |> Array.find (fun x -> x.Name = "Cons")
    let fieldTypes = cons.GetFields()
    fieldTypes.[0].PropertyType.FullName |> equal typeof<int>.FullName
    fieldTypes.[1].PropertyType.GetGenericTypeDefinition().FullName |> equal typedefof<MyList<obj>>.FullName

[<Fact>]
let ``test Calling constructor of generic type in inline functions works`` () =
    let a = create<A>()
    let b = create<B>()
    a.Value |> equal 5
    b.Value |> equal 10

// See https://github.com/Microsoft/visualfsharp/issues/5992
[<Fact>]
let ``test Generic numbers type info doesn't get into runtime`` () =
    let value = 0.7833263478179128134089M
    value.GetType().FullName |> equal "System.Decimal"

  // See https://github.com/thoth-org/Thoth.Json/issues/74
[<Fact>]
let ``test Reflection info of int64/decimal with units of measure works`` () =
    typeof< int64 > = typeof< int64<m> > |> equal true
    typeof< decimal > = typeof< decimal<m> > |> equal true


[<Fact>]
let ``test Reflection works with enums`` () =
      typeof<MyEnum>.IsEnum |> equal true
      typeof<int>.IsEnum |> equal false
      let t = typeof<MyEnum>
      t.IsEnum |> equal true
      t.GetEnumUnderlyingType() |> equal typeof<sbyte>
      System.Enum.GetUnderlyingType(t) |> equal typeof<sbyte>

[<Fact>]
let ``test Can create generic classes at runtime`` () =
    let t = typedefof<MyClass<obj, obj>>
    let t = t.MakeGenericType(typeof<int>, typeof<string>)
    let x = System.Activator.CreateInstance(t, 123, "abc")
    x :? MyClass |> equal true
    x :? MyClass2 |> equal false
    let x = x :?> MyClass<int, string>
    x.Value1 |> equal 123
    x.Value2 |> equal "abc"

[<Fact>]
let ``test IsSubclassOf works`` () =
    let t1 = typeof<MyClass>
    let t2 = typeof<MyClass<obj, obj>>
    let t3 = typeof<MyClass2>
    t3.IsSubclassOf(t1) |> equal false
    t2.IsSubclassOf(t1) |> equal true
    t1.IsSubclassOf(t2) |> equal false

[<Fact>]
let ``test .GetInterface works when types are know at compile time`` () = // #2321
    let t = typeof<MyClass3<int>>.GetInterface("MyInterface`1")
    t.GetGenericArguments().[0] = typeof<int> |> equal true
    t.GetGenericArguments().[0] = typeof<string> |> equal false
    typeof<MyClass3<int>>.GetInterface("myInterface`1") |> isNull |> equal true
    typeof<MyClass3<int>>.GetInterface("myInterface`1", true) |> isNull |> equal false
    typeof<MyClass2>.GetInterface("MyInterface`1") |> isNull |> equal true


[<Fact>]
let ``test GetType and typeof return the same Type instance for primitive types`` () =
    let inline getTypeGeneric (x: 'T) =
      x.GetType()

    obj.ReferenceEquals(getTypeGeneric 2, typeof<int>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2, typeof<uint32>) |> equal false
    obj.ReferenceEquals(getTypeGeneric 2u, typeof<uint32>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2uy, typeof<byte>) |> equal true
    obj.ReferenceEquals(getTypeGeneric 2s, typeof<int16>) |> equal true

    obj.ReferenceEquals(getTypeGeneric([| 2 |]).GetElementType(), typeof<int>) |> equal true
    obj.ReferenceEquals(getTypeGeneric([| 2 |]).GetElementType(), typeof<uint32>) |> equal false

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

[<Fact>]
let ``test Recursively reading generic arguments of nested generic types works`` () =
    let typeInfo = Types.get<Maybe<Maybe<int>>>()

    // recursively reads the generic arguments
    let rec getGenericArgs (typeDef: System.Type) : string list =
        [ yield typeDef.Name
          for genericTypeArg in typeDef.GetGenericArguments() do
            yield! getGenericArgs genericTypeArg ]

    getGenericArgs typeInfo
    |> equal ["Maybe`1"; "Maybe`1"; "Int32"]

[<Fact>]
let ``test Name can be extracted from RecWithGenDU`` () =
    let name = Types.getNameOf<Maybe<list<RecWithGenDU<string>>>>()
    equal false (name = "")

[<Fact>]
let ``test Name can be extracted from GenericTestRecord`` () =
    let name = Types.getNameOf<Maybe<list<GenericTestRecord<string>>>>()
    equal false (name = "")

[<Fact>]
let ``test Can check unions and records without type`` () =
    let x = box Union20_A
    let y = box { FieldA = 5; FieldB = "foo" }
    isUnion x |> equal true
    isRecord x |> equal false
    isUnion y |> equal false
    isRecord y |> equal true

[<Fact>]
let ``test Can get union values without type`` () =
    let x = box Union20_A
    let y = Union20_B(5, "foo") |> box
    getCaseTag x |> equal 0
    getCaseTag y |> equal 1
    getCaseName x |> equal "Union20_A"
    getCaseName y |> equal "Union20_B"
    getCaseFields x |> equal [||]
    getCaseFields y |> equal [|5; "foo"|]

type ReactiveNode<'T>(value: 'T) =
    member _.Value = value

[<Erase>]
type ErasedView<'T> =
    | ErasedView of node: ReactiveNode<'T>

type ModelWithErasedField = { Item: ErasedView<int> }

type DuWithErasedField =
    | Wrapped of ErasedView<int>
    | Empty

[<Fact>]
let ``test An erased union reflects as the type it erases to`` () =
    let erasedTyp = typeof<ErasedView<int>>
    let nodeTyp = typeof<ReactiveNode<int>>
    erasedTyp.FullName |> equal nodeTyp.FullName
    FSharpType.IsUnion erasedTyp |> equal false

[<Fact>]
let ``test Reflection works for a record with an erased generic union field`` () =
    let typ = typeof<ModelWithErasedField>
    FSharpType.IsRecord typ |> equal true
    let fields = FSharpType.GetRecordFields typ
    fields.Length |> equal 1
    fields.[0].PropertyType.GetGenericArguments().[0] |> equal typeof<int>

[<Fact>]
let ``test Reflection works for a union with an erased generic union field`` () =
    let typ = typeof<DuWithErasedField>
    let case = (FSharpType.GetUnionCases typ).[0]
    case.GetFields().[0].PropertyType.GetGenericArguments().[0] |> equal typeof<int>

#endif
#endif
