module Fable.Transforms.Replacements.Util

#nowarn "1182"

open System
open System.Text.RegularExpressions

open Fable
open Fable.AST
open Fable.AST.Fable
open Fable.Transforms

type Context = FSharp2Fable.Context
type ICompiler = FSharp2Fable.IFableCompiler
type CallInfo = ReplaceCallInfo

type Helper =
    static member ConstructorCall
        (consExpr: Expr, returnType: Type, args: Expr list, ?argTypes, ?genArgs, ?loc: SourceLocation)
        =
        let info =
            CallInfo.Create(args = args, ?sigArgTypes = argTypes, ?genArgs = genArgs, isCons = true)

        Call(consExpr, info, returnType, loc)

    static member InstanceCall
        (
            callee: Expr,
            memb: string,
            returnType: Type,
            args: Expr list,
            ?argTypes: Type list,
            ?genArgs,
            ?loc: SourceLocation
        )
        =
        let callee = getField callee memb

        let info = CallInfo.Create(args = args, ?sigArgTypes = argTypes, ?genArgs = genArgs)

        Call(callee, info, returnType, loc)

    static member Application
        (callee: Expr, returnType: Type, args: Expr list, ?argTypes: Type list, ?loc: SourceLocation)
        =
        let info = defaultArg argTypes [] |> makeCallInfo None args
        Call(callee, info, returnType, loc)

    static member LibValue(com, coreModule: string, coreMember: string, returnType: Type) =
        makeImportLib com returnType coreMember coreModule

    static member LibCall
        (
            com,
            coreModule: string,
            coreMember: string,
            returnType: Type,
            args: Expr list,
            ?argTypes: Type list,
            ?genArgs,
            ?thisArg: Expr,
            ?hasSpread: bool,
            ?isModuleMember,
            ?isConstructor: bool,
            ?loc: SourceLocation
        )
        =
        let isInstanceMember = Option.isSome thisArg
        let isModuleMember = defaultArg isModuleMember (not isInstanceMember)

        let callee =
            LibraryImportInfo.Create(isInstanceMember = isInstanceMember, isModuleMember = isModuleMember)
            |> makeImportLibWithInfo com Any coreMember coreModule

        let memberRef =
            match hasSpread with
            | Some true ->
                let argTypes =
                    argTypes |> Option.defaultWith (fun () -> args |> List.map (fun a -> a.Type))

                GeneratedMember.Function(
                    coreMember,
                    argTypes,
                    returnType,
                    isInstance = isInstanceMember,
                    hasSpread = true
                )
                |> Some
            | Some false
            | None -> None

        let info =
            CallInfo.Create(
                ?thisArg = thisArg,
                args = args,
                ?sigArgTypes = argTypes,
                ?genArgs = genArgs,
                ?memberRef = memberRef,
                ?isCons = isConstructor
            )

        Call(callee, info, returnType, loc)

    static member ImportedValue(com, coreModule: string, coreMember: string, returnType: Type) =
        makeImportUserGenerated None Any coreMember coreModule

    static member ImportedCall
        (
            path: string,
            selector: string,
            returnType: Type,
            args: Expr list,
            ?argTypes: Type list,
            ?genArgs,
            ?thisArg: Expr,
            ?hasSpread: bool,
            ?isConstructor: bool,
            ?loc: SourceLocation
        )
        =
        let callee = makeImportUserGenerated None Any selector path

        let memberRef =
            match hasSpread with
            | Some true ->
                let argTypes =
                    argTypes |> Option.defaultWith (fun () -> args |> List.map (fun a -> a.Type))

                GeneratedMember.Function(selector, argTypes, returnType, isInstance = false, hasSpread = true)
                |> Some
            | Some false
            | None -> None

        let info =
            CallInfo.Create(
                ?thisArg = thisArg,
                args = args,
                ?sigArgTypes = argTypes,
                ?genArgs = genArgs,
                ?memberRef = memberRef,
                ?isCons = isConstructor
            )

        Call(callee, info, returnType, loc)

    static member GlobalCall
        (
            ident: string,
            returnType: Type,
            args: Expr list,
            ?argTypes: Type list,
            ?genArgs,
            ?memb: string,
            ?isConstructor: bool,
            ?loc: SourceLocation
        )
        =
        let callee =
            match memb with
            | Some memb -> getField (makeIdentExpr ident) memb
            | None -> makeIdentExpr ident

        let info =
            CallInfo.Create(args = args, ?sigArgTypes = argTypes, ?genArgs = genArgs, ?isCons = isConstructor)

        Call(callee, info, returnType, loc)

    static member GlobalIdent(ident: string, memb: string, typ: Type, ?loc: SourceLocation) =
        getFieldWith loc typ (makeIdentExpr ident) memb

type NumberKind with

    member this.Number = Number(this, NumberInfo.Empty)

let makeUniqueIdent com ctx t name =
    FSharp2Fable.Helpers.getIdentUniqueName com ctx name |> makeTypedIdent t

let withTag tag =
    function
    | Call(e, i, t, r) -> Call(e, { i with Tags = tag :: i.Tags }, t, r)
    | Get(e, FieldGet i, t, r) -> Get(e, FieldGet { i with Tags = tag :: i.Tags }, t, r)
    | Operation(op, tags, t, r) -> Operation(op, tag :: tags, t, r)
    | Emit(i, t, r) -> Emit({ i with EmitInfo.CallInfo.Tags = tag :: i.CallInfo.Tags }, t, r)
    | e -> e

let getTags =
    function
    | Call(e, i, t, r) -> i.Tags
    | Get(e, FieldGet i, t, r) -> i.Tags
    | _e -> []

let objValue (k, v) : ObjectExprMember =
    {
        Name = k
        Args = []
        Body = v
        IsMangled = false
        MemberRef = GeneratedMember.Value(k, v.Type)
    }

let typedObjExpr t kvs =
    ObjectExpr(List.map objValue kvs, t, None)

let objExpr kvs = typedObjExpr Any kvs

let add left right =
    Operation(Binary(BinaryPlus, left, right), Tags.empty, left.Type, None)

let sub left right =
    Operation(Binary(BinaryMinus, left, right), Tags.empty, left.Type, None)

let eq left right =
    Operation(Binary(BinaryEqual, left, right), Tags.empty, Boolean, None)

let neq left right =
    Operation(Binary(BinaryUnequal, left, right), Tags.empty, Boolean, None)

let nullCheck r isNull expr =
    let op =
        if isNull then
            BinaryEqual
        else
            BinaryUnequal

    Operation(Binary(op, expr, Value(Null expr.Type, None)), Tags.empty, Boolean, r)

let str txt = Value(StringConstant txt, None)

let genArg (com: ICompiler) (ctx: Context) r i (genArgs: Type list) =
    List.tryItem i genArgs
    |> Option.defaultWith (fun () ->
        "Couldn't find generic argument in position " + (string<int> i)
        |> addError com ctx.InlinePath r

        Any
    )

let toArray r t expr =
    let t, kind =
        match t with
        | Array(t, kind) -> t, kind
        // This is used also by Seq.cache, which returns `'T seq` instead of `'T array`
        | DeclaredType(_, [ t ])
        | t -> t, MutableArray

    Value(NewArray(ArrayFrom expr, t, kind), r)

type NumberValue with

    static member GetZero(kind: NumberKind) : NumberValue =
        match kind with
        | NumberKind.Int8 -> NumberValue.Int8(0y: int8)
        | NumberKind.UInt8 -> NumberValue.UInt8(0uy: uint8)
        | NumberKind.Int16 -> NumberValue.Int16(0s: int16)
        | NumberKind.UInt16 -> NumberValue.UInt16(0us: uint16)
        | NumberKind.Int32 -> NumberValue.Int32(0: int32)
        | NumberKind.UInt32 -> NumberValue.UInt32(0u: uint32)
        | NumberKind.Int64 -> NumberValue.Int64(0L: int64)
        | NumberKind.UInt64 -> NumberValue.UInt64(0UL: uint64)
        | NumberKind.Int128 -> NumberValue.Int128(0UL, 0UL) //System.Int128.Zero
        | NumberKind.UInt128 -> NumberValue.UInt128(0UL, 0UL) //System.UInt128.Zero
        | NumberKind.BigInt -> NumberValue.BigInt(0I: bigint)
        | NumberKind.NativeInt -> NumberValue.NativeInt(0n: nativeint)
        | NumberKind.UNativeInt -> NumberValue.UNativeInt(0un: unativeint)
        | NumberKind.Float16 -> NumberValue.Float16(0.f: float32) //System.Half.Zero
        | NumberKind.Float32 -> NumberValue.Float32(0.f: float32)
        | NumberKind.Float64 -> NumberValue.Float64(0.: float)
        | NumberKind.Decimal -> NumberValue.Decimal(0M: decimal)

    static member GetOne(kind: NumberKind) : NumberValue =
        match kind with
        | NumberKind.Int8 -> NumberValue.Int8(1y: int8)
        | NumberKind.UInt8 -> NumberValue.UInt8(1uy: uint8)
        | NumberKind.Int16 -> NumberValue.Int16(1s: int16)
        | NumberKind.UInt16 -> NumberValue.UInt16(1us: uint16)
        | NumberKind.Int32 -> NumberValue.Int32(1: int32)
        | NumberKind.UInt32 -> NumberValue.UInt32(1u: uint32)
        | NumberKind.Int64 -> NumberValue.Int64(1L: int64)
        | NumberKind.UInt64 -> NumberValue.UInt64(1UL: uint64)
        | NumberKind.Int128 -> NumberValue.Int128(0UL, 1UL) //System.Int128.One
        | NumberKind.UInt128 -> NumberValue.UInt128(0UL, 1UL) //System.UInt128.One
        | NumberKind.BigInt -> NumberValue.BigInt(1I: bigint)
        | NumberKind.NativeInt -> NumberValue.NativeInt(1n: nativeint)
        | NumberKind.UNativeInt -> NumberValue.UNativeInt(1un: unativeint)
        | NumberKind.Float16 -> NumberValue.Float16(1.f: float32) //System.Half.One
        | NumberKind.Float32 -> NumberValue.Float32(1.f: float32)
        | NumberKind.Float64 -> NumberValue.Float64(1.: float)
        | NumberKind.Decimal -> NumberValue.Decimal(1M: decimal)

type BuiltinType =
    | BclGuid
    | BclTimeSpan
    | BclDateTime
    | BclDateTimeOffset
    | BclDateOnly
    | BclTimeOnly
    | BclRune
    | BclTimer
    | BclHashSet of Type
    | BclDictionary of key: Type * value: Type
    | BclKeyValuePair of key: Type * value: Type
    | FSharpSet of Type
    | FSharpMap of key: Type * value: Type
    | FSharpChoice of genArgs: Type list
    | FSharpResult of ok: Type * err: Type
    | FSharpReference of Type

[<return: Struct>]
let (|BuiltinDefinition|_|) =
    function
    | Types.guid -> ValueSome BclGuid
    | Types.timespan -> ValueSome BclTimeSpan
    | Types.datetime -> ValueSome BclDateTime
    | Types.datetimeOffset -> ValueSome BclDateTimeOffset
    | Types.dateOnly -> ValueSome BclDateOnly
    | Types.timeOnly -> ValueSome BclTimeOnly
    | Types.rune -> ValueSome BclRune
    | Types.timer -> ValueSome BclTimer
    | Types.fsharpSet -> ValueSome(FSharpSet(Any))
    | Types.fsharpMap -> ValueSome(FSharpMap(Any, Any))
    | Types.hashset -> ValueSome(BclHashSet(Any))
    | Types.dictionary -> ValueSome(BclDictionary(Any, Any))
    | Types.keyValuePair -> ValueSome(BclKeyValuePair(Any, Any))
    | Types.result -> ValueSome(FSharpResult(Any, Any))
    | Types.byref -> ValueSome(FSharpReference(Any))
    | Types.byref2 -> ValueSome(FSharpReference(Any))
    | Types.refCell -> ValueSome(FSharpReference(Any))
    | Naming.StartsWith Types.choiceNonGeneric genArgs ->
        List.replicate (int genArgs[1..]) Any |> FSharpChoice |> ValueSome
    | _ -> ValueNone

[<return: Struct>]
let (|BuiltinEntity|_|) (ent: string, genArgs) =
    match ent, genArgs with
    | BuiltinDefinition(FSharpSet _), [ t ] -> ValueSome(FSharpSet(t))
    | BuiltinDefinition(FSharpMap _), [ k; v ] -> ValueSome(FSharpMap(k, v))
    | BuiltinDefinition(BclHashSet _), [ t ] -> ValueSome(BclHashSet(t))
    | BuiltinDefinition(BclDictionary _), [ k; v ] -> ValueSome(BclDictionary(k, v))
    | BuiltinDefinition(BclKeyValuePair _), [ k; v ] -> ValueSome(BclKeyValuePair(k, v))
    | BuiltinDefinition(FSharpResult _), [ k; v ] -> ValueSome(FSharpResult(k, v))
    | BuiltinDefinition(FSharpReference _), [ t ] -> ValueSome(FSharpReference(t))
    | BuiltinDefinition(FSharpReference _), [ t; _ ] -> ValueSome(FSharpReference(t))
    | BuiltinDefinition(FSharpChoice _), genArgs -> ValueSome(FSharpChoice genArgs)
    | BuiltinDefinition t, _ -> ValueSome t
    | _ -> ValueNone

[<return: Struct>]
let (|Builtin|_|) =
    function
    | DeclaredType(ent, genArgs) ->
        match ent.FullName, genArgs with
        | BuiltinEntity x -> ValueSome x
        | _ -> ValueNone
    | _ -> ValueNone

let (|BuiltinSystemException|_|) (ent: string) =
    match ent with
    | "System.ApplicationException"
    | "System.ArgumentException"
    | "System.ArgumentNullException"
    | "System.ArgumentOutOfRangeException"
    | "System.ArithmeticException"
    | "System.DivideByZeroException"
    | "System.FormatException"
    | "System.IndexOutOfRangeException"
    | "System.InvalidOperationException"
    | "System.NotFiniteNumberException"
    | "System.NotImplementedException"
    | "System.NotSupportedException"
    | "System.NullReferenceException"
    | "System.OutOfMemoryException"
    | "System.OverflowException"
    | "System.RankException"
    | "System.StackOverflowException"
    | "System.SystemException"
    | "System.TimeoutException" ->
        let entName = ent.Substring(ent.LastIndexOf('.') + 1)
        Some entName
    | _ -> None

// isThrowExceptionAfterDisposed follows cancellationToken in the library signatures
let mailboxArgs (i: CallInfo) (args: Expr list) =
    match args, i.SignatureArgTypes with
    | body :: isThrow :: rest, bodyType :: (Boolean as isThrowType) :: restTypes ->
        let token, tokenType =
            match rest, restTypes with
            | token :: _, tokenType :: _ -> token, tokenType
            | _ -> Value(NewOption(None, Any, false), None), Option(Any, false)

        [ body; token; isThrow ], [ bodyType; tokenType; isThrowType ]
    | _ -> args, i.SignatureArgTypes

let getElementType =
    function
    | Array(t, _) -> t
    | List t -> t
    | DeclaredType(_, [ t ]) -> t
    | _ -> Any

let genericTypeInfoError (name: string) =
    $"Cannot get type info of generic parameter %s{name}. Fable erases generics at runtime, try inlining the functions so generics can be resolved at compile time."

// This is mainly intended for typeof errors because we want to show the user where the function is originally called
let changeRangeToCallSite (inlinePath: InlinePath list) (range: SourceLocation option) =
    List.tryLast inlinePath
    |> Option.bind (fun i -> i.FromRange)
    |> Option.orElse range

let splitFullName (fullname: string) =
    let fullname =
        match fullname.IndexOf("[", StringComparison.Ordinal) with
        | -1 -> fullname
        | i -> fullname[.. i - 1]

    match fullname.LastIndexOf(".", StringComparison.Ordinal) with
    | -1 -> "", fullname
    | i -> fullname.Substring(0, i), fullname.Substring(i + 1)

let getTypeNameFromFullName (fullname: string) =
    let fullname =
        match fullname.IndexOf("[", StringComparison.Ordinal) with
        | -1 -> fullname
        | i -> fullname[.. i - 1]

    match fullname.LastIndexOf(".", StringComparison.Ordinal) with
    | -1 -> fullname
    | i -> fullname.Substring(i + 1)

let rec getTypeName com (ctx: Context) r t =
    match t with
    | GenericParam(name = name) ->
        genericTypeInfoError name |> addError com ctx.InlinePath r
        name
    | Array(elemType, _) -> // TODO: check kind
        getTypeName com ctx r elemType + "[]"
    | MultiArray(elemType, rank) -> getTypeName com ctx r elemType + getMultiArraySuffix rank
    | AnonymousRecordType(fieldNames, _, isStruct) -> getAnonymousRecordName fieldNames isStruct
    | _ -> getTypeFullName false t |> splitFullName |> snd

let rec getTypeNamespace t =
    match t with
    | Array(elemType, _)
    | MultiArray(elemType, _) -> getTypeNamespace elemType
    | AnonymousRecordType _ -> ""
    | _ -> getTypeFullName false t |> splitFullName |> fst

let (|Array2DCall|_|) (i: CallInfo) (thisArg: Expr option) (args: Expr list) (entityFullName: string) =
    match entityFullName, i.CompiledName, thisArg, args with
    | "Microsoft.FSharp.Collections.Array2DModule", meth, None, args ->
        match meth with
        | "Length1"
        | "Length2"
        | "Create"
        | "ZeroCreate"
        | "Map"
        | "Copy" -> Some(Naming.lowerFirst meth, args)
        | "Base1"
        | "Base2" -> Some("getLowerBound", args @ [ makeIntConst (int meth[4] - int '1') ])
        | "Initialize" -> Some("initialize", args)
        | "Iterate" -> Some("iterate", args)
        | "IterateIndexed" -> Some("iterateIndexed", args)
        | "MapIndexed" -> Some("mapIndexed", args)
        | "CopyTo" -> Some("copyTo", args)
        | "Get" -> Some("getItem", args)
        | "Set" -> Some("setItem", args)
        | _ -> None
    | "Microsoft.FSharp.Core.LanguagePrimitives.IntrinsicFunctions", "GetArray2D", _, args -> Some("getItem", args)
    | "Microsoft.FSharp.Core.LanguagePrimitives.IntrinsicFunctions", "SetArray2D", _, args -> Some("setItem", args)
    | "Microsoft.FSharp.Core.ExtraTopLevelOperators", "CreateArray2D", _, args -> Some("ofRows", args)
    | "Microsoft.FSharp.Core.Operators.OperatorIntrinsics", meth, _, args ->
        match meth with
        | "GetArraySlice2D" -> Some("getSlice", args)
        | "GetArraySlice2DFixed1" -> Some("getSliceFixed1", args)
        | "GetArraySlice2DFixed2" -> Some("getSliceFixed2", args)
        | "SetArraySlice2D" -> Some("setSlice", args)
        | "SetArraySlice2DFixed1" -> Some("setSliceFixed1", args)
        | "SetArraySlice2DFixed2" -> Some("setSliceFixed2", args)
        | _ -> None
    | Types.array, meth, Some(ExprType(MultiArray(_, 2)) as ar), args ->
        match meth with
        | "get_Length" -> Some("length", [ ar ])
        | "get_Rank" -> Some("rank", [ ar ])
        | "Clone" -> Some("copy", [ ar ])
        | "GetLength"
        | "GetLowerBound"
        | "GetUpperBound" -> Some(Naming.lowerFirst meth, ar :: args)
        | _ -> None
    | _ -> None

let makeDeclaredType assemblyName genArgs fullName =
    let entRef: EntityRef =
        {
            FullName = fullName
            Path = CoreAssemblyName assemblyName
        }

    DeclaredType(entRef, genArgs)

let makeRuntimeType genArgs fullName =
    makeDeclaredType "System.Runtime" genArgs fullName

let makeFSharpCoreType genArgs fullName =
    makeDeclaredType "FSharp.Core" genArgs fullName

let makeStringTemplate
    tag
    (str: string)
    (holes:
        {|
            Index: int
            Length: int
        |} array)
    values
    =
    let mutable prevIndex = 0

    let parts =
        [
            for i = 0 to holes.Length - 1 do
                let m = holes[i]
                let strPart = str.Substring(prevIndex, m.Index - prevIndex)
                prevIndex <- m.Index + m.Length
                strPart
            str.Substring(prevIndex)
        ]

    StringTemplate(tag, parts, values)


// A float32 is a double at runtime, and only its type tells that %g without digits prints the shortest float32 digits
let isShortestSingleFormat (fmtSpec: string) (typ: Type) =
    match typ with
    | Number(Float32, _) -> Regex.IsMatch(fmtSpec, @"\.0+[gG]$")
    | _ -> false

let makeSingleFormatSpecs (indexes: int list) =
    Value(NewArray(ArrayValues(List.map makeIntConst indexes), Any, MutableArray), None)

// Parses an F# interpolated string format, finds every %P(...) hole (optionally preceded by a
// printf format specifier), and builds a StringTemplate from the literal parts and the
// supplied value expressions.
//
// A hole takes one of these shapes:
//   - `%P()`            → no format; the value is used as-is.
//   - `%<spec>%P()`     → a printf-style format spec (e.g. `%0.2f`); handled by `handleFormatSpec`.
//   - `%P(<spec>)`      → a .NET format spec (e.g. `X4` from `$"{x:X4}"`).
//   - `%<align>P(...)`  → an alignment width (e.g. `%6P()` from `$"{x,6}"`, `%-6P(X4)` from
//                         `$"{x,-6:X4}"`).
// Alignment and/or .NET format holes are always wrapped in a `String.format("{0,align:spec}", value)`
// call (parts omitted when absent), which every target implements.
//
// For each printf hole the caller supplies `handleFormatSpec`:
//   - Some fmtSpec → wraps the value (the callback receives the spec, e.g. "%0.2f").
//   - None         → aborts the whole template (None is returned for the string).
let private makeStringTemplateFromWith
    (com: ICompiler)
    (simpleFormats: string array)
    (handleFormatSpec: string -> Expr -> Expr option)
    (values: Expr list)
    =
    function
    | StringConst str ->
        // In the case of interpolated strings, the F# compiler doesn't resolve escaped %
        // (though it does resolve double braces {{ }})
        let str = str.Replace("%%", "%")

        let matches =
            Regex.Matches(str, @"((?<!%)%(?:[0+\- ]*)(?:\d+)?(?:\.\d+)?\w)?%([0+\- ]*\d*)P\(([^)]*)\)")
            |> Seq.cast<Match>

        (Some([], values), matches)
        ||> Seq.fold (fun acc m ->
            match acc with
            | None -> None
            | Some(_, []) -> None // fewer values than matches
            | Some(mapped, value :: restValues) ->
                let alignment = m.Groups[2].Value
                let dotnetFormat = m.Groups[3].Value

                let resolved =
                    if alignment <> "" || dotnetFormat <> "" then
                        // Alignment (`$"{x,6}"`) and/or .NET format spec (`$"{x:X4}"`).
                        // Wrap value in: String.format("{0[,<align>][:<spec>]}", value)
                        let alignPart =
                            if alignment <> "" then
                                "," + alignment
                            else
                                ""

                        let fmtPart =
                            if dotnetFormat <> "" then
                                ":" + dotnetFormat
                            else
                                ""

                        let fmtStr = Value(StringConstant("{0" + alignPart + fmtPart + "}"), None)
                        Helper.LibCall(com, "String", "format", String, [ fmtStr; value ]) |> Some
                    elif m.Groups[1].Success && not (Array.contains m.Groups[1].Value simpleFormats) then
                        handleFormatSpec m.Groups[1].Value value
                    else
                        Some value

                resolved |> Option.map (fun v -> v :: mapped, restValues)
        )
        |> Option.map (fun (mapped, _) ->
            let holes =
                matches
                |> Seq.map (fun m ->
                    {|
                        Index = m.Index
                        Length = m.Length
                    |}
                )
                |> Seq.toArray

            let mappedValues = List.rev mapped
            makeStringTemplate None str holes mappedValues
        )
    | _ -> None

/// Try to build a StringTemplate from an F# interpolated string.
/// Returns None if any hole carries a printf format specifier that is not in simpleFormats,
/// because those require runtime formatting that can't be inlined into a plain template.
/// Holes carrying a .NET format spec (e.g. `%P(X4)`) are always inlined as a String.format call.
let makeStringTemplateFrom com simpleFormats values strExpr =
    // Abort (return None) for any non-simple printf format spec.
    makeStringTemplateFromWith com simpleFormats (fun _ _ -> None) values strExpr

/// Like makeStringTemplateFrom but always succeeds for string literals.
/// Values with format specifiers not in simpleFormats are individually wrapped in a
/// String.interpolate call so they evaluate to strings.
/// Used for JSX templates, where every hole must produce a value (formatted or not).
let makeStringTemplateFromAllowingFormat (com: ICompiler) simpleFormats (values: Expr list) strExpr =
    makeStringTemplateFromWith
        com
        simpleFormats
        (fun fmtSpec value ->
            // Wrap value in: String.interpolate("%fmtspec%P()", [| value |])
            let fmtStr = Value(StringConstant(fmtSpec + "%P()"), None)
            let valArr = Value(NewArray(ArrayValues [ value ], Any, MutableArray), None)

            let singles =
                match value with
                | TypeCast(value, Any)
                | value when isShortestSingleFormat fmtSpec value.Type -> [ makeSingleFormatSpecs [ 0 ] ]
                | _ -> []

            Helper.LibCall(com, "String", "interpolate", String, [ fmtStr; valArr ] @ singles)
            |> Some
        )
        values
        strExpr

let isNeverNullStringWith (isNeverNull: Expr -> bool) (expr: Expr) =
    let rec check targets expr =
        match expr with
        | Value((StringConstant _ | CharConstant _ | StringTemplate(None, _, _)), _) -> true
        | TypeCast(expr, _) -> check targets expr
        | Let(_, _, body) -> check targets body
        | Sequential exprs -> List.tryLast exprs |> Option.exists (check targets)
        | IfThenElse(_, thenExpr, elseExpr, _) -> check targets thenExpr && check targets elseExpr
        | DecisionTree(expr, targets) -> check targets expr
        | DecisionTreeSuccess(index, _, _) -> List.tryItem index targets |> Option.exists (snd >> check [])
        | expr -> isNeverNull expr

    check [] expr

let isNeverNullString (expr: Expr) =
    isNeverNullStringWith (fun _ -> false) expr

// The flag of a hole is true when the hole was a string template before it was formatted
let formatStringTemplateWith
    (isNeverNullString: Expr -> bool)
    (isFormattedByTemplate: Expr -> bool)
    (toString: SourceLocation option -> Expr -> Expr)
    r
    (parts: string list)
    (holes: (Expr * bool) list)
    =
    let isString (value: Expr, isTemplate) =
        isTemplate || (value.Type = String && isNeverNullString value)

    match parts, holes with
    | [ ""; "" ], [ value, _ as hole ] ->
        if isString hole then
            value
        else
            toString r value
    | _ ->
        let values =
            holes
            |> List.map (fun (value, _ as hole) ->
                if isString hole || isFormattedByTemplate value then
                    value
                else
                    toString None value
            )

        Value(StringTemplate(None, parts, values), r)

let rec namesof com ctx acc e =
    match acc, e with
    | acc, Get(e, ExprGet(StringConst prop), _, _) -> namesof com ctx (prop :: acc) e
    | acc, Get(e, FieldGet i, _, _) -> namesof com ctx (i.Name :: acc) e
    | [], IdentExpr ident -> ident.DisplayName :: acc |> Some
    | [], NestedLambda(args, Call(IdentExpr ident, info, _, _), c) ->
        if
            List.sameLength args info.Args
            && List.zip args info.Args
               |> List.forall (fun (a1, a2) ->
                   match a2 with
                   | IdentExpr id2 -> a1.Name = id2.Name
                   | _ -> false
               )
        then
            ident.DisplayName :: acc |> Some
        else
            None
    | [], Value(TypeInfo(t, _), r) -> (getTypeName com ctx r t) :: acc |> Some
    | [], _ -> None
    | acc, _ -> Some acc

let curriedApply r t applied args = CurriedApply(applied, args, t, r)

/// Builds Option/ValueOption replacements that apply a function argument directly as AST
/// (not via a lib call), so a lambda literal beta-reduces away instead of allocating a closure.
module Options =
    let innerType t =
        match t with
        | Option(genArg, _) -> genArg
        | t -> t

    /// Binds `value` to a fresh ident evaluated eagerly, once, before `body` (which may
    /// reference it only conditionally) - required if `value` can be side-effecting.
    let bindOnce (com: ICompiler) ctx name (value: Expr) (body: Expr -> Expr) =
        let ident = makeUniqueIdent com ctx value.Type name
        Let(ident, value, body (IdentExpr ident))

    /// `let o = opt in if o is Some then someExpr(o, value(o)) else noneExpr`, binding `opt`
    /// once (it's used by both the test and the unwrap, and may be side-effecting).
    let matchOption (com: ICompiler) ctx r (opt: Expr) (someExpr: Expr -> Expr -> Expr) (noneExpr: Expr) =
        bindOnce
            com
            ctx
            "option"
            opt
            (fun optExpr ->
                let unwrapped = Get(optExpr, OptionValue, innerType opt.Type, r)
                IfThenElse(Test(optExpr, OptionTest true, r), someExpr optExpr unwrapped, noneExpr, r)
            )

    /// `Option.iter`/`ValueOption.iter`.
    let iterate (com: ICompiler) ctx r (t: Type) (action: Expr) (opt: Expr) =
        bindOnce
            com
            ctx
            "action"
            action
            (fun actionExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun _ unwrapped -> curriedApply r t actionExpr [ unwrapped ])
                    (Value(UnitConstant, None))
            )

    /// `Option.map`/`ValueOption.map`.
    let map (com: ICompiler) ctx r (t: Type) isStruct (mapping: Expr) (opt: Expr) =
        let retType = innerType t

        bindOnce
            com
            ctx
            "mapping"
            mapping
            (fun mappingExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun _ unwrapped ->
                        NewOption(curriedApply r retType mappingExpr [ unwrapped ] |> Some, retType, isStruct)
                        |> makeValue r
                    )
                    (NewOption(None, retType, isStruct) |> makeValue r)
            )

    /// `Option.map2`/`ValueOption.map2`.
    let map2 (com: ICompiler) ctx r (t: Type) isStruct (mapping: Expr) (opt1: Expr) (opt2: Expr) =
        let retType = innerType t

        bindOnce
            com
            ctx
            "mapping"
            mapping
            (fun mappingExpr ->
                let opt1Ident = makeUniqueIdent com ctx opt1.Type "option1"
                let opt2Ident = makeUniqueIdent com ctx opt2.Type "option2"
                let opt1Expr = IdentExpr opt1Ident
                let opt2Expr = IdentExpr opt2Ident
                let unwrapped1 = Get(opt1Expr, OptionValue, innerType opt1.Type, r)
                let unwrapped2 = Get(opt2Expr, OptionValue, innerType opt2.Type, r)
                let noneExpr = NewOption(None, retType, isStruct) |> makeValue r

                let someExpr =
                    NewOption(curriedApply r retType mappingExpr [ unwrapped1; unwrapped2 ] |> Some, retType, isStruct)
                    |> makeValue r

                let inner = IfThenElse(Test(opt2Expr, OptionTest true, r), someExpr, noneExpr, r)
                let outer = IfThenElse(Test(opt1Expr, OptionTest true, r), inner, noneExpr, r)
                Let(opt1Ident, opt1, Let(opt2Ident, opt2, outer))
            )

    /// `Option.map3`/`ValueOption.map3`.
    let map3 (com: ICompiler) ctx r (t: Type) isStruct (mapping: Expr) (opt1: Expr) (opt2: Expr) (opt3: Expr) =
        let retType = innerType t

        bindOnce
            com
            ctx
            "mapping"
            mapping
            (fun mappingExpr ->
                let opt1Ident = makeUniqueIdent com ctx opt1.Type "option1"
                let opt2Ident = makeUniqueIdent com ctx opt2.Type "option2"
                let opt3Ident = makeUniqueIdent com ctx opt3.Type "option3"
                let opt1Expr = IdentExpr opt1Ident
                let opt2Expr = IdentExpr opt2Ident
                let opt3Expr = IdentExpr opt3Ident
                let unwrapped1 = Get(opt1Expr, OptionValue, innerType opt1.Type, r)
                let unwrapped2 = Get(opt2Expr, OptionValue, innerType opt2.Type, r)
                let unwrapped3 = Get(opt3Expr, OptionValue, innerType opt3.Type, r)
                let noneExpr = NewOption(None, retType, isStruct) |> makeValue r

                let someExpr =
                    NewOption(
                        curriedApply r retType mappingExpr [ unwrapped1; unwrapped2; unwrapped3 ]
                        |> Some,
                        retType,
                        isStruct
                    )
                    |> makeValue r

                let inner2 = IfThenElse(Test(opt3Expr, OptionTest true, r), someExpr, noneExpr, r)
                let inner1 = IfThenElse(Test(opt2Expr, OptionTest true, r), inner2, noneExpr, r)
                let outer = IfThenElse(Test(opt1Expr, OptionTest true, r), inner1, noneExpr, r)
                Let(opt1Ident, opt1, Let(opt2Ident, opt2, Let(opt3Ident, opt3, outer)))
            )

    /// `Option.bind`/`ValueOption.bind`.
    let bind (com: ICompiler) ctx r (t: Type) isStruct (binder: Expr) (opt: Expr) =
        let retType = innerType t

        bindOnce
            com
            ctx
            "binder"
            binder
            (fun binderExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun _ unwrapped -> curriedApply r t binderExpr [ unwrapped ])
                    (NewOption(None, retType, isStruct) |> makeValue r)
            )

    /// `Option.filter`/`ValueOption.filter`.
    let filter (com: ICompiler) ctx r isStruct (predicate: Expr) (opt: Expr) =
        let valueType = innerType opt.Type
        let noneExpr = NewOption(None, valueType, isStruct) |> makeValue r

        bindOnce
            com
            ctx
            "predicate"
            predicate
            (fun predicateExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun optExpr unwrapped ->
                        IfThenElse(curriedApply r Boolean predicateExpr [ unwrapped ], optExpr, noneExpr, r)
                    )
                    noneExpr
            )

    /// `Option.defaultWith`/`ValueOption.defaultWith`.
    let defaultWith (com: ICompiler) ctx r (t: Type) (defThunk: Expr) (opt: Expr) =
        bindOnce
            com
            ctx
            "defThunk"
            defThunk
            (fun defThunkExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun _ unwrapped -> unwrapped)
                    (curriedApply r t defThunkExpr [ Value(UnitConstant, None) ])
            )

    /// `Option.orElseWith`/`ValueOption.orElseWith`.
    let orElseWith (com: ICompiler) ctx r (t: Type) (ifNoneThunk: Expr) (opt: Expr) =
        bindOnce
            com
            ctx
            "ifNoneThunk"
            ifNoneThunk
            (fun ifNoneThunkExpr ->
                matchOption
                    com
                    ctx
                    r
                    opt
                    (fun optExpr _ -> optExpr)
                    (curriedApply r t ifNoneThunkExpr [ Value(UnitConstant, None) ])
            )

/// `x |> f` evaluates `x` before `f`
let pipeRight (com: ICompiler) ctx r t (args: Expr list) f =
    let rec tryTakeLambdaArgs idents count =
        function
        | body when count = 0 -> Some(List.rev idents, body)
        | Lambda(ident, body, _) -> tryTakeLambdaArgs (ident :: idents) (count - 1) body
        | _ -> None

    let isDecimalLiteral =
        function
        | Call(Import({
                          Selector = "fromParts"
                          Kind = LibraryImport _
                      },
                      _,
                      _),
               info,
               Number(Decimal, _),
               _) ->
            info.Args
            |> List.forall (
                function
                | Value((NumberConstant _ | BoolConstant _), _) -> true
                | _ -> false
            )
        | _ -> false

    let canDependOnOrder e =
        canHaveSideEffects com e && not (isDecimalLiteral e)

    let canFunctionDependOnOrder =
        match f with
        | NestedRevLets(bindings, Lambda _) -> List.exists (snd >> canDependOnOrder) bindings
        | f -> canHaveSideEffects com f

    if canFunctionDependOnOrder && List.exists canDependOnOrder args then
        let idents, body =
            match f with
            // `x |> f a` usually comes as `let y = a in fun x -> ...`
            | NestedRevLets(bindings, lambda) ->
                tryTakeLambdaArgs [] args.Length lambda
                |> Option.map (fun (idents, body) ->
                    idents, List.fold (fun body (i, v) -> Let(i, v, body)) body bindings
                )
            | _ -> None
            |> Option.defaultWith (fun () ->
                let idents = args |> List.map (fun arg -> makeUniqueIdent com ctx arg.Type "arg")
                idents, curriedApply r t f (List.map IdentExpr idents)
            )

        (idents, args, body)
        |||> List.foldBack2 (fun ident arg body -> Let({ ident with IsCompilerGenerated = true }, arg, body))
    else
        curriedApply r t f args

let private composeWith evaluateSecondFirst (com: ICompiler) ctx r t (f1: Expr) (f2: Expr) =
    let argType, retType =
        match t with
        | LambdaType(argType, retType) -> argType, retType
        | _ -> Any, Any

    let interType =
        match f1.Type with
        | LambdaType(_, interType) -> interType
        | _ -> Any

    let arg = makeUniqueIdent com ctx argType "arg"
    // Eagerly evaluate and capture the value of the functions, see #2851
    // If possible, the bindings will be optimized away in FableTransforms
    let capturedFun1Var = makeUniqueIdent com ctx f1.Type "f1"
    let capturedFun2Var = makeUniqueIdent com ctx f2.Type "f2"

    let argExpr =
        match argType with
        // Erase unit references, because the arg may be erased
        | Unit -> Value(UnitConstant, None)
        | _ -> IdentExpr arg

    let body =
        [ argExpr ]
        |> curriedApply None interType (IdentExpr capturedFun1Var)
        |> List.singleton
        |> curriedApply r retType (IdentExpr capturedFun2Var)

    let lambda = Lambda(arg, body, None)

    if evaluateSecondFirst then
        Let(capturedFun2Var, f2, Let(capturedFun1Var, f1, lambda))
    else
        Let(capturedFun1Var, f1, Let(capturedFun2Var, f2, lambda))

let compose com ctx r t f1 f2 = composeWith false com ctx r t f1 f2

/// `f2 << f1` evaluates `f2` before `f1`
let composeLeft com ctx r t f2 f1 = composeWith true com ctx r t f1 f2

let private bindEffects (com: Compiler) bindings (e: Expr) =
    // See `emitRawString`
    let isRawString =
        function
        | Emit({
                   Macro = macro
                   CallInfo = { Args = [] }
               },
               String,
               _) -> macro.StartsWith("\"", StringComparison.Ordinal)
        | _ -> false

    if canHaveSideEffects com e && not (isRawString e) then
        let ident = makeTypedIdent e.Type $"partial%d{com.IncrementCounter()}"
        IdentExpr ident, (ident, e) :: bindings
    else
        e, bindings

let partialApplyAtRuntime (com: Compiler) t arity (expr: Expr) (partialArgs: Expr list) =
    match com.Options.Language with
    | JavaScript
    | TypeScript
    | Dart
    | Python ->
        match uncurryLambdaType (arity + List.length partialArgs) [] expr.Type with
        | ([] | [ _ ]), _ -> expr
        | argTypes, returnType ->
            let curriedType = makeLambdaType argTypes returnType

            let curried =
                match com.Options.Language with
                | Python ->
                    Helper.LibCall(com, "Curry", "curry", curriedType, [ makeNativeIntConst argTypes.Length; expr ])
                | _ -> Helper.LibCall(com, "Util", $"curry%d{argTypes.Length}", curriedType, [ expr ])

            match partialArgs with
            | [] -> curried
            | partialArgs -> curriedApply None t curried partialArgs
    | _ ->
        // Check if argTypes.Length < arity?
        let makeArgIdent i typ = makeTypedIdent typ $"a%d{i}" // $"a{com.IncrementCounter()}$"
        let argTypes, returnType = uncurryLambdaType arity [] t
        let argIdents = argTypes |> List.mapi makeArgIdent
        let args = argIdents |> List.map Fable.IdentExpr


        let expr, bindings = bindEffects com [] expr

        let partialArgs, bindings =
            (bindings, partialArgs) ||> List.mapFold (bindEffects com)

        let body = Helper.Application(expr, returnType, partialArgs @ args)

        (makeLambda argIdents body, bindings)
        ||> List.fold (fun body (ident, value) -> Let(ident, value, body))

let curryExprAtRuntime (com: Compiler) arity (expr: Expr) =
    if arity = 1 then
        expr
    else
        match expr with
        | Value(Null _, _) -> expr
        | Value(NewOption(value, t, isStruct), r) ->
            match value with
            | None -> expr
            | Some v ->
                let curried = partialApplyAtRuntime com t arity v []
                Value(NewOption(Some curried, t, isStruct), r)
        | ExprType(Option(t, isStruct)) ->
            let uncurriedType =
                let argTypes, returnType = uncurryLambdaType arity [] t
                DelegateType(argTypes, returnType)

            let f = makeTypedIdent uncurriedType "f"
            let fe = makeTypedIdent t "f" |> IdentExpr
            let curried = partialApplyAtRuntime com t arity fe []
            let fn = Delegate([ f ], curried, None, Tags.empty)
            // TODO: This may be different per language
            Helper.LibCall(com, "Option", "map", Option(curried.Type, isStruct), [ fn; expr ])
        | _ -> partialApplyAtRuntime com expr.Type arity expr []

let uncurryExprAtRuntime (com: Compiler) arity (expr: Expr) =
    let uncurry (expr: Expr) =
        // Check if argTypes.Length < arity?
        let argTypes, returnType = uncurryLambdaType arity [] expr.Type

        match com.Options.Language with
        | JavaScript
        | TypeScript
        | Dart
        | Python ->
            let uncurriedType = DelegateType(argTypes, returnType)

            match com.Options.Language with
            | Python -> Helper.LibCall(com, "Curry", "uncurry", uncurriedType, [ makeNativeIntConst arity; expr ])
            | _ -> Helper.LibCall(com, "Util", $"uncurry%d{arity}", uncurriedType, [ expr ])
        | _ ->
            // let makeArgIdent typ = makeTypedIdent typ $"a{com.IncrementCounter()}$"
            // let argIdents = argTypes |> List.map makeArgIdent
            // let expr, argIdents2 =
            //     match expr with
            //     | Extended(Curry(expr, arity2),_) when arity2 >= arity ->
            //         if arity2 = arity
            //         then expr, []
            //         else
            //             let argTypes2, _returnType = uncurryLambdaType arity2 [] expr.Type
            //             expr, argTypes2 |> List.skip arity |> List.map makeArgIdent
            //     | _ -> expr, []
            // let args = (argIdents1 @ argIdents2) |> List.map IdentExpr
            // let body = curriedApply None returnType expr args
            // let body = makeLambda argIdents2 body
            // Delegate(argIdents1, body, None, Tags.empty)
            let argTypes, returnType =
                match expr.Type with
                | Fable.LambdaType(argType, returnType) -> uncurryLambdaType arity [] expr.Type
                | Fable.DelegateType(argTypes, returnType) -> argTypes, returnType
                | _ -> [], expr.Type

            let makeArgIdent i typ = makeTypedIdent typ $"b%d{i}" // $"a{com.IncrementCounter()}$"
            let argIdents = argTypes |> List.mapi makeArgIdent
            let args = argIdents |> List.map Fable.IdentExpr

            let expr, bindings =
                let rec bindCallee bindings =
                    function
                    | Let(ident, value, body) -> bindCallee ((ident, value) :: bindings) body
                    | CurriedApply(callee, args, t, r) ->
                        let callee, bindings = bindCallee bindings callee
                        let args, bindings = (bindings, args) ||> List.mapFold (bindEffects com)
                        CurriedApply(callee, args, t, r), bindings
                    | Extended(Curry(callee, arity), r) ->
                        let callee, bindings = bindCallee bindings callee
                        Extended(Curry(callee, arity), r), bindings
                    | e -> bindEffects com bindings e

                bindCallee [] expr

            let body = curriedApply None returnType expr args

            (Fable.Delegate(argIdents, body, None, Fable.Tags.empty), bindings)
            ||> List.fold (fun body (ident, value) -> Let(ident, value, body))

    match expr with
    | Value(Null _, _) -> expr
    | Value(NewOption(value, t, isStruct), r) ->
        let t = Fable.DelegateType(uncurryLambdaType arity [] t)

        match value with
        | None -> Value(NewOption(None, t, isStruct), r)
        | Some v -> Value(NewOption(Some(uncurry v), t, isStruct), r)
    | ExprType(Option(t, isStruct)) ->
        let f = makeTypedIdent t "f"
        let uncurried = uncurry (IdentExpr f)
        let fn = Delegate([ f ], uncurried, None, Tags.empty)
        // TODO: This may be different per language
        Helper.LibCall(com, "Option", "map", Option(uncurried.Type, isStruct), [ fn; expr ])
    | expr -> uncurry expr

[<return: Struct>]
let (|Namesof|_|) com ctx e =
    match namesof com ctx [] e with
    | Some x -> ValueSome x
    | None -> ValueNone

[<return: Struct>]
let (|Nameof|_|) com ctx e =
    match namesof com ctx [] e |> Option.bind List.tryLast with
    | Some x -> ValueSome x
    | None -> ValueNone

[<return: Struct>]
let (|ReplaceName|_|) (namesAndReplacements: (string * string) list) name =
    namesAndReplacements
    |> List.tryPick (fun (name2, replacement) ->
        if name2 = name then
            Some replacement
        else
            None
    )
    |> function
        | Some x -> ValueSome x
        | None -> ValueNone

let (|OrDefault|) (def: 'T) =
    function
    | Some v -> v
    | None -> def

[<return: Struct>]
let (|IsByRefType|_|) (com: Compiler) =
    function
    | DeclaredType(entRef, genArgs) ->
        let ent = com.GetEntity(entRef)

        match ent.IsByRef, genArgs with
        | true, (genArg :: _) -> ValueSome genArg
        | _ -> ValueNone
    | _ -> ValueNone

/// F# types the locals it generates for copy-and-update expressions (`inputRecord`, `copyOfStruct`)
/// as byrefs, but Fable binds the struct value itself to them.
let getIdentValueType (com: Compiler) (ident: Ident) (typ: Type) =
    if ident.IsCompilerGenerated then
        match typ with
        | IsByRefType com innerType -> innerType
        | typ -> typ
    else
        typ

[<return: Struct>]
let (|IsInRefType|_|) (com: Compiler) =
    function
    | DeclaredType(entRef, genArgs) ->
        let ent = com.GetEntity(entRef)

        match ent.IsByRef, genArgs with
        | true, [ genArg; DeclaredType(byRefKind, _) ] when byRefKind.FullName = Types.byrefKindIn -> ValueSome genArg
        | _ -> ValueNone
    | _ -> ValueNone

[<return: Struct>]
let (|IsReferenceType|_|) (com: Compiler) (t: Type) =
    match t with
    | Measure _
    | MetaType
    | Unit
    | Boolean
    | Char
    | Number _ -> ValueNone

    | Any
    | Regex
    | String
    | LambdaType _
    | DelegateType _ -> ValueSome t

    | Array _
    | MultiArray _
    | List _ -> ValueSome t

    | Nullable(_, isStruct)
    | Option(_, isStruct)
    | Tuple(_, isStruct)
    | AnonymousRecordType(_, _, isStruct) ->
        if isStruct then
            ValueNone
        else
            ValueSome t

    | GenericParam(_name, _isMeasure, constraints) ->
        let isNullable = constraints |> List.contains Fable.Constraint.IsNullable
        let isReferenceType = constraints |> List.contains Fable.Constraint.IsReferenceType

        if isNullable || isReferenceType then
            ValueSome t
        else
            ValueNone

    | DeclaredType(entRef, _) ->
        let ent = com.GetEntity(entRef)

        if ent.IsValueType then
            ValueNone
        else
            ValueSome t

[<return: Struct>]
let rec (|HasReferenceEquality|_|) (com: Compiler) (t: Type) =
    match t with
    | Measure _
    | MetaType
    | Unit
    | Boolean
    | Char
    | Number _ -> ValueNone

    | Any
    | Regex
    | String
    | LambdaType _
    | DelegateType _ -> ValueSome t

    | Array _
    | MultiArray _
    | List _ -> ValueNone

    | Nullable(genArg, isStruct) ->
        if isStruct then
            ValueNone
        else
            (|HasReferenceEquality|_|) com genArg

    | Option _
    | Tuple _
    | AnonymousRecordType _ -> ValueNone

    | GenericParam(_name, _isMeasure, constraints) ->
        let isNullable = constraints |> List.contains Fable.Constraint.IsNullable
        let isReferenceType = constraints |> List.contains Fable.Constraint.IsReferenceType

        if isNullable || isReferenceType then
            ValueSome t
        else
            ValueNone

    | DeclaredType(entRef, _) ->
        let ent = com.GetEntity(entRef)

        if ent |> FSharp2Fable.Util.hasStructuralEquality then
            ValueNone
        else
            ValueSome t

[<return: Struct>]
let (|ListLiteral|_|) expr =
    let rec untail t acc =
        function
        | Value(NewList(None, _), _) -> Some(List.rev acc, t)
        | Value(NewList(Some(head, tail), _), _) -> untail t (head :: acc) tail
        | _ -> None

    match expr with
    | NewList(None, t) -> ValueSome([], t)
    | NewList(Some(head, tail), t) ->
        match untail t [ head ] tail with
        | Some x -> ValueSome x
        | None -> ValueNone
    | _ -> ValueNone

[<return: Struct>]
let (|ArrayOrListLiteral|_|) =
    function
    | MaybeCasted(Value((NewArray(ArrayValues vals, t, _) | ListLiteral(vals, t)), _)) -> ValueSome(vals, t)
    | _ -> ValueNone

/// `CultureInfo.InvariantCulture`, which every target replaces with an empty object literal (see
/// `globalization`). Matching it keeps "culture is ignored" warnings quiet when the culture asked
/// for is the one Fable uses anyway.
[<return: Struct>]
let (|InvariantCulture|_|) =
    function
    | MaybeCasted(ObjectExpr([], DeclaredType(entRef, _), None)) when entRef.FullName = Types.cultureInfo -> ValueSome()
    | _ -> ValueNone

[<return: Struct>]
let (|IsEntity|_|) fullName =
    function
    | DeclaredType(entRef, genArgs) ->
        if entRef.FullName = fullName then
            ValueSome(entRef, genArgs)
        else
            ValueNone
    | _ -> ValueNone

let (|IDictionary|IEqualityComparer|Other|) =
    function
    | MaybeNullable(DeclaredType(entRef, _))
    | DeclaredType(entRef, _) ->
        match entRef.FullName with
        | Types.idictionary -> IDictionary
        | Types.iequalityComparerGeneric -> IEqualityComparer
        | _ -> Other
    | _ -> Other

let (|IEnumerable|IEqualityComparer|Other|) =
    function
    | MaybeNullable(DeclaredType(entRef, _))
    | DeclaredType(entRef, _) ->
        match entRef.FullName with
        | Types.ienumerableGeneric -> IEnumerable
        | Types.iequalityComparerGeneric -> IEqualityComparer
        | _ -> Other
    | _ -> Other

let (|Enumerator|Other|) =
    function
    | "System.CharEnumerator"
    | "System.Collections.Generic.List`1.Enumerator"
    | "System.Collections.Generic.HashSet`1.Enumerator"
    | "System.Collections.Generic.Dictionary`2.Enumerator"
    | "System.Collections.Generic.Dictionary`2.KeyCollection.Enumerator"
    | "System.Collections.Generic.Dictionary`2.ValueCollection.Enumerator" -> Enumerator
    | _ -> Other

[<return: Struct>]
let (|IsEnumerator|_|) =
    function
    | MaybeNullable(DeclaredType(entRef, genArgs))
    | DeclaredType(entRef, genArgs) ->
        match entRef.FullName with
        | Enumerator -> ValueSome(entRef, genArgs)
        | _ -> ValueNone
    | _ -> ValueNone

[<return: Struct>]
let (|IsNewAnonymousRecord|_|) =
    function
    // The F# compiler may create some bindings of expression arguments to fix https://github.com/dotnet/fsharp/issues/6487
    | NestedRevLets(bindings, Value(NewAnonymousRecord(exprs, fieldNames, genArgs, isStruct), r)) ->
        ValueSome(List.rev bindings, exprs, fieldNames, genArgs, isStruct, r)
    | Value(NewAnonymousRecord(exprs, fieldNames, genArgs, isStruct), r) ->
        ValueSome([], exprs, fieldNames, genArgs, isStruct, r)
    | _ -> ValueNone

let (|ListSingleton|) x = [ x ]

let tryFindInScope (ctx: Context) identName =
    let rec findInScopeInner scope identName =
        match scope with
        | [] -> None
        | (_, ident2: Ident, expr) :: prevScope ->
            if identName = ident2.Name then
                match expr with
                | Some(MaybeCasted(IdentExpr ident)) -> findInScopeInner prevScope ident.Name
                | expr -> expr
                |> Option.map (fun e ->
                    if not (isNull ctx.CapturedBindings) then
                        ctx.CapturedBindings.Add(identName) |> ignore

                    e
                )
            else
                findInScopeInner prevScope identName

    findInScopeInner ctx.Scope identName

let (|MaybeInScope|) (ctx: Context) e =
    match e with
    | MaybeCasted(IdentExpr ident) when not ident.IsMutable ->
        match tryFindInScope ctx ident.Name with
        | Some(MaybeCasted e) -> e
        | None -> e
    | e -> e

[<return: Struct>]
let rec (|MaybeInScopeStringConst|_|) ctx =
    function
    | MaybeInScope ctx expr ->
        match expr with
        | StringConst s -> ValueSome s
        | Operation(Binary(BinaryPlus, (MaybeInScopeStringConst ctx s1), (MaybeInScopeStringConst ctx s2)), _, _, _) ->
            ValueSome(s1 + s2)
        | Value(StringTemplate(None, start :: parts, values), _) ->
            (Some [], values)
            ||> List.fold (fun acc value ->
                match acc, value with
                | None, _ -> None
                | Some acc, MaybeInScopeStringConst ctx value -> Some(value :: acc)
                | _ -> None
            )
            |> Option.map (fun values ->
                let valuesAndParts = List.zip (List.rev values) parts

                (start, valuesAndParts) ||> List.fold (fun acc (v, p) -> acc + v + p)
            )
            |> function
                | Some x -> ValueSome x
                | None -> ValueNone
        | _ -> ValueNone

let rec (|RequireStringConst|) com (ctx: Context) r e =
    match e with
    | MaybeInScopeStringConst ctx s -> s
    | _ ->
        addError com ctx.InlinePath r "Expecting string literal"
        ""

let rec (|RequireStringConstOrTemplate|) com (ctx: Context) r e =
    match e with
    | MaybeInScopeStringConst ctx s -> [ s ], []
    // If any of the interpolated values can have side effects, beta binding reduction won't work
    // so we don't check interpolation in scope
    | Value(StringTemplate(None, parts, values), _) -> parts, values
    | _ ->
        addError com ctx.InlinePath r "Expecting string literal"
        [ "" ], []

[<return: Struct>]
let (|CustomOp|_|) (com: ICompiler) (ctx: Context) r t opName (argExprs: Expr list) sourceTypes =
    let argTypes = argExprs |> List.map (fun a -> a.Type)

    match FSharp2Fable.TypeHelpers.tryFindWitness ctx argTypes false opName with
    | Some w ->
        let callInfo = makeCallInfo None argExprs w.ArgTypes
        makeCall r t callInfo w.Expr |> ValueSome
    | None ->
        sourceTypes
        |> List.tryPick (
            function
            | DeclaredType(ent, _) ->
                let ent = com.GetEntity(ent)

                FSharp2Fable.TypeHelpers.tryFindMember ent ctx.GenericArgs opName false argTypes
                |> Option.orElseWith (fun () ->
                    if FSharp2Fable.TypeHelpers.resolvesStaticInterfaceCalls com.Options.Language then
                        FSharp2Fable.TypeHelpers.tryFindStaticInterfaceImplName
                            ent
                            (fun _ slotName -> slotName = opName)
                        |> Option.bind (fun implName ->
                            FSharp2Fable.TypeHelpers.tryFindMember ent ctx.GenericArgs implName false argTypes
                        )
                    else
                        None
                )
            | _ -> None
        )
        |> Option.map (FSharp2Fable.Util.makeCallFrom com ctx r t [] None argExprs)
        |> function
            | Some x -> ValueSome x
            | None -> ValueNone

module RegexOption =
    [<Literal>]
    let IgnoreCase = 1

    [<Literal>]
    let Multiline = 2

    [<Literal>]
    let ExplicitCapture = 4

    [<Literal>]
    let Compiled = 8

    [<Literal>]
    let Singleline = 16

    [<Literal>]
    let IgnorePatternWhitespace = 32

    [<Literal>]
    let RightToLeft = 64

    [<Literal>]
    let ECMAScript = 256

    [<Literal>]
    let CultureInvariant = 512

    [<Literal>]
    let NonBacktracking = 1024

    let names =
        [
            IgnoreCase, "IgnoreCase"
            Multiline, "Multiline"
            ExplicitCapture, "ExplicitCapture"
            Compiled, "Compiled"
            Singleline, "Singleline"
            IgnorePatternWhitespace, "IgnorePatternWhitespace"
            RightToLeft, "RightToLeft"
            ECMAScript, "ECMAScript"
            CultureInvariant, "CultureInvariant"
            NonBacktracking, "NonBacktracking"
        ]

[<return: Struct>]
let (|RegexFlags|_|) e =
    let rec getFlags =
        function
        | NumberConst(NumberValue.Int32 value, _) ->
            match value with
            | RegexOption.IgnoreCase -> Some [ RegexIgnoreCase ]
            | RegexOption.Multiline -> Some [ RegexMultiline ]
            | RegexOption.Compiled -> Some []
            | RegexOption.Singleline -> Some [ RegexSingleline ]
            | RegexOption.ECMAScript -> Some []
            | RegexOption.NonBacktracking -> Some []
            | _ -> None
        | Operation(Binary(BinaryOrBitwise, flags1, flags2), _, _, _) ->
            match getFlags flags1, getFlags flags2 with
            | Some flags1, Some flags2 -> Some(flags1 @ flags2)
            | _ -> None
        | _ -> None

    match getFlags e with
    | Some x -> ValueSome x
    | None -> ValueNone

[<return: Struct>]
let (|RegexOptionsConst|_|) (e: Expr) =
    let rec fold =
        function
        | NumberConst(NumberValue.Int32 value, _) -> Some value
        | Operation(Binary(BinaryOrBitwise, left, right), _, _, _) ->
            match fold left, fold right with
            | Some left, Some right -> Some(left ||| right)
            | _ -> None
        | _ -> None

    match e.Type, fold e with
    | Number(Int32, NumberInfo.IsEnum ent), Some value when ent.FullName = Types.regexOptions -> ValueSome value
    | _ -> ValueNone

let checkRegexOptions (com: ICompiler) (ctx: Context) r (supported: int) (args: Expr list) =
    for arg in args do
        match arg with
        | RegexOptionsConst options when options &&& ~~~supported <> 0 ->
            let unsupported = options &&& ~~~supported

            let names =
                RegexOption.names
                |> List.choose (fun (bit, name) ->
                    if unsupported &&& bit <> 0 then
                        Some $"RegexOptions.%s{name}"
                    else
                        None
                )

            let names =
                if List.isEmpty names then
                    [ $"RegexOptions value 0x%X{unsupported}" ]
                else
                    names

            let names = String.concat ", " names

            $"%s{names} is not supported by Fable on this target"
            |> addError com ctx.InlinePath r
        | _ -> ()

[<return: Struct>]
let (|UniversalFableCoreHelpers|_|) (com: ICompiler) (ctx: Context) r t (i: CallInfo) args error =
    function
    | "op_ErasedCast"
    | "op_Implicit" ->
        match List.tryHead args with
        | Some x -> ValueSome x
        | None -> ValueNone
    | ".ctor" -> typedObjExpr t [] |> ValueSome
    | "jsNative"
    | "pyNative"
    | "nativeOnly" ->
        // TODO: Fail at compile time?
        addWarning
            com
            ctx.InlinePath
            r
            $"%s{i.CompiledName} is being compiled without replacement, this will fail at runtime."

        let runtimeMsg =
            "A function supposed to be replaced by native code has been called, please check."
            |> StringConstant
            |> makeValue None

        makeThrow r t (error com runtimeMsg) |> ValueSome

    | "nameof"
    | "nameof2" as meth ->
        match args with
        | [ Nameof com ctx name as arg ] ->
            if meth = "nameof2" then
                makeTuple r true [ makeStrConst name; arg ] |> ValueSome
            else
                makeStrConst name |> ValueSome
        | _ ->
            "Cannot infer name of expression" |> addError com ctx.InlinePath r
            makeStrConst Naming.unknown |> ValueSome

    | "nameofLambda"
    | "namesofLambda" as meth ->
        match args with
        | [ MaybeInScope ctx (Lambda(_, (Namesof com ctx names), _)) ] -> Some names
        | _ -> None
        |> Option.defaultWith (fun () ->
            "Cannot infer name of expression" |> addError com ctx.InlinePath r
            [ Naming.unknown ]
        )
        |> fun names ->
            if meth = "namesofLambda" then
                List.map makeStrConst names |> makeArray String |> ValueSome
            else
                match List.tryHead names |> Option.map makeStrConst with
                | Some x -> ValueSome x
                | None -> ValueNone

    | "casenameWithFieldCount"
    | "casenameWithFieldIndex" as meth ->
        let rec inferCasename =
            function
            | Lambda(arg, IfThenElse(Test(IdentExpr arg2, UnionCaseTest tag, _), thenExpr, _, _), _) when
                arg.Name = arg2.Name
                ->
                match arg.Type with
                | DeclaredType(e, _) ->
                    let e = com.GetEntity(e)

                    if e.IsFSharpUnion then
                        let c = e.UnionCases[tag]
                        let caseName = defaultArg c.CompiledName c.Name

                        if meth = "casenameWithFieldCount" then
                            Some(caseName, c.UnionCaseFields.Length)
                        else
                            match thenExpr with
                            | NestedRevLets(bindings, IdentExpr i) ->
                                bindings
                                |> List.tryPick (fun (i2, v) ->
                                    match v with
                                    | Get(_, UnionField unionInfo, _, _) when i.Name = i2.Name ->
                                        Some unionInfo.FieldIndex
                                    | _ -> None
                                )
                                |> Option.map (fun fieldIdx -> caseName, fieldIdx)
                            | _ -> None
                    else
                        None
                | _ -> None
            | _ -> None

        match args with
        | [ MaybeInScope ctx e ] -> inferCasename e
        | _ -> None
        |> Option.orElseWith (fun () ->
            "Cannot infer case name of expression" |> addError com ctx.InlinePath r

            Some(Naming.unknown, -1)
        )
        |> Option.map (fun (s, i) -> makeTuple r true [ makeStrConst s; makeIntConst i ])
        |> function
            | Some x -> ValueSome x
            | None -> ValueNone

    | _ -> ValueNone

module AnonRecords =
    open System
    open Fable.Transforms.FSharp2Fable
    open FSharp.Compiler.Symbols

    [<Flags>]
    type private Allow =
        | TheUsual = 0b0000
        /// Enums in F# are uint32
        /// -> Allow into all int & uint
        | EnumIntoInt = 0b0001
        // Erased Unions are reduced to `Any`
        // -> Cannot distinguish between 'normal' Any (like `obj`) and Erased Union (like Erased Union with string field)
        //
        // For interface members the FSharp Type is available
        // -> `Ux<...>` receive special treatment and its types are extracted
        // -> `abstract Value: U2<int,string>` -> extract `int` & `string`
        // BUT: for Expressions in Anon Records that's not possible, and `U2<int,string>` is only recognized as `Any`
        // -> `{| Value = v |}`: `v: int` and `v: string` are recognized as matching,
        //    but `v: U2<int,string>` isn't: only `Any`/`obj` as Type available
        // To recognize as matching, we must allow all `Any` expressions for `U2` in interface place.
        //
        // Note: Only `Ux<...>` are currently handled (on interface side), not other Erased Unions!
        //| AnyIntoErased = 0b0010
        /// Unlike `AnyIntoErased`, this allows all expressions of type `Any` in all interface properties.
        /// (The other way is always allow: Expression of all Types fits into `Any`)
        | AlwaysAny = 0b0100

    let private makeType = TypeHelpers.makeType Map.empty
    let private quote s = $"'%s{s}'"
    let private unreachable () = failwith "unreachable"
    let private formatType = getTypeFullName true

    let private formatTypes = List.map (formatType >> quote) >> String.concat "; "

    /// Returns for:
    /// * `Ux<...>`: extracted types from `<....>`: `U2<string,int>` -> `[String; Int]`
    /// * `Option<Ux<...>>`: extracted types from `<...>`, then made Optional: `Option<U2<string,int>>` -> `[Option String; Option Int]`
    /// * 'normal' type: `makeType`ed type: `string` -> `[String]`
    ///     Note: Erased Unions (except handled `Ux<...>`) are reduced to `Any`
    ///
    /// Extracting necessary: Erased Unions are reduced to `Any` -> special handling for `Ux<...>`
    ///
    /// Note: nested types aren't handled: `U2<string, U<int, float>>` -> `[Int; Any]`
    let rec private collectTypes (ty: FSharpType) : Fable.Type list =
        // Special treatment for Ux<...> and Option<Ux<...>>: extract types in Ux
        // This is necessary because: `makeType` reduces Erased Unions (including Ux) to `Any` -> no type info any more
        //
        // Note: no handling of nested types: `U2<string, U<int, float>>` -> `int` & `float` don't get extract
        let ty = Helpers.nonAbbreviatedType ty

        match ty with
        | UType tys -> tys |> List.map makeType |> List.distinct
        | OptionType(UType tys, isStruct) ->
            tys |> List.map (fun t -> Fable.Option(makeType t, isStruct)) |> List.distinct
        | _ -> makeType ty |> List.singleton

    and [<return: Struct>] private (|OptionType|_|) (ty: FSharpType) =
        match ty with
        | Patterns.TypeDefinition tdef ->
            match FsEnt.FullName tdef with
            | Types.valueOption -> ValueSome(Helpers.nonAbbreviatedType ty.GenericArguments[0], true)
            | Types.option -> ValueSome(Helpers.nonAbbreviatedType ty.GenericArguments[0], false)
            | _ -> ValueNone
        | _ -> ValueNone

    and [<return: Struct>] private (|UType|_|) (ty: FSharpType) =
        let (|UName|_|) (tdef: FSharpEntity) =
            if
                tdef.Namespace = Some "Fable.Core"
                && (let name = tdef.DisplayName
                    name.Length = 2 && name[0] = 'U' && Char.IsDigit name[1])
            then
                Some()
            else
                None

        match ty with
        | Patterns.TypeDefinition UName -> ty.GenericArguments |> Seq.mapToList Helpers.nonAbbreviatedType |> ValueSome
        | _ -> ValueNone

    /// Special Rules mostly for Indexers:
    ///     For direct interface member implementation we want to be precise (-> exact_ish match)
    ///     But for indexer allow a bit more types like erased union with string field when indexer is string
    let private fitsInto (rules: Allow) (expected: Fable.Type list) (actual: Fable.Type) =
        assert (expected |> List.isEmpty |> not)

        let (|IntNumber|_|) =
            function
            | Fable.Number((Int8 | UInt8 | Int16 | UInt16 | Int32 | UInt32), _) -> Some()
            | _ -> None

        let fitsIntoSingle (rules: Allow) (expected: Fable.Type) (actual: Fable.Type) =
            match expected, actual with
            | Fable.Any, _ -> true
            | _, Fable.Any when rules.HasFlag Allow.AlwaysAny ->
                // Erased Unions are reduced to `Any`
                // -> cannot distinguish between 'normal' Any (like 'obj')
                // and Erased Union (like Erased Union with string field)
                true
            | IntNumber, Fable.Number(_, Fable.NumberInfo.IsEnum _) when rules.HasFlag Allow.EnumIntoInt ->
                // the underlying type of enum in F# is uint32
                // For practicality: allow in all uint & int fields
                true
            | Fable.Option(t1, _), Fable.Option(t2, _)
            | Fable.Option(t1, _), t2
            | t1, t2 -> typeEquals false t1 t2

        let fitsIntoMulti (rules: Allow) (expected: Fable.Type list) (actual: Fable.Type) =
            expected |> List.contains Fable.Any
            || (
            // special treatment for actual=Any & multiple expected:
            // multiple expected -> `Ux<...>` -> extracted types
            // BUT: in actual that's not possible -> in actual `Ux<...>` = `Any`
            //      -> no way to distinguish Ux (or other Erased Unions) from 'normal` Any (like obj)
            //rules.HasFlag Allow.AnyIntoErased
            //&&
            expected |> List.isMultiple && actual = Fable.Any)
            || expected |> List.exists (fun expected -> fitsIntoSingle rules expected actual)

        fitsIntoMulti rules expected actual

    let private formatMissingFieldError
        (range: SourceLocation option)
        (interface_: FSharpEntity)
        (fieldName: string)
        (expectedTypes: Fable.Type list)
        =
        assert (expectedTypes |> List.isEmpty |> not)

        let interfaceName = interface_.DisplayName

        // adjust error messages based on:
        // * 1, more expectedTypes
        let msg =
            match expectedTypes with
            | [] -> unreachable ()
            | [ expectedType ] ->
                let expectedType = expectedType |> formatType
                $"Object doesn't contain field '%s{fieldName}' of type '%s{expectedType}' required by interface '%s{interfaceName}'"
            | _ ->
                let expectedTypes = expectedTypes |> formatTypes
                $"Object doesn't contain field '%s{fieldName}' of any type [%s{expectedTypes}] required by interface '%s{interfaceName}'"

        (range, fieldName, msg)

    let private formatUnexpectedTypeError
        (range: SourceLocation option)
        (interface_: FSharpEntity)
        (indexers: FSharpMemberOrFunctionOrValue list option)
        (fieldName: string)
        (expectedTypes: Fable.Type list)
        (actualType: Fable.Type)
        (r: SourceLocation option)
        =
        assert (expectedTypes |> List.isEmpty |> not)

        let interfaceName = interface_.DisplayName
        let actualType = actualType |> formatType

        // adjust error messages based on:
        // * 1, more expectedTypes
        // * 0 (None), 1, more indexer
        let msg =
            match indexers with
            | None ->
                match expectedTypes with
                | [] -> unreachable ()
                | [ expectedType ] ->
                    let expectedType = expectedType |> formatType
                    $"Expected type '%s{expectedType}' for field '%s{fieldName}' in interface '%s{interfaceName}', but is '%s{actualType}'"
                | _ ->
                    let expectedTypes = expectedTypes |> formatTypes
                    $"Expected any type of [%s{expectedTypes}] for field '%s{fieldName}' in interface '%s{interfaceName}', but is '%s{actualType}'"
            | Some indexers ->
                assert (indexers |> List.isEmpty |> not)

                let indexers = indexers |> List.map (fun i -> i.DisplayName) |> List.distinct

                match indexers with
                | [] -> unreachable ()
                | [ indexerName ] ->
                    match expectedTypes with
                    | [] -> unreachable ()
                    | [ expectedType ] ->
                        let expectedType = expectedType |> formatType
                        $"Expected type '%s{expectedType}' for field '%s{fieldName}' because of Indexer '%s{indexerName}' in interface '%s{interfaceName}', but is '%s{actualType}'"
                    | _ ->
                        let expectedTypes = expectedTypes |> formatTypes
                        $"Expected any type of [%s{expectedTypes}] for field '%s{fieldName}' because of Indexer '%s{indexerName}' in interface '%s{interfaceName}', but is '%s{actualType}'"
                | _ ->
                    let indexerNames = indexers |> List.map (quote) |> String.concat "; "

                    match expectedTypes with
                    | [] -> unreachable ()
                    | [ expectedType ] ->
                        let expectedType = expectedType |> formatType
                        $"Expected type '%s{expectedType}' for field '%s{fieldName}' because of Indexers [%s{indexerNames}] in interface '%s{interfaceName}', but is '%s{actualType}'"
                    | _ ->
                        let expectedTypes = expectedTypes |> formatTypes
                        $"Expected any type of [%s{expectedTypes}] for field '%s{fieldName}' because of Indexers [%s{indexerNames}] in interface '%s{interfaceName}', but is '%s{actualType}'"

        let r = r |> Option.orElse range // fall back to anon record range

        (r, fieldName, msg)

    /// Returns: errors
    let private fitsInterfaceMembers
        range
        (argExprs: Fable.Expr list)
        fieldNames
        (interface_: FSharpEntity)
        (fieldsToIgnore: Set<string>)
        (interfaceMembers: FSharpMemberOrFunctionOrValue list)
        =

        interfaceMembers
        |> List.filter (fun m -> not (m.Attributes |> Helpers.hasAttrib Atts.emitIndexer))
        |> List.filter (fun m -> m.IsPropertyGetterMethod)
        |> List.choose (fun m ->
            if fieldsToIgnore |> Set.contains m.DisplayName then
                None
            else
                let expectedTypes = m.ReturnParameter.Type |> collectTypes

                fieldNames
                |> Array.tryFindIndex ((=) m.DisplayName)
                |> function
                    | None ->
                        if
                            expectedTypes
                            |> List.forall (
                                function
                                | Fable.Option _ -> true
                                | _ -> false
                            )
                        then
                            None // Optional fields can be missing
                        else
                            formatMissingFieldError range interface_ m.DisplayName expectedTypes |> Some
                    | Some i ->
                        let expr = List.item i argExprs
                        let ty = expr.Type

                        if ty |> fitsInto (Allow.TheUsual (*||| Allow.AnyIntoErased*) ) expectedTypes then
                            None
                        else
                            formatUnexpectedTypeError range interface_ None m.DisplayName expectedTypes ty expr.Range
                            |> Some
        )

    /// Returns errors
    let private fitsInterfaceIndexers
        range
        (argExprs: Fable.Expr list)
        fieldNames
        (interface_: FSharpEntity)
        (fieldsToIgnore: Set<string>)
        (interfaceMembers: FSharpMemberOrFunctionOrValue list)
        =

        // Note: Indexers are assumed to be "valid" index properties (like `string` and/or `int` input (TS rules))
        let indexers =
            interfaceMembers
            |> List.filter (fun m -> m.Attributes |> Helpers.hasAttrib Atts.emitIndexer)
            // Indexer:
            // * with explicit get: IsPropertyGetterMethod
            // * with explicit set: IsPropertySetterMetod
            // * without explicit get (readonly -> same as get): IsPropertyGetterMethod = false
            |> List.filter (fun m -> not m.IsPropertySetterMethod)
        // far from perfect: Erased Types are `Fable.Any` instead of their actual type
        // (exception: `Ux<...>` (and `Option<Ux<...>>`) -> types get extracted)
        let validTypes =
            indexers
            |> List.collect (fun i -> collectTypes i.ReturnParameter.Type)
            |> List.distinct

        match validTypes with
        | [] -> [] // no indexer
        | _ when validTypes |> List.contains Fable.Any -> []
        | _ ->
            List.zip (fieldNames |> Array.toList) argExprs
            |> List.filter (fun (fieldName, _) -> fieldsToIgnore |> Set.contains fieldName |> not)
            |> List.choose (fun (name, expr) ->
                let ty = expr.Type

                if fitsInto (Allow.TheUsual ||| Allow.EnumIntoInt (*||| Allow.AnyIntoErased*) ) validTypes ty then
                    None
                else
                    formatUnexpectedTypeError range interface_ (Some indexers) name validTypes ty expr.Range
                    |> Some
            )

    //let withoutErrored
    //    (interfaceMembers: FSharpMemberOrFunctionOrValue list)
    //    (errors: _ list)
    //    =
    //    let fieldsWithError = errors |> List.map (fun (_, fieldName, _) -> fieldName) |> Set.ofList
    //    interfaceMembers
    //    |> List.filter (fun m -> fieldsWithError |> Set.contains (m.DisplayName) |> not)

    let fitsInInterface
        (_com: IFableCompiler)
        (range: SourceLocation option)
        (argExprs: Fable.Expr list)
        (fieldNames: string array)
        (interface_: Fable.Entity)
        =
        match interface_ with
        | :? FsEnt as fsEnt ->
            let interface_ = fsEnt.FSharpEntity

            let interfaceMembers = Helpers.getAllInterfaceMembers interface_ |> Seq.toList

            // TODO: Check also if there are extra fields in the record not present in the interface?
            let fieldErrors =
                fitsInterfaceMembers range argExprs fieldNames interface_ Set.empty interfaceMembers

            let indexerErrors =
                fitsInterfaceIndexers
                    range
                    argExprs
                    fieldNames
                    interface_
                    // don't check already errored fields
                    (fieldErrors |> List.map (fun (_, fieldName, _) -> fieldName) |> Set.ofList)
                    interfaceMembers

            List.append fieldErrors indexerErrors
            |> List.map (fun (r, _, m) -> (r, m))
            // sort errors by their appearance in code
            |> List.sortBy fst
            |> function
                | [] -> Ok()
                | errors -> Error errors
        | _ -> Ok() // TODO: Error instead if we cannot check the interface?

/// Shared quotation replacement functions for all targets.
/// Each target calls these with its own library module name (e.g., "quotation" for Python/Beam, "Quotation" for JS).
/// Python converts to snake_case (quotation.py). Beam adds fable_ prefix (fable_quotation.erl).
module Quotations =

    // F# Quotation: FSharpExpr static methods (e.g. Expr.Value, Expr.Lambda, etc.)
    let quotationExprs
        (libModule: string)
        (com: ICompiler)
        (_ctx: Context)
        r
        (t: Type)
        (i: CallInfo)
        (thisArg: Expr option)
        (args: Expr list)
        =
        match i.CompiledName, thisArg, args with
        | "Value", _, [ value; typeArg ] ->
            Helper.LibCall(com, libModule, "mkValue", t, [ value; typeArg ], ?loc = r)
            |> Some
        | "Var", _, [ var ] -> Helper.LibCall(com, libModule, "mkVar", t, [ var ], ?loc = r) |> Some
        | "Lambda", _, [ var; body ] -> Helper.LibCall(com, libModule, "mkLambda", t, [ var; body ], ?loc = r) |> Some
        | "Application", _, [ func; arg ] ->
            Helper.LibCall(com, libModule, "mkApplication", t, [ func; arg ], ?loc = r)
            |> Some
        | "Let", _, [ var; value; body ] ->
            Helper.LibCall(com, libModule, "mkLet", t, [ var; value; body ], ?loc = r)
            |> Some
        | "IfThenElse", _, [ guard; thenExpr; elseExpr ] ->
            Helper.LibCall(com, libModule, "mkIfThenElse", t, [ guard; thenExpr; elseExpr ], ?loc = r)
            |> Some
        | "Call", _, [ instance; methodInfo; argList ] ->
            // Pass an explicit empty declaringType: Rust's mkCall has 4 non-defaulted params, so
            // 3 args would partial-apply instead of returning an FSharpExpr. Harmless elsewhere.
            Helper.LibCall(com, libModule, "mkCall", t, [ instance; methodInfo; argList; makeStrConst "" ], ?loc = r)
            |> Some
        | "NewTuple", _, [ elements ] -> Helper.LibCall(com, libModule, "mkNewTuple", t, [ elements ], ?loc = r) |> Some
        | "Sequential", _, [ first; second ] ->
            Helper.LibCall(com, libModule, "mkSequential", t, [ first; second ], ?loc = r)
            |> Some
        | "get_Type", Some callee, _ -> Helper.LibCall(com, libModule, "getType", t, [ callee ], ?loc = r) |> Some
        | "GetFreeVars", Some callee, _ ->
            Helper.LibCall(com, libModule, "getFreeVars", t, [ callee ], ?loc = r) |> Some
        | "Substitute", Some callee, [ fn ] ->
            Helper.LibCall(com, libModule, "substitute", t, [ callee; fn ], ?loc = r)
            |> Some
        | "ToString", Some callee, _
        | "ToString", Some callee, [ _ ] ->
            Helper.LibCall(com, libModule, "exprToString", t, [ callee ], ?loc = r) |> Some
        | _ -> None

    // F# Quotation: FSharpVar (.ctor, get_Name, get_Type, get_IsMutable)
    let quotationVars
        (libModule: string)
        (com: ICompiler)
        (_ctx: Context)
        r
        (t: Type)
        (i: CallInfo)
        (thisArg: Expr option)
        (args: Expr list)
        =
        match i.CompiledName, thisArg, args with
        | ".ctor", None, [ name; typ; isMutable ] ->
            Helper.LibCall(com, libModule, "mkQuotVar", t, [ name; typ; isMutable ], ?loc = r)
            |> Some
        | ".ctor", None, [ name; typ ] ->
            Helper.LibCall(com, libModule, "mkQuotVar", t, [ name; typ; makeBoolConst false ], ?loc = r)
            |> Some
        | "get_Name", Some callee, _ -> Helper.LibCall(com, libModule, "varGetName", t, [ callee ], ?loc = r) |> Some
        | "get_Type", Some callee, _ -> Helper.LibCall(com, libModule, "varGetType", t, [ callee ], ?loc = r) |> Some
        | "get_IsMutable", Some callee, _ ->
            Helper.LibCall(com, libModule, "varGetIsMutable", t, [ callee ], ?loc = r)
            |> Some
        | _ -> None

    // F# Quotation: PatternsModule (active patterns like ValuePattern, LambdaPattern, etc.)
    let quotationPatterns
        (libModule: string)
        (com: ICompiler)
        (_ctx: Context)
        r
        (t: Type)
        (i: CallInfo)
        (_thisArg: Expr option)
        (args: Expr list)
        =
        match i.CompiledName, args with
        | ("ValuePattern" | "|Value|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isValue", t, [ expr ], ?loc = r) |> Some
        | ("VarPattern" | "|Var|_|"), [ expr ] -> Helper.LibCall(com, libModule, "isVar", t, [ expr ], ?loc = r) |> Some
        | ("LambdaPattern" | "|Lambda|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isLambda", t, [ expr ], ?loc = r) |> Some
        | ("ApplicationPattern" | "|Application|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isApplication", t, [ expr ], ?loc = r) |> Some
        | ("LetPattern" | "|Let|_|"), [ expr ] -> Helper.LibCall(com, libModule, "isLet", t, [ expr ], ?loc = r) |> Some
        | ("IfThenElsePattern" | "|IfThenElse|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isIfThenElse", t, [ expr ], ?loc = r) |> Some
        | ("CallPattern" | "|Call|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isCall", t, [ expr ], ?loc = r) |> Some
        | ("NewTuplePattern" | "|NewTuple|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isNewTuple", t, [ expr ], ?loc = r) |> Some
        | ("SequentialPattern" | "|Sequential|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isSequential", t, [ expr ], ?loc = r) |> Some
        | ("NewUnionCasePattern" | "|NewUnionCase|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isNewUnionCase", t, [ expr ], ?loc = r) |> Some
        | ("NewRecordPattern" | "|NewRecord|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isNewRecord", t, [ expr ], ?loc = r) |> Some
        | ("TupleGetPattern" | "|TupleGet|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isTupleGet", t, [ expr ], ?loc = r) |> Some
        | ("PropertyGetPattern" | "|PropertyGet|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isFieldGet", t, [ expr ], ?loc = r) |> Some
        | _ -> None

    /// DerivedPatterns are the ones F# defines on top of Patterns. AndAlso and
    /// OrElse matter because `&&` and `||` desugar to IfThenElse, so without them
    /// a consumer has to re-derive that shape by hand; SpecificCall is how
    /// operators are matched by identity rather than by compiled name.
    let quotationDerivedPatterns
        (libModule: string)
        (com: ICompiler)
        (ctx: Context)
        r
        (t: Type)
        (i: CallInfo)
        (_thisArg: Expr option)
        (args: Expr list)
        =
        match i.CompiledName, args with
        | ("AndAlsoPattern" | "|AndAlso|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isAndAlso", t, [ expr ], ?loc = r) |> Some
        | ("OrElsePattern" | "|OrElse|_|"), [ expr ] ->
            Helper.LibCall(com, libModule, "isOrElse", t, [ expr ], ?loc = r) |> Some
        // SpecificCall is curried in FSharp.Core: applying it to the template
        // returns the function that then tests the expression. Rather than have
        // each runtime return a closure -- which the Rust backend uncurries back
        // into a two-argument function -- the runtimes take both arguments and
        // the partial application is built here.
        | ("SpecificCallPattern" | "|SpecificCall|_|"), [ template ] ->
            let exprType, resultType =
                match t with
                | LambdaType(argType, returnType) -> argType, returnType
                | _ -> Any, Any

            let exprIdent = makeUniqueIdent com ctx exprType "expr"

            let body =
                Helper.LibCall(
                    com,
                    libModule,
                    "isSpecificCall",
                    resultType,
                    [ template; IdentExpr exprIdent ],
                    ?loc = r
                )

            Lambda(exprIdent, body, None) |> Some
        | _ -> None

    let tryQuotationCall
        (libModule: string)
        (com: ICompiler)
        (ctx: Context)
        r
        (t: Type)
        (info: CallInfo)
        (thisArg: Expr option)
        (args: Expr list)
        (typeName: string)
        =
        match typeName with
        | Types.fsharpExpr
        | Types.fsharpExprGeneric -> quotationExprs libModule com ctx r t info thisArg args
        | Types.fsharpVar -> quotationVars libModule com ctx r t info thisArg args
        | Types.patternsModule -> quotationPatterns libModule com ctx r t info thisArg args
        | Types.derivedPatternsModule -> quotationDerivedPatterns libModule com ctx r t info thisArg args
        | "Microsoft.FSharp.Linq.RuntimeHelpers.LeafExpressionConverter" ->
            match info.CompiledName, args with
            | "EvaluateQuotation", [ expr ] -> Helper.LibCall(com, libModule, "evaluate", t, [ expr ], ?loc = r) |> Some
            | _ -> None
        | _ -> None
