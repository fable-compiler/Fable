module Fable.Transforms.JS.Replacements

#nowarn "1182"

open System
open System.Text.RegularExpressions
open Fable
open Fable.AST
open Fable.AST.Fable
open Fable.Transforms
open Replacements.Util

[<return: Struct>]
let (|Floats|_|) =
    function
    | Float16
    | Float32
    | Float64 as kind -> ValueSome kind
    | _ -> ValueNone

[<return: Struct>]
let (|Integers|_|) =
    function
    | Int8
    | UInt8
    | Int16
    | UInt16
    | Int32
    | UInt32 as kind -> ValueSome kind
    | _ -> ValueNone

[<return: Struct>]
let (|BigIntegers|_|) =
    function
    | Int64
    | UInt64
    | Int128
    | UInt128
    | NativeInt
    | UNativeInt
    | BigInt as kind -> ValueSome kind
    | _ -> ValueNone

[<return: Struct>]
let (|Numbers|_|) =
    function
    | Integers kind -> ValueSome kind
    | Floats kind -> ValueSome kind
    | _ -> ValueNone

[<return: Struct>]
let (|TypedArrayCompatible|_|) (com: Compiler) (arrayKind: ArrayKind) t =
    match arrayKind, t with
    | ResizeArray, _ -> ValueNone
    | _, Number(kind, _) when com.Options.TypedArrays ->
        match kind with
        | Int8 -> ValueSome "Int8Array"
        | UInt8 when com.Options.ClampByteArrays -> ValueSome "Uint8ClampedArray"
        | UInt8 -> ValueSome "Uint8Array"
        | Int16 -> ValueSome "Int16Array"
        | UInt16 -> ValueSome "Uint16Array"
        | Int32 -> ValueSome "Int32Array"
        | UInt32 -> ValueSome "Uint32Array"
        | Int64 -> ValueSome "BigInt64Array"
        | UInt64 -> ValueSome "BigUint64Array"
        | Float32 -> ValueSome "Float32Array"
        | Float64 -> ValueSome "Float64Array"

        | Float16
        | Int128
        | UInt128
        | NativeInt
        | UNativeInt
        | Decimal
        | BigInt -> ValueNone
    | _ -> ValueNone

let error com msg =
    Helper.LibCall(com, "Util", "Exception", Any, [ msg ], isConstructor = true)

let coreModFor =
    function
    | BclGuid -> "Guid"
    | BclDateTime -> "Date"
    | BclDateTimeOffset -> "DateOffset"
    | BclDateOnly -> "DateOnly"
    | BclTimeOnly -> "TimeOnly"
    | BclTimer -> "Timer"
    | BclTimeSpan -> "TimeSpan"
    | FSharpSet _ -> "Set"
    | FSharpMap _ -> "Map"
    | FSharpResult _ -> "Result"
    | FSharpChoice _ -> "Choice"
    | FSharpReference _ -> "Types"
    | BclHashSet _ -> "MutableSet"
    | BclDictionary _ -> "MutableMap"
    | BclRune
    | BclKeyValuePair _ -> FableError "Cannot decide core module" |> raise

let dateOnlyModule (com: Compiler) =
    if com.Options.JsTemporal then
        "DateOnlyTemporal"
    else
        "DateOnly"

let timeOnlyModule (com: Compiler) =
    if com.Options.JsTemporal then
        "TimeOnlyTemporal"
    else
        "TimeOnly"

let timeSpanModule (com: Compiler) =
    if com.Options.JsTemporal then
        "TimeSpanTemporal"
    else
        "TimeSpan"

let dateTimeModule (com: Compiler) =
    if com.Options.JsTemporal then
        "DateTimeTemporal"
    else
        "Date"

let dateTimeOffsetModule (com: Compiler) =
    if com.Options.JsTemporal then
        "DateTimeOffsetTemporal"
    else
        "DateOffset"

let private temporalSubtractionName opName (argTypes: Type list) =
    if opName <> Operators.subtraction then
        opName
    else
        match List.tryLast argTypes with
        // DateTime - DateTime and DateTimeOffset - DateTimeOffset yield a TimeSpan
        | Some(Builtin(BclDateTime | BclDateTimeOffset)) -> "subtractDate"
        | _ -> "subtractTimeSpan"

let private temporalDivisionName opName (argTypes: Type list) =
    if opName <> Operators.division then
        opName
    else
        match List.tryLast argTypes with
        // TimeSpan / TimeSpan yields a ratio, TimeSpan / float another TimeSpan
        | Some(Builtin BclTimeSpan) -> "divideByTimeSpan"
        | _ -> "divide"

let makeDecimal com r t (x: decimal) =
    let str = x.ToString(System.Globalization.CultureInfo.InvariantCulture)
    Helper.LibCall(com, "Decimal", "default", t, [ makeStrConst str ], isConstructor = true, ?loc = r)

let makeDecimalFromExpr com r t (e: Expr) =
    Helper.LibCall(com, "Decimal", "default", t, [ e ], isConstructor = true, ?loc = r)

let createAtom com (value: Expr) =
    let typ = value.Type
    // TS annotation uses delegate type so mutX1()(a, b, c) type-checks;
    // the Fable type stays LambdaType so curryReceivedArgs detects arity.
    let tsTyp =
        let rec loop acc =
            function
            | LambdaType(arg, rest) -> loop (arg :: acc) rest
            | ret -> DelegateType(List.rev acc, ret)

        match typ with
        | LambdaType _ -> loop [] typ
        | _ -> typ

    Helper.LibCall(com, "Util", "createAtom", typ, [ value ], [ typ ], genArgs = [ tsTyp ])

let getRefCell com r typ (expr: Expr) = getFieldWith r typ expr "contents"

let setRefCell com r (expr: Expr) (value: Expr) =
    setExpr r expr (makeStrConst "contents") value

let makeRefCell com r genArg args =
    let typ = makeFSharpCoreType [ genArg ] Types.refCell
    Helper.LibCall(com, "Types", "FSharpRef", typ, args, isConstructor = true, ?loc = r)

let makeRefCellFromValue com r (value: Expr) =
    let typ = value.Type
    makeRefCell com r typ [ value ]

let makeRefFromMutableValue com ctx r t (value: Expr) =
    let getter = Delegate([], value, None, Tags.empty)

    let setter =
        let v = makeUniqueIdent com ctx t "v"

        Delegate([ v ], Set(value, ValueSet, t, IdentExpr v, None), None, Tags.empty)

    makeRefCell com r t [ getter; setter ]

let makeRefFromMutableField com ctx r t callee key =
    let getter =
        Delegate([], Get(callee, FieldInfo.Create(key, isMutable = true), t, r), None, Tags.empty)

    let setter =
        let v = makeUniqueIdent com ctx t "v"

        Delegate([ v ], Set(callee, FieldSet(key), t, IdentExpr v, r), None, Tags.empty)

    makeRefCell com r t [ getter; setter ]

// Mutable and public module values are compiled as functions, because
// values imported from ES2015 modules cannot be modified (see #986)
let makeRefFromMutableFunc com ctx r t (value: Expr) =
    let getter =
        let info = makeCallInfo None [] []
        let value = makeCall r t info value
        Delegate([], value, None, Tags.empty)

    let setter =
        let v = makeUniqueIdent com ctx t "v"
        let args = [ IdentExpr v ]

        let info = makeCallInfo None args [ t; Boolean ]

        let value = makeCall r Unit info value
        Delegate([ v ], value, None, Tags.empty)

    makeRefCell com r t [ getter; setter ]

let getParseParams (kind: NumberKind) =
    let isFloatOrDecimal, numberModule, unsigned, bitsize =
        match kind with
        | Int8 -> false, "Int32", false, 8
        | UInt8 -> false, "Int32", true, 8
        | Int16 -> false, "Int32", false, 16
        | UInt16 -> false, "Int32", true, 16
        | Int32 -> false, "Int32", false, 32
        | UInt32 -> false, "Int32", true, 32
        | Int64 -> false, "Long", false, 64
        | UInt64 -> false, "Long", true, 64
        | Float32 -> true, "Double", false, 32
        | Float64 -> true, "Double", false, 64
        | Decimal -> true, "Decimal", false, 128
        | x -> FableError $"Unexpected kind in getParseParams: %A{x}" |> raise

    isFloatOrDecimal, numberModule, unsigned, bitsize

let getBigIntegerParams (kind: NumberKind) =
    match kind with
    | Int64
    | NativeInt -> 64, true
    | UInt64
    | UNativeInt -> 64, false
    | Int128 -> 128, true
    | UInt128 -> 128, false
    | x -> FableError $"Unexpected kind in getBigIntegerParams: %A{x}" |> raise

let kindIndex kind = //         0   1   2   3   4   5   6   7   8   9  10  11
    match kind with //         i8 i16 i32 i64  u8 u16 u32 u64 f32 f64 dec big
    | Int8 -> 0 //  0 i8   -   -   -   -   +   +   +   +   -   -   -   +
    | Int16 -> 1 //  1 i16  +   -   -   -   +   +   +   +   -   -   -   +
    | Int32 -> 2 //  2 i32  +   +   -   -   +   +   +   +   -   -   -   +
    | Int64 -> 3 //  3 i64  +   +   +   -   +   +   +   +   -   -   -   +
    | UInt8 -> 4 //  4 u8   +   +   +   +   -   -   -   -   -   -   -   +
    | UInt16 -> 5 //  5 u16  +   +   +   +   +   -   -   -   -   -   -   +
    | UInt32 -> 6 //  6 u32  +   +   +   +   +   +   -   -   -   -   -   +
    | UInt64 -> 7 //  7 u64  +   +   +   +   +   +   +   -   -   -   -   +
    | Float32 -> 8 //  8 f32  +   +   +   +   +   +   +   +   -   -   -   +
    | Float64 -> 9 //  9 f64  +   +   +   +   +   +   +   +   -   -   -   +
    | Decimal -> 10 // 10 dec  +   +   +   +   +   +   +   +   -   -   -   +
    | BigInt -> 11 // 11 big  +   +   +   +   +   +   +   +   +   +   +   -
    | Float16 -> FableError "Casting to/from float16 is unsupported" |> raise
    | Int128
    | UInt128 -> FableError "Casting to/from (u)int128 is unsupported" |> raise
    | NativeInt
    | UNativeInt -> FableError "Casting to/from (u)nativeint is unsupported" |> raise

let needToCast fromKind toKind =
    let v = kindIndex fromKind // argument type (vertical)
    let h = kindIndex toKind // return type (horizontal)
    ((v > h) || (v < 4 && h > 3)) && (h < 8) || (h <> v && (h = 11 || v = 11))

let roundToFloat32 r t (expr: Expr) =
    match t with
    | Number(Float32, _) -> emitExpr r t [ expr ] "Math.fround($0)"
    | _ -> expr

let private (|CharConstantAs|_|) (targetType: Type) (expr: Expr) =
    match expr, targetType with
    | Value(CharConstant c, _), Number(kind, _) ->
        match kind with
        | Int8 -> Some(box (sbyte c))
        | UInt8 -> Some(box (byte c))
        | Int16 -> Some(box (int16 c))
        | UInt16 -> Some(box (uint16 c))
        | Int32 -> Some(box (int c))
        | UInt32 -> Some(box (uint32 c))
        | Int64 -> Some(box (int64 c))
        | UInt64 -> Some(box (uint64 c))
        | Float32 -> Some(box (float32 c))
        | Float64 -> Some(box (float c))
        | Decimal -> Some(box (decimal c))
        | _ -> None
    | _ -> None

let private charCode com r (expr: Expr) =
    match expr with
    | StringCharRead(str, idx, _) ->
        Helper.LibCall(
            com,
            "String",
            "getCharCodeAtIndex",
            Int32.Number,
            [ str; idx ],
            [ String; Int32.Number ],
            ?loc = r
        )
    | _ -> Helper.InstanceCall(expr, "charCodeAt", Int32.Number, [ makeIntConst 0 ])

/// Conversions to floating point
let toFloat com (ctx: Context) r targetType (args: Expr list) : Expr =
    let value =
        match args.Head.Type with
        | Char -> TypeCast(charCode com r args.Head, targetType)
        | String ->
            let style =
                int (
                    System.Globalization.NumberStyles.Float
                    ||| System.Globalization.NumberStyles.AllowThousands
                )

            Helper.LibCall(com, "Double", "parse", targetType, [ args.Head; makeIntConst style ])
        | Number(kind, _) ->
            match kind with
            | Decimal -> Helper.LibCall(com, "Decimal", "toFloat64", targetType, args)
            | BigIntegers _ -> Helper.LibCall(com, "BigInt", "toFloat64", targetType, args)
            | _ -> TypeCast(args.Head, targetType)
        | _ ->
            addWarning com ctx.InlinePath r "Cannot make conversion because source type is unknown"

            TypeCast(args.Head, targetType)

    match args.Head, args.Head.Type with
    | CharConstantAs targetType value, _ -> makeTypeConst r targetType value
    | _, Char
    | _, Number((Float32 | Int8 | UInt8 | Int16 | UInt16), _) -> value
    | _ -> roundToFloat32 r targetType value

let toDecimal com (ctx: Context) r targetType (args: Expr list) : Expr =
    match args.Head.Type with
    | Char ->
        match args.Head with
        | CharConstantAs targetType value -> makeTypeConst r targetType value
        | arg -> charCode com r arg |> makeDecimalFromExpr com r targetType
    // FSharp.Core's decimal parses with NumberStyles.Float
    | String ->
        let style = int System.Globalization.NumberStyles.Float
        Helper.LibCall(com, "Decimal", "parse", targetType, [ args.Head; makeIntConst style ], ?loc = r)
    | Number(kind, _) ->
        match kind with
        | Decimal -> args.Head
        | BigIntegers _ -> Helper.LibCall(com, "BigInt", "toDecimal", targetType, args)
        | Float32 -> Helper.LibCall(com, "Decimal", "fromFloat32", targetType, args, ?loc = r)
        | Float64 -> Helper.LibCall(com, "Decimal", "fromFloat64", targetType, args, ?loc = r)
        | _ -> makeDecimalFromExpr com r targetType args.Head
    | _ ->
        addWarning com ctx.InlinePath r "Cannot make conversion because source type is unknown"

        TypeCast(args.Head, targetType)

// Apparently ~~ is faster than Math.floor (see https://coderwall.com/p/9b6ksa/is-faster-than-math-floor)
let fastIntFloor expr =
    let inner = makeUnOp None Any expr UnaryNotBitwise
    makeUnOp None (Int32.Number) inner UnaryNotBitwise

let stringToInt com (ctx: Context) r targetType (args: Expr list) : Expr =
    let kind =
        match targetType with
        | Number(kind, _) -> kind
        | x -> FableError $"Unexpected type in stringToInt: %A{x}" |> raise

    let _isFloatOrDecimal, numberModule, unsigned, bitsize = getParseParams kind

    let parseArgs = [ makeBoolConst unsigned; makeIntConst bitsize ]

    Helper.LibCall(com, numberModule, "fromString", targetType, [ args.Head ] @ parseArgs @ args.Tail, ?loc = r)

let parseInt com (ctx: Context) r targetType (str: Expr) : Expr =
    let kind =
        match targetType with
        | Number(kind, _) -> kind
        | x -> FableError $"Unexpected type in parseInt: %A{x}" |> raise

    let _isFloatOrDecimal, numberModule, unsigned, bitsize = getParseParams kind

    let parseArgs = [ str; makeBoolConst unsigned; makeIntConst bitsize ]

    Helper.LibCall(com, numberModule, "convertString", targetType, parseArgs, ?loc = r)

let private bigIntAsIntN (bits: int) (signed: bool) t (arg: Expr) =
    let meth =
        if signed then
            "asIntN"
        else
            "asUintN"

    Helper.GlobalCall("BigInt", t, [ makeIntConst bits; arg ], memb = meth)

let wrapLong com (ctx: Context) r t (arg: Expr) : Expr =
    match t with
    | Number(BigInt, _) -> arg
    | Number(BigIntegers kind, _) ->
        let bits, signed = getBigIntegerParams kind
        bigIntAsIntN bits signed t arg
    | Number(kind, _) ->
        let toMeth = "to" + kind.ToString() + "_unchecked"
        Helper.LibCall(com, "BigInt", toMeth, t, [ arg ])
    | _ ->
        addWarning com ctx.InlinePath r "Unexpected conversion to long"
        TypeCast(arg, t)

let private longFitsIn (fromKind: NumberKind) (toKind: NumberKind) =
    match fromKind, toKind with
    | _, BigInt -> true
    | (UInt8 | UInt16 | UInt32), BigIntegers _ -> true
    | (Int8 | Int16 | Int32), BigIntegers _ -> snd (getBigIntegerParams toKind)
    | BigIntegers _, BigIntegers _ when fromKind <> BigInt ->
        let fromBits, fromSigned = getBigIntegerParams fromKind
        let toBits, toSigned = getBigIntegerParams toKind

        (fromSigned = toSigned && toBits >= fromBits)
        || (not fromSigned && toSigned && toBits > fromBits)
    | _ -> false

let toLong com (ctx: Context) r targetType (args: Expr list) : Expr =
    let sourceType = args.Head.Type

    match sourceType, targetType with
    | Char, _ ->
        match args.Head with
        | CharConstantAs targetType value -> makeTypeConst r targetType value
        | arg -> TypeCast(Helper.GlobalCall("BigInt", BigInt.Number, [ charCode com r arg ], ?loc = r), targetType)
    | String, _ -> stringToInt com ctx r targetType args |> wrapLong com ctx r targetType
    | Number(fromKind, _), Number(toKind, _) ->
        match fromKind with
        | BigInt ->
            let toMeth = "to" + toKind.ToString()
            Helper.LibCall(com, "BigInt", toMeth, targetType, args)
        | Decimal ->
            let toMeth = "to" + toKind.ToString()
            Helper.LibCall(com, "Decimal", toMeth, targetType, args)
        | Int8
        | Int16
        | Int32
        | UInt8
        | UInt16
        | UInt32
        | BigIntegers _ ->
            let value =
                match fromKind with
                | BigIntegers _ -> args.Head
                | _ -> Helper.GlobalCall("BigInt", BigInt.Number, args, ?loc = r)

            if longFitsIn fromKind toKind then
                TypeCast(value, targetType)
            else
                wrapLong com ctx r targetType value
        | _ ->
            let fromMeth = "from" + fromKind.ToString()

            Helper.LibCall(com, "BigInt", fromMeth, BigInt.Number, args, ?loc = r)
            |> wrapLong com ctx r targetType
    | _ ->
        addWarning com ctx.InlinePath r "Cannot make conversion because source type is unknown"
        TypeCast(args.Head, targetType)

let emitIntCast toKind arg =
    match toKind with
    // `~~` truncates toward zero before the wrap, so negative fractions round like .NET
    | Int8 -> emitExpr None Int8.Number [ arg ] "(~~$0 + 0x80 & 0xFF) - 0x80"
    | Int16 -> emitExpr None Int16.Number [ arg ] "(~~$0 + 0x8000 & 0xFFFF) - 0x8000"
    | Int32 -> fastIntFloor arg
    | UInt8 -> emitExpr None UInt8.Number [ arg ] "~~$0 & 0xFF"
    | UInt16 -> emitExpr None UInt16.Number [ arg ] "~~$0 & 0xFFFF"
    | UInt32 -> emitExpr None UInt32.Number [ arg ] "$0 >>> 0"
    | _ -> FableError $"Unexpected non-integer type %A{toKind}" |> raise

/// Conversion to integers (excluding longs and bigints)
let toInt com (ctx: Context) r targetType (args: Expr list) =
    let sourceType = args.Head.Type

    match sourceType, targetType with
    | Char, Number(toKind, _) ->
        match args.Head with
        | CharConstantAs targetType value -> makeTypeConst r targetType value
        | arg ->
            let code = charCode com r arg

            match toKind with
            | Int8 -> emitExpr None targetType [ code ] "($0 + 0x80 & 0xFF) - 0x80"
            | UInt8 -> emitExpr None targetType [ code ] "$0 & 0xFF"
            | Int16 -> emitExpr None targetType [ code ] "($0 + 0x8000 & 0xFFFF) - 0x8000"
            | _ -> TypeCast(code, targetType)
    | String, _ -> stringToInt com ctx r targetType args
    | Number(fromKind, _), Number(toKind, _) ->
        if needToCast fromKind toKind then
            match fromKind with
            | BigInt ->
                let toMeth = "to" + toKind.ToString()
                Helper.LibCall(com, "BigInt", toMeth, targetType, args)
            | BigIntegers _ ->
                let bits, signed =
                    match toKind with
                    | Int8 -> 8, true
                    | UInt8 -> 8, false
                    | Int16 -> 16, true
                    | UInt16 -> 16, false
                    | Int32 -> 32, true
                    | _ -> 32, false

                Helper.GlobalCall("Number", targetType, [ bigIntAsIntN bits signed BigInt.Number args.Head ])
            | Decimal ->
                let toMeth = "to" + toKind.ToString()
                Helper.LibCall(com, "Decimal", toMeth, targetType, args)
            | _ -> args.Head
            |> emitIntCast toKind
        else
            TypeCast(args.Head, targetType)
    | _ ->
        addWarning com ctx.InlinePath r "Cannot make conversion because source type is unknown"
        TypeCast(args.Head, targetType)

let toChar com (ctx: Context) r (arg: Expr) =
    match arg.Type with
    | Char -> arg
    | String -> TypeCast(arg, Char)
    | Number(BigInt, _) -> Helper.LibCall(com, "BigInt", "toChar", Char, [ arg ], ?loc = r)
    | Number(Decimal, _) -> Helper.LibCall(com, "Decimal", "toChar", Char, [ arg ], ?loc = r)
    | _ ->
        let code = toInt com ctx r UInt16.Number [ arg ]
        Helper.GlobalCall("String", Char, [ code ], memb = "fromCharCode")

let private toStringWith nullAsEmpty com (ctx: Context) r (args: Expr list) =
    match args with
    | [] ->
        "toString is called with empty args"
        |> addErrorAndReturnNull com ctx.InlinePath r
    | head :: tail ->
        match head.Type with
        | String ->
            if nullAsEmpty && not (isNeverNullString head) then
                Operation(Logical(LogicalOr, head, makeStrConst ""), Tags.empty, String, r)
            else
                head
        | Char -> TypeCast(head, String)
        | Builtin BclGuid when tail.IsEmpty -> head
        | Builtin BclDateOnly -> Helper.LibCall(com, dateOnlyModule com, "toString", String, args)
        | Builtin BclTimeOnly -> Helper.LibCall(com, timeOnlyModule com, "toString", String, args)
        | Builtin BclTimeSpan when com.Options.JsTemporal ->
            Helper.LibCall(com, timeSpanModule com, "toString", String, args)
        | Builtin BclDateTime when com.Options.JsTemporal ->
            Helper.LibCall(com, dateTimeModule com, "toString", String, args)
        | Builtin BclDateTimeOffset when com.Options.JsTemporal ->
            Helper.LibCall(com, dateTimeOffsetModule com, "toString", String, args)
        | Builtin(BclGuid | BclTimeSpan | BclDateTime | BclDateTimeOffset as bt) ->
            Helper.LibCall(com, coreModFor bt, "toString", String, args)
        | Number(Int16, _) -> Helper.LibCall(com, "Util", "int16ToString", String, args)
        | Number(Int32, _) -> Helper.LibCall(com, "Util", "int32ToString", String, args)
        | Number(Int64, _) -> Helper.LibCall(com, "Util", "int64ToString", String, args)
        | Number(NativeInt, _) -> Helper.LibCall(com, "Util", "int64ToString", String, args)
        | Number(BigInt, _) -> Helper.LibCall(com, "BigInt", "toString", String, args)
        | Number(Decimal, _) -> Helper.LibCall(com, "Decimal", "toString", String, args)
        | Number(Float64, _) -> Helper.LibCall(com, "String", "float64ToString", String, [ head ])
        | Number(Float32, _) -> Helper.LibCall(com, "String", "float32ToString", String, [ head ])
        | Number _ -> Helper.InstanceCall(head, "toString", String, tail)
        | Array _
        | List _ -> Helper.LibCall(com, "Types", "seqToString", String, [ head ], ?loc = r)
        | DeclaredTypeFullName Types.regexMatch -> emitExpr r String [ head ] "$0?.[0] ?? \"\""
        | DeclaredTypeFullName Types.regexGroup ->
            Helper.LibCall(com, "RegExp", "groupValue", String, [ head ], ?loc = r)
        // | DeclaredType(ent, _) when ent.IsFSharpUnion || ent.IsFSharpRecord || ent.IsValueType ->
        //     Helper.InstanceCall(head, "toString", String, [], ?loc=r)
        // | DeclaredType(ent, _) ->
        | _ ->
            let funcName =
                if nullAsEmpty then
                    "toStringOrEmpty"
                else
                    "toString"

            Helper.LibCall(com, "Types", funcName, String, [ head ], [ Any ], ?loc = r)

let toString com ctx r args = toStringWith false com ctx r args

/// F#'s `string` operator returns an empty string for null
let stringOperator com ctx r args = toStringWith true com ctx r args

[<Literal>]
let private formattedHoleTag = "formatted-hole"

let formatStringTemplate com ctx r parts holes =
    let isNeverNull (expr: Expr) =
        expr
        |> isNeverNullStringWith (
            function
            | Call(Import({
                              Path = path
                              Kind = LibraryImport _
                          },
                          _,
                          _),
                   _,
                   String,
                   _) -> IO.Path.GetFileNameWithoutExtension(path) = "String"
            | _ -> false
        )

    let isFormattedByTemplate (value: Expr) =
        match value.Type with
        | Char -> true
        | Number((Float32 | Float64 | Decimal | BigInt), _) -> false
        | Number _ -> true
        | _ -> false

    let toString r value = stringOperator com ctx r [ value ]

    match formatStringTemplateWith isNeverNull isFormattedByTemplate toString r parts holes with
    | Value(StringTemplate(tag, parts, values), r) ->
        let values =
            (holes, values)
            ||> List.map2 (fun (hole, _) value ->
                if obj.ReferenceEquals(hole, value) then
                    value
                else
                    withTag formattedHoleTag value
            )

        Value(StringTemplate(tag, parts, values), r)
    | expr -> expr

// FableTransforms inlines a template into a `JSX.html` call after the template is formatted
let unformatStringTemplateHole (hole: Expr) =
    match hole with
    | Operation(Logical(LogicalOr, value, _), Tags.Contains formattedHoleTag, _, _)
    | Call(Import({ Kind = LibraryImport _ }, _, _),
           {
               Args = value :: _
               Tags = Tags.Contains formattedHoleTag
           },
           _,
           _)
    | Emit({
               CallInfo = {
                              Args = value :: _
                              Tags = Tags.Contains formattedHoleTag
                          }
           },
           _,
           _) -> value
    | hole -> hole

let round com (args: Expr list) =
    match args.Head.Type with
    | Number(Decimal, _) ->
        let rounded = Helper.LibCall(com, "Decimal", "round", Decimal.Number, [ args.Head ])
        rounded :: args.Tail
    | Number(Floats _, _) ->
        let rounded = Helper.LibCall(com, "Util", "round", Float64.Number, [ args.Head ])
        rounded :: args.Tail
    | _ -> args

let roundCall (com: ICompiler) r t moduleName (i: CallInfo) (args: Expr list) =
    let isMidpointRounding =
        match List.tryLast i.SignatureArgTypes with
        | Some(Number(_, NumberInfo.IsEnum ent)) -> ent.FullName = "System.MidpointRounding"
        | _ -> false

    match args with
    | [ _; _ ] when isMidpointRounding -> Helper.LibCall(com, moduleName, "roundMode", t, args, ?loc = r)
    | [ ExprType(Number(Float32, _)); _; _ ] when isMidpointRounding ->
        Helper.LibCall(com, moduleName, "roundToModeFloat32", t, args, ?loc = r)
    | [ _; _; _ ] when isMidpointRounding -> Helper.LibCall(com, moduleName, "roundToMode", t, args, ?loc = r)
    | [ ExprType(Number(Float32, _)); _ ] ->
        Helper.LibCall(com, moduleName, "roundFloat32", t, args, i.SignatureArgTypes, ?loc = r)
    | _ -> Helper.LibCall(com, moduleName, "round", t, args, i.SignatureArgTypes, ?loc = r)

let toList com returnType expr =
    Helper.LibCall(com, "List", "ofSeq", returnType, [ expr ])

let stringToCharArray e =
    Helper.InstanceCall(e, "split", Array(Char, MutableArray), [ makeStrConst "" ])

let maskShiftCount (mask: int) (count: Expr) =
    match count with
    | Value(NumberConstant(NumberValue.Int32 n, _), _) -> makeIntConst (n &&& mask)
    | _ -> Operation(Binary(BinaryAndBitwise, count, makeIntConst mask), Tags.empty, Int32.Number, None)

let private (|IntegerWrap|_|) (e: Expr) =
    let (|IntConst|_|) e =
        match e with
        | Value(NumberConstant(NumberValue.Int32 n, _), _) -> Some n
        | _ -> None

    match e with
    | Operation(Binary((BinaryOrBitwise | BinaryShiftRightZeroFill), inner, IntConst 0), _, _, _) -> Some(inner, 32)
    | Operation(Binary(BinaryAndBitwise, inner, IntConst 0xFF), _, _, _) -> Some(inner, 8)
    | Operation(Binary(BinaryAndBitwise, inner, IntConst 0xFFFF), _, _, _) -> Some(inner, 16)
    | Operation(Binary(BinaryShiftRightSignPropagating,
                       Operation(Binary(BinaryShiftLeft, inner, IntConst left), _, _, _),
                       IntConst right),
                _,
                _,
                _) when left = right && (left = 16 || left = 24) -> Some(inner, 32 - left)
    | _ -> None

let private integerWidth (t: Type) =
    match t with
    | Number((Int8 | UInt8), _) -> Some 8
    | Number((Int16 | UInt16), _) -> Some 16
    | Number((Int32 | UInt32), _) -> Some 32
    | _ -> None

/// Upper bound of log2 |e| when e is known to be an integer, operands being in the range of their type
let rec private integerBits (e: Expr) =
    match e with
    | IntegerWrap(_, width) -> Some width
    | Operation(kind, _, t, _) ->
        match integerWidth t, kind with
        | None, _ -> None
        | Some _, Binary((BinaryPlus | BinaryMinus), left, right) ->
            Option.map2 (fun left right -> max left right + 1) (integerBits left) (integerBits right)
        | Some _, Binary(BinaryMultiply, left, right) -> Option.map2 (+) (integerBits left) (integerBits right)
        | Some _,
          Binary((BinaryModulus | BinaryShiftLeft | BinaryShiftRightSignPropagating | BinaryShiftRightZeroFill | BinaryOrBitwise | BinaryXorBitwise | BinaryAndBitwise),
                 _,
                 _)
        | Some _, Unary((UnaryMinus | UnaryPlus | UnaryNotBitwise), _) -> Some 32
        | Some _, _ -> None
    | _ -> integerWidth e.Type

let private maxExactIntegerBits = 53

let private unwrapInt32Operand (width: int) (e: Expr) =
    match e with
    | IntegerWrap(inner, innerWidth) when innerWidth >= width -> inner
    | _ -> e

let private unwrapArithmeticOperands (width: int) (combineBits: int -> int -> int) (left: Expr) (right: Expr) =
    let unwrap e =
        match e with
        | IntegerWrap(inner, innerWidth) when innerWidth >= width && Option.isSome (integerBits inner) -> inner
        | _ -> e

    let isExact (left, right) =
        match integerBits left, integerBits right with
        | Some leftBits, Some rightBits -> combineBits leftBits rightBits <= maxExactIntegerBits
        | _ -> false

    [ unwrap left, unwrap right; unwrap left, right; left, unwrap right ]
    |> List.tryFind isExact
    |> Option.defaultValue (left, right)

let applyOp (com: ICompiler) (ctx: Context) r t opName (args: Expr list) =
    let unOp operator operand =
        Operation(Unary(operator, operand), Tags.empty, t, r)

    let binOp op left right =
        Operation(Binary(op, left, right), Tags.empty, t, r)

    let binOpChar op left right =
        let toUInt16 e = toInt com ctx None UInt16.Number [ e ]

        Operation(Binary(op, toUInt16 left, toUInt16 right), Tags.empty, UInt16.Number, r)
        |> toChar com ctx r

    let truncateUnsigned operation = // see #1550
        match t with
        | Number(UInt32, _) -> Operation(Binary(BinaryShiftRightZeroFill, operation, makeIntConst 0), Tags.empty, t, r)
        | _ -> operation

    let truncateNarrowUnsigned operation =
        match t with
        | Number(UInt8, _) -> binOp BinaryAndBitwise operation (makeIntConst 0xFF)
        | Number(UInt16, _) -> binOp BinaryAndBitwise operation (makeIntConst 0xFFFF)
        | _ -> truncateUnsigned operation

    let signExtend (bits: int) operation =
        binOp BinaryShiftRightSignPropagating (binOp BinaryShiftLeft operation (makeIntConst bits)) (makeIntConst bits)

    let truncateNarrow operation =
        match t with
        | Number(Int8, _) -> signExtend 24 operation
        | Number(Int16, _) -> signExtend 16 operation
        | _ -> truncateNarrowUnsigned operation

    let truncateArithmetic operation =
        match t with
        | Number(Int32, _) -> binOp BinaryOrBitwise operation (makeIntConst 0)
        | Number((Int8 | Int16 | UInt8 | UInt16 | UInt32), _) -> truncateNarrow operation
        | _ -> operation

    let addOrSubtract op left right =
        let left, right =
            match integerWidth t with
            | Some width -> unwrapArithmeticOperands width (fun left right -> max left right + 1) left right
            | None -> left, right

        binOp op left right |> truncateArithmetic

    let multiply left right =
        match t with
        | Number((Int32 | UInt32), _) ->
            let args = [ unwrapInt32Operand 32 left; unwrapInt32Operand 32 right ]

            Helper.GlobalCall("Math", t, args, memb = "imul", ?loc = r) |> truncateUnsigned
        | _ ->
            let left, right =
                match integerWidth t with
                | Some width -> unwrapArithmeticOperands width (+) left right
                | None -> left, right

            binOp BinaryMultiply left right |> truncateArithmetic

    let int32Op op left right =
        binOp op (unwrapInt32Operand 32 left) (unwrapInt32Operand 32 right)

    let resultWidth = integerWidth t |> Option.defaultValue 32

    let maskNarrowShiftCount argTypes count =
        match argTypes with
        | Number((Int8 | UInt8), _) :: _ -> maskShiftCount 7 count
        | Number((Int16 | UInt16), _) :: _ -> maskShiftCount 15 count
        | _ -> count

    let logicOp op left right =
        Operation(Logical(op, left, right), Tags.empty, Boolean, r)

    let nativeOp opName argTypes args =
        match opName, args with
        | Operators.addition, [ left; right ] ->
            match argTypes with
            | Char :: _ -> binOpChar BinaryPlus left right
            | _ -> addOrSubtract BinaryPlus left right
        | Operators.subtraction, [ left; right ] ->
            match argTypes with
            | Char :: _ -> binOpChar BinaryMinus left right
            | _ -> addOrSubtract BinaryMinus left right
        | Operators.multiply, [ left; right ] -> multiply left right
        | (Operators.division | Operators.divideByInt), [ left; right ] ->
            match argTypes with
            | Number((Int8 | Int16 | UInt32), _) :: _ -> binOp BinaryDivide left right |> truncateNarrow
            // Floor result of integer divisions (see #172)
            | Number(Integers _, _) :: _ -> binOp BinaryDivide left right |> fastIntFloor
            | _ -> binOp BinaryDivide left right
        | Operators.modulus, [ left; right ] -> binOp BinaryModulus left right
        | Operators.leftShift, [ left; right ] ->
            let right = maskNarrowShiftCount argTypes (unwrapInt32Operand 32 right)

            binOp BinaryShiftLeft (unwrapInt32Operand resultWidth left) right
            |> truncateNarrow // See #1530
        | Operators.rightShift, [ left; right ] ->
            let left = unwrapInt32Operand 32 left
            let right = maskNarrowShiftCount argTypes (unwrapInt32Operand 32 right)

            match argTypes with
            | Number(UInt32, _) :: _ -> binOp BinaryShiftRightZeroFill left right // See #646
            | _ -> binOp BinaryShiftRightSignPropagating left right
        | Operators.bitwiseAnd, [ left; right ] -> int32Op BinaryAndBitwise left right |> truncateUnsigned
        | Operators.bitwiseOr, [ left; right ] -> int32Op BinaryOrBitwise left right |> truncateUnsigned
        | Operators.exclusiveOr, [ left; right ] -> int32Op BinaryXorBitwise left right |> truncateUnsigned
        | Operators.booleanAnd, [ left; right ] -> logicOp LogicalAnd left right
        | Operators.booleanOr, [ left; right ] -> logicOp LogicalOr left right
        | Operators.logicalNot, [ operand ] ->
            let width =
                match t with
                | Number((UInt8 | UInt16), _) -> resultWidth
                | _ -> 32

            unOp UnaryNotBitwise (unwrapInt32Operand width operand)
            |> truncateNarrowUnsigned
        | Operators.unaryNegation, [ operand ] ->
            match argTypes with
            | Number(Int8, _) :: _ -> Helper.LibCall(com, "Int32", "op_UnaryNegation_Int8", t, args, ?loc = r)
            | Number(Int16, _) :: _ -> Helper.LibCall(com, "Int32", "op_UnaryNegation_Int16", t, args, ?loc = r)
            | Number(Int32, _) :: _ -> Helper.LibCall(com, "Int32", "op_UnaryNegation_Int32", t, args, ?loc = r)
            | _ -> unOp UnaryMinus operand
        | Operators.unaryPlus, [ operand ] -> unOp UnaryPlus operand
        | _ ->
            $"Operator %s{opName} not found in %A{argTypes}"
            |> addErrorAndReturnNull com ctx.InlinePath r

    let argTypes = args |> List.map (fun a -> a.Type)

    match argTypes with
    | Number(Decimal, _) :: _ ->
        let opName =
            if opName = Operators.divideByInt then
                Operators.division
            else
                opName

        Helper.LibCall(com, "Decimal", opName, t, args, argTypes, ?loc = r)
    | Number(BigIntegers kind, _) :: _ ->
        let args =
            match opName, args with
            | (Operators.leftShift | Operators.rightShift), [ left; right ] ->
                match kind with
                | Int64
                | UInt64
                | NativeInt
                | UNativeInt -> [ left; maskShiftCount 63 right ]
                | _ -> args
            | _ -> args

        let cannotOverflow =
            match opName with
            | Operators.bitwiseAnd
            | Operators.bitwiseOr
            | Operators.exclusiveOr
            | Operators.rightShift
            | Operators.unaryPlus -> true
            | Operators.logicalNot -> kind = BigInt || snd (getBigIntegerParams kind)
            | _ -> kind = BigInt

        match opName, args with
        | (Operators.leftShift | Operators.rightShift), [ left; Value(NumberConstant(NumberValue.Int32 0, _), _) ] when
            kind <> BigInt
            ->
            left
        | _ ->
            let shiftCount count =
                match count with
                | Value(NumberConstant(NumberValue.Int32 n, _), _) ->
                    Value(NumberConstant(NumberValue.Int64(int64 n), NumberInfo.Empty), None)
                | _ -> Helper.GlobalCall("BigInt", t, [ count ])

            let op =
                match kind, opName, args with
                | BigInt, _, _ -> Helper.LibCall(com, "BigInt", opName, t, args, argTypes, ?loc = r)
                | _, Operators.addition, [ left; right ] -> binOp BinaryPlus left right
                | _, Operators.subtraction, [ left; right ] -> binOp BinaryMinus left right
                | _, Operators.multiply, [ left; right ] -> binOp BinaryMultiply left right
                | _, Operators.division, [ left; right ] -> binOp BinaryDivide left right
                | _, Operators.modulus, [ left; right ] -> binOp BinaryModulus left right
                | _, Operators.leftShift, [ left; count ] -> binOp BinaryShiftLeft left (shiftCount count)
                | _, Operators.rightShift, [ left; count ] ->
                    binOp BinaryShiftRightSignPropagating left (shiftCount count)
                | _, Operators.bitwiseAnd, [ left; right ] -> binOp BinaryAndBitwise left right
                | _, Operators.bitwiseOr, [ left; right ] -> binOp BinaryOrBitwise left right
                | _, Operators.exclusiveOr, [ left; right ] -> binOp BinaryXorBitwise left right
                | _, Operators.logicalNot, [ operand ] -> unOp UnaryNotBitwise operand
                | _, Operators.unaryNegation, [ operand ] -> unOp UnaryMinus operand
                | _, Operators.unaryPlus, [ operand ] -> operand
                | _ -> Helper.LibCall(com, "BigInt", opName, t, args, argTypes, ?loc = r)

            if cannotOverflow then
                op
            else
                wrapLong com ctx r t op
    | Builtin BclDateTime :: _ when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeTemporal", temporalSubtractionName opName argTypes, t, args, argTypes, ?loc = r)
    | Builtin BclDateTimeOffset :: _ when com.Options.JsTemporal ->
        Helper.LibCall(
            com,
            "DateTimeOffsetTemporal",
            temporalSubtractionName opName argTypes,
            t,
            args,
            argTypes,
            ?loc = r
        )
    | Builtin(BclDateTime | BclDateTimeOffset | BclDateOnly as bt) :: _ ->
        Helper.LibCall(com, coreModFor bt, opName, t, args, argTypes, ?loc = r)
    | Builtin(FSharpSet _) :: _ ->
        let mangledName = Naming.buildNameWithoutSanitationFrom "FSharpSet" true opName ""

        Helper.LibCall(com, "Set", mangledName, t, args, argTypes, ?loc = r)
    // | Builtin (FSharpMap _)::_ ->
    //     let mangledName = Naming.buildNameWithoutSanitationFrom "FSharpMap" true opName overloadSuffix.Value
    //     Helper.LibCall(com, "Map", mangledName, t, args, argTypes, ?loc=r)
    | Builtin BclTimeSpan :: _ when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", temporalDivisionName opName argTypes, t, args, argTypes, ?loc = r)
    | Builtin BclTimeSpan :: _ -> nativeOp opName argTypes args
    | CustomOp com ctx r t opName args e -> e
    | _ -> nativeOp opName argTypes args

let isCompatibleWithNativeComparison (com: Compiler) typ =
    match typ with
    // Temporal.PlainTime and Temporal.Duration cannot be compared natively
    | Builtin(BclTimeOnly | BclTimeSpan) -> not com.Options.JsTemporal
    | Builtin BclGuid
    | Boolean
    | Char
    | String
    | Number(Numbers _, _) -> true
    // TODO: Non-record/union declared types without custom equality
    // should be compatible with JS comparison
    | _ -> false

// Overview of hash rules:
// * `hash`, `Unchecked.hash` first check if GetHashCode is implemented and then default to structural hash.
// * `.GetHashCode` called directly defaults to identity hash (for reference types except string) if not implemented.
// * `LanguagePrimitive.PhysicalHash` creates an identity hash no matter whether GetHashCode is implemented or not.

let identityHash (com: ICompiler) r (arg: Expr) =
    match arg.Type with
    | Builtin BclTimeOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeOnlyTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | Builtin BclTimeSpan when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | _ ->
        let methodName =
            match arg.Type with
            // These are the same for identity/structural hashing
            | Char
            | String
            | Builtin BclGuid -> "stringHash"
            | Number(Decimal, _) -> "safeHash"
            | Number(BigIntegers _, _) -> "bigintHash"
            | Number(Numbers _, _) -> "numberHash"
            | Builtin BclTimeSpan
            | Builtin BclTimeOnly -> "numberHash"
            | List _ -> "safeHash"
            | Tuple _ -> "arrayHash" // F# tuples must use structural hashing
            // These are only used for structural hashing
            // | Array _ -> "arrayHash"
            // | Builtin (BclDateTime|BclDateTimeOffset) -> "dateHash"
            | MultiArray _ -> "physicalHash"
            | DeclaredType _ -> "safeHash"
            | _ -> "identityHash"

        Helper.LibCall(com, "Util", methodName, Int32.Number, [ arg ], ?loc = r)

let structuralHash (com: ICompiler) r (arg: Expr) =
    match arg.Type with
    | Builtin BclDateOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateOnlyTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | Builtin BclTimeOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeOnlyTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | Builtin BclTimeSpan when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | Builtin BclDateTime when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | Builtin BclDateTimeOffset when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeOffsetTemporal", "hash", Int32.Number, [ arg ], ?loc = r)
    | _ ->

        let methodName =
            match arg.Type with
            | Char
            | String
            | Builtin BclGuid -> "stringHash"
            | Number(Decimal, _) -> "safeHash"
            | Number(BigIntegers _, _) -> "bigintHash"
            | Number(Numbers _, _) -> "numberHash"
            | Builtin BclTimeSpan
            | Builtin BclTimeOnly -> "numberHash"
            | List _ -> "safeHash"
            // TODO: Get hash functions of the generic arguments
            // for better performance when using tuples as map keys
            | Tuple _
            | Array _ -> "arrayHash"
            | Builtin(BclDateTime | BclDateTimeOffset | BclDateOnly) -> "dateHash"
            | DeclaredType(ent, _) when ent.FullName = Types.array -> "structuralHash"
            | DeclaredType(ent, _) ->
                let ent = com.GetEntity(ent)

                if not ent.IsInterface then
                    "safeHash"
                else
                    "structuralHash"
            | _ -> "structuralHash"

        Helper.LibCall(com, "Util", methodName, Int32.Number, [ arg ], ?loc = r)

let rec equals (com: ICompiler) ctx r equal (left: Expr) (right: Expr) =
    let is equal expr =
        if equal then
            expr
        else
            makeUnOp None Boolean expr UnaryNot

    match left.Type with
    | Number(Decimal, _) ->
        Helper.LibCall(com, "Decimal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Number(BigIntegers _, _) ->
        Helper.LibCall(com, "BigInt", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin BclTimeOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeOnlyTemporal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin BclTimeSpan when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin(BclGuid | BclTimeSpan | BclTimeOnly)
    | Boolean
    | Char
    | String
    | Number _
    | Nullable _
    | MetaType ->
        if equal then
            makeBinOp r Boolean left right BinaryEqual
        else
            makeBinOp r Boolean left right BinaryUnequal

    // Use BinaryEquals for MetaType to have a change of optimization in FableTransforms.operationReduction
    // We will call Reflection.equals in the Fable2Babel step
    //| MetaType -> Helper.LibCall(com, "Reflection", "equals", Boolean, [left; right], ?loc=r) |> is equal
    | Builtin BclDateOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateOnlyTemporal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin BclDateTime when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeTemporal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin BclDateTimeOffset when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeOffsetTemporal", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin(BclDateTime | BclDateTimeOffset | BclDateOnly) ->
        Helper.LibCall(com, "Date", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Builtin(FSharpSet _ | FSharpMap _) -> Helper.InstanceCall(left, "Equals", Boolean, [ right ]) |> is equal
    | DeclaredType _ ->
        Helper.LibCall(com, "Util", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Array(_, ResizeArray) ->
        // ResizeArray (System.Collections.Generic.List) uses reference equality in .NET, see #3718
        if equal then
            makeBinOp r Boolean left right BinaryEqual
        else
            makeBinOp r Boolean left right BinaryUnequal
    | Array(t, _) ->
        let f = makeEqualityFunction com ctx t

        Helper.LibCall(com, "Array", "equalsWith", Boolean, [ f; left; right ], ?loc = r)
        |> is equal
    | MultiArray(t, _) ->
        let f = makeEqualityFunction com ctx t

        Helper.LibCall(com, "Array2D", "equalsWith", Boolean, [ f; left; right ], ?loc = r)
        |> is equal
    | List _ ->
        Helper.LibCall(com, "Util", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | Tuple _ ->
        Helper.LibCall(com, "Util", "equalArrays", Boolean, [ left; right ], ?loc = r)
        |> is equal
    | _ ->
        Helper.LibCall(com, "Util", "equals", Boolean, [ left; right ], ?loc = r)
        |> is equal

/// Compare function that will call Util.compare or instance `CompareTo` as appropriate
and compare (com: ICompiler) ctx r (left: Expr) (right: Expr) =
    let t = Int32.Number

    match left.Type with
    | Number(Decimal, _) -> Helper.LibCall(com, "Decimal", "compare", t, [ left; right ], ?loc = r)
    | Number(BigIntegers _, _) -> Helper.LibCall(com, "BigInt", "compare", t, [ left; right ], ?loc = r)
    | Builtin BclTimeOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeOnlyTemporal", "compare", t, [ left; right ], ?loc = r)
    | Builtin BclTimeSpan when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "compare", t, [ left; right ], ?loc = r)
    | Builtin(BclGuid | BclTimeSpan | BclTimeOnly)
    | Boolean
    | Char
    | String
    | Number _ -> Helper.LibCall(com, "Util", "comparePrimitives", t, [ left; right ], ?loc = r)
    | Builtin BclDateOnly when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateOnlyTemporal", "compare", t, [ left; right ], ?loc = r)
    | Builtin BclDateTime when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeTemporal", "compare", t, [ left; right ], ?loc = r)
    | Builtin BclDateTimeOffset when com.Options.JsTemporal ->
        Helper.LibCall(com, "DateTimeOffsetTemporal", "compare", t, [ left; right ], ?loc = r)
    | Builtin(BclDateTime | BclDateTimeOffset | BclDateOnly) ->
        Helper.LibCall(com, "Date", "compare", t, [ left; right ], ?loc = r)
    | DeclaredType _ -> Helper.LibCall(com, "Util", "compare", t, [ left; right ], ?loc = r)
    | Array(t, _) ->
        let f = makeComparerFunction com ctx t
        // Note Array.compareWith doesn't check the length first, see #2961
        Helper.LibCall(com, "Array", "compareTo", t, [ f; left; right ], ?loc = r)
    | List _ -> Helper.LibCall(com, "Util", "compare", t, [ left; right ], ?loc = r)
    | Tuple _ -> Helper.LibCall(com, "Util", "compareArrays", t, [ left; right ], ?loc = r)
    | _ -> Helper.LibCall(com, "Util", "compare", t, [ left; right ], ?loc = r)

/// Boolean comparison operators like <, >, <=, >=
and booleanCompare (com: ICompiler) ctx r (left: Expr) (right: Expr) op =
    if isCompatibleWithNativeComparison com left.Type then
        makeEqOp r left right op
    else
        let comparison = compare com ctx r left right
        makeEqOp r comparison (makeIntConst 0) op

and makeComparerFunction (com: ICompiler) ctx typArg =
    let x = makeUniqueIdent com ctx typArg "x"
    let y = makeUniqueIdent com ctx typArg "y"
    let body = compare com ctx None (IdentExpr x) (IdentExpr y)

    Delegate([ x; y ], body, None, Tags.empty)

and makeComparer (com: ICompiler) ctx typArg =
    match com.Options.Language with
    | JavaScript
    | TypeScript when isCompatibleWithNativeComparison com typArg -> makeImportLib com Any "primitiveComparer" "Util"
    | _ -> objExpr [ "Compare", makeComparerFunction com ctx typArg ]

and makeEqualityFunction (com: ICompiler) ctx typArg =
    let x = makeUniqueIdent com ctx typArg "x"
    let y = makeUniqueIdent com ctx typArg "y"
    let body = equals com ctx None true (IdentExpr x) (IdentExpr y)

    Delegate([ x; y ], body, None, Tags.empty)

let makeEqualityComparer (com: ICompiler) ctx typArg =
    let x = makeUniqueIdent com ctx typArg "x"
    let y = makeUniqueIdent com ctx typArg "y"

    objExpr
        [
            "Equals", Delegate([ x; y ], equals com ctx None true (IdentExpr x) (IdentExpr y), None, Tags.empty)
            "GetHashCode", Delegate([ x ], structuralHash com None (IdentExpr x), None, Tags.empty)
        ]

/// Matches EqualityComparer<T>.Default, which compares arrays and List<T> by reference in .NET
let makeDefaultEqualityComparer (com: ICompiler) ctx typArg =
    match typArg with
    | Array _
    | MultiArray _ ->
        let x = makeUniqueIdent com ctx typArg "x"
        let y = makeUniqueIdent com ctx typArg "y"

        let hash =
            Helper.LibCall(com, "Util", "physicalHash", Int32.Number, [ IdentExpr x ])

        objExpr
            [
                "Equals", Delegate([ x; y ], makeEqOp None (IdentExpr x) (IdentExpr y) BinaryEqual, None, Tags.empty)
                "GetHashCode", Delegate([ x ], hash, None, Tags.empty)
            ]
    | _ -> makeEqualityComparer com ctx typArg

// TODO: Try to detect at compile-time if the object already implements `Compare`?
let inline makeComparerFromEqualityComparer e = e // leave it as is, if implementation supports it
// Helper.LibCall(com, "Util", "comparerFromEqualityComparer", Any, [e])

/// Adds comparer as last argument for set creator methods
let makeSet (com: ICompiler) ctx r t methName args genArg =
    let args = args @ [ makeComparer com ctx genArg ]
    Helper.LibCall(com, "Set", Naming.lowerFirst methName, t, args, ?loc = r)

/// Adds comparer as last argument for map creator methods
let makeMap (com: ICompiler) ctx r t methName args genArg =
    let args = args @ [ makeComparer com ctx genArg ]
    Helper.LibCall(com, "Map", Naming.lowerFirst methName, t, args, ?loc = r)

let private listAsArray (com: ICompiler) (sourceSeq: Expr) =
    match sourceSeq with
    | MaybeCasted(ExprType(List t) as list) ->
        Helper.LibCall(com, "List", "toArray", Array(t, ResizeArray), [ list ])
        |> withTag "array"
    | _ -> sourceSeq

let makeDictionaryWithComparer com r t sourceSeq comparer =
    Helper.LibCall(com, "MutableMap", "Dictionary", t, [ sourceSeq; comparer ], isConstructor = true, ?loc = r)

let private makeDictionaryWithKeyComparer makeKeyComparer (com: ICompiler) ctx r t sourceSeq =
    match t with
    | DeclaredType(_, [ key; _ ]) when not (isCompatibleWithNativeComparison com key) ->
        // makeComparer com ctx key
        makeKeyComparer com ctx key |> makeDictionaryWithComparer com r t sourceSeq
    | _ -> Helper.GlobalCall("Map", t, [ sourceSeq ], isConstructor = true, ?loc = r)

let makeDictionary (com: ICompiler) ctx r t sourceSeq =
    match t with
    | DeclaredType(_, [ key; _ ]) when not (isCompatibleWithNativeComparison com key) ->
        let dic =
            makeEqualityComparer com ctx key
            |> makeDictionaryWithComparer com None t (makeArray Any [])

        Helper.LibCall(com, "MapUtil", "setItemsInDict", t, [ dic; sourceSeq ], ?loc = r)
    | _ -> Helper.GlobalCall("Map", t, [ listAsArray com sourceSeq ], isConstructor = true, ?loc = r)

let makeBclDictionary (com: ICompiler) ctx r t sourceSeq =
    makeDictionaryWithKeyComparer makeDefaultEqualityComparer com ctx r t sourceSeq

let makeHashSetWithComparer com r t sourceSeq comparer =
    Helper.LibCall(com, "MutableSet", "HashSet", t, [ sourceSeq; comparer ], isConstructor = true, ?loc = r)

let makeHashSet (com: ICompiler) ctx r t sourceSeq =
    match t with
    | DeclaredType(_, [ key ]) when not (isCompatibleWithNativeComparison com key) ->
        // makeComparer com ctx key
        makeDefaultEqualityComparer com ctx key
        |> makeHashSetWithComparer com r t sourceSeq
    | _ -> Helper.GlobalCall("Set", t, [ listAsArray com sourceSeq ], isConstructor = true, ?loc = r)

let tryEntityIdent (com: Compiler) entFullName =
    match entFullName with
    | BuiltinDefinition BclDateOnly when com.Options.JsTemporal ->
        makeImportLib com Any "PlainDate" "DateOnlyTemporal" |> Some
    | BuiltinDefinition BclTimeOnly when com.Options.JsTemporal ->
        makeImportLib com Any "PlainTime" "TimeOnlyTemporal" |> Some
    | BuiltinDefinition BclTimeSpan when com.Options.JsTemporal ->
        makeImportLib com Any "Duration" "TimeSpanTemporal" |> Some
    | BuiltinDefinition BclDateTime when com.Options.JsTemporal ->
        makeImportLib com Any "PlainDateTime" "DateTimeTemporal" |> Some
    | BuiltinDefinition BclDateTimeOffset when com.Options.JsTemporal ->
        makeImportLib com Any "ZonedDateTime" "DateTimeOffsetTemporal" |> Some
    | BuiltinDefinition BclDateOnly
    | BuiltinDefinition BclDateTime
    | BuiltinDefinition BclDateTimeOffset -> makeIdentExpr "Date" |> Some
    | BuiltinDefinition BclTimer -> makeImportLib com Any "default" "Timer" |> Some
    | BuiltinDefinition(FSharpReference _) -> makeImportLib com Any "FSharpRef" "Types" |> Some
    | BuiltinDefinition(FSharpResult _) -> makeImportLib com Any "FSharpResult$2" "Result" |> Some
    | BuiltinDefinition(FSharpChoice genArgs) ->
        let membName = $"FSharpChoice$%d{List.length genArgs}"
        makeImportLib com Any membName "Choice" |> Some
    // | BuiltinDefinition BclGuid -> jsTypeof "string" expr
    // | BuiltinDefinition BclTimeSpan -> jsTypeof "number" expr
    // | BuiltinDefinition BclHashSet _ -> fail "MutableSet" // TODO:
    // | BuiltinDefinition BclDictionary _ -> fail "MutableMap" // TODO:
    // | BuiltinDefinition BclKeyValuePair _ -> fail "KeyValuePair" // TODO:
    // | BuiltinDefinition FSharpSet _ -> fail "Set" // TODO:
    // | BuiltinDefinition FSharpMap _ -> fail "Map" // TODO:
    | Types.matchFail -> makeImportLib com Any "MatchFailureException" "Types" |> Some
    | Types.exception_ -> makeImportLib com Any "Exception" "Util" |> Some
    | "System.OperationCanceledException" -> makeImportLib com Any "OperationCanceledException" "AsyncBuilder" |> Some
    | "System.Threading.Tasks.TaskCanceledException" ->
        makeImportLib com Any "TaskCanceledException" "AsyncBuilder" |> Some
    | "System.Collections.Generic.KeyNotFoundException" ->
        makeImportLib com Any "KeyNotFoundException" "System.Collections.Generic"
        |> Some
    | "System.ObjectDisposedException" -> makeImportLib com Any "ObjectDisposedException" "System" |> Some
    | BuiltinSystemException entName -> makeImportLib com Any entName "System" |> Some
    // | Naming.EndsWith "Exception" _ -> makeImportLib com Any "Exception" "Util" |> Some
    | Types.attribute -> makeImportLib com Any "Attribute" "Types" |> Some
    | "System.Uri" -> makeImportLib com Any "Uri" "Uri" |> Some
    | "System.Diagnostics.Stopwatch" -> makeImportLib com Any "Stopwatch" "Stopwatch" |> Some
    | "Microsoft.FSharp.Control.FSharpAsyncReplyChannel`1" ->
        makeImportLib com Any "AsyncReplyChannel" "AsyncBuilder" |> Some
    | "Microsoft.FSharp.Control.FSharpEvent`1" -> makeImportLib com Any "Event" "Event" |> Some
    | "Microsoft.FSharp.Control.FSharpEvent`2" -> makeImportLib com Any "Event$2" "Event" |> Some
    | "Microsoft.FSharp.Core.CompilerServices.ListCollector`1" ->
        makeImportLib com Any "ListCollector$1" "FSharp.Core.CompilerServices" |> Some
    | _ -> None

let tryConstructor com (ent: Entity) =
    if FSharp2Fable.Util.isReplacementCandidate ent.Ref then
        tryEntityIdent com ent.FullName
    else
        FSharp2Fable.Util.tryEntityIdentMaybeGlobalOrImported com ent

let constructor com ent =
    match tryConstructor com ent with
    | Some e -> e
    | None -> $"Cannot find %s{ent.FullName} constructor" |> addErrorAndReturnNull com [] None

let emptyGuid () =
    makeStrConst "00000000-0000-0000-0000-000000000000"

/// For a struct union, returns its first case with the default value of each field.
/// For other user-defined value types (structs), returns a constructor call initialized with
/// a zero value for each instance field. Only instance fields are constructor parameters;
/// static fields (from `static let` bindings) are excluded to avoid deep recursion through
/// static field type graphs. Returns None if no constructor is available or the type is
/// not a value type.
let rec private tryZeroValueTypeConstructor (com: ICompiler) (ctx: Context) (t: Type) (ent: Entity) =
    match t, ent.UnionCases with
    | DeclaredType(entRef, genArgs), firstCase :: _ when
        ent.IsValueType && not (FSharp2Fable.Util.isErasedOrStringEnumEntity ent)
        ->
        let genArgsMap =
            Seq.zip (ent.GenericParameters |> List.map (fun p -> p.Name)) genArgs |> Map

        let values =
            firstCase.UnionCaseFields
            |> List.map (fun f -> AST.resolveInlineType genArgsMap f.FieldType |> defaultof com ctx None)

        NewUnion(values, 0, entRef, genArgs) |> makeValue None |> Some
    | _ when ent.IsValueType ->
        tryConstructor com ent
        |> Option.map (fun e ->
            let args =
                if FSharp2Fable.Util.isReplacementCandidate ent.Ref then
                    []
                else
                    ent.FSharpFields
                    |> List.choose (fun f ->
                        if f.IsStatic then
                            None
                        else
                            getZero com ctx f.FieldType |> Some
                    )

            Helper.ConstructorCall(e, t, args)
        )
    | _ -> None

and private getZero (com: ICompiler) (ctx: Context) (t: Type) =
    match t with
    | Boolean -> makeBoolConst false
    | Char -> makeCharConst '\000'
    | String -> makeStrConst "" // TODO: Use null for string?
    | Number(kind, uom) -> NumberConstant(NumberValue.GetZero kind, uom) |> makeValue None
    | Builtin BclTimeOnly when com.Options.JsTemporal -> Helper.LibCall(com, "TimeOnlyTemporal", "minValue", t, [])
    | Builtin BclTimeSpan when com.Options.JsTemporal -> Helper.LibCall(com, "TimeSpanTemporal", "zero", t, [])
    | Builtin(BclTimeSpan | BclTimeOnly) -> TypeCast(makeIntConst 0, t)
    | Builtin BclDateTime as t -> Helper.LibCall(com, dateTimeModule com, "minValue", t, [])
    | Builtin BclDateTimeOffset as t -> Helper.LibCall(com, dateTimeOffsetModule com, "minValue", t, [])
    | Builtin BclDateOnly as t -> Helper.LibCall(com, dateOnlyModule com, "minValue", t, [])
    | Builtin(FSharpSet genArg) as t -> makeSet com ctx None t "Empty" [] genArg
    | Builtin(BclKeyValuePair(k, v)) -> makeTuple None true [ getZero com ctx k; getZero com ctx v ]
    | ListSingleton(CustomOp com ctx None t "get_Zero" [] e) -> e
    | DeclaredType(entRef, _) ->
        com.GetEntity(entRef)
        |> tryZeroValueTypeConstructor com ctx t
        |> Option.defaultValue (Value(Null Any, None)) // null
    | _ -> Value(Null Any, None) // null

and defaultof (com: ICompiler) (ctx: Context) r t =
    match t with
    | Nullable _ -> Value(Null t, r)
    // Non-struct tuples default to null
    | Tuple(args, true) -> NewTuple(args |> List.map (defaultof com ctx r), true) |> makeValue None
    | Boolean
    | Number _
    | Builtin BclTimeSpan
    | Builtin BclDateTime
    | Builtin BclDateTimeOffset
    | Builtin BclDateOnly
    | Builtin BclTimeOnly -> getZero com ctx t
    | Builtin BclGuid -> emptyGuid ()
    | DeclaredType(entRef, _) ->
        let ent = com.GetEntity(entRef)
        // TODO: For BCL types we cannot access the constructor, raise error or warning?
        tryZeroValueTypeConstructor com ctx t ent
        |> Option.defaultWith (fun () ->
            // Null t |> makeValue None
            Helper.LibCall(com, "Util", "defaultOf", t, [], ?loc = r)
        )
    | Char -> makeCharConst '\000'
    // TODO: Fail (or raise warning) if this is an unresolved generic parameter?
    | _ ->
        // Null t |> makeValue None
        Helper.LibCall(com, "Util", "defaultOf", t, [], ?loc = r)

let getOne (com: ICompiler) (ctx: Context) (t: Type) =
    match t with
    | Boolean -> makeBoolConst true
    | Number(kind, uom) -> NumberConstant(NumberValue.GetOne kind, uom) |> makeValue None
    | ListSingleton(CustomOp com ctx None t "get_One" [] e) -> e
    | _ -> makeIntConst 1

let makeAddFunction (com: ICompiler) ctx t =
    let x = makeUniqueIdent com ctx t "x"
    let y = makeUniqueIdent com ctx t "y"

    let body = applyOp com ctx None t Operators.addition [ IdentExpr x; IdentExpr y ]

    Delegate([ x; y ], body, None, Tags.empty)

let makeGenericAdder (com: ICompiler) ctx t =
    objExpr
        [
            "GetZero", getZero com ctx t |> makeDelegate []
            "Add", makeAddFunction com ctx t
        ]

let makeGenericAverager (com: ICompiler) ctx t =
    let divideFn =
        let x = makeUniqueIdent com ctx t "x"
        let i = makeUniqueIdent com ctx (Int32.Number) "i"

        let body = applyOp com ctx None t Operators.divideByInt [ IdentExpr x; IdentExpr i ]

        Delegate([ x; i ], body, None, Tags.empty)

    objExpr
        [
            "GetZero", getZero com ctx t |> makeDelegate []
            "Add", makeAddFunction com ctx t
            "DivideByInt", divideFn
        ]

// The code below is not functional because I was not able to make a clean implementation
// of it using functional approach.
// I believe this is not an issue because the code is more readable than all my functional attempts.
type private MakePojoFromLambdaItem =
    | Property of string * Expr
    | Object of MakePojoFromLambdaContext

and private MakePojoFromLambdaContext(segment: string) =

    // We can't use ResizeArray alias here because it also exist in Fable AST
    member val Children = Collections.Generic.List<MakePojoFromLambdaItem>()

    member val Segment = segment

    member this.AddChildAt(segments: string list, property: string * Expr) =
        let rec add (path: string list) (newProperty: string * Expr) (current: MakePojoFromLambdaContext) =
            match path with
            | [] -> current.Children.Add(Property(newProperty))
            | head :: tailPath ->
                let child =
                    let existingObject =
                        current.Children
                        |> Seq.tryFind (fun c ->
                            match c with
                            | Object b -> b.Segment = head
                            | _ -> false
                        )

                    match existingObject with
                    | Some(Object c) -> c
                    | None ->
                        let newChild = MakePojoFromLambdaContext(head)
                        current.Children.Add(Object(newChild))
                        newChild
                    | _ -> failwith "Should not happen, as 'Some' case can only be an Object at this point"

                add tailPath newProperty child

        add segments property this
        this

let makePojoFromLambda com (arg: Expr) =
    let rec flattenSequential =
        function
        | Sequential statements -> List.collect flattenSequential statements
        | e -> [ e ]

    let typ, genArgs =
        match arg.Type with
        | LambdaType(argType, _) -> argType, Some [ argType ]
        | _ -> Any, None

    match arg with
    | Lambda(_, lambdaBody, _) ->
        let flattened = flattenSequential lambdaBody

        // Returns None on the first unsupported statement, so the caller falls back
        // to the runtime call instead of silently dropping it.
        let rec groupByGetter (acc: MakePojoFromLambdaContext) (body: Expr list) =
            match body with
            | [] -> Some acc
            | head :: tail ->
                match head with
                | Set(IdentExpr _, FieldSet(fieldName), _, value, _) ->
                    let updatedAcc = acc.AddChildAt([], (fieldName, value))
                    groupByGetter updatedAcc tail

                | Set(Get _ as getExpr, FieldSet(fieldName), _, value, _) ->
                    let rec getGetterSegments (acc: string list) (expr: Expr) =
                        match expr with
                        | Get(IdentExpr _, FieldGet(name), _, _) -> name.Name :: acc
                        | Get(expr, FieldGet(name), _, _) -> getGetterSegments (name.Name :: acc) expr
                        | _ -> acc

                    let updatedAcc =
                        let getterSegments = getGetterSegments [] getExpr
                        acc.AddChildAt(getterSegments, (fieldName, value))

                    // This is a nested property
                    groupByGetter updatedAcc tail

                // Assigning to a non-property interface member (a plain abstract method
                // declared without `with get, set`) is invalid F#: the compiler rejects it
                // with `FS0971: Undefined value 'copyOfStruct'`. Fable's FCS fork doesn't
                // surface that diagnostic, instead handing us the address of a throwaway
                // local (`&copyOfStruct`) compiled as `let addr = FSharpRef(...) in addr.contents <- value`.
                | Let(addrIdent,
                      Call(Import(importInfo, _, _), callInfo, _, _),
                      Set(IdentExpr setIdent, ExprSet _, _, _, r)) when
                    importInfo.Selector = "FSharpRef"
                    && List.contains "new" callInfo.Tags
                    && setIdent.Name = addrIdent.Name
                    ->
                    "Cannot set a non-property member in 'jsOptions'. Declare the interface member as a settable property, e.g. `abstract X: T with get, set`."
                    |> addError com [] r

                    groupByGetter acc tail

                // Anything else (dynamic sets, loops, conditionals, etc.) can't be inlined.
                | _ -> None

        let rec mapToExpression (node: MakePojoFromLambdaItem) =
            match node with
            | Property(name, value) -> objValue (name, value)
            | Object b ->
                let mappedChildren = b.Children |> Seq.map mapToExpression |> Seq.toList
                objValue (b.Segment, ObjectExpr(mappedChildren, Any, None))

        // Note: If the user mix nested getter and jsOptions then the last one will bein effect
        // We could try to generate a warning/error in this case but it seems complicated for little gain
        match groupByGetter (MakePojoFromLambdaContext("/")) flattened with
        | None -> None
        | Some root ->
            if root.Children.Count = 0 then
                None
            else
                root.Children |> Seq.map mapToExpression |> Seq.toList |> Some
    | _ -> None
    |> Option.map (fun members -> TypeCast(ObjectExpr(members, Any, None), typ))
    |> Option.defaultWith (fun () ->
        // TODO: Do we want to support nested getters here too?
        // This could be complex because here the user can mix any code
        // so it can be difficult to detect the pattern we want
        Helper.LibCall(com, "Util", "jsOptions", typ, [ arg ], ?genArgs = genArgs)
    )

let makePojo (com: Compiler) caseRule keyValueList =
    let makeObjMember caseRule name values =
        let value =
            match values with
            | [] -> makeBoolConst true
            | [ value ] -> value
            | values -> Value(NewArray(ArrayValues values, Any, MutableArray), None)

        objValue (Naming.applyCaseRule caseRule name, value)

    // let rec findKeyValueList scope identName =
    //     match scope with
    //     | [] -> None
    //     | (_,ident2,expr)::prevScope ->
    //         if identName = ident2.Name then
    //             match expr with
    //             | Some(ArrayOrListLiteral(kvs,_)) -> Some kvs
    //             | Some(MaybeCasted(IdentExpr ident)) -> findKeyValueList prevScope ident.Name
    //             | _ -> None
    //         else findKeyValueList prevScope identName

    let caseRule =
        match caseRule with
        | Some(NumberConst(NumberValue.Int32 rule, _)) -> Some rule
        | _ -> None
        |> Option.map enum
        |> Option.defaultValue Fable.Core.CaseRules.None

    match keyValueList with
    | ArrayOrListLiteral(kvs, _) -> Some kvs
    // | MaybeCasted(IdentExpr ident) -> findKeyValueList ctx.Scope ident.Name
    | _ -> None
    |> Option.bind (fun kvs ->
        (kvs, Some [])
        ||> List.foldBack (fun m acc ->
            match acc, m with
            // Try to get the member key and value at compile time for unions and tuples
            | Some acc, MaybeCasted(Value(NewUnion(values, uci, ent, _), _)) ->
                let uci = com.GetEntity(ent).UnionCases |> List.item uci
                let name = defaultArg uci.CompiledName uci.Name
                makeObjMember caseRule name values :: acc |> Some
            | Some acc, MaybeCasted(Value(NewTuple((StringConst name) :: values, _), _)) ->
                match values with
                | [ MaybeCasted(Value(NewOption(None, _, _), _)) ] -> Some acc
                | values ->
                    // Don't change the case for tuples in disguise
                    makeObjMember Core.CaseRules.None name values :: acc |> Some
            | _ -> None
        )
    )
    |> Option.map (fun members -> ObjectExpr(members, Any, None))

let injectArg (com: ICompiler) (ctx: Context) r moduleName methName (genArgs: Type list) args =
    let injectArgInner args (injectType, injectGenArgIndex) =
        let fail () =
            $"Cannot inject arg to %s{moduleName}.%s{methName} (genArgs %A{genArgs} - expected index %i{injectGenArgIndex})"
            |> addError com ctx.InlinePath r

            args

        match List.tryItem injectGenArgIndex genArgs with
        | None -> fail ()
        | Some genArg ->
            match injectType with
            | Types.icomparerGeneric -> args @ [ makeComparer com ctx genArg ]
            | Types.iequalityComparerGeneric -> args @ [ makeEqualityComparer com ctx genArg ]
            | Types.arrayCons ->
                match genArg with
                // We don't have a module for ResizeArray so let's assume the kind is MutableArray
                | TypedArrayCompatible com MutableArray consName -> args @ [ makeIdentExpr consName ]
                | _ -> args
            | Types.adder -> args @ [ makeGenericAdder com ctx genArg ]
            | Types.averager -> args @ [ makeGenericAverager com ctx genArg ]
            | _ -> fail ()

    Map.tryFind moduleName ReplacementsInject.fableReplacementsModules
    |> Option.bind (Map.tryFind methName)
    |> function
        | None -> args
        | Some injectInfo -> injectArgInner args injectInfo

let tryOp com r t op args =
    Helper.LibCall(com, "Option", "tryOp", t, op :: args, ?loc = r)

let tryCoreOp com r t coreModule coreMember args =
    let op = Helper.LibValue(com, coreModule, coreMember, Any)
    tryOp com r t op args

let fableCoreLib (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let fixDynamicImportPath =
        function
        | Value(StringConstant path, r) when path.EndsWith(".fs", StringComparison.Ordinal) ->
            let fileExt = com.Options.FileExtension
            Value(StringConstant(Path.ChangeExtension(path, fileExt)), r)
        | path -> path

    match i.DeclaringEntityFullName, i.CompiledName with
    | _, UniversalFableCoreHelpers com ctx r t i args error expr -> Some expr

    // Extensions
    | _, "Async.AwaitPromise.Static" -> Helper.LibCall(com, "Async", "awaitPromise", t, args, ?loc = r) |> Some
    | _, "Async.StartAsPromise.Static" -> Helper.LibCall(com, "Async", "startAsPromise", t, args, ?loc = r) |> Some
    | _, "FormattableString.GetStrings" -> getFieldWith r t thisArg.Value "strs" |> Some

    | "Fable.Core.Testing.Assert", _ ->
        match i.CompiledName with
        | "AreEqual" -> Helper.LibCall(com, "Util", "assertEqual", t, args, ?loc = r) |> Some
        | "NotEqual" -> Helper.LibCall(com, "Util", "assertNotEqual", t, args, ?loc = r) |> Some
        | _ -> None
    | "Fable.Core.Reflection", meth -> Helper.LibCall(com, "Reflection", meth, t, args, ?loc = r) |> Some
    | "Fable.Core.Compiler", meth ->
        match meth with
        | "version" -> makeStrConst Literals.VERSION |> Some
        | "majorMinorVersion" ->
            try
                let m = System.Text.RegularExpressions.Regex.Match(Literals.VERSION, @"^\d+\.\d+")

                float m.Value |> makeFloatConst |> Some
            with _ ->
                "Cannot parse compiler version"
                |> addErrorAndReturnNull com ctx.InlinePath r
                |> Some
        | "debugMode" -> makeBoolConst com.Options.DebugMode |> Some
        | "typedArrays" -> makeBoolConst com.Options.TypedArrays |> Some
        | "extension" -> makeStrConst com.Options.FileExtension |> Some
        | "triggeredByDependency" -> makeBoolConst com.Options.TriggeredByDependency |> Some
        | "isDotnet" -> makeBoolConst false |> Some
        | "isJavaScript" -> makeBoolConst (com.Options.Language = JavaScript) |> Some
        | "isTypeScript" -> makeBoolConst (com.Options.Language = TypeScript) |> Some
        | "isPython" -> makeBoolConst (com.Options.Language = Python) |> Some
        | "isDart" -> makeBoolConst (com.Options.Language = Dart) |> Some
        | "isRust" -> makeBoolConst (com.Options.Language = Rust) |> Some
        | "isPhp" -> makeBoolConst (com.Options.Language = Php) |> Some
        | "isBeam" -> makeBoolConst (com.Options.Language = Beam) |> Some
        | _ -> None
    | "Fable.Core.JS", ("js" | "expr_js" as meth) ->
        let isStatement = meth <> "expr_js"

        match args with
        | RequireStringConstOrTemplate com ctx r template :: _ -> emitTemplate r t [] isStatement template |> Some
        | _ -> None
    | "Fable.Core.JsInterop", meth ->
        match meth, args with
        | "importDynamic", [ path ] ->
            let path = fixDynamicImportPath path
            Helper.GlobalCall("import", t, [ path ], ?loc = r) |> Some
        | "emitJsTopDirectivePrologue", [ StringConst arg ] ->
            "\"" + arg + "\"" |> emit r t [] false |> withTag "topDirectiveProloge" |> Some
        | "emitJsDirectivePrologue", [ StringConst arg ] -> "\"" + arg + "\"" |> emit r t [] false |> Some
        | "importValueDynamic", [ MaybeInScope ctx arg ] ->
            let dynamicImport selector path apply =
                let path = fixDynamicImportPath path
                let import = Helper.GlobalCall("import", t, [ path ], ?loc = r)

                match selector with
                | StringConst "*" -> import
                | selector ->
                    let selector =
                        let m = makeIdent "m"

                        Delegate([ m ], Get(IdentExpr m, ExprGet selector, Any, None) |> apply, None, Tags.empty)

                    Helper.InstanceCall(import, "then", t, [ selector ])

            match arg with
            // TODO: Check this is not a fable-library import?
            | Import(info, _, _) -> dynamicImport (makeStrConst info.Selector) (makeStrConst info.Path) id |> Some
            | NestedLambda(args, Call(Import(importInfo, _, _), callInfo, _, _), None) when argEquals args callInfo.Args ->
                dynamicImport (makeStrConst importInfo.Selector) (makeStrConst importInfo.Path) id
                |> Some
            | Call(Import(importInfo, _, _), callInfo, t, r) ->
                dynamicImport (makeStrConst importInfo.Selector) (makeStrConst importInfo.Path) (makeCall r t callInfo)
                |> Some
            | _ ->
                "The imported value is not coming from a different file"
                |> addErrorAndReturnNull com ctx.InlinePath r
                |> Some
        | Naming.StartsWith "import" suffix, _ ->
            match suffix, args with
            | "Member", [ RequireStringConst com ctx r path ] ->
                makeImportUserGenerated r t Naming.placeholder path |> Some
            | "Default", [ RequireStringConst com ctx r path ] -> makeImportUserGenerated r t "default" path |> Some
            | "SideEffects", [ RequireStringConst com ctx r path ] -> makeImportUserGenerated r t "" path |> Some
            | "All", [ RequireStringConst com ctx r path ] -> makeImportUserGenerated r t "*" path |> Some
            | _, [ RequireStringConst com ctx r selector; RequireStringConst com ctx r path ] ->
                makeImportUserGenerated r t selector path |> Some
            | _ -> None
        // Dynamic casting, erase
        | "op_BangHat", [ arg ] -> TypeCast(arg, t) |> Some
        | "op_BangBang", [ arg ] ->
            match arg, i.GenericArgs with
            | IsNewAnonymousRecord(_, exprs, fieldNames, _, _, _), [ _; DeclaredType(ent, []) ] ->
                let ent = com.GetEntity(ent)

                if ent.IsInterface then
                    AnonRecords.fitsInInterface com r exprs fieldNames ent
                    |> function
                        | Error errors ->
                            errors
                            |> List.iter (fun (range, error) -> addWarning com ctx.InlinePath range error)

                            TypeCast(arg, t) |> Some
                        | Ok() -> TypeCast(arg, t) |> Some
                else
                    Some arg
            | _ -> Some arg
        | "op_Dynamic", [ left; memb ] -> getExpr r t left memb |> Some
        | "op_DynamicAssignment", [ callee; prop; MaybeLambdaUncurriedAtCompileTime value ] ->
            setExpr r callee prop value |> Some
        | ("op_Dollar" | "createNew" as m), callee :: args ->
            let args = destructureTupleArgs args

            if m = "createNew" then
                "new $0($1...)"
            else
                "$0($1...)"
            |> emitExpr r t (callee :: args)
            |> Some
        | Naming.StartsWith "emitJs" rest, [ args; macro ] ->
            match macro with
            | RequireStringConstOrTemplate com ctx r template ->
                let args = destructureTupleArgs [ args ]
                let isStatement = rest = "Statement"
                emitTemplate r t args isStatement template |> Some
        | "op_EqualsEqualsGreater", [ name; MaybeLambdaUncurriedAtCompileTime value ] ->
            makeTuple r true [ name; value ] |> Some
        | "createObj", _ -> Helper.LibCall(com, "Util", "createObj", Any, args) |> withTag "pojo" |> Some
        | "keyValueList", [ caseRule; keyValueList ] ->
            // makePojo com ctx caseRule keyValueList
            let args = [ keyValueList; caseRule ]

            Helper.LibCall(com, "MapUtil", "keyValueList", Any, args)
            |> withTag "pojo"
            |> Some
        | "toPlainJsObj", _ ->
            let emptyObj = ObjectExpr([], t, None)

            Helper.GlobalCall("Object", Any, emptyObj :: args, memb = "assign", ?loc = r)
            |> Some
        | "jsOptions", [ arg ] -> makePojoFromLambda com arg |> Some
        | "jsThis", _ -> emitExpr r t [] "this" |> Some
        | "jsConstructor", _ ->
            match (genArg com ctx r 0 i.GenericArgs) with
            | DeclaredType(ent, _) -> com.GetEntity(ent) |> constructor com |> Some
            | _ ->
                "Only declared types define a function constructor in JS"
                |> addError com ctx.InlinePath r

                None
        | "createEmpty", _ -> TypeCast(objExpr [], t) |> Some
        // Deprecated methods
        | "ofJson", _ -> Helper.GlobalCall("JSON", t, args, memb = "parse", ?loc = r) |> Some
        | "toJson", _ -> Helper.GlobalCall("JSON", t, args, memb = "stringify", ?loc = r) |> Some
        | ("inflate" | "deflate"), _ -> List.tryHead args
        | _ -> None
    | "Fable.Core.JSX", meth ->
        match meth with
        | "create" -> Helper.LibCall(com, "JSX", "create", t, args, ?loc = r) |> withTag "jsx" |> Some
        | "spread" ->
            Helper.LibCall(com, "JSX", "spread", t, args, ?loc = r)
            |> withTag "jsx-spread"
            |> Some
        | "html"
        | "jsx" ->
            Helper.LibCall(com, "JSX", "html", t, args, ?loc = r)
            |> withTag "jsx-template"
            |> Some
        | "text" -> TypeCast(args.Head, t) |> Some
        | "nothing" -> makeNullTyped t |> Some
        | _ -> None
    | _ -> None

let refCells (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | "get_Value", Some callee, _ -> getRefCell com r t callee |> Some
    | "set_Value", Some callee, [ value ] -> setRefCell com r callee value |> Some
    | _ -> None

let getMangledNames (i: CallInfo) (thisArg: Expr option) =
    let isStatic = Option.isNone thisArg
    let pos = i.DeclaringEntityFullName.LastIndexOf('.')

    let moduleName =
        i.DeclaringEntityFullName.Substring(0, pos).Replace("Microsoft.", "")

    let entityName =
        i.DeclaringEntityFullName.Substring(pos + 1)
        |> FSharp2Fable.Helpers.cleanNameAsJsIdentifier

    let memberName = i.CompiledName |> FSharp2Fable.Helpers.cleanNameAsJsIdentifier

    let mangledName =
        Naming.buildNameWithoutSanitationFrom entityName isStatic memberName i.OverloadSuffix

    moduleName, mangledName

let bclType (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | "ToString", Some callee, [] -> Helper.InstanceCall(callee, "toString", t, args, ?loc = r) |> Some
    | "GetHashCode", Some callee, [] -> Helper.InstanceCall(callee, i.CompiledName, t, args, ?loc = r) |> Some
    | "Equals", Some callee, [ other ] -> Helper.InstanceCall(callee, i.CompiledName, t, args, ?loc = r) |> Some
    | _ ->
        let moduleName, mangledName = getMangledNames i thisArg

        let args =
            match thisArg with
            | Some callee -> callee :: FSharp2Fable.Util.dropUnitCallArg com args i.SignatureArgTypes None
            | _ -> args

        Helper.LibCall(com, moduleName, mangledName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some

let listCollector (com: ICompiler) (_: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", None ->
        Helper.LibCall(com, "FSharp.Core.CompilerServices", "ListCollector$1", t, [], isConstructor = true, ?loc = r)
        |> Some
    | meth, Some callee ->
        Helper.InstanceCall(callee, meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let fsharpModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName, mangledName = getMangledNames i thisArg

    Helper.LibCall(com, moduleName, mangledName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
    |> Some

/// Matches printf("constant") where constant has no format specifiers.
/// These can be passed directly to console.log/error instead of going through toConsole.
let (|PrintfNoFormatSpecifiers|_|) (arg: Expr) =
    match arg with
    | MaybeCasted(Call(Import({ Selector = "printf" }, _, _), callInfo, _, _)) ->
        match callInfo.Args with
        | [ Value(StringConstant str, _) ] when not (str.Contains("%")) -> Some str
        | _ -> None
    | _ -> None

// The fallback only runs for a nullish read, and every out-of-bounds read is nullish
let readAtCallSite (com: ICompiler) r t container idx (fallback: Expr) =
    let rec canRepeat e =
        match e with
        | IdentExpr _
        | Value((StringConstant _ | NumberConstant _ | CharConstant _ | BoolConstant _), _) -> true
        | TypeCast(e, _) -> canRepeat e
        | Get(e, FieldGet info, _, _) -> not info.CanHaveSideEffects && canRepeat e
        | _ -> false

    let rec canRepeatIndex e =
        match e with
        | Operation(Binary(_, left, right), _, Number _, _) -> canRepeatIndex left && canRepeatIndex right
        | TypeCast(e, _) -> canRepeatIndex e
        | Call(Get(IdentExpr { Name = "Math" }, FieldGet { Name = "imul" }, _, _), { Args = args }, _, _) ->
            List.forall canRepeatIndex args
        | e -> canRepeat e

    let canRepeatContainer e =
        match e with
        | IndexedReadOrFallback(container, idx, _) -> canRepeat container && canRepeat idx
        | e -> canRepeat e

    if canRepeatContainer container && canRepeatIndex idx then
        makeIndexedReadOrFallback r t container idx fallback
    else
        fallback

let (|InterpolatedPrintf|_|) (arg: Expr) =
    match arg with
    | MaybeCasted(Call(Import({ Selector = "interpolatedPrintf" }, _, _), callInfo, _, _)) ->
        match callInfo.Args with
        | [ _; text ] -> Some text
        | _ -> None
    | _ -> None

// A `*` width takes the printer argument before the one of its specifier; `%a` and `%.*` throw at runtime and are not counted
let private shortestSingleFormatSpecs (format: string) (printer: Type) =
    let rec argTypes typ =
        match typ with
        | LambdaType(argType, returnType) -> argType :: argTypes returnType
        | _ -> []

    let specs =
        Regex.Matches(format, @"(?<!%)%[0+\- ]*(\*|\d+)?(?:\.\d+)?\w")
        |> Seq.cast<Match>

    (([], argTypes printer), Seq.indexed specs)
    ||> Seq.fold (fun (indexes, argTypes) (index, spec) ->
        let argTypes =
            match argTypes with
            | _ :: argTypes when spec.Groups[1].Value = "*" -> argTypes
            | argTypes -> argTypes

        match argTypes with
        | argType :: argTypes when isShortestSingleFormat spec.Value argType -> index :: indexes, argTypes
        | _ :: argTypes -> indexes, argTypes
        | [] -> indexes, []
    )
    |> fst
    |> List.rev

let fsFormat (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let unwrapInterpolated =
        function
        | InterpolatedPrintf text -> text
        | arg -> arg

    let consoleCall consoleMember libMember args =
        let args = List.map unwrapInterpolated args

        match args with
        | [ PrintfNoFormatSpecifiers str ] ->
            Helper.GlobalCall("console", t, [ makeStrConst str ], memb = consoleMember, ?loc = r)
            |> Some
        | _ ->
            Helper.LibCall(com, "String", libMember, t, args, i.SignatureArgTypes, ?loc = r)
            |> Some

    match i.CompiledName, thisArg, args with
    | "get_Value", Some callee, _ -> getFieldWith None t callee "input" |> Some
    | "PrintFormatToStringThen", _, _ ->
        match args with
        | [ _ ] ->
            Helper.LibCall(com, "String", "toText", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | [ cont; InterpolatedPrintf text ] -> curriedApply r t cont [ text ] |> Some
        | [ cont; fmt ] -> Helper.InstanceCall(fmt, "cont", t, [ cont ]) |> Some
        | _ -> None
    | "PrintFormatToString", _, _ ->
        match List.map unwrapInterpolated args with
        | [ template ] when template.Type = String -> Some template
        | _ ->
            Helper.LibCall(com, "String", "toText", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
    | "PrintFormatLine", _, _ -> consoleCall "log" "toConsole" args
    | ("PrintFormatToError" | "PrintFormatLineToError"), _, _ -> consoleCall "error" "toConsoleError" args
    | ("PrintFormatToTextWriter" | "PrintFormatLineToTextWriter"), _, _ :: args ->
        // addWarning com ctx.FileName r "fprintfn will behave as printfn"
        consoleCall "log" "toConsole" args
    | "PrintFormat", _, _ ->
        // addWarning com ctx.FileName r "Printf will behave as printfn"
        consoleCall "log" "toConsole" args
    | "PrintFormatThen", _, arg :: InterpolatedPrintf text :: _ -> curriedApply r t arg [ text ] |> Some
    | "PrintFormatThen", _, arg :: callee :: _ -> Helper.InstanceCall(callee, "cont", t, [ arg ]) |> Some
    | "PrintFormatToStringThenFail", _, _ ->
        let args = List.map unwrapInterpolated args

        Helper.LibCall(com, "String", "toFail", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("PrintFormatToStringBuilder" | "PrintFormatToStringBuilderThen"), // Printf.kbprintf
      _,
      _ -> fsharpModule com ctx r t i thisArg args
    | ".ctor", _, str :: (Value(NewArray(ArrayValues templateArgs, _, _), _) as values) :: _ ->
        let text =
            match makeStringTemplateFrom com [| "%s"; "%i" |] templateArgs str with
            | Some v -> makeValue r v
            | None ->
                // Try to build a StringTemplate where formatted values are individually wrapped
                // in String.interpolate calls. This keeps the AST as a StringTemplate (rather than
                // a single runtime interpolate call) so that JSX templates can still use it.
                match makeStringTemplateFromAllowingFormat com [| "%s"; "%i" |] templateArgs str with
                | Some v -> makeValue r v
                | None ->
                    Helper.LibCall(com, "String", "interpolate", String, [ str; values ], i.SignatureArgTypes, ?loc = r)

        Helper.LibCall(com, "String", "interpolatedPrintf", t, [ str; text ], ?loc = r)
        |> Some
    | ".ctor", _, arg :: _ ->
        let singles =
            match arg, t with
            | StringConst format, DeclaredType(_, printer :: _) ->
                match shortestSingleFormatSpecs format printer with
                | [] -> []
                | indexes -> [ makeSingleFormatSpecs indexes ]
            | _ -> []

        Helper.LibCall(com, "String", "printf", t, arg :: singles, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let operators (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let math r t (args: Expr list) argTypes methName =
        let meth = Naming.lowerFirst methName
        Helper.GlobalCall("Math", t, args, argTypes, memb = meth, ?loc = r)

    match i.CompiledName, args with
    | ("DefaultArg" | "DefaultValueArg"), [ opt; defValue ] ->
        match opt with
        | MaybeInScope ctx (Value(NewOption(opt, _, _), _)) ->
            match opt with
            | Some value -> Some value
            | None -> Some defValue
        | _ ->
            Helper.LibCall(com, "Option", "defaultArg", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
            |> Some
    | ("PrintValue" | "PrintValueLine" as meth), [ arg ] ->
        if meth = "PrintValue" then
            WarningCodes.printBehavesAsPrintn |> addWarningWithCode com ctx.InlinePath r

        Helper.GlobalCall("console", t, [ stringOperator com ctx r [ arg ] ], memb = "log", ?loc = r)
        |> Some
    | "DefaultAsyncBuilder", _ -> makeImportLib com t "singleton" "AsyncBuilder" |> Some
    // Erased operators.
    // KeyValuePair is already compiled as a tuple
    | ("KeyValuePattern" | "Identity" | "Box" | "Unbox" | "ToEnum"), [ arg ] -> TypeCast(arg, t) |> Some
    // Quotation splice: %expr inside a quotation. The arg is already a QuotExpr at runtime.
    | ("SpliceExpression" | "SpliceUntypedExpression"), [ arg ] -> Some arg
    // Cast to unit to make sure nothing is returned when wrapped in a lambda, see #1360
    | "Ignore", _ -> TypeCast(args.Head, Unit) |> Some
    // Number and String conversions
    | ("ToSByte" | "ToByte" | "ToInt8" | "ToUInt8" | "ToInt16" | "ToUInt16" | "ToInt" | "ToUInt" | "ToInt32" | "ToUInt32"),
      _ -> toInt com ctx r t args |> Some
    | ("ToInt64" | "ToUInt64" | "ToIntPtr" | "ToUIntPtr"), _ -> toLong com ctx r t args |> Some
    // Unlike Double.Parse, FSharp.Core's float and float32 remove underscores
    | ("ToSingle" | "ToDouble"), [ ExprType String as str ] ->
        Helper.LibCall(com, "Double", "parseIgnoringUnderscores", t, [ str ], ?loc = r)
        |> roundToFloat32 r t
        |> Some
    | ("ToSingle" | "ToDouble"), _ -> toFloat com ctx r t args |> Some
    | "ToDecimal", _ -> toDecimal com ctx r t args |> Some
    | "ToChar", _ -> toChar com ctx r args.Head |> Some
    | "ToString", _ -> stringOperator com ctx r args |> Some
    | "CreateSequence", [ xs ] -> TypeCast(xs, t) |> Some
    | ("CreateDictionary" | "CreateReadOnlyDictionary"), [ arg ] -> makeDictionary com ctx r t arg |> Some
    | "CreateSet", _ -> (genArg com ctx r 0 i.GenericArgs) |> makeSet com ctx r t "OfSeq" args |> Some
    // Ranges
    | ("op_Range" | "op_RangeStep"), _ ->
        let genArg = genArg com ctx r 0 i.GenericArgs

        let addStep args =
            match args with
            | [ first; last ] -> [ first; getOne com ctx genArg; last ]
            | _ -> args

        let modul, meth, args =
            match genArg with
            | Char -> "Range", "rangeChar", args
            | Number(Int64, _) -> "Range", "rangeInt64", addStep args
            | Number(UInt64, _) -> "Range", "rangeUInt64", addStep args
            | Number(Decimal, _) -> "Range", "rangeDecimal", addStep args
            | Number(Float32, _) -> "Range", "rangeSingle", addStep args
            | Number(Float64, _) -> "Range", "rangeFloat", addStep args
            | Number(Numbers _, _) -> "Range", "rangeDouble", addStep args
            | Number(BigIntegers _, _) -> "Range", "rangeBigInt", addStep args
            | x -> FableError "Unsupported range type: %A{x}" |> raise

        Helper.LibCall(com, modul, meth, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    // Pipes and composition
    | "op_PipeRight", [ x; f ] -> pipeRight com ctx r t [ x ] f |> Some
    | "op_PipeLeft", [ f; x ] -> curriedApply r t f [ x ] |> Some
    | "op_PipeRight2", [ x; y; f ] -> pipeRight com ctx r t [ x; y ] f |> Some
    | "op_PipeLeft2", [ f; x; y ] -> curriedApply r t f [ x; y ] |> Some
    | "op_PipeRight3", [ x; y; z; f ] -> pipeRight com ctx r t [ x; y; z ] f |> Some
    | "op_PipeLeft3", [ f; x; y; z ] -> curriedApply r t f [ x; y; z ] |> Some
    | "op_ComposeRight", [ f1; f2 ] -> compose com ctx r t f1 f2 |> Some
    | "op_ComposeLeft", [ f2; f1 ] -> composeLeft com ctx r t f2 f1 |> Some
    // Strings
    | ("PrintFormatToString" | "PrintFormatToStringThen" | "PrintFormat" | "PrintFormatLine" | "PrintFormatToError" | "PrintFormatLineToError" | "PrintFormatThen" | "PrintFormatToStringThenFail" | "PrintFormatToStringBuilder" | "PrintFormatToStringBuilderThen"), // Printf.kbprintf
      _ -> fsFormat com ctx r t i thisArg args
    | "FailurePattern", [ exn ] -> Helper.LibCall(com, "Util", "failurePattern", t, [ exn ], ?loc = r) |> Some
    | ("Failure" | "LazyPattern" | "Lock" | "NullArg" | "Using"), _ -> fsharpModule com ctx r t i thisArg args
    // Thrown at the call site so V8 sees a non-returning branch rather than a call
    | ("InvalidArg" | "InvalidOp"), _ -> fsharpModule com ctx r t i thisArg args |> Option.map (makeThrow r t)
    | ("IsNullV" | "NonNull" | "NonNullV" | "NullMatchPattern" | "NullValueMatchPattern" | "NonNullQuickPattern" | "NonNullQuickValuePattern" | "WithNull" | "WithNullV" | "NullV" | "NullArgCheck"),
      _ -> fsharpModule com ctx r t i thisArg args
    // Exceptions
    | "FailWith", [ msg ] -> makeThrow r t (error com msg) |> Some
    | "Raise", [ arg ] -> makeThrow r t arg |> Some
    | "Reraise", _ ->
        match ctx.CaughtException with
        | Some ex -> makeThrow r t (IdentExpr ex) |> Some
        | None ->
            "`reraise` used in context where caught exception is not available, please report"
            |> addError com ctx.InlinePath r

            makeThrow r t (error com (str "")) |> Some
    // Math functions
    // TODO: optimize square pow: x * x
    | "PowInteger", [ ExprType(Number(Integers kind, _)); _ ] ->
        let _, _, unsigned, bitsize = getParseParams kind
        let args = args @ [ makeBoolConst unsigned; makeIntConst bitsize ]

        Helper.LibCall(com, "Int32", "pown", t, args, ?loc = r) |> Some
    | "PowInteger", [ ExprType(Number(BigInt, _)); _ ] ->
        Helper.LibCall(com, "BigInt", "pown", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "PowInteger", [ ExprType(Number(BigIntegers kind, _)); _ ] ->
        let bits, signed = getBigIntegerParams kind
        let args = makeIntConst bits :: args @ [ makeBoolConst signed ]

        Helper.LibCall(com, "BigInt", "pownIntN", t, args, ?loc = r) |> Some
    | "Pow", _
    | "PowInteger", _
    | "op_Exponentiation", _ ->
        let argTypes = args |> List.map (fun a -> a.Type)

        match argTypes with
        | Number(Decimal, _) :: _ ->
            Helper.LibCall(com, "Decimal", "pow", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | CustomOp com ctx r t "Pow" args e -> Some e
        | _ -> math r t args i.SignatureArgTypes "pow" |> Some
    | ("Ceiling" | "Floor" as meth), _ ->
        let meth = Naming.lowerFirst meth

        match args with
        | ExprType(Number(Decimal, _)) :: _ ->
            Helper.LibCall(com, "Decimal", meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            let meth =
                if meth = "ceiling" then
                    "ceil"
                else
                    meth

            math r t args i.SignatureArgTypes meth |> Some
    | "Log", [ arg1; arg2 ] ->
        // "Math.log($0) / Math.log($1)"
        let dividend = math None t [ arg1 ] (List.take 1 i.SignatureArgTypes) "log"

        let divisor = math None t [ arg2 ] (List.skip 1 i.SignatureArgTypes) "log"

        makeBinOp r t dividend divisor BinaryDivide |> Some
    | "Abs", _ ->
        match args with
        | ExprType(Number(Decimal, _)) :: _ ->
            Helper.LibCall(com, "Decimal", "abs", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | ExprType(Number((Int64 | NativeInt | Int128 as kind), _)) :: _ ->
            let bits, _ = getBigIntegerParams kind

            Helper.LibCall(com, "BigInt", "absIntN", t, makeIntConst bits :: args, ?loc = r)
            |> Some
        | ExprType(Number(BigIntegers _, _)) :: _ ->
            Helper.LibCall(com, "BigInt", "abs", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | ExprType(Number((Int8 | Int16 | Int32 as kind), _)) :: _ ->
            let _, _, _, bitsize = getParseParams kind

            Helper.LibCall(com, "Int32", "abs", t, args @ [ makeIntConst bitsize ], ?loc = r)
            |> Some
        | _ -> math r t args i.SignatureArgTypes i.CompiledName |> Some
    | ("Acos" | "Asin" | "Atan" | "Atan2" | "Cos" | "Cosh" | "Exp" | "Log" | "Log2" | "Log10" | "Sin" | "Sinh" | "Sqrt" | "Tan" | "Tanh"),
      _ ->
        match args with
        | ExprType(Number(_, _)) :: _ -> math r t args i.SignatureArgTypes i.CompiledName |> Some
        | _ -> applyOp com ctx r t i.CompiledName args |> Some
    | "Round", _ ->
        match args with
        | ExprType(Number(Decimal, _)) :: _ -> roundCall com r t "Decimal" i args |> Some
        | _ -> roundCall com r t "Util" i args |> Some
    | "Truncate", _ ->
        match args with
        | ExprType(Number(Decimal, _)) :: _ ->
            Helper.LibCall(com, "Decimal", "truncate", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            Helper.GlobalCall("Math", t, args, i.SignatureArgTypes, memb = "trunc", ?loc = r)
            |> Some
    | "Sign", _ ->
        let args = toFloat com ctx r t args |> List.singleton

        Helper.LibCall(com, "Util", "sign", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "DivRem", _ ->
        match i.SignatureArgTypes with
        | Number(BigIntegers _, _) :: _ ->
            Helper.LibCall(com, "BigInt", "divRem", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | _ ->
            Helper.LibCall(com, "Int32", "divRem", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
    // Numbers
    | ("Infinity" | "InfinitySingle"), _ -> Helper.GlobalIdent("Number", "POSITIVE_INFINITY", t, ?loc = r) |> Some
    | ("NaN" | "NaNSingle"), _ -> Helper.GlobalIdent("Number", "NaN", t, ?loc = r) |> Some
    | "Fst", [ tup ] -> Get(tup, TupleIndex 0, t, r) |> Some
    | "Snd", [ tup ] -> Get(tup, TupleIndex 1, t, r) |> Some
    // Reference
    | "op_Dereference", [ arg ] -> getRefCell com r t arg |> Some
    | "op_ColonEquals", [ o; v ] -> setRefCell com r o v |> Some
    | "Ref", [ arg ] -> makeRefCellFromValue com r arg |> Some
    | ("Increment" | "Decrement"), [ arg ] ->
        let opName =
            if i.CompiledName = "Increment" then
                Operators.addition
            else
                Operators.subtraction

        let update cell =
            let current = getRefCell com None Int32.Number cell

            applyOp com ctx None Int32.Number opName [ current; makeIntConst 1 ]
            |> setRefCell com r cell

        match arg with
        | IdentExpr _ -> update arg |> Some
        | _ ->
            let ident = makeUniqueIdent com ctx arg.Type "refCell"
            Let(ident, arg, update (IdentExpr ident)) |> Some
    // Concatenates two lists
    | "op_Append", _ ->
        Helper.LibCall(com, "List", "append", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | (Operators.inequality | "Neq"), [ left; right ] -> equals com ctx r false left right |> Some
    | (Operators.equality | "Eq"), [ left; right ] -> equals com ctx r true left right |> Some
    | "IsNull", [ arg ] -> nullCheck r true arg |> Some
    | "IsNotNull", [ arg ] -> nullCheck r false arg |> Some
    | "Hash", [ arg ] -> structuralHash com r arg |> Some
    // Comparison
    | "Compare", [ left; right ] -> compare com ctx r left right |> Some
    | (Operators.lessThan | "Lt"), [ left; right ] -> booleanCompare com ctx r left right BinaryLess |> Some
    | (Operators.lessThanOrEqual | "Lte"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryLessOrEqual |> Some
    | (Operators.greaterThan | "Gt"), [ left; right ] -> booleanCompare com ctx r left right BinaryGreater |> Some
    | (Operators.greaterThanOrEqual | "Gte"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryGreaterOrEqual |> Some
    | ("Min" | "Max" | "MinMagnitude" | "MaxMagnitude" | "Clamp" as meth), _ ->
        let meth = Naming.lowerFirst meth

        match args with
        | ExprType(Number(Decimal, _)) :: _ ->
            Helper.LibCall(com, "Decimal", meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | ExprType(Number(BigIntegers _, _)) :: _ ->
            Helper.LibCall(com, "BigInt", meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | ExprType(Number _) :: _ ->
            Helper.LibCall(com, "Double", meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            let f = makeComparerFunction com ctx t

            Helper.LibCall(com, "Util", meth, t, f :: args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
            |> Some
    | "Not", [ operand ] -> // TODO: Check custom operator?
        makeUnOp r t operand UnaryNot |> Some
    | Patterns.SetContains Operators.standardSet, _ -> applyOp com ctx r t i.CompiledName args |> Some
    // Type info
    | "TypeOf", _ ->
        (genArg com ctx r 0 i.GenericArgs)
        |> makeTypeInfo (changeRangeToCallSite ctx.InlinePath r)
        |> Some
    | "TypeDefOf", _ ->
        (genArg com ctx r 0 i.GenericArgs)
        |> makeTypeDefinitionInfo (changeRangeToCallSite ctx.InlinePath r)
        |> Some
    | _ -> None

let objects (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, _ -> typedObjExpr t [] |> Some
    | "ToString", Some arg, _ -> toString com ctx r [ arg ] |> Some
    | "ReferenceEquals", _, [ left; right ] -> makeEqOp r left right BinaryEqual |> Some
    | "Equals", Some(MaybeCasted arg1), [ MaybeCasted arg2 ]
    | "Equals", None, [ MaybeCasted arg1; MaybeCasted arg2 ] ->
        match arg1.Type, arg2.Type with
        | (Array _ | MultiArray _), _
        | _, (Array _ | MultiArray _) -> makeEqOp r arg1 arg2 BinaryEqual |> Some
        | _ -> equals com ctx r true arg1 arg2 |> Some
    | "GetHashCode", Some arg, _ -> identityHash com r arg |> Some
    | "GetType", Some arg, _ ->
        if arg.Type = Any then
            WarningCodes.getTypeOnObj |> addWarningWithCode com ctx.InlinePath r

        makeTypeInfo (changeRangeToCallSite ctx.InlinePath r) arg.Type |> Some
    | _ -> None

let valueTypes (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, _ -> typedObjExpr t [] |> Some
    | "ToString", Some arg, _ -> toString com ctx r [ arg ] |> Some
    | "Equals", Some arg1, [ arg2 ]
    | "Equals", None, [ arg1; arg2 ] -> equals com ctx r true arg1 arg2 |> Some
    | "GetHashCode", Some arg, _ -> structuralHash com r arg |> Some
    | "CompareTo", Some arg1, [ arg2 ] -> compare com ctx r arg1 arg2 |> Some
    | _ -> None

let chars (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "ToUpper"
    | "ToLower" ->
        let methName = Naming.lowerFirst i.CompiledName

        match args with
        | [ c ] -> Helper.LibCall(com, "Char", methName, t, [ c ], [ c.Type ], ?loc = r) |> Some
        | [ c; culture ] ->
            // Fable can only build CultureInfo.InvariantCulture, so use the invariant mapping
            let call =
                Helper.LibCall(com, "Char", methName + "Invariant", t, [ c ], [ c.Type ], ?loc = r)

            match culture with
            | InvariantCulture -> Some call
            | _ ->
                WarningCodes.cultureInfoIgnored |> addWarningWithCode com ctx.InlinePath r

                if canHaveSideEffects com culture then
                    Sequential [ culture; call ] |> Some
                else
                    Some call
        | _ -> None
    | "ToUpperInvariant"
    | "ToLowerInvariant"
    | "ToUpperOrdinal"
    | "ToLowerOrdinal" ->
        match args with
        | [ c ] ->
            Helper.LibCall(com, "Char", Naming.lowerFirst i.CompiledName, t, [ c ], [ c.Type ], ?loc = r)
            |> Some
        | _ -> None
    | "ToString" -> toString com ctx r args |> Some
    | "GetUnicodeCategory"
    | "IsControl"
    | "IsDigit"
    | "IsLetter"
    | "IsLetterOrDigit"
    | "IsUpper"
    | "IsLower"
    | "IsNumber"
    | "IsPunctuation"
    | "IsSeparator"
    | "IsSymbol"
    | "IsWhiteSpace"
    | "IsHighSurrogate"
    | "IsLowSurrogate"
    | "IsSurrogate"
    | "IsAscii"
    | "IsAsciiDigit"
    | "IsAsciiLetterLower"
    | "IsAsciiLetterUpper"
    | "IsAsciiLetter"
    | "IsAsciiLetterOrDigit"
    | "IsAsciiHexDigitLower"
    | "IsAsciiHexDigitUpper"
    | "IsAsciiHexDigit"
    | "GetNumericValue" ->
        let methName = Naming.lowerFirst i.CompiledName

        let methName =
            if List.length args > 1 then
                methName + "2"
            else
                methName

        Helper.LibCall(com, "Char", methName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "IsBetween"
    | "ConvertFromUtf32" ->
        let methName = Naming.lowerFirst i.CompiledName

        Helper.LibCall(com, "Char", methName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "ConvertToUtf32" ->
        // (char, char) -> convertToUtf32, (string, int) -> convertToUtf322
        let methName =
            match args with
            | ExprType String :: _ -> "convertToUtf322"
            | _ -> "convertToUtf32"

        Helper.LibCall(com, "Char", methName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "IsSurrogatePair"
    | "Parse"
    | "TryParse" ->
        let methName = Naming.lowerFirst i.CompiledName

        Helper.LibCall(com, "Char", methName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "GetHashCode" ->
        // .NET's char.GetHashCode() is (code << 16) | code, not a string hash
        Helper.LibCall(com, "Char", "getHashCode", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("Compare" | "CompareTo" | "Equals") -> valueTypes com ctx r t i thisArg args
    | _ -> None

// JS can hold an int as -0, which runtime number formatting would print with its sign
let rec private normalizeIntegerFormatArg (arg: Expr) =
    match arg with
    | TypeCast(e, t) -> TypeCast(normalizeIntegerFormatArg e, t)
    | Value(NewArray(ArrayValues values, typ, kind), r) ->
        Value(NewArray(ArrayValues(List.map normalizeIntegerFormatArg values), typ, kind), r)
    | e ->
        match e.Type with
        | Number(Integers _, _) -> makeBinOp None e.Type e (makeIntConst 0) BinaryPlus
        | _ -> e

let implementedStringFunctions =
    set
        [|
            "Compare"
            "CompareTo"
            "Format"
            "IndexOfAny"
            "Insert"
            "IsNullOrEmpty"
            "IsNullOrWhiteSpace"
            "PadLeft"
            "PadRight"
            "Remove"
            "Replace"
            "Substring"
        |]

let getEnumerator com r t expr =
    Helper.LibCall(com, "Util", "getEnumerator", t, [ expr ], ?loc = r)

let strings (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, fstArg :: _ ->
        match fstArg.Type with
        | Char ->
            match args with
            | [ _; _ ] -> emitExpr r t args "Array($1 + 1).join($0)" |> Some // String(char, int)
            | _ ->
                "Unexpected arguments in System.String constructor."
                |> addErrorAndReturnNull com ctx.InlinePath r
                |> Some
        | Array _ ->
            match args with
            | [ _ ] -> emitExpr r t args "$0.join('')" |> Some // String(char[])
            | [ _; _; _ ] -> emitExpr r t args "$0.join('').substr($1, $2)" |> Some // String(char[], int, int)
            | _ ->
                "Unexpected arguments in System.String constructor."
                |> addErrorAndReturnNull com ctx.InlinePath r
                |> Some
        | _ -> fsFormat com ctx r t i thisArg args
    | "get_Length", Some c, _ -> getFieldWith r t c "length" |> Some
    | "get_Chars", Some c, [ idx ] ->
        Helper.LibCall(com, "String", "getCharAtIndex", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> readAtCallSite com r t c idx
        |> Some
    | "Equals", Some x, [ y ]
    | "Equals", None, [ x; y ] -> makeEqOp r x y BinaryEqual |> Some
    | "Equals", Some x, [ y; kind ]
    | "Equals", None, [ x; y; kind ] ->
        let left = Helper.LibCall(com, "String", "compare", Int32.Number, [ x; y; kind ])

        makeEqOp r left (makeIntConst 0) BinaryEqual |> Some
    | "GetEnumerator", Some c, _ -> stringToCharArray c |> getEnumerator com r t |> Some
    | "Contains", Some c, [ arg ] ->
        let left = Helper.InstanceCall(c, "indexOf", Int32.Number, [ arg ])
        makeEqOp r left (makeIntConst 0) BinaryGreaterOrEqual |> Some
    | "Contains", Some c, [ _arg; _comp ] ->
        Helper.LibCall(com, "String", "contains", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some
    | "StartsWith", Some c, [ _str ] -> Helper.InstanceCall(c, "startsWith", Boolean, args) |> Some
    | "StartsWith", Some c, [ _str; _comp ] ->
        Helper.LibCall(com, "String", "startsWith", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some
    | "StartsWith", Some c, [ value; ignoreCase; _culture ] ->
        WarningCodes.cultureInfoIgnored |> addWarningWithCode com ctx.InlinePath r
        let args = [ value; ignoreCase ]

        Helper.LibCall(com, "String", "startsWith", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some
    | "EndsWith", Some c, [ _str ] -> Helper.InstanceCall(c, "endsWith", Boolean, args) |> Some
    | "EndsWith", Some c, [ _str; _comp ] ->
        Helper.LibCall(com, "String", "endsWith", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some
    | "EndsWith", Some c, [ value; ignoreCase; _culture ] ->
        WarningCodes.cultureInfoIgnored |> addWarningWithCode com ctx.InlinePath r
        let args = [ value; ignoreCase ]

        Helper.LibCall(com, "String", "endsWith", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some

    | ReplaceName [ "ToUpper", "toLocaleUpperCase"
                    "ToUpperInvariant", "toUpperCase"
                    "ToLower", "toLocaleLowerCase"
                    "ToLowerInvariant", "toLowerCase" ] methName,
      Some c,
      args ->
        Helper.InstanceCall(c, methName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | ("IndexOf" | "LastIndexOf"), Some c, _ ->
        match args with
        | [ ExprType Char ]
        | [ ExprType String ]
        | [ ExprType Char; ExprType(Number(Int32, NumberInfo.Empty)) ]
        | [ ExprType String; ExprType(Number(Int32, NumberInfo.Empty)) ] ->
            Helper.InstanceCall(
                c,
                Naming.lowerFirst i.CompiledName,
                t,
                args,
                i.SignatureArgTypes,
                genArgs = i.GenericArgs,
                ?loc = r
            )
            |> Some
        // The runtime functions take the comparison before the (optional) start index,
        // so the arguments are reordered to match their signature.
        | [ (ExprType String as value); (StringComparisonEnumValue as comparison) ] ->
            Helper.LibCall(
                com,
                "String",
                Naming.lowerFirst i.CompiledName,
                t,
                [ value; comparison ],
                thisArg = c,
                ?loc = r
            )
            |> Some
        | [ (ExprType String as value)
            (ExprType(Number(Int32, NumberInfo.Empty)) as startIndex)
            (StringComparisonEnumValue as comparison) ] ->
            Helper.LibCall(
                com,
                "String",
                Naming.lowerFirst i.CompiledName,
                t,
                [ value; comparison; startIndex ],
                thisArg = c,
                ?loc = r
            )
            |> Some
        | _ ->
            "The only extra argument accepted for String.IndexOf/LastIndexOf is startIndex."
            |> addErrorAndReturnNull com ctx.InlinePath r
            |> Some
    | ("Trim" | "TrimStart" | "TrimEnd"), Some c, _ ->
        let methName = Naming.lowerFirst i.CompiledName

        match args with
        | [] ->
            Helper.InstanceCall(c, methName, t, [], i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
            |> Some
        | head :: tail ->
            let spread =
                match head.Type, tail with
                | Array _, [] -> true
                | _ -> false

            Helper.LibCall(com, "String", methName, t, c :: args, hasSpread = spread, ?loc = r)
            |> Some
    | "ToCharArray", Some c, _ ->
        match args with
        | [] -> stringToCharArray c |> Some
        | [ ExprType(Number(Int32, _)); ExprType(Number(Int32, _)) ] ->
            Helper.LibCall(com, "String", "toCharArray2", t, c :: args, ?loc = r) |> Some
        | _ -> None
    | "Split", Some c, _ ->
        match args with
        // Optimization
        | [] -> Helper.InstanceCall(c, "split", t, [ makeStrConst " " ]) |> Some
        | [ Value(CharConstant _, _) as separator ]
        | [ StringConst _ as separator ]
        | [ Value(NewArray(ArrayValues [ separator ], _, _), _) ] ->
            Helper.InstanceCall(c, "split", t, [ separator ]) |> Some
        | [ arg1; ExprType(Number(_, NumberInfo.IsEnum _)) as arg2 ] ->
            let arg1 =
                match arg1.Type with
                | Array _ -> arg1
                | _ -> Value(NewArray(ArrayValues [ arg1 ], String, MutableArray), None)

            let args = [ arg1; makeNone (Int32.Number); arg2 ]

            Helper.LibCall(com, "String", "split", t, c :: args, ?loc = r) |> Some
        | arg1 :: args ->
            let arg1 =
                match arg1.Type with
                | Array _ -> arg1
                | _ -> Value(NewArray(ArrayValues [ arg1 ], String, MutableArray), None)

            Helper.LibCall(com, "String", "split", t, arg1 :: args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
    | "Join", None, _ ->
        let methName =
            match i.SignatureArgTypes with
            | [ _; MaybeNullable(Array _); Number _; Number _ ] -> "joinWithIndices"
            | _ -> "join"

        let args =
            match args with
            | [ sep; values ] -> [ sep; listAsArray com values ]
            | _ -> args

        Helper.LibCall(com, "String", methName, t, args, ?loc = r) |> Some
    | "Concat", None, _ ->
        match i.SignatureArgTypes with
        | [ MaybeNullable(Array _) | MaybeNullable(IEnumerable) ] ->
            let args = args |> List.map (listAsArray com)

            Helper.LibCall(com, "String", "join", t, ((makeStrConst "") :: args), ?loc = r)
            |> Some
        | _ -> Helper.LibCall(com, "String", "concat", t, args, ?loc = r) |> Some
    | "CompareOrdinal", None, _ -> Helper.LibCall(com, "String", "compareOrdinal", t, args, ?loc = r) |> Some
    | "Normalize", Some str, _ ->
        match args with
        | [] ->
            Helper.InstanceCall(
                str,
                Naming.lowerFirst i.CompiledName,
                t,
                [ makeStrConst "NFC" ],
                i.SignatureArgTypes,
                genArgs = i.GenericArgs,
                ?loc = r
            )
            |> Some
        | [ NormalizationFormEnumValue normalizationForm ] ->
            Helper.InstanceCall(
                str,
                Naming.lowerFirst i.CompiledName,
                t,
                [ makeStrConst normalizationForm ],
                i.SignatureArgTypes,
                genArgs = i.GenericArgs,
                ?loc = r
            )
            |> Some
        | _ ->
            "Normalization expects an optional System.Text.NormalizationForm"
            |> addErrorAndReturnNull com ctx.InlinePath r
            |> Some
    | "Replace", Some c, [ _oldValue; _newValue; _ignoreCase; _culture ] ->
        WarningCodes.cultureInfoIgnored |> addWarningWithCode com ctx.InlinePath r

        Helper.LibCall(com, "String", "replace", t, args, i.SignatureArgTypes, thisArg = c, ?loc = r)
        |> Some
    | Patterns.SetContains implementedStringFunctions, thisArg, args ->
        let args =
            match i.CompiledName, args with
            | "Format", format :: formatArgs -> format :: List.map normalizeIntegerFormatArg formatArgs
            | _ -> args

        Helper.LibCall(
            com,
            "String",
            Naming.lowerFirst i.CompiledName,
            t,
            args,
            i.SignatureArgTypes,
            hasSpread = i.HasSpread,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some
    | _ -> None

let stringModule (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | "Length", [ arg ] -> getFieldWith r t arg "length" |> Some
    | ("Iterate" | "IterateIndexed" | "ForAll" | "Exists"), _ ->
        // Cast the string to char[], see #1279
        let args = args |> List.replaceLast stringToCharArray

        Helper.LibCall(
            com,
            "Seq",
            Naming.lowerFirst i.CompiledName,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some
    | ("Map" | "MapIndexed" | "Collect"), _ ->
        // Cast the string to char[], see #1279
        let args = args |> List.replaceLast stringToCharArray
        let name = Naming.lowerFirst i.CompiledName

        emitExpr r t [ Helper.LibCall(com, "Seq", name, Any, args, i.SignatureArgTypes) ] "Array.from($0).join('')"
        |> Some
    | "Concat", [ sep; strings ] ->
        Helper.LibCall(com, "String", "join", t, [ sep; listAsArray com strings ], ?loc = r)
        |> Some
    // Rest of StringModule methods
    | meth, args ->
        Helper.LibCall(com, "String", Naming.lowerFirst meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some

let formattableString
    (com: ICompiler)
    (_ctx: Context)
    r
    (t: Type)
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    match i.CompiledName, thisArg, args with
    // Even if we're going to wrap it again to make it compatible with FormattableString API, we use a JS template string
    // because the strings array will always have the same reference so it can be used as a key in a WeakMap
    // Attention, if we change the shape of the object ({ strs, args }) we need to change the resolution
    // of the FormattableString.GetStrings extension in Fable.Core too
    | "Create", None, [ StringConst str; Value(NewArray(ArrayValues args, _, _), _) ] ->
        let matches = Regex.Matches(str, @"\{\d+(.*?)\}") |> Seq.cast<Match> |> Seq.toArray

        let hasFormat = matches |> Array.exists (fun m -> m.Groups[1].Value.Length > 0)

        let tag =
            if not hasFormat then
                Helper.LibValue(com, "String", "fmt", Any) |> Some
            else
                let fmtArg =
                    matches
                    |> Array.map (fun m -> makeStrConst m.Groups[1].Value)
                    |> Array.toList
                    |> makeArray String

                Helper.LibCall(com, "String", "fmtWith", Any, [ fmtArg ]) |> Some

        let holes =
            matches
            |> Array.map (fun m ->
                {|
                    Index = m.Index
                    Length = m.Length
                |}
            )

        let template =
            match makeStringTemplate tag str holes args with
            | StringTemplate(tag, parts, values) ->
                let parts =
                    parts |> List.map (fun part -> part.Replace("{{", "{").Replace("}}", "}"))

                StringTemplate(tag, parts, values)
            | template -> template

        // Use a type cast to keep the FormattableString type
        TypeCast(makeValue r template, t) |> Some
    | "get_Format", Some x, _ -> Helper.LibCall(com, "String", "getFormat", t, [ x ], ?loc = r) |> Some
    | "get_ArgumentCount", Some x, _ -> getFieldWith r t (getField x "args") "length" |> Some
    | "GetArgument", Some x, [ idx ] -> getExpr r t (getField x "args") idx |> Some
    | "GetArguments", Some x, [] -> getFieldWith r t x "args" |> Some
    | _ -> None

let seqModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | "Cast", _ -> Helper.LibCall(com, "Util", "downcast", t, args) |> withTag "downcast" |> Some
    | "CreateEvent", [ addHandler; removeHandler; _createHandler ] ->
        Helper.LibCall(com, "Event", "createEvent", t, [ addHandler; removeHandler ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("Distinct" | "DistinctBy" | "Except" | "GroupBy" | "CountBy" as meth), args ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Seq2" meth i.GenericArgs args

        Helper.LibCall(com, "Seq2", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | meth, _ ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Seq" meth i.GenericArgs args

        Helper.LibCall(
            com,
            "Seq",
            meth,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some

let injectIndexOfArgs com ctx r genArgs args =
    let args =
        match args with
        | [ ar; item; start; count ] -> [ ar; item; start; count ]
        | [ ar; item; start ] -> [ ar; item; start; makeNone (Int32.Number) ]
        | [ ar; item ] -> [ ar; item; makeNone (Int32.Number); makeNone (Int32.Number) ]
        | _ -> failwith "Unexpected number of arguments"

    injectArg com ctx r "Array" "indexOf" genArgs args

let copyToArray (com: ICompiler) r t (i: CallInfo) args =
    Helper.LibCall(com, "Util", "copyToArray", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
    |> Some

let binarySearch (com: ICompiler) ctx r t rangeMeth (ar: Expr) args =
    let call meth args comparer =
        let comparer =
            match comparer with
            // .NET uses the default comparer when the comparer is null. The null literal
            // gets here as Util.defaultOf() unless its type is nullable (see defaultof)
            | None
            | Some NullConst
            | Some(MaybeCasted(Call(Import({ Selector = "defaultOf" }, _, _), _, _, _))) ->
                makeComparer com ctx (getElementType ar.Type)
            | Some comparer -> comparer

        Helper.LibCall(com, "Array", meth, t, ar :: args @ [ comparer ], ?loc = r)
        |> Some

    match args with
    | [ value ] -> call "binarySearch" [ value ] None
    | [ value; comparer ] -> call "binarySearch" [ value ] (Some comparer)
    | [ index; length; value ] -> call rangeMeth [ index; length; value ] None
    | [ index; length; value; comparer ] -> call rangeMeth [ index; length; value ] (Some comparer)
    | _ -> None

let private getItemWith (meth: string) (com: ICompiler) r (t: Type) (args: Expr list) (signatureArgTypes: Type list) =
    let item = Helper.LibCall(com, "Array", meth, t, args, signatureArgTypes, ?loc = r)

    match args with
    // V8 cannot specialise the read inside the shared `item` once it sees many array kinds
    | [ idx; ar ] -> readAtCallSite com r t ar idx item |> Some
    | _ -> Some item

let arrayGetItem (com: ICompiler) r (t: Type) (args: Expr list) (signatureArgTypes: Type list) =
    getItemWith "arrayItem" com r t args signatureArgTypes

let resizeArrayGetItem (com: ICompiler) r (t: Type) (args: Expr list) (signatureArgTypes: Type list) =
    getItemWith "item" com r t args signatureArgTypes

let resizeArrays (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, [] -> makeResizeArray (getElementType t) [] |> Some
    // Don't pass the size to `new Array()` because that would fill the array with null values
    | ".ctor", _, [ ExprType(Number _) ] -> makeResizeArray (getElementType t) [] |> Some
    // Optimize expressions like `ResizeArray [|1|]` or `ResizeArray [1]`
    | ".ctor", _, [ ArrayOrListLiteral(vals, _) ] -> makeResizeArray (getElementType t) vals |> Some
    | ".ctor", _, [ MaybeCasted(ExprType(List _)) as arg ] ->
        Helper.LibCall(com, "Util", "downcast", t, [ listAsArray com arg ])
        |> withTag "downcast"
        |> Some
    | ".ctor", _, args ->
        Helper.GlobalCall("Array", t, args, memb = "from", ?loc = r)
        |> withTag "array"
        |> Some
    | "get_Item", Some ar, [ idx ] -> resizeArrayGetItem com r t [ idx; ar ] []
    | "set_Item", Some ar, [ idx; value ] ->
        Helper.LibCall(com, "Array", "setItem", t, [ ar; idx; value ], ?loc = r) |> Some
    | "CopyTo", Some ar, [ target ] ->
        let count = getFieldWith r t ar "length"
        copyToArray com r t i [ ar; makeIntConst 0; target; makeIntConst 0; count ]
    | "CopyTo", Some ar, [ target; targetIndex ] ->
        let count = getFieldWith r t ar "length"
        copyToArray com r t i [ ar; makeIntConst 0; target; targetIndex; count ]
    | "CopyTo", Some ar, [ _sourceIndex; _target; _targetIndex; _count ] -> copyToArray com r t i (ar :: args)
    | "Add", Some ar, [ arg ] ->
        "void ($0)"
        |> emitExpr r t [ Helper.InstanceCall(ar, "push", t, [ arg ]) ]
        |> Some
    | "Remove", Some ar, [ arg ] ->
        let args = injectArg com ctx r "Array" "removeInPlace" i.GenericArgs [ arg; ar ]

        Helper.LibCall(com, "Array", "removeInPlace", t, args, ?loc = r) |> Some
    | "RemoveAll", Some ar, [ arg ] ->
        Helper.LibCall(com, "Array", "removeAllInPlace", t, [ arg; ar ], ?loc = r)
        |> Some
    | "FindIndex", Some ar, [ arg ] -> Helper.InstanceCall(ar, "findIndex", t, [ arg ], ?loc = r) |> Some
    | "FindLastIndex", Some ar, [ arg ] ->
        Helper.LibCall(com, "Array", "findLastIndex", t, [ arg; ar ], ?loc = r) |> Some
    | "ForEach", Some ar, [ arg ] -> Helper.InstanceCall(ar, "forEach", t, [ arg ], ?loc = r) |> Some
    | "GetEnumerator", Some ar, _ -> getEnumerator com r t ar |> Some
    // ICollection members, implemented in dictionaries and sets too. We need runtime checks (see #1120)
    | "get_Count", Some(MaybeCasted(ar)), _ ->
        match ar.Type with
        // Fable translates System.Collections.Generic.List as Array
        // TODO: Check also IList?
        | Array _ -> getFieldWith r t ar "length" |> Some
        | _ -> Helper.LibCall(com, "Util", "count", t, [ ar ], ?loc = r) |> Some
    | "Clear", Some ar, _ -> Helper.LibCall(com, "Util", "clear", t, [ ar ], ?loc = r) |> Some
    | "ConvertAll", Some ar, [ arg ] -> Helper.LibCall(com, "Array", "map", t, [ arg; ar ], ?loc = r) |> Some
    | "Find", Some ar, [ arg ] ->
        let opt = Helper.LibCall(com, "Array", "tryFind", t, [ arg; ar ], ?loc = r)

        Helper.LibCall(com, "Option", "defaultArg", t, [ opt; defaultof com ctx r t ], ?loc = r)
        |> Some
    | "Exists", Some ar, [ arg ] ->
        let left = Helper.InstanceCall(ar, "findIndex", Int32.Number, [ arg ], ?loc = r)

        makeEqOp r left (makeIntConst -1) BinaryGreater |> Some
    | "FindLast", Some ar, [ arg ] ->
        let opt = Helper.LibCall(com, "Array", "tryFindBack", t, [ arg; ar ], ?loc = r)

        Helper.LibCall(com, "Option", "defaultArg", t, [ opt; defaultof com ctx r t ], ?loc = r)
        |> Some
    | "FindAll", Some ar, [ arg ] -> Helper.LibCall(com, "Array", "findAll", t, [ arg; ar ], ?loc = r) |> Some
    | "AddRange", Some ar, [ arg ] ->
        Helper.LibCall(com, "Array", "addRangeInPlace", t, [ arg; ar ], ?loc = r)
        |> Some
    | "GetRange", Some ar, [ idx; cnt ] ->
        Helper.LibCall(com, "Array", "getRange", t, [ ar; idx; cnt ], ?loc = r) |> Some
    | "Contains", Some(MaybeCasted(ar)), [ arg ] ->
        let args = injectArg com ctx r "Array" "contains" i.GenericArgs [ arg; ar ]

        let moduleName =
            match ar.Type with
            | Array _ -> "Array"
            | _ -> "Seq"

        Helper.LibCall(com, moduleName, "contains", t, args, ?loc = r) |> Some
    | "IndexOf", Some ar, args ->
        let args = injectIndexOfArgs com ctx r i.GenericArgs (ar :: args)
        Helper.LibCall(com, "Array", "indexOf", t, args, ?loc = r) |> Some
    | "BinarySearch", Some ar, args -> binarySearch com ctx r t "binarySearchRangeCount" ar args
    | "Insert", Some ar, [ idx; arg ] ->
        Helper.InstanceCall(ar, "splice", t, [ idx; makeIntConst 0; arg ], ?loc = r)
        |> Some
    | "InsertRange", Some ar, [ idx; arg ] ->
        Helper.LibCall(com, "Array", "insertRangeInPlace", t, [ idx; arg; ar ], ?loc = r)
        |> Some
    | "RemoveRange", Some ar, args -> Helper.InstanceCall(ar, "splice", t, args, ?loc = r) |> Some
    | "RemoveAt", Some ar, [ idx ] -> Helper.InstanceCall(ar, "splice", t, [ idx; makeIntConst 1 ], ?loc = r) |> Some
    | "Reverse", Some ar, [] -> Helper.InstanceCall(ar, "reverse", t, args, ?loc = r) |> Some
    | "Sort", Some ar, [] ->
        let compareFn = (genArg com ctx r 0 i.GenericArgs) |> makeComparerFunction com ctx

        Helper.InstanceCall(ar, "sort", t, [ compareFn ], ?loc = r) |> Some
    | "Sort", Some ar, [ ExprType(DelegateType _) ] -> Helper.InstanceCall(ar, "sort", t, args, ?loc = r) |> Some
    | "Sort", Some ar, [ arg ] ->
        Helper.LibCall(com, "Array", "sortInPlace", t, [ ar; arg ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ToArray", Some ar, [] -> Helper.InstanceCall(ar, "slice", t, args, ?loc = r) |> Some
    | _ -> None

let private mapUtilFunction (com: Compiler) (collection: Expr option) name =
    match com.Options.Language, collection with
    | (JavaScript | TypeScript), Some(ExprType(DeclaredType(_, key :: _))) when
        not (isCompatibleWithNativeComparison com key)
        ->
        name + "Structural"
    | _ -> name

let collectionExtensions
    (com: ICompiler)
    (ctx: Context)
    r
    (t: Type)
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    match i.CompiledName, thisArg, args with
    | "AddRange", None, [ ar; arg ] ->
        Helper.LibCall(com, "Array", "addRangeInPlace", t, [ arg; ar ], ?loc = r)
        |> Some
    | "InsertRange", None, [ ar; idx; arg ] ->
        Helper.LibCall(com, "Array", "insertRangeInPlace", t, [ idx; arg; ar ], ?loc = r)
        |> Some
    | "TryAdd", None, [ dict; _; _ ] ->
        Helper.LibCall(com, "MapUtil", mapUtilFunction com (Some dict) "tryAddToDict", t, args, ?loc = r)
        |> Some
    | _ -> None

let readOnlySpans (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | "op_Implicit", [ arg ] -> arg |> Some
    | _ -> None

let nativeArrayFunctions =
    dict
        [|
            "Exists", "some"
            "Filter", "filter"
            "ForAll", "every"
            "Iterate", "forEach"
            "SortInPlaceWith", "sort"
        |]

let tuples (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let changeKind isStruct =
        function
        | Value(NewTuple(args, _), r) :: _ -> Value(NewTuple(args, isStruct), r) |> Some
        | (ExprType(Tuple(genArgs, _)) as e) :: _ -> TypeCast(e, Tuple(genArgs, isStruct)) |> Some
        | _ -> None

    match i.CompiledName, thisArg with
    | (".ctor" | "Create"), _ ->
        let isStruct =
            i.DeclaringEntityFullName.StartsWith("System.ValueTuple", StringComparison.Ordinal)

        Value(NewTuple(args, isStruct), r) |> Some
    | "get_Item1", Some x -> Get(x, TupleIndex 0, t, r) |> Some
    | "get_Item2", Some x -> Get(x, TupleIndex 1, t, r) |> Some
    | "get_Item3", Some x -> Get(x, TupleIndex 2, t, r) |> Some
    | "get_Item4", Some x -> Get(x, TupleIndex 3, t, r) |> Some
    | "get_Item5", Some x -> Get(x, TupleIndex 4, t, r) |> Some
    | "get_Item6", Some x -> Get(x, TupleIndex 5, t, r) |> Some
    | "get_Item7", Some x -> Get(x, TupleIndex 6, t, r) |> Some
    | "get_Rest", Some x -> Get(x, TupleIndex 7, t, r) |> Some
    // System.TupleExtensions
    | "ToValueTuple", _ -> changeKind true args
    | "ToTuple", _ -> changeKind false args
    | _ -> None

let arrayCopy (com: ICompiler) (ctx: Context) r t source sourceIndex target targetIndex count =
    let toInt32 (arg: Expr) =
        match arg.Type with
        | Number(Int32, _) -> arg
        | _ -> toInt com ctx r Int32.Number [ arg ]

    let args =
        [ source; toInt32 sourceIndex; target; toInt32 targetIndex; toInt32 count ]

    Helper.LibCall(com, "Array", "copyTo", t, args, ?loc = r) |> Some

let array2D (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (meth: string) (args: Expr list) =
    let args =
        match meth, t with
        | "zeroCreate", MultiArray(elemType, _) -> args @ [ getZero com ctx elemType ]
        | _ -> args

    let args =
        match meth, t with
        | ("zeroCreate" | "create" | "initialize" | "map" | "mapIndexed" | "ofRows"),
          MultiArray(TypedArrayCompatible com MutableArray consName, _) -> args @ [ makeIdentExpr consName ]
        | _ -> args

    Helper.LibCall(com, "Array2D", meth, t, args, i.SignatureArgTypes, ?loc = r)
    |> Some

let arrays (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | "get_Length", Some arg, _ -> getFieldWith r t arg "length" |> Some
    | "get_Item", Some arg, [ idx ] -> getExpr r t arg idx |> Some
    | "set_Item", Some arg, [ idx; value ] -> setExpr r arg idx value |> Some
    | "Copy", None, [ source; sourceIndex; target; targetIndex; count ] ->
        arrayCopy com ctx r t source sourceIndex target targetIndex count
    | "Copy", None, [ source; target; count ] ->
        arrayCopy com ctx r t source (makeIntConst 0) target (makeIntConst 0) count
    | "ConvertAll", None, [ source; mapping ] ->
        Helper.LibCall(com, "Array", "map", t, [ mapping; source ], ?loc = r) |> Some
    | "IndexOf", None, args ->
        let args = injectIndexOfArgs com ctx r i.GenericArgs args

        Helper.LibCall(com, "Array", "indexOf", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "BinarySearch", None, ar :: args -> binarySearch com ctx r t "binarySearchRange" ar args
    | "GetEnumerator", Some arg, _ -> getEnumerator com r t arg |> Some
    | "Resize", None, args ->
        let args =
            args @ [ getZero com ctx (List.head i.GenericArgs) ]
            |> injectArg com ctx r "Array" "resize" i.GenericArgs

        Helper.LibCall(com, "Array", "resize", Unit, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | _ -> None

let arrayModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    let newArrayAlloc size t =
        Value(NewArray(ArrayAlloc size, t, MutableArray), None)

    let createArray size value =
        let size =
            match size with
            | Value(NumberConstant(NumberValue.Int32 n, _), _) when n >= 0 -> size
            | _ -> Helper.LibCall(com, "Array", "checkNonNegativeCount", size.Type, [ size ], ?loc = r)

        match t, value with
        | Array(TypedArrayCompatible com MutableArray _ as t2, _), None -> newArrayAlloc size t2
        | Array(t2, _), value ->
            let value = value |> Option.defaultWith (fun () -> getZero com ctx t2)
            // If we don't fill the array some operations may behave unexpectedly, like Array.prototype.reduce
            Helper.InstanceCall(newArrayAlloc size t2, "fill", t, [ value ])
        | _ ->
            $"Expecting an array type but got %A{t}"
            |> addErrorAndReturnNull com ctx.InlinePath r

    let isTypedArray (e: Expr) =
        match e.Type with
        | Array(elemType, kind) ->
            match elemType with
            | TypedArrayCompatible com kind _ -> true
            | _ -> false
        | _ -> false

    let isTypedIntegerArray elemType kind =
        match elemType with
        | Number((Float32 | Float64), _) -> false
        | TypedArrayCompatible com kind _ -> true
        | _ -> false

    match i.CompiledName, args with
    | "PartitionWith", _ ->
        let cons t =
            match t with
            | TypedArrayCompatible com MutableArray consName -> makeIdentExpr consName
            | _ -> Value(Null Any, None)

        let args = args @ (i.GenericArgs |> List.skip 1 |> List.map cons)
        Helper.LibCall(com, "Array", "partitionWith", t, args, ?loc = r) |> Some
    | "ToSeq", [ arg ] -> Some arg
    | "OfSeq", [ arg ] -> toArray r t arg |> Some
    | "OfList", args ->
        Helper.LibCall(com, "List", "toArray", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> withTag "array"
        |> Some
    | "ToList", args ->
        Helper.LibCall(com, "List", "ofArray", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | ("Length" | "Count"), [ arg ] -> getFieldWith r t arg "length" |> Some
    | "Item", [ idx; ar ] -> arrayGetItem com r t [ idx; ar ] i.SignatureArgTypes
    | "Get", [ ar; idx ] -> arrayGetItem com r t [ idx; ar ] (i.SignatureArgTypes |> List.rev)
    | "Set", [ ar; idx; value ] ->
        Helper.LibCall(com, "Array", "arraySetItem", t, [ ar; idx; value ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ZeroCreate", [ count ] -> createArray count None |> Some
    | "Create", [ count; value ] -> createArray count (Some value) |> Some
    | "Empty", _ ->
        let t =
            match t with
            | Array(t, _) -> t
            | _ -> Any

        newArrayAlloc (makeIntConst 0) t |> Some
    | "IsEmpty", [ ar ] -> eq (getFieldWith r (Int32.Number) ar "length") (makeIntConst 0) |> Some
    | ("Sort" | "SortDescending" | "SortInPlace" as meth), [ ExprType(Array(elemType, kind)) ] when
        isTypedIntegerArray elemType kind
        ->
        let libMeth =
            match meth with
            | "Sort" -> "sortIntegers"
            | "SortDescending" -> "sortIntegersDescending"
            | _ -> "sortIntegersInPlace"

        let args = injectArg com ctx r "Array" (Naming.lowerFirst meth) i.GenericArgs args

        Helper.LibCall(com, "Array", libMeth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | Patterns.DicContains nativeArrayFunctions meth, _ when meth = "sort" || not (isTypedArray (List.last args)) ->
        let args, thisArg = List.splitLast args
        let argTypes = List.take (List.length args) i.SignatureArgTypes
        Helper.InstanceCall(thisArg, meth, t, args, argTypes, ?loc = r) |> Some
    | ("Distinct" | "DistinctBy" | "Except" | "GroupBy" | "CountBy" as meth), args ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Seq2" meth i.GenericArgs args

        Helper.LibCall(com, "Seq2", "Array_" + meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | meth, _ ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Array" meth i.GenericArgs args

        Helper.LibCall(com, "Array", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some

let lists (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    // list.Head and list.Tail raise InvalidOperationException, List.head and List.tail ArgumentException
    // PHP's FSharpList has no such members, so PHP keeps the head/tail functions below.
    | ("get_Head" | "get_Tail"), Some x, _ when com.Options.Language <> Php ->
        let mangledName =
            Naming.buildNameWithoutSanitationFrom "FSharpList" false i.CompiledName ""

        Helper.LibCall(com, "List", mangledName, t, [], thisArg = x, ?loc = r) |> Some
    | ReplaceName [ "get_Head", "head"
                    "get_Tail", "tail"
                    "get_Item", "item"
                    "get_Length", "length"
                    "GetSlice", "getSlice" ] methName,
      Some x,
      _ ->
        let args =
            match args with
            | [ ExprType Unit ] -> [ x ]
            | args -> args @ [ x ]

        Helper.LibCall(com, "List", methName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "get_IsEmpty", Some x, _ -> Test(x, ListTest false, r) |> Some
    | "get_Empty", None, _ -> NewList(None, (genArg com ctx r 0 i.GenericArgs)) |> makeValue r |> Some
    | "Cons", None, [ h; t ] -> NewList(Some(h, t), (genArg com ctx r 0 i.GenericArgs)) |> makeValue r |> Some
    | ("GetHashCode" | "Equals" | "CompareTo"), Some callee, _ ->
        Helper.InstanceCall(callee, i.CompiledName, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | _ -> None

let listModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | "IsEmpty", [ x ] -> Test(x, ListTest false, r) |> Some
    | "Empty", _ -> NewList(None, (genArg com ctx r 0 i.GenericArgs)) |> makeValue r |> Some
    | "Singleton", [ x ] ->
        NewList(Some(x, Value(NewList(None, t), None)), (genArg com ctx r 0 i.GenericArgs))
        |> makeValue r
        |> Some
    // Use a cast to give it better chances of optimization (e.g. converting list
    // literals to arrays) after the beta reduction pass
    | "ToSeq", [ x ] -> TypeCast(x, t) |> Some
    | "ToArray", args ->
        Helper.LibCall(com, "List", "toArray", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> withTag "array"
        |> Some
    | ("Distinct" | "DistinctBy" | "Except" | "GroupBy" | "CountBy" as meth), args ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Seq2" meth i.GenericArgs args

        Helper.LibCall(com, "Seq2", "List_" + meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | meth, _ ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "List" meth i.GenericArgs args

        Helper.LibCall(com, "List", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some

let sets (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | ".ctor" -> (genArg com ctx r 0 i.GenericArgs) |> makeSet com ctx r t "OfSeq" args |> Some
    | _ ->
        let isStatic = Option.isNone thisArg

        let mangledName =
            Naming.buildNameWithoutSanitationFrom "FSharpSet" isStatic i.CompiledName ""

        let args = injectArg com ctx r "Set" mangledName i.GenericArgs args

        Helper.LibCall(com, "Set", mangledName, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some

let setModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    let meth = Naming.lowerFirst i.CompiledName

    let args =
        match meth, i.GenericArgs with
        | "partitionWith", [ _; t1; t2 ] -> args @ [ makeComparer com ctx t1; makeComparer com ctx t2 ]
        | _ -> injectArg com ctx r "Set" meth i.GenericArgs args

    Helper.LibCall(com, "Set", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
    |> Some

let maps (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | ".ctor" -> (genArg com ctx r 0 i.GenericArgs) |> makeMap com ctx r t "OfSeq" args |> Some
    | _ ->
        let isStatic = Option.isNone thisArg

        let mangledName =
            Naming.buildNameWithoutSanitationFrom "FSharpMap" isStatic i.CompiledName ""

        let args = injectArg com ctx r "Map" mangledName i.GenericArgs args

        Helper.LibCall(com, "Map", mangledName, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some

let mapModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    let meth = Naming.lowerFirst i.CompiledName
    let args = injectArg com ctx r "Map" meth i.GenericArgs args

    Helper.LibCall(com, "Map", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
    |> Some

let disposables (com: ICompiler) (_: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    // `use` will call Dispose without a null check so use a safe version just in case, see #2719
    | "Dispose", Some c -> Helper.LibCall(com, "Util", "disposeSafe", t, [ c ], ?loc = r) |> Some
    | _ -> None

let results (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Bind"
    | "Map"
    | "MapError"
    | "IsOk"
    | "IsError"
    | "Contains"
    | "Count"
    | "DefaultValue"
    | "DefaultWith"
    | "Exists"
    | "Fold"
    | "FoldBack"
    | "ForAll"
    | "Iterate"
    | "ToArray"
    | "ToList"
    | "ToOption"
    | "ToValueOption" as meth -> Some("Result_" + meth)
    | _ -> None
    |> Option.map (fun meth ->
        Helper.LibCall(com, "Result", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
    )

let nullables (com: ICompiler) (_: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", None -> List.tryHead args
    | "get_Value", Some c -> Helper.LibCall(com, "Option", "nonNullValue", t, [ c ], ?loc = r) |> Some
    | "get_HasValue", Some c -> Test(c, OptionTest true, r) |> Some
    | _ -> None

let nullableModule (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    let convert (targetType: Type) (value: Expr) =
        match targetType with
        | Char -> toChar com ctx r value
        | Number(BigIntegers _, _) -> toLong com ctx r targetType [ value ]
        | Number(Integers _, _) -> toInt com ctx r targetType [ value ]
        | Number(Floats _, _) -> toFloat com ctx r targetType [ value ]
        | Number(Decimal, _) -> toDecimal com ctx r targetType [ value ]
        | _ -> TypeCast(value, targetType)

    match i.CompiledName.Replace("$W", ""), List.tryLast args, t with
    | ("ToByte" | "ToUInt8" | "ToSByte" | "ToInt8" | "ToInt16" | "ToUInt16" | "ToInt" | "ToInt32" | "ToUInt" | "ToUInt32" | "ToInt64" | "ToUInt64" | "ToIntPtr" | "ToUIntPtr" | "ToSingle" | "ToFloat32" | "ToDouble" | "ToFloat" | "ToDecimal" | "ToChar" | "ToEnum"),
      Some value,
      Nullable(targetType, _) ->
        match value with
        | Value(Null _, _) -> Value(Null t, None) |> Some
        | Value((NumberConstant _ | CharConstant _), _) -> convert targetType value |> Some
        | _ ->
            let sourceType =
                match value.Type with
                | Nullable(sourceType, _) -> sourceType
                | sourceType -> sourceType

            let v = makeUniqueIdent com ctx sourceType "v"
            let mapping = Delegate([ v ], convert targetType (IdentExpr v), None, Tags.empty)

            Helper.LibCall(com, "Option", "map", t, [ mapping; value ], ?loc = r) |> Some
    | _ -> None

// `some(undefined)` returns a new `Some`, which only `value` unwraps
let private canBeSomeUndefined (com: ICompiler) (t: Type) =
    match t with
    | String
    | Nullable(String, _) -> false
    | _ -> canOptionValueBeNull com t

let private optionValue (com: ICompiler) (ctx: Context) r (t: Type) (opt: Expr) =
    match opt.Type with
    | Option(genArg, _) when
        not (mustWrapOption genArg)
        && not (com.Options.Language = TypeScript && containsFunctionType genArg)
        ->
        let value opt =
            if canOptionValueBeNull com genArg then
                Get(opt, OptionValue, genArg, r)
            else
                let someCons = Helper.LibValue(com, "Option", "Some", Any)

                IfThenElse(
                    emitExpr None Boolean [ opt; someCons ] "$0 instanceof $1",
                    getImmutableFieldWith r genArg opt "value",
                    Get(opt, OptionValue, genArg, r),
                    r
                )

        let unwrap opt =
            IfThenElse(
                Test(opt, OptionTest false, None),
                Helper.LibCall(com, "Util", "throwOptionHasNoValue", genArg, []),
                value opt,
                r
            )

        match opt with
        | _ when canBeSomeUndefined com genArg ->
            Helper.LibCall(com, "Option", "value", t, [ opt ], genArgs = [ genArg ], ?loc = r)
        | IdentExpr _ when canOptionValueBeNull com genArg -> unwrap opt
        | _ ->
            // TypeScript narrows an option to its value type, which rejects `instanceof Some`
            let identType =
                if canOptionValueBeNull com genArg then
                    opt.Type
                else
                    Any

            let ident = makeUniqueIdent com ctx identType "opt"
            Let(ident, opt, unwrap (IdentExpr ident))
    | _ -> Helper.LibCall(com, "Option", "value", t, [ opt ], ?loc = r)

// See fable-library-ts/Option.ts for more info on how options behave in Fable runtime
let options
    isStruct
    (com: ICompiler)
    (ctx: Context)
    r
    (t: Type)
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    match i.CompiledName, thisArg with
    | "Some", _ -> NewOption(List.tryHead args, t.Generics.Head, isStruct) |> makeValue r |> Some
    | "get_None", _ -> NewOption(None, t.Generics.Head, isStruct) |> makeValue r |> Some
    | "get_Value", Some c -> optionValue com ctx r t c |> Some
    | "get_IsSome", Some c -> Test(c, OptionTest true, r) |> Some
    | "get_IsNone", Some c -> Test(c, OptionTest false, r) |> Some
    | _ -> None

let optionModule isStruct (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    let toArray r t arg =
        let genArgs = List.truncate 1 i.GenericArgs

        Helper.LibCall(com, "Option", "toArray", Array(t, MutableArray), [ arg ], genArgs = genArgs, ?loc = r)

    match i.CompiledName, args with
    | "None", _ -> NewOption(None, t, isStruct) |> makeValue r |> Some
    | "GetValue", [ c ] -> optionValue com ctx r t c |> Some
    | ("OfObj" | "OfNullable"), _ ->
        Helper.LibCall(com, "Option", "ofNullable", t, args, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | ("ToObj" | "ToNullable"), _ ->
        Helper.LibCall(com, "Option", "toNullable", t, args, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "IsSome", [ c ] -> Test(c, OptionTest true, r) |> Some
    | "IsNone", [ c ] -> Test(c, OptionTest false, r) |> Some
    | "Flatten", args ->
        Helper.LibCall(com, "Option", "flatten", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "Map", [ mapping; opt ] -> Options.map com ctx r t isStruct mapping opt |> Some
    | "Map2", [ mapping; opt1; opt2 ] -> Options.map2 com ctx r t isStruct mapping opt1 opt2 |> Some
    | "Map3", [ mapping; opt1; opt2; opt3 ] -> Options.map3 com ctx r t isStruct mapping opt1 opt2 opt3 |> Some
    | "Bind", [ binder; opt ] -> Options.bind com ctx r t isStruct binder opt |> Some
    | "Filter", [ predicate; opt ] -> Options.filter com ctx r isStruct predicate opt |> Some
    | "ToArray", [ arg ] -> toArray r t arg |> Some
    | "ToList", [ arg ] ->
        let args = args |> List.replaceLast (toArray None t)
        Helper.LibCall(com, "List", "ofArray", t, args, ?loc = r) |> Some
    | "FoldBack", [ folder; opt; state ] ->
        Helper.LibCall(
            com,
            "Seq",
            "foldBack",
            t,
            [ folder; toArray None t opt; state ],
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some
    | "DefaultValue", _ -> Helper.LibCall(com, "Option", "defaultArg", t, List.rev args, ?loc = r) |> Some
    | "DefaultWith", [ defThunk; opt ] -> Options.defaultWith com ctx r t defThunk opt |> Some
    | "OrElse", _ -> Helper.LibCall(com, "Option", "orElse", t, List.rev args, ?loc = r) |> Some
    | "OrElseWith", [ ifNoneThunk; opt ] -> Options.orElseWith com ctx r t ifNoneThunk opt |> Some
    | "Iterate", [ action; opt ] -> Options.iterate com ctx r t action opt |> Some
    | "Count", [ opt ] ->
        IfThenElse(Test(opt, OptionTest true, None), makeIntConst 1, makeIntConst 0, r)
        |> Some
    | ("Contains" | "Exists" | "Fold" | "ForAll" as meth), _ ->
        let meth = Naming.lowerFirst meth
        let args = args |> List.replaceLast (toArray None t)
        let args = injectArg com ctx r "Seq" meth i.GenericArgs args

        Helper.LibCall(com, "Seq", meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | ("OfOption" | "ToOption" | "OfValueOption" | "ToValueOption"), [ arg ] -> arg |> Some
    | _ -> None

let parseBool (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | ("Parse" | "TryParse" as method), args ->
        let func = Naming.lowerFirst method

        Helper.LibCall(com, "Boolean", func, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("Compare" | "CompareTo" | "Equals" | "GetHashCode"), _ -> valueTypes com ctx r t i thisArg args
    | _ -> None

let numericStringFormat (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) format =
    let libCallFormat (token: string option) =
        let format = emitExpr r String [ format ] "'{0:' + $0 + '}'"
        let thisArg = thisArg.Value

        let meth, thisArg =
            match thisArg.Type, token |> Option.map (fun token -> token.ToLower()) with
            | Number(Float32, _), (None | Some("g" | "r")) -> "formatSingle", thisArg
            // "G" and "R" would print the sign of an int that JS holds as -0
            | Number(Integers _, _), (None | Some("g" | "r")) ->
                "format", makeBinOp r thisArg.Type thisArg (makeIntConst 0) BinaryPlus
            | _ -> "format", thisArg

        Helper.LibCall(com, "String", meth, t, [ format; thisArg ], [ format.Type; thisArg.Type ], ?loc = r)
        |> Some

    match format with
    | StringConst format ->
        let m = Regex.Match(format, "^(?<token>[a-zA-Z])(?<precision>\d{0,2})$")

        if m.Success then
            let token = m.Groups.["token"].Value

            let numberKind =
                match i.DeclaringEntityFullName with
                | Patterns.DicContains FSharp2Fable.TypeHelpers.numberTypes kind -> kind
                | x -> failwithf $"Unexpected type in parse: %A{x}"

            let errorOpt =
                match token.ToLower() with
                | "b" ->
                    match numberKind with
                    | Integers _ -> None
                    | BigIntegers _ -> "with binary format specifier is not supported by Fable" |> Some
                    | _ -> "does not support binary format specifier" |> Some

                | "c" -> None
                | "d" ->
                    match numberKind with
                    | Integers _
                    | BigIntegers _ -> None
                    | _ -> "does not support decimal format specifier" |> Some
                | "e" ->
                    match numberKind with
                    | Int64
                    | UInt64 -> None
                    | BigIntegers _ -> "does not support exponential format specifier" |> Some
                    | _ -> None
                | "f"
                | "g"
                | "n"
                | "p"
                | "r" -> None
                | "x" ->
                    match numberKind with
                    | Integers _
                    | BigIntegers _ -> None
                    | _ -> "does not support hexadecimal format specifier" |> Some
                | _ -> "received an unknown format specifier" |> Some

            match errorOpt with
            | Some message ->
                $"%s{i.DeclaringEntityFullName}.ToString %s{message}"
                |> addError com ctx.InlinePath r

                None
            | None -> libCallFormat (Some token)
        else
            libCallFormat (Some format)

    | _ -> libCallFormat None


let parseNum (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let parseCall meth str args (style: Expr) =
        let kind =
            match i.DeclaringEntityFullName with
            | Patterns.DicContains FSharp2Fable.TypeHelpers.numberTypes kind -> kind
            | x -> failwithf $"Unexpected type in parse: %A{x}"

        let isFloatOrDecimal, numberModule, unsigned, bitsize = getParseParams kind

        let outValue =
            if meth = "TryParse" then
                [ List.last args ]
            else
                []

        let args =
            if isFloatOrDecimal then
                [ str; style ] @ outValue
            else
                [ str; style; makeBoolConst unsigned; makeIntConst bitsize ] @ outValue

        let meth =
            match kind with
            | Float32 -> meth + "Single"
            | _ -> meth

        let callExpr =
            Helper.LibCall(com, numberModule, Naming.lowerFirst meth, t, args, ?loc = r)

        match t with
        | Number(BigIntegers _, _) -> wrapLong com ctx r t callExpr
        | _ -> callExpr

    let isFloatOrDecimalType =
        match i.DeclaringEntityFullName with
        | Types.decimal
        | Types.float32
        | Types.float64 -> true
        | _ -> false

    let supportedFloatStyles = int System.Globalization.NumberStyles.Any

    let checkFormatProvider meth hasStyle =
        let acceptedArgs =
            (if meth = "Parse" then
                 1
             else
                 2)
            + (if hasStyle then
                   1
               else
                   0)

        match List.tryItem acceptedArgs args with
        // InvariantCulture asks for exactly what Fable does, so there is nothing to report.
        | None
        | Some InvariantCulture -> ()
        | Some _ -> WarningCodes.formatProviderIgnored |> addWarningWithCode com ctx.InlinePath r

    let isFloat =
        match i.SignatureArgTypes with
        | Number(Floats _, _) :: _ -> true
        | _ -> false

    match i.CompiledName, args with
    | "IsNaN", [ _ ] when isFloat -> Helper.GlobalCall("Number", t, args, memb = "isNaN", ?loc = r) |> Some
    | "Log2", _ ->
        match i.SignatureArgTypes with
        | Number(BigIntegers _, _) :: _ ->
            Helper.LibCall(com, "BigInt", "ilog2", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | _ ->
            let log = Helper.GlobalCall("Math", t, args, memb = "log2", ?loc = r)

            if isFloat then
                log |> Some
            else
                toInt com ctx r t [ log ] |> Some
    | "IsPositiveInfinity", [ _ ] when isFloat ->
        Helper.LibCall(com, "Double", "isPositiveInfinity", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "IsNegativeInfinity", [ _ ] when isFloat ->
        Helper.LibCall(com, "Double", "isNegativeInfinity", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "IsInfinity", [ _ ] when isFloat ->
        Helper.LibCall(com, "Double", "isInfinity", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "IsInfinity", [ _ ] when isFloat ->
        Helper.LibCall(com, "Double", "isInfinity", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("Min" | "Max" | "MinMagnitude" | "MaxMagnitude" | "Clamp"), _ -> operators com ctx r t i thisArg args
    | ("Parse" | "TryParse") as meth, str :: (ExprType(Number(Int32, _)) as style) :: _ ->
        match style with
        | NumberConst(NumberValue.Int32 style, _) when isFloatOrDecimalType && style &&& ~~~supportedFloatStyles <> 0 ->
            WarningCodes.numberStylesIgnored style
            |> addWarningWithCode com ctx.InlinePath r
        | _ -> ()

        checkFormatProvider meth true
        parseCall meth str args style |> Some
    | ("Parse" | "TryParse") as meth, str :: _ ->
        checkFormatProvider meth false

        let style =
            match i.DeclaringEntityFullName with
            | Types.decimal -> System.Globalization.NumberStyles.Number
            | Types.float32
            | Types.float64 ->
                System.Globalization.NumberStyles.Float
                ||| System.Globalization.NumberStyles.AllowThousands
            | _ -> System.Globalization.NumberStyles.Integer

        parseCall meth str args (makeIntConst (int style)) |> Some
    | "Pow", _ ->
        Helper.GlobalCall("Math", t, args, i.SignatureArgTypes, memb = "pow", ?loc = r)
        |> Some
    | "ToString", [ ExprTypeAs(String, format) ]
    | "ToString", [ ExprTypeAs(String, format); _ (* Culture info *) ] ->
        numericStringFormat com ctx r t i thisArg format
    | "ToString", _ ->
        match thisArg.Value.Type with
        | Number((Float32 | Float64), _) -> toString com ctx r [ thisArg.Value ] |> Some
        | _ -> Helper.GlobalCall("String", String, [ thisArg.Value ], ?loc = r) |> Some
    | ("Compare" | "CompareTo" | "Equals" | "GetHashCode"), _ -> valueTypes com ctx r t i thisArg args
    | _ -> None

let decimals (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | (".ctor" | "MakeDecimal"), ([ low; mid; high; isNegative; scale ] as args) ->
        Helper.LibCall(com, "Decimal", "fromParts", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ".ctor", [ Value(NewArray(ArrayValues([ low; mid; high; signExp ] as args), _, _), _) ] ->
        Helper.LibCall(com, "Decimal", "fromInts", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ".ctor", [ arg ] ->
        match arg.Type with
        | Array(Number(Int32, NumberInfo.Empty), _) ->
            Helper.LibCall(com, "Decimal", "fromIntArray", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | _ -> makeDecimalFromExpr com r t arg |> Some
    | "GetBits", _ ->
        Helper.LibCall(com, "Decimal", "getBits", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("Parse" | "TryParse"), _ -> parseNum com ctx r t i thisArg args
    | Operators.lessThan, [ left; right ] -> booleanCompare com ctx r left right BinaryLess |> Some
    | Operators.lessThanOrEqual, [ left; right ] -> booleanCompare com ctx r left right BinaryLessOrEqual |> Some
    | Operators.greaterThan, [ left; right ] -> booleanCompare com ctx r left right BinaryGreater |> Some
    | Operators.greaterThanOrEqual, [ left; right ] -> booleanCompare com ctx r left right BinaryGreaterOrEqual |> Some
    | (Operators.addition | Operators.subtraction | Operators.multiply | Operators.division | Operators.divideByInt | Operators.modulus | Operators.unaryNegation),
      _ -> applyOp com ctx r t i.CompiledName args |> Some
    | "op_Explicit", _ ->
        match t with
        | Char -> toChar com ctx r args.Head |> Some
        | Number(kind, _) ->
            match kind with
            | BigIntegers _ -> toLong com ctx r t args |> Some
            | Integers _ -> toInt com ctx r t args |> Some
            | Floats _ -> toFloat com ctx r t args |> Some
            | Decimal -> toDecimal com ctx r t args |> Some
            | _ -> None
        | _ -> None
    | "Round", _ -> roundCall com r t "Decimal" i args |> Some
    | ("Ceiling" | "Floor" | "Truncate" | "Min" | "Max" | "MinMagnitude" | "MaxMagnitude" | "Clamp" | "Add" | "Subtract" | "Multiply" | "Divide" | "Remainder" | "Negate" as meth),
      _ ->
        let meth = Naming.lowerFirst meth

        Helper.LibCall(com, "Decimal", meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("ToByte" | "ToSByte" | "ToInt16" | "ToUInt16" | "ToInt32" | "ToUInt32" | "ToInt64" | "ToUInt64" | "ToSingle" | "ToDouble"),
      [ _ ] ->
        match t with
        | Number(BigIntegers _, _) -> toLong com ctx r t args |> Some
        | Number(Integers _, _) -> toInt com ctx r t args |> Some
        | Number(Floats _, _) -> toFloat com ctx r t args |> Some
        | _ -> None
    | "ToString", [ ExprTypeAs(String, format) ]
    | "ToString", [ ExprTypeAs(String, format); _ (* Culture info *) ] ->
        numericStringFormat com ctx r t i thisArg format
    | "ToString", _ -> Helper.InstanceCall(thisArg.Value, "toString", String, [], ?loc = r) |> Some
    | ("Compare" | "CompareTo" | "Equals" | "GetHashCode"), _ -> valueTypes com ctx r t i thisArg args
    | _, _ -> None

let bigints (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", None ->
        match i.SignatureArgTypes with
        | [ Array _ ] ->
            Helper.LibCall(com, "BigInt", "fromByteArray", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | [ Number(kind, _) ] ->
            let meth = "from" + kind.ToString()

            Helper.LibCall(com, "BigInt", meth, t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | _ -> None
    | "op_Explicit", None ->
        match t with
        | Char -> toChar com ctx r args.Head |> Some
        | Number(kind, _) ->
            match kind with
            | BigIntegers _ -> toLong com ctx r t args |> Some
            | Integers _ -> toInt com ctx r t args |> Some
            | Floats _ -> toFloat com ctx r t args |> Some
            | Decimal -> toDecimal com ctx r t args |> Some
            | _ -> None
        | _ -> None
    | "Log", None ->
        match args with
        | [ arg1; arg2 ] ->
            Helper.LibCall(com, "BigInt", "log", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            Helper.LibCall(com, "BigInt", "ln", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
    | "Log2", None ->
        Helper.LibCall(com, "BigInt", "ilog2", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | ("Parse" | "TryParse") as meth, None ->
        let inputs, outValue =
            if meth = "TryParse" then
                List.splitAt (args.Length - 1) args
            else
                args, []

        let str, style, provider =
            match inputs with
            | str :: (ExprType(Number(Int32, _)) as style) :: rest -> str, style, List.tryHead rest
            | str :: rest -> str, makeIntConst (int System.Globalization.NumberStyles.Integer), List.tryHead rest
            | [] -> failwith "Unexpected BigInteger parse call without arguments"

        match provider with
        | None
        | Some InvariantCulture -> ()
        | Some _ -> WarningCodes.formatProviderIgnored |> addWarningWithCode com ctx.InlinePath r

        let providerArg =
            match provider, outValue with
            | Some provider, _ -> [ provider ]
            | None, [] -> []
            | None, _ -> [ makeNull () ]

        Helper.LibCall(com, "BigInt", Naming.lowerFirst meth, t, [ str; style ] @ providerArg @ outValue, ?loc = r)
        |> Some
    | meth, callee ->
        let args =
            match callee, meth with
            | None, _ -> args
            | Some c, _ -> c :: args

        Helper.LibCall(com, "BigInt", Naming.lowerFirst meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some

// Compile static strings to their constant values
// reference: https://msdn.microsoft.com/en-us/visualfsharpdocs/conceptual/languageprimitives.errorstrings-module-%5bfsharp%5d
let errorStrings =
    function
    | "InputArrayEmptyString" -> str "The input array was empty" |> Some
    | "InputSequenceEmptyString" -> str "The input sequence was empty" |> Some
    | "InputMustBeNonNegativeString" -> str "The input must be non-negative" |> Some
    | _ -> None

let languagePrimitives (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | Naming.EndsWith "Dynamic" operation, arg :: _ ->
        let operation =
            if operation = Operators.divideByInt then
                operation
            else
                "op_" + operation

        if operation = "op_Explicit" then
            Some arg // TODO
        else
            applyOp com ctx r t operation args |> Some
    | "DivideByInt", _ -> applyOp com ctx r t i.CompiledName args |> Some
    | "GenericZero", _ -> getZero com ctx t |> Some
    | "GenericOne", _ -> getOne com ctx t |> Some
    | ("SByteWithMeasure" | "Int16WithMeasure" | "Int32WithMeasure" | "Int64WithMeasure" | "Float32WithMeasure" | "FloatWithMeasure" | "DecimalWithMeasure"),
      [ arg ] -> arg |> Some
    | "EnumOfValue", [ arg ] -> TypeCast(arg, t) |> Some
    | "EnumToValue", [ arg ] -> TypeCast(arg, t) |> Some
    | ("GenericHash" | "GenericHashIntrinsic"), [ arg ] -> structuralHash com r arg |> Some
    | ("FastHashTuple2" | "FastHashTuple3" | "FastHashTuple4" | "FastHashTuple5" | "GenericHashWithComparer" | "GenericHashWithComparerIntrinsic"),
      [ comp; arg ] ->
        Helper.InstanceCall(comp, "GetHashCode", t, [ arg ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("GenericComparison" | "GenericComparisonIntrinsic"), [ left; right ] -> compare com ctx r left right |> Some
    | ("FastCompareTuple2" | "FastCompareTuple3" | "FastCompareTuple4" | "FastCompareTuple5" | "GenericComparisonWithComparer" | "GenericComparisonWithComparerIntrinsic"),
      [ comp; left; right ] ->
        Helper.InstanceCall(comp, "Compare", t, [ left; right ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("GenericLessThan" | "GenericLessThanIntrinsic"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryLess |> Some
    | ("GenericLessOrEqual" | "GenericLessOrEqualIntrinsic"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryLessOrEqual |> Some
    | ("GenericGreaterThan" | "GenericGreaterThanIntrinsic"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryGreater |> Some
    | ("GenericGreaterOrEqual" | "GenericGreaterOrEqualIntrinsic"), [ left; right ] ->
        booleanCompare com ctx r left right BinaryGreaterOrEqual |> Some
    | ("GenericEquality" | "GenericEqualityIntrinsic"), [ left; right ] -> equals com ctx r true left right |> Some
    | ("GenericEqualityER" | "GenericEqualityERIntrinsic"), [ left; right ] ->
        // TODO: In ER mode, equality on two NaNs returns "true".
        equals com ctx r true left right |> Some
    | ("FastEqualsTuple2" | "FastEqualsTuple3" | "FastEqualsTuple4" | "FastEqualsTuple5" | "GenericEqualityWithComparer" | "GenericEqualityWithComparerIntrinsic"),
      [ comp; left; right ] ->
        Helper.InstanceCall(comp, "Equals", t, [ left; right ], i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("PhysicalEquality" | "PhysicalEqualityIntrinsic"), [ left; right ] -> makeEqOp r left right BinaryEqual |> Some
    | ("PhysicalHash" | "PhysicalHashIntrinsic"), [ arg ] ->
        Helper.LibCall(com, "Util", "physicalHash", Int32.Number, [ arg ], ?loc = r)
        |> Some
    | ("GenericEqualityComparer" | "GenericEqualityERComparer" | "FastGenericComparer" | "FastGenericComparerFromTable" | "FastGenericEqualityComparer" | "FastGenericEqualityComparerFromTable"),
      _ -> fsharpModule com ctx r t i thisArg args
    | ("ParseInt32" | "ParseUInt32"), [ arg ] -> toInt com ctx r t [ arg ] |> Some
    | "ParseInt64", [ arg ] -> toLong com ctx r t [ arg ] |> Some
    | "ParseUInt64", [ arg ] -> toLong com ctx r t [ arg ] |> Some
    | _ -> None

let intrinsicFunctions (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    // Erased operators
    | "CheckThis", _, [ arg ]
    | "UnboxFast", _, [ arg ] -> TypeCast(arg, t) |> Some
    | "UnboxGeneric", _, [ arg ] ->
        Helper.LibCall(com, "Util", "downcast", t, [ arg ])
        |> withTag "downcast"
        |> Some
    | "MakeDecimal", _, _ -> decimals com ctx r t i thisArg args
    | "GetString", _, [ str; idx ] ->
        Helper.LibCall(com, "String", "getCharAtIndex", t, [ str; idx ], i.SignatureArgTypes, ?loc = r)
        |> readAtCallSite com r t str idx
        |> Some
    | "GetArray", _, [ ar; idx ] -> arrayGetItem com r t [ idx; ar ] (i.SignatureArgTypes |> List.rev)
    | "SetArray", _, [ ar; idx; value ] -> setExpr r ar idx value |> Some
    | ("GetArraySlice" | "GetStringSlice"), None, [ ar; lower; upper ] ->
        // JS slice counts a negative index from the end, .NET clamps it to 0
        let clampToZero (index: Expr) =
            match index with
            | Value(NumberConstant(NumberValue.Int32 n, _), _) when n >= 0 -> index
            | _ -> Helper.GlobalCall("Math", Int32.Number, [ index; makeIntConst 0 ], memb = "max")

        let lower =
            match lower with
            | Value(NewOption(None, _, _), _) -> makeIntConst 0
            | Value(NewOption(Some lower, _, _), _)
            | lower -> clampToZero lower

        let upper =
            match upper with
            | Value(NewOption(None, _, _), _) -> getExpr None (Int32.Number) ar (makeStrConst "length")
            | Value(NewOption(Some upper, _, _), _)
            | upper ->
                match upper with
                | Value(NumberConstant(NumberValue.Int32 n, _), _) when n >= 0 -> makeIntConst (n + 1)
                | upper -> add upper (makeIntConst 1) |> clampToZero

        Helper.InstanceCall(ar, "slice", t, [ lower; upper ], ?loc = r) |> Some
    | "SetArraySlice", None, args ->
        Helper.LibCall(com, "Array", "setSlice", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | ("TypeTestGeneric" | "TypeTestFast"), None, [ expr ] ->
        Test(expr, TypeTest((genArg com ctx r 0 i.GenericArgs)), r) |> Some
    | "CreateInstance", None, _ ->
        match genArg com ctx r 0 i.GenericArgs with
        | DeclaredType(ent, _) ->
            let ent = com.GetEntity(ent)
            Helper.ConstructorCall(constructor com ent, t, [], ?loc = r) |> Some
        | t ->
            $"Cannot create instance of type unresolved at compile time: %A{t}"
            |> addErrorAndReturnNull com ctx.InlinePath r
            |> Some
    // reference: https://msdn.microsoft.com/visualfsharpdocs/conceptual/operatorintrinsics.powdouble-function-%5bfsharp%5d
    // Type: PowDouble : float -> int -> float
    // Usage: PowDouble x n
    | "PowDouble", None, _ ->
        Helper.GlobalCall("Math", t, args, i.SignatureArgTypes, memb = "pow", ?loc = r)
        |> Some
    | "PowDecimal", None, _ ->
        Helper.LibCall(com, "Decimal", "pow", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    // reference: https://msdn.microsoft.com/visualfsharpdocs/conceptual/operatorintrinsics.rangechar-function-%5bfsharp%5d
    // Type: RangeChar : char -> char -> char seq
    // Usage: RangeChar start stop
    | "RangeChar", None, _ ->
        Helper.LibCall(com, "Range", "rangeChar", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    // reference: https://msdn.microsoft.com/visualfsharpdocs/conceptual/operatorintrinsics.rangedouble-function-%5bfsharp%5d
    // Type: RangeDouble: float -> float -> float -> float seq
    // Usage: RangeDouble start step stop
    | ("RangeSByte" | "RangeByte" | "RangeInt16" | "RangeUInt16" | "RangeInt32" | "RangeUInt32"), None, args ->
        Helper.LibCall(com, "Range", "rangeDouble", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "RangeDouble", None, args ->
        Helper.LibCall(com, "Range", "rangeFloat", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "RangeSingle", None, args ->
        Helper.LibCall(com, "Range", "rangeSingle", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "RangeInt64", None, args ->
        Helper.LibCall(com, "Range", "rangeInt64", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "RangeUInt64", None, args ->
        Helper.LibCall(com, "Range", "rangeUInt64", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let runtimeHelpers (com: ICompiler) (ctx: Context) r t (i: CallInfo) thisArg args =
    match i.CompiledName, args with
    | "GetHashCode", [ arg ] -> identityHash com r arg |> Some
    | _ -> None

// ExceptionDispatchInfo is used to raise exceptions through different threads in async workflows
// We don't need to do anything in JS, see #2396
let exceptionDispatchInfo (com: ICompiler) (ctx: Context) r t (i: CallInfo) thisArg args =
    match i.CompiledName, thisArg, args with
    | "Capture", _, [ arg ] -> Some arg
    | "Throw", Some arg, _ -> makeThrow r t arg |> Some
    | _ -> None

let funcs (com: ICompiler) (ctx: Context) r t (i: CallInfo) thisArg args =
    match i.CompiledName, thisArg with
    // Just use Emit to change the type of the arg, Fable will automatically uncurry the function
    | "Adapt", _ -> emitExpr r t args "$0" |> Some
    // Use emit so auto-uncurrying is applied
    | "DynamicInvoke", Some callee -> emitExpr r t (callee :: args) "$0(...$1)" |> Some
    | "Invoke", Some callee -> Helper.Application(callee, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | _ -> None

let keyValuePairs (com: ICompiler) (ctx: Context) r t (i: CallInfo) thisArg args =
    match i.CompiledName, thisArg with
    | ".ctor", _ -> makeTuple r true args |> Some
    | "get_Key", Some c -> Get(c, TupleIndex 0, t, r) |> Some
    | "get_Value", Some c -> Get(c, TupleIndex 1, t, r) |> Some
    | _ -> None

let dictionaries (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let mapUtil = mapUtilFunction com thisArg

    match i.CompiledName, thisArg with
    | ".ctor", _ ->
        match i.SignatureArgTypes, args with
        | ([] | [ Number _ ]), _ -> makeBclDictionary com ctx r t (makeArray Any []) |> Some
        | [ IDictionary ], [ arg ] -> makeBclDictionary com ctx r t arg |> Some
        | [ IDictionary; IEqualityComparer ], [ arg; eqComp ] ->
            makeComparerFromEqualityComparer eqComp
            |> makeDictionaryWithComparer com r t arg
            |> Some
        | [ IEnumerable ], [ arg ] ->
            match t with
            | DeclaredType(_, [ key; _ ]) when isCompatibleWithNativeComparison com key ->
                Helper.LibCall(com, "MapUtil", "dictionaryOfSeq", t, [ arg ], ?loc = r) |> Some
            | _ -> makeBclDictionary com ctx r t arg |> Some
        | [ IEnumerable; IEqualityComparer ], [ arg; eqComp ] ->
            makeComparerFromEqualityComparer eqComp
            |> makeDictionaryWithComparer com r t arg
            |> Some
        | [ IEqualityComparer ], [ eqComp ]
        | [ Number _; IEqualityComparer ], [ _; eqComp ] ->
            makeComparerFromEqualityComparer eqComp
            |> makeDictionaryWithComparer com r t (makeArray Any [])
            |> Some
        | _ -> None
    | "get_IsReadOnly", _ -> makeBoolConst false |> Some
    | "get_Count", _ -> getFieldWith r t thisArg.Value "size" |> Some
    | "GetEnumerator", Some callee -> getEnumerator com r t callee |> Some
    | "ContainsValue", _ ->
        match thisArg, args with
        | Some c, [ arg ] -> Helper.LibCall(com, "MapUtil", "containsValue", t, [ arg; c ], ?loc = r) |> Some
        | _ -> None
    | "TryGetValue", _ ->
        Helper.LibCall(
            com,
            "MapUtil",
            mapUtil "tryGetValue",
            t,
            args,
            i.SignatureArgTypes,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some
    | "Add", _ ->
        Helper.LibCall(com, "MapUtil", mapUtil "addToDict", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "TryAdd", _ ->
        Helper.LibCall(
            com,
            "MapUtil",
            mapUtil "tryAddToDict",
            t,
            args,
            i.SignatureArgTypes,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some
    | "get_Item", _ ->
        Helper.LibCall(
            com,
            "MapUtil",
            mapUtil "getItemFromDict",
            t,
            args,
            i.SignatureArgTypes,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some
    | ReplaceName [ "set_Item", "set"
                    "get_Keys", "keys"
                    "get_Values", "values"
                    "ContainsKey", "has"
                    "Clear", "clear"
                    "Remove", "delete" ] methName,
      Some c -> Helper.InstanceCall(c, methName, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | _ -> None

let collections (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | "get_Item", Some ar ->
        Helper.LibCall(com, "CollectionUtil", "item", t, ar :: args, genArgs = [ t ], ?loc = r)
        |> Some
    | ("get_Count" | "get_IsReadOnly" | "Add" | "Remove" | "Clear" | "Contains" | "CopyTo") as meth, Some ar ->
        let meth = Naming.removeGetSetPrefix meth |> Naming.lowerFirst
        Helper.LibCall(com, "CollectionUtil", meth, t, ar :: args, ?loc = r) |> Some
    | "GetEnumerator", Some callee -> getEnumerator com r t callee |> Some
    | _ -> None

let conditionalWeakTable (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", _ ->
        match i.GenericArgs with
        | [ keyType; _ ] ->
            match keyType with
            | Boolean
            | String
            | Number _ ->
                $"ConditionalWeakTable does not support primitive keys in JS"
                |> addError com ctx.InlinePath r
            | _ -> ()
        | _ ->
            $"Unexpected number of generic arguments for ConditionalWeakTable: %A{i.GenericArgs}"
            |> addError com ctx.InlinePath r

        Helper.LibCall(
            com,
            "ConditionalWeakTable",
            "default",
            t,
            args,
            i.SignatureArgTypes,
            isConstructor = true,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some
    | "Add", _ ->
        Helper.LibCall(com, "MapUtil", "addToDict", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "GetOrCreateValue", _ -> None
    | "GetValue", _ ->
        Helper.LibCall(
            com,
            "MapUtil",
            "getItemFromDictOrCreate",
            t,
            args,
            i.SignatureArgTypes,
            ?thisArg = thisArg,
            ?loc = r
        )
        |> Some
    | "TryAdd", _ ->
        Helper.LibCall(com, "MapUtil", "tryAddToDict", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "TryGetValue", _ ->
        Helper.LibCall(com, "MapUtil", "tryGetValue", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | ReplaceName [ "AddOrUpdate", "set"; "Clear", "clear"; "Remove", "delete" ] meth, Some c ->
        Helper.InstanceCall(c, meth, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | _ -> None

let hashSets (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, _ ->
        match i.SignatureArgTypes, args with
        | ([] | [ Number _ ]), _ -> makeHashSet com ctx r t (makeArray Any []) |> Some
        | [ IEnumerable ], [ arg ] -> makeHashSet com ctx r t arg |> Some
        | [ IEnumerable; IEqualityComparer ], [ arg; eqComp ] ->
            makeComparerFromEqualityComparer eqComp
            |> makeHashSetWithComparer com r t arg
            |> Some
        | [ IEqualityComparer ], [ eqComp ]
        | [ Number _; IEqualityComparer ], [ _; eqComp ] ->
            makeComparerFromEqualityComparer eqComp
            |> makeHashSetWithComparer com r t (makeArray Any [])
            |> Some
        | _ -> None
    | "get_Count", _, _ -> getFieldWith r t thisArg.Value "size" |> Some
    | "get_IsReadOnly", _, _ -> BoolConstant false |> makeValue r |> Some
    | ReplaceName [ "Clear", "clear"; "Contains", "has"; "Remove", "delete" ] methName, Some c, args ->
        Helper.InstanceCall(c, methName, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | "GetEnumerator", Some c, _ -> getEnumerator com r t c |> Some
    | "Add", Some c, [ arg ] ->
        Helper.LibCall(com, "MapUtil", mapUtilFunction com thisArg "addToSet", t, [ arg; c ], ?loc = r)
        |> Some
    | ("IsProperSubsetOf" | "IsProperSupersetOf" | "UnionWith" | "IntersectWith" | "ExceptWith" | "IsSubsetOf" | "IsSupersetOf" as meth),
      Some c,
      args ->
        let meth = Naming.lowerFirst meth
        let args = injectArg com ctx r "Set" meth i.GenericArgs args
        Helper.LibCall(com, "Set", meth, t, c :: args, ?loc = r) |> Some
    | "CopyTo", Some c, args ->
        let count = getFieldWith r Int32.Number c "size"

        match args with
        | [ target ] ->
            Helper.LibCall(com, "Set", "copyToArray", t, [ c; target; makeIntConst 0; makeIntConst 0; count ], ?loc = r)
            |> Some
        | [ target; targetIndex ] ->
            Helper.LibCall(com, "Set", "copyToArray", t, [ c; target; makeIntConst 0; targetIndex; count ], ?loc = r)
            |> Some
        | [ target; targetIndex; copyCount ] ->
            Helper.LibCall(
                com,
                "Set",
                "copyToArray",
                t,
                [ c; target; makeIntConst 0; targetIndex; copyCount ],
                ?loc = r
            )
            |> Some
        | _ -> None
    | "SetEquals", Some c, [ other ] -> Helper.LibCall(com, "Set", "setEquals", t, [ c; other ], ?loc = r) |> Some
    | "Overlaps", Some c, [ other ] -> Helper.LibCall(com, "Set", "overlaps", t, [ c; other ], ?loc = r) |> Some
    | "SymmetricExceptWith", Some c, [ other ] ->
        Helper.LibCall(com, "Set", "symmetricExceptWith", t, [ c; other ], ?loc = r)
        |> Some
    | _ -> None

let exceptions (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    // The fields are on the instance, and `super.message` only looks in the parent class
    let getExceptionField e fieldName =
        let e =
            match e with
            | Value(BaseValue(Some boundThis, _), _) -> IdentExpr boundThis
            | Value(BaseValue(None, typ), r) -> Value(ThisValue typ, r)
            | e -> e

        getFieldWith r t e fieldName |> Some

    match i.CompiledName, thisArg with
    | ".ctor", _ ->
        match i.DeclaringEntityFullName with
        | "System.Collections.Generic.KeyNotFoundException"
        | "System.ObjectDisposedException"
        | BuiltinSystemException _ -> bclType com ctx r t i thisArg args
        // The library classes have no CancellationToken or Task property
        | "System.OperationCanceledException"
        | "System.Threading.Tasks.TaskCanceledException" as entName ->
            let className = entName.Substring(entName.LastIndexOf('.') + 1)

            let construct args =
                Helper.LibCall(com, "AsyncBuilder", className, t, args, isConstructor = true, ?loc = r)

            match List.tryLast i.SignatureArgTypes with
            | Some(DeclaredTypeFullName(Types.cancellationToken | Types.task)) ->
                let args, dropped = List.splitAt (List.length args - 1) args

                if List.exists (canHaveSideEffects com) dropped then
                    let bindings, args =
                        args
                        |> List.map (fun arg ->
                            if canHaveSideEffects com arg then
                                let ident = makeUniqueIdent com ctx arg.Type "arg"
                                Some(ident, arg), IdentExpr ident
                            else
                                None, arg
                        )
                        |> List.unzip

                    (List.choose id bindings, Sequential(dropped @ [ construct args ]))
                    ||> List.foldBack (fun (ident, value) body -> Let(ident, value, body))
                    |> Some
                else
                    construct args |> Some
            | _ -> construct args |> Some
        | _ ->
            Helper.LibCall(com, "Util", "Exception", Any, args, isConstructor = true)
            |> Some
    | "get_Message", Some(Value(BaseValue _, _) as e) -> getExceptionField e "message"
    | "get_Message", Some e -> Helper.LibCall(com, "Util", "getExceptionMessage", t, [ e ], ?loc = r) |> Some
    | "get_StackTrace", Some e -> getExceptionField e "stack"
    | "get_InnerException", Some e -> getExceptionField e "innerException"
    | ("get_ParamName" | "get_ObjectName"), Some _ -> bclType com ctx r t i thisArg args
    | _ -> None

let unchecked (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName, args with
    | "DefaultOf", _ -> (genArg com ctx r 0 i.GenericArgs) |> defaultof com ctx r |> Some
    | "Hash", [ arg ] -> structuralHash com r arg |> Some
    | "Equals", [ arg1; arg2 ] -> equals com ctx r true arg1 arg2 |> Some
    | "Compare", [ arg1; arg2 ] -> compare com ctx r arg1 arg2 |> Some
    | ("NonNull" | "WithNull"), [ arg ] -> arg |> Some
    | _ -> None

let enums (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg, i.CompiledName, args with
    | Some this, "HasFlag", [ arg ] ->
        // x.HasFlags(y) => (int x) &&& (int y) <> 0
        makeBinOp r (Int32.Number) this arg BinaryAndBitwise
        |> fun bitwise -> makeEqOp r bitwise (makeIntConst 0) BinaryUnequal
        |> Some
    | None,
      Patterns.DicContains (dict [ "Parse", "parseEnum"
                                   "TryParse", "tryParseEnum"
                                   "IsDefined", "isEnumDefined"
                                   "GetName", "getEnumName"
                                   "GetNames", "getEnumNames"
                                   "GetValues", "getEnumValues"
                                   "GetUnderlyingType", "getEnumUnderlyingType" ]) meth,
      args ->
        let args =
            match meth, args with
            // TODO: Parse at compile time if we know the type
            | "parseEnum", [ value ] -> [ makeTypeInfo None t; value ]
            | "tryParseEnum", [ value; refValue ] ->
                [ genArg com ctx r 0 i.GenericArgs |> makeTypeInfo None; value; refValue ]
            | _ -> args

        Helper.LibCall(com, "Reflection", meth, t, args, ?loc = r) |> Some
    | _ -> None

let log (com: ICompiler) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    let args =
        match args with
        | [] -> []
        | [ v ] -> [ v ]
        | (StringConst _ as format) :: formatArgs ->
            let args = format :: List.map normalizeIntegerFormatArg formatArgs
            [ Helper.LibCall(com, "String", "format", t, args, i.SignatureArgTypes) ]
        | _ -> [ args.Head ]

    Helper.GlobalCall("console", t, args, memb = "log", ?loc = r)

let bitConvert (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "GetBytes" ->
        let memberName =
            match args.Head.Type with
            | Boolean -> "getBytesBoolean"
            | Char
            | String -> "getBytesChar"
            | Number(Int16, _) -> "getBytesInt16"
            | Number(Int32, _) -> "getBytesInt32"
            | Number(UInt16, _) -> "getBytesUInt16"
            | Number(UInt32, _) -> "getBytesUInt32"
            | Number(Float32, _) -> "getBytesSingle"
            | Number(Float64, _) -> "getBytesDouble"
            | Number(Int64, _) -> "getBytesInt64"
            | Number(UInt64, _) -> "getBytesUInt64"
            | x -> FableError $"Unsupported type in BitConverter.GetBytes(): %A{x}" |> raise

        let expr =
            Helper.LibCall(com, "BitConverter", memberName, t, args, i.SignatureArgTypes, ?loc = r)

        if com.Options.TypedArrays then
            expr |> Some
        else
            toArray r t expr |> Some // convert to dynamic array
    | _ ->
        let memberName = Naming.lowerFirst i.CompiledName

        Helper.LibCall(com, "BitConverter", memberName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some

// The library decodes into a Uint8Array regardless of the typedArrays option
let private decodedBytes (com: ICompiler) r t expr =
    if com.Options.TypedArrays then
        expr
    else
        toArray r t expr

let convert (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    let stringToParse () =
        match args, i.SignatureArgTypes with
        | [ ExprType String as str ], _ -> Some str
        | [ ExprType String; _ ], [ _; Number _ ] -> None
        | [ ExprType String as str; provider ], _ ->
            match provider with
            | InvariantCulture -> ()
            | _ -> WarningCodes.formatProviderIgnored |> addWarningWithCode com ctx.InlinePath r

            Some str
        | _ -> None

    match i.CompiledName with
    | "ToSByte"
    | "ToByte"
    | "ToInt16"
    | "ToUInt16"
    | "ToInt32"
    | "ToUInt32" ->
        match stringToParse () with
        | Some str -> parseInt com ctx r t str |> Some
        | None -> round com args |> toInt com ctx r t |> Some
    | "ToInt64"
    | "ToUInt64" ->
        match stringToParse () with
        | Some str -> parseInt com ctx r t str |> wrapLong com ctx r t |> Some
        | None -> round com args |> toLong com ctx r t |> Some
    | "ToSingle"
    | "ToDouble" -> toFloat com ctx r t args |> Some
    | "ToDecimal" ->
        match args with
        // Convert.ToDecimal(string) parses with Decimal.Parse's default style
        | ExprType String :: _ -> Helper.LibCall(com, "Decimal", "parse", t, [ args.Head ], ?loc = r) |> Some
        | _ -> toDecimal com ctx r t args |> Some
    | "ToChar" -> toChar com ctx r args.Head |> Some
    | "ToString" -> toString com ctx r args |> Some
    | "ToBase64String"
    | "FromBase64String" ->
        if not (List.isSingle args) then
            WarningCodes.base64ArgumentsIgnored |> addWarningWithCode com ctx.InlinePath r

        let expr =
            Helper.LibCall(com, "String", (Naming.lowerFirst i.CompiledName), t, args, i.SignatureArgTypes, ?loc = r)

        match i.CompiledName with
        | "FromBase64String" -> decodedBytes com r t expr |> Some
        | _ -> Some expr
    | "ToHexString"
    | "ToHexStringLower" ->
        Helper.LibCall(com, "String", Naming.lowerFirst i.CompiledName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "FromHexString" when List.isSingle args ->
        Helper.LibCall(com, "String", "fromHexString", t, args, i.SignatureArgTypes, ?loc = r)
        |> decodedBytes com r t
        |> Some
    | _ -> None

let console (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "get_Out" -> Helper.GlobalIdent("console", "log", t) |> Some
    | "get_Error" -> Helper.GlobalIdent("console", "error", t) |> Some
    | "Write" ->
        WarningCodes.writeBehavesAsWriteLine |> addWarningWithCode com ctx.InlinePath r
        log com r t i thisArg args |> Some
    | "WriteLine" -> log com r t i thisArg args |> Some
    | _ -> None

/// System.IO.TextWriter, as returned by Console.Out/Console.Error: `thisArg`
/// is the console.log/console.error function itself, so WriteLine just calls it.
let textWriter (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg, i.CompiledName with
    | Some writeFn, "WriteLine" -> Helper.Application(writeFn, t, args, ?loc = r) |> Some
    | _ -> None

let debug (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Write" ->
        WarningCodes.writeBehavesAsWriteLine |> addWarningWithCode com ctx.InlinePath r
        log com r t i thisArg args |> Some
    | "WriteLine" -> log com r t i thisArg args |> Some
    | "Break" -> makeDebugger r |> Some
    | "Assert" ->
        let unit = Value(Null Unit, None)

        match args with
        | []
        | [ Value(BoolConstant true, _) ] -> Some unit
        | [ Value(BoolConstant false, _) ] -> makeDebugger r |> Some
        | arg :: _ ->
            // emit i "if (!$0) { debugger; }" i.args |> Some
            let cond = Operation(Unary(UnaryNot, arg), Tags.empty, Boolean, r)
            IfThenElse(cond, makeDebugger r, unit, r) |> Some
    | _ -> None

/// Drops the `IFormatProvider` (and `DateTimeStyles`, where present) a date/time `Parse` was
/// given, warning once per discarded argument. `Parse arg` with no extra argument discards
/// nothing, so it must not warn.
let ignoreFormatProvider com (ctx: Context) r meth args =
    // Passing InvariantCulture asks for exactly what Fable does, so there is nothing to report.
    let warnProvider culture =
        match culture with
        | InvariantCulture -> ()
        | _ -> WarningCodes.formatProviderIgnored |> addWarningWithCode com ctx.InlinePath r

    let warnStyles styles =
        match styles with
        | NumberConst(NumberValue.Int32 0, _) -> () // DateTimeStyles.None: no special handling
        | _ -> WarningCodes.dateTimeStylesIgnored |> addWarningWithCode com ctx.InlinePath r

    match meth, args with
    | "Parse", arg :: culture :: styles :: _ ->
        warnProvider culture
        warnStyles styles
        [ arg ]
    | "Parse", arg :: culture :: _ ->
        warnProvider culture
        [ arg ]
    | "Parse", arg :: _ -> [ arg ]
    | "TryParse", input :: culture :: styles :: defVal :: _ ->
        warnProvider culture
        warnStyles styles
        [ input; defVal ]
    | "TryParse", input :: culture :: defVal :: _ ->
        warnProvider culture
        [ input; defVal ]
    | _ -> args

let private warnOnSubMillisecondPrecisionLoss
    (com: ICompiler)
    (ctx: Context)
    r
    (typeName: string)
    (i: CallInfo)
    (args: Expr list)
    =
    let ticksPerMillisecond = 10000L
    let microsecondsPerMillisecond = 1000L

    let isInt32 (e: Expr) =
        match e.Type with
        | Number(Int32, NumberInfo.Empty) -> true
        | _ -> false

    let lossyArg =
        match typeName, i.CompiledName, args with
        | ("DateTime" | "DateTimeOffset"), ".ctor", (ExprType(Number(Int64, _)) as ticks) :: _
        | ("DateTime" | "DateTimeOffset"), "AddTicks", [ ticks ]
        | "TimeSpan", (".ctor" | "FromTicks"), [ ticks ]
        | "TimeOnly", ".ctor", [ ExprType(Number(Int64, _)) as ticks ] -> Some(ticks, ticksPerMillisecond)
        | ("DateTime" | "DateTimeOffset"), ".ctor", _ :: _ :: _ :: _ :: _ :: _ :: _ :: us :: _ when isInt32 us ->
            Some(us, microsecondsPerMillisecond)
        | "TimeSpan", ".ctor", [ _; _; _; _; _; us ]
        | "TimeOnly", ".ctor", [ _; _; _; _; us ] -> Some(us, microsecondsPerMillisecond)
        | _ -> None

    match lossyArg with
    | _ when com.Options.JsTemporal -> ()
    | None -> ()
    | Some(MaybeCasted(Call(Import({ Selector = "getTicks" }, _, _), _, _, _)), _) -> ()
    | Some(Value(NumberConstant(NumberValue.Int64 value, _), _), unitsPerMillisecond) when
        value % unitsPerMillisecond = 0L
        ->
        ()
    | Some(Value(NumberConstant(NumberValue.Int32 value, _), _), unitsPerMillisecond) when
        int64 value % unitsPerMillisecond = 0L
        ->
        ()
    | Some _ ->
        WarningCodes.subMillisecondPrecisionDropped typeName
        |> addWarningWithCode com ctx.InlinePath r

let dateTime (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName = dateTimeModule com
    warnOnSubMillisecondPrecisionLoss com ctx r "DateTime" i args

    match i.CompiledName with
    | ".ctor" ->
        match args with
        | [] -> Helper.LibCall(com, moduleName, "minValue", t, [], [], ?loc = r) |> Some
        | ExprType(Number(Int64, _)) :: _ ->
            Helper.LibCall(com, moduleName, "fromTicks", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | ExprType(DeclaredType(ent, [])) :: _ when ent.FullName = Types.dateOnly ->
            if com.Options.JsTemporal then
                Helper.LibCall(com, "DateOnlyTemporal", "toDateTime", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
            else
                Helper.LibCall(com, moduleName, "fromDateTime", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
        | _ ->
            let last = List.last args

            match args.Length, last.Type with
            | 7, Number(_, NumberInfo.IsEnum ent) when ent.FullName = "System.DateTimeKind" ->
                let args = (List.take 6 args) @ [ makeIntConst 0; last ]

                let argTypes = (List.take 6 i.SignatureArgTypes) @ [ Int32.Number; last.Type ]

                Helper.LibCall(com, moduleName, "create", t, args, argTypes, ?loc = r) |> Some

            | 8, Number(Int32, NumberInfo.Empty) ->
                Helper.LibCall(com, moduleName, "createWithMicroseconds", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
            | 9, Number(_, NumberInfo.IsEnum ent) when
                ent.FullName = "System.DateTimeKind"
                && (
                    match args[7].Type with
                    | Number(Int32, NumberInfo.Empty) -> true
                    | _ -> false
                )
                ->
                Helper.LibCall(com, moduleName, "createWithMicroseconds", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some

            | _ ->
                Helper.LibCall(com, moduleName, "create", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
    | "ToString" ->
        Helper.LibCall(com, moduleName, "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "Subtract" when com.Options.JsTemporal ->
        // Overloaded on the argument: DateTime -> TimeSpan, TimeSpan -> DateTime
        let meth =
            match i.SignatureArgTypes with
            | [ Builtin BclDateTime ] -> "subtractDate"
            | _ -> "subtractTimeSpan"

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "get_Kind" ->
        Helper.LibCall(com, moduleName, "getKind", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_Ticks" ->
        Helper.LibCall(com, moduleName, "getTicks", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_Year"
    | "get_Month"
    | "get_Day"
    | "get_Hour"
    | "get_Minute"
    | "get_Second"
    | "get_Millisecond"
    | "get_DayOfYear" when com.Options.JsTemporal ->
        // These map one-to-one onto the equivalent Temporal.PlainDateTime properties
        let fieldName = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        getFieldWith r t thisArg.Value fieldName |> Some
    | meth ->
        let args = ignoreFormatProvider com ctx r meth args
        let meth = Naming.removeGetSetPrefix meth |> Naming.lowerFirst

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some


let dateTimeOffset (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName = dateTimeOffsetModule com
    warnOnSubMillisecondPrecisionLoss com ctx r "DateTimeOffset" i args

    match i.CompiledName with
    | ".ctor" ->
        match args with
        | [] -> Helper.LibCall(com, moduleName, "minValue", t, [], [], ?loc = r) |> Some
        | ExprType(Number(Int64, _)) :: _ ->
            Helper.LibCall(com, moduleName, "fromTicks", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | ExprType(DeclaredType(ent, [])) :: _ when ent.FullName = Types.datetime ->
            Helper.LibCall(com, moduleName, "fromDate", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | ExprType(DeclaredType(ent, [])) :: _ when ent.FullName = Types.dateOnly ->
            if com.Options.JsTemporal then
                Helper.LibCall(com, "DateOnlyTemporal", "toDateTimeOffset", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
            else
                Helper.LibCall(com, moduleName, "fromDateTime", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
        | _ ->
            match args.Length with
            | 7
            | 8 ->
                Helper.LibCall(com, moduleName, "create", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
            | 9 when
                (match args[7].Type with
                 | Number(Int32, NumberInfo.Empty) -> true
                 | _ -> false)
                ->
                Helper.LibCall(com, moduleName, "createWithMicroseconds", t, args, i.SignatureArgTypes, ?loc = r)
                |> Some
            | _ ->
                "JavaScript Date doesn't support microseconds precision"
                |> addError com ctx.InlinePath r

                None
    | "op_Implicit" ->
        Helper.LibCall(com, moduleName, "fromDate", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ToString" ->
        Helper.LibCall(com, moduleName, "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "get_Offset" ->
        Helper.LibCall(com, moduleName, "offset", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "Subtract" when com.Options.JsTemporal ->
        // Overloaded on the argument: DateTimeOffset -> TimeSpan, TimeSpan -> DateTimeOffset
        let meth =
            match i.SignatureArgTypes with
            | [ Builtin BclDateTimeOffset ] -> "subtractDate"
            | _ -> "subtractTimeSpan"

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "get_UtcDateTime" when com.Options.JsTemporal ->
        Helper.LibCall(com, moduleName, "utcDateTime", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_UtcDateTime" ->
        Helper.LibCall(com, "DateOffset", "toUniversalTime", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_DateTime" when com.Options.JsTemporal ->
        Helper.LibCall(com, moduleName, "dateTimeProp", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_DateTime" ->
        let kind = DateTimeKind.Unspecified |> int |> makeIntConst

        Helper.LibCall(
            com,
            "Date",
            "fromDateTimeOffset",
            t,
            [ thisArg.Value; kind ],
            [ thisArg.Value.Type; kind.Type ],
            ?loc = r
        )
        |> Some
    | "get_Ticks" ->
        // Non-temporal DateTimeOffset reuses Date.getTicks; the Temporal module has its own
        let ticksModule =
            if com.Options.JsTemporal then
                moduleName
            else
                "Date"

        Helper.LibCall(com, ticksModule, "getTicks", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_UtcTicks" ->
        Helper.LibCall(com, moduleName, "getUtcTicks", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    | "get_Year"
    | "get_Month"
    | "get_Day"
    | "get_Hour"
    | "get_Minute"
    | "get_Second"
    | "get_Millisecond"
    | "get_DayOfYear" when com.Options.JsTemporal ->
        // These map one-to-one onto the equivalent Temporal.ZonedDateTime properties
        let fieldName = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        getFieldWith r t thisArg.Value fieldName |> Some
    | meth ->
        let args = ignoreFormatProvider com ctx r meth args
        let meth = Naming.removeGetSetPrefix meth |> Naming.lowerFirst

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some


let dateOnly (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName = dateOnlyModule com

    match i.CompiledName with
    | ".ctor" when args.Length = 4 ->
        "DateOnly constructor with the calendar parameter is not supported."
        |> addError com ctx.InlinePath r

        None
    | ".ctor" ->
        Helper.LibCall(com, moduleName, "create", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ToString" ->
        match args with
        | [ ExprType String ]
        | [ StringConst _ ] ->
            "DateOnly.ToString without CultureInfo is not supported, please add CultureInfo.InvariantCulture"
            |> addError com ctx.InlinePath r

            None
        | [ StringConst("d" | "o" | "O"); _ ] ->
            Helper.LibCall(com, moduleName, "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | [ StringConst _; _ ] ->
            "DateOnly.ToString doesn't support custom format. It only handles \"d\", \"o\", \"O\" format, with CultureInfo.InvariantCulture."
            |> addError com ctx.InlinePath r

            None
        | [ _ ] ->
            Helper.LibCall(
                com,
                moduleName,
                "toString",
                t,
                makeStrConst "d" :: args,
                i.SignatureArgTypes,
                ?thisArg = thisArg,
                ?loc = r
            )
            |> Some
        | _ -> None
    | "Equals"
    | "CompareTo" -> valueTypes com ctx r t i thisArg args
    | "AddDays"
    | "AddMonths"
    | "AddYears" when not com.Options.JsTemporal ->
        let meth = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        Helper.LibCall(com, "Date", meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "get_Year"
    | "get_Month"
    | "get_Day"
    | "get_DayOfYear" when com.Options.JsTemporal ->
        let fieldName = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        getFieldWith r t thisArg.Value fieldName |> Some
    | meth ->
        let args = ignoreFormatProvider com ctx r meth args
        let meth = Naming.removeGetSetPrefix meth |> Naming.lowerFirst

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some

let timeSpans (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName = timeSpanModule com
    warnOnSubMillisecondPrecisionLoss com ctx r "TimeSpan" i args

    let timeSpanLibCall meth args =
        let args = ignoreFormatProvider com ctx r meth args
        let meth = Naming.removeGetSetPrefix meth |> Naming.lowerFirst

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some

    let isNotDefaultInt64ZeroValue (expr: Expr) =
        match expr with
        | Value(NumberConstant(NumberValue.Int64 0L, _), _) -> false
        | _ -> true

    let limitArgsCountToMilliseconds (meth: string) (maxArgsCount: int) =
        if args.Length > maxArgsCount then
            if isNotDefaultInt64ZeroValue args.[maxArgsCount] then
                WarningCodes.timeSpanPrecisionIgnored |> addWarningWithCode com ctx.InlinePath r

            args |> List.take maxArgsCount |> timeSpanLibCall meth

        else
            timeSpanLibCall meth args

    // let callee = match i.callee with Some c -> c | None -> i.args.Head
    match i.CompiledName with
    | ".ctor" ->
        let meth =
            match args with
            | [ _ticks ] -> "fromTicks"
            | _ -> "create"

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "get_TotalMilliseconds" when not com.Options.JsTemporal -> TypeCast(thisArg.Value, t) |> Some
    | "Equals" -> valueTypes com ctx r t i thisArg args
    | "op_Multiply" ->
        // .NET overloads the operator on both sides: TimeSpan * float and float * TimeSpan
        let args, argTypes =
            match i.SignatureArgTypes with
            | Builtin BclTimeSpan :: _ -> args, i.SignatureArgTypes
            | _ -> List.rev args, List.rev i.SignatureArgTypes

        Helper.LibCall(com, moduleName, "multiply", t, args, argTypes, ?loc = r) |> Some
    | "Divide" when com.Options.JsTemporal ->
        // Overloaded on the argument: TimeSpan -> float ratio, float -> TimeSpan
        let meth =
            match i.SignatureArgTypes with
            | [ Builtin BclTimeSpan ] -> "divideByTimeSpan"
            | _ -> "divide"

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "get_Days"
    | "get_Hours"
    | "get_Minutes"
    | "get_Seconds"
    | "get_Milliseconds" when com.Options.JsTemporal ->
        let fieldName = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        getFieldWith r t thisArg.Value fieldName |> Some
    | "ToString" when (args.Length = 1) ->
        "TimeSpan.ToString with one argument is not supported, because it depends on local culture, please add CultureInfo.InvariantCulture"
        |> addError com ctx.InlinePath r

        None
    | "ToString" when (args.Length = 2) ->
        match args.Head with
        | StringConst "c"
        | StringConst "g"
        | StringConst "G" ->
            Helper.LibCall(com, moduleName, "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            "TimeSpan.ToString don't support custom format. It only handles \"c\", \"g\" and \"G\" format, with CultureInfo.InvariantCulture."
            |> addError com ctx.InlinePath r

            None
    | "FromDays" -> limitArgsCountToMilliseconds "fromDays" 5
    | "FromHours" -> limitArgsCountToMilliseconds "fromHours" 4
    | "FromMinutes" -> limitArgsCountToMilliseconds "fromMinutes" 3
    | "FromSeconds" -> limitArgsCountToMilliseconds "fromSeconds" 2
    | "FromMilliseconds" -> limitArgsCountToMilliseconds "fromMilliseconds" 1

    | meth -> timeSpanLibCall meth args

let timeOnly (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let moduleName = timeOnlyModule com
    warnOnSubMillisecondPrecisionLoss com ctx r "TimeOnly" i args

    match i.CompiledName with
    | ".ctor" ->
        match args with
        | [ ExprType(Number(Int64, _)) ] ->
            Helper.LibCall(com, moduleName, "fromTicks", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | _ ->
            Helper.LibCall(com, moduleName, "create", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
    | "get_MinValue" when not com.Options.JsTemporal -> makeIntConst 0 |> Some
    | "Equals"
    | "CompareTo" -> valueTypes com ctx r t i thisArg args
    | "ToTimeSpan" when not com.Options.JsTemporal ->
        // The representation is identical
        thisArg
    | "get_Hour"
    | "get_Minute"
    | "get_Second"
    | "get_Millisecond"
    | "get_Microsecond"
    | "get_Nanosecond" when com.Options.JsTemporal ->
        let fieldName = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        getFieldWith r t thisArg.Value fieldName |> Some
    | "get_Hour"
    | "get_Minute"
    | "get_Second"
    | "get_Millisecond" ->
        // Translate TimeOnly properties with a name in singular to the equivalent properties on TimeSpan
        timeSpans com ctx r t { i with CompiledName = i.CompiledName + "s" } thisArg args
    | "get_Ticks" when not com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpan", "ticks", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "ToString" ->
        match args with
        | [ ExprType String ]
        | [ StringConst _ ] ->
            "TimeOnly.ToString without CultureInfo is not supported, please add CultureInfo.InvariantCulture"
            |> addError com ctx.InlinePath r

            None
        | [ StringConst("r" | "R" | "o" | "O" | "t" | "T"); _ ] ->
            Helper.LibCall(com, moduleName, "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
        | [ StringConst _; _ ] ->
            "TimeOnly.ToString doesn't support custom format. It only handles \"r\", \"R\", \"o\", \"O\", \"t\", \"T\" format, with CultureInfo.InvariantCulture."
            |> addError com ctx.InlinePath r

            None
        | [ _ ] ->
            Helper.LibCall(
                com,
                moduleName,
                "toString",
                t,
                makeStrConst "t" :: args,
                i.SignatureArgTypes,
                ?thisArg = thisArg,
                ?loc = r
            )
            |> Some
        | _ -> None
    | meth ->
        let args = ignoreFormatProvider com ctx r meth args
        let meth = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

        Helper.LibCall(com, moduleName, meth, t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
        |> Some

let timers (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | ".ctor", _, _ ->
        Helper.LibCall(com, "Timer", "default", t, args, i.SignatureArgTypes, isConstructor = true, ?loc = r)
        |> Some
    | Naming.StartsWith "get_" meth, Some x, _ -> getFieldWith r t x meth |> Some
    | Naming.StartsWith "set_" meth, Some x, [ value ] -> setExpr r x (makeStrConst meth) value |> Some
    | meth, Some x, args -> Helper.InstanceCall(x, meth, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | _ -> None

let stopwatch (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let toTimeSpan (ms: Expr) =
        Helper.LibCall(com, timeSpanModule com, "fromMilliseconds", t, [ ms ], ?loc = r)

    let float64 = Number(Float64, NumberInfo.Empty)

    match i.CompiledName, thisArg with
    | ".ctor", _ -> Helper.LibCall(com, "Stopwatch", "create", t, [], ?loc = r) |> Some
    | ("StartNew" | "GetTimestamp" as meth), None ->
        Helper.LibCall(com, "Stopwatch", Naming.lowerFirst meth, t, [], ?loc = r)
        |> Some
    | ("Start" | "Stop" | "Reset" | "Restart" as meth), Some x ->
        Helper.LibCall(com, "Stopwatch", Naming.lowerFirst meth, t, [ x ], ?loc = r)
        |> Some
    | ("get_IsRunning" | "get_ElapsedMilliseconds" | "get_ElapsedTicks" as meth), Some x ->
        Helper.LibCall(com, "Stopwatch", Naming.removeGetSetPrefix meth |> Naming.lowerFirst, t, [ x ], ?loc = r)
        |> Some
    | "get_Elapsed", Some x ->
        Helper.LibCall(com, "Stopwatch", "elapsedTotalMilliseconds", float64, [ x ], ?loc = r)
        |> toTimeSpan
        |> Some
    | "GetElapsedTime", None ->
        Helper.LibCall(com, "Stopwatch", "getElapsedTotalMilliseconds", float64, args, ?loc = r)
        |> toTimeSpan
        |> Some
    | _ -> None

let systemEnv (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "get_NewLine" -> Some(makeStrConst "\n")
    | "GetEnvironmentVariable" ->
        Helper.LibCall(com, "Environment", "getEnvironmentVariable", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "get_ProcessorCount" -> Helper.LibCall(com, "Environment", "processorCount", t, [], ?loc = r) |> Some
    | "get_CurrentDirectory" -> Helper.GlobalCall("process", t, [], memb = "cwd", ?loc = r) |> Some
    | "set_CurrentDirectory" -> Helper.GlobalCall("process", t, args, memb = "chdir", ?loc = r) |> Some
    | _ -> None

let paths (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "GetDirectoryName" ->
        Helper.ImportedCall("path", "dirname", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetExtension" ->
        Helper.ImportedCall("path", "extname", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetFileName" ->
        Helper.ImportedCall("path", "basename", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetFileNameWithoutExtension" ->
        Helper.LibCall(com, "Path", "getFileNameWithoutExtension", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetFullPath" ->
        Helper.ImportedCall("path", "resolve", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetRandomFileName" -> Helper.LibCall(com, "Path", "getRandomFileName", t, [], ?loc = r) |> Some
    | "GetTempFileName" -> Helper.LibCall(com, "Path", "getTempFileName", t, [], ?loc = r) |> Some
    | "GetTempPath" -> Helper.ImportedCall("os", "tmpdir", t, [], ?loc = r) |> Some
    | "HasExtension" ->
        Helper.LibCall(com, "Path", "hasExtension", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "Combine" ->
        Helper.ImportedCall("path", "join", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let files (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Copy" ->
        Helper.ImportedCall("fs", "copyFileSync", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "Delete" ->
        Helper.ImportedCall("fs", "unlinkSync", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "Exists" ->
        Helper.ImportedCall("fs", "existsSync", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "Move" ->
        Helper.ImportedCall("fs", "renameSync", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ReadAllBytes" ->
        Helper.LibCall(com, "File", "readAllBytes", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ReadAllLines" ->
        Helper.LibCall(com, "File", "readAllLines", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "ReadAllText" ->
        Helper.LibCall(com, "File", "readAllText", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "WriteAllBytes" ->
        Helper.LibCall(com, "File", "writeAllBytes", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "WriteAllLines" ->
        Helper.LibCall(com, "File", "writeAllLines", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "WriteAllText" ->
        Helper.ImportedCall("fs", "writeFileSync", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let directories (com: ICompiler) (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Exists" ->
        Helper.LibCall(com, "Directory", "exists", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "CreateDirectory" ->
        Helper.LibCall(com, "Directory", "createDirectory", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

// Initial support, making at least InvariantCulture compile-able
// to be used System.Double.Parse and System.Single.Parse
// see https://github.com/fable-compiler/Fable/pull/1197#issuecomment-348034660
let globalization
    (com: ICompiler)
    (ctx: Context)
    (_: SourceLocation option)
    t
    (i: CallInfo)
    (_: Expr option)
    (_: Expr list)
    =
    match i.CompiledName with
    | "get_InvariantCulture" ->
        // System.Globalization namespace is not supported by Fable. The value InvariantCulture will be compiled to an empty object literal
        ObjectExpr([], t, None) |> Some
    | _ -> None

let random (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", _ ->
        match args with
        | [] -> Helper.LibCall(com, "Random", "nonSeeded", t, [], [], ?loc = r) |> Some
        | args ->
            Helper.LibCall(com, "Random", "seeded", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
    | "get_Shared", None -> Helper.LibCall(com, "Random", "shared", t, [], ?loc = r) |> Some
    // Not yet supported
    | ("NextInt64" | "NextSingle"), _ -> None
    | meth, Some thisArg ->
        let meth =
            if meth = "Next" then
                $"Next%d{List.length args}"
            else
                meth

        Helper.InstanceCall(thisArg, meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let cancels (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let isRegistration =
        i.DeclaringEntityFullName = "System.Threading.CancellationTokenRegistration"

    match i.CompiledName with
    | "get_None" // TODO: implement as non-cancellable token
    | ".ctor" ->
        Helper.LibCall(com, "Async", "createCancellationToken", t, args, i.SignatureArgTypes)
        |> Some
    | "get_Token" when not isRegistration -> thisArg
    | "Cancel"
    | "CancelAfter"
    | "get_IsCancellationRequested"
    | "ThrowIfCancellationRequested" ->
        let args, argTypes =
            match thisArg with
            | Some c -> c :: args, c.Type :: i.SignatureArgTypes
            | None -> args, i.SignatureArgTypes

        Helper.LibCall(
            com,
            "Async",
            Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst,
            t,
            args,
            argTypes,
            ?loc = r
        )
        |> Some
    | "CreateLinkedTokenSource" ->
        let tokens =
            match args with
            | [ ExprType(Array _) as tokens ] -> tokens
            | tokens -> makeArray (List.head i.SignatureArgTypes) tokens

        Helper.LibCall(com, "Async", "createLinkedTokenSource", t, [ tokens ], ?loc = r)
        |> Some
    // A default registration is null, see disposables
    | "Dispose" when isRegistration ->
        Helper.LibCall(com, "Util", "disposeSafe", t, [ thisArg.Value ], ?loc = r)
        |> Some
    | "Unregister" when isRegistration ->
        Helper.LibCall(com, "Async", "unregister", t, [ thisArg.Value ], ?loc = r)
        |> Some
    // TODO: Add check so CancellationTokenSource cannot be cancelled after disposed?
    | "Dispose" -> Helper.InstanceCall(thisArg.Value, i.CompiledName, t, [], ?loc = r) |> Some
    | "Register" ->
        Helper.InstanceCall(thisArg.Value, "register", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let monitor (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Enter"
    | "Exit" -> Null Type.Unit |> makeValue r |> Some
    | _ -> None

let activator (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | "CreateInstance", None, ([ _type ] | [ _type; (ExprType(Array(Any, _))) ]) ->
        Helper.LibCall(com, "Reflection", "createInstance", t, args, ?loc = r) |> Some
    | _ -> None

let private isTimeSpan =
    function
    | DeclaredTypeFullName Types.timespan -> true
    | _ -> false

let private regexCall
    com
    (ctx: Context)
    r
    t
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    (argTypes: Type list)
    =
    let propInt p callee = getExpr r t callee (makeIntConst p)
    let propStr p callee = getExpr r t callee (makeStrConst p)

    checkRegexOptions
        com
        ctx
        r
        (RegexOption.IgnoreCase
         ||| RegexOption.Multiline
         ||| RegexOption.Compiled
         ||| RegexOption.Singleline
         ||| RegexOption.ECMAScript
         ||| RegexOption.NonBacktracking)
        args

    let isGroup =
        match thisArg with
        | Some(ExprType(DeclaredTypeFullName Types.regexGroup)) -> true
        | _ -> false

    let createRegex r t args =
        match args with
        | [ StringConst pattern ] -> makeRegexConst r pattern []
        | StringConst pattern :: (RegexFlags flags) :: _ -> makeRegexConst r pattern flags
        | _ -> Helper.LibCall(com, "RegExp", "create", t, args, ?loc = r)

    match i.CompiledName with
    | ".ctor" -> createRegex r t args |> Some
    | "get_Options" ->
        Helper.LibCall(com, "RegExp", "options", t, [ thisArg.Value ], [ thisArg.Value.Type ], ?loc = r)
        |> Some
    // Capture
    | "get_Index" ->
        if not isGroup then
            emitExpr r t [ thisArg.Value ] "$0?.index ?? 0" |> Some
        else
            "Accessing index of Regex groups is not supported"
            |> addErrorAndReturnNull com ctx.InlinePath r
            |> Some
    | "get_Value" ->
        if isGroup then
            Helper.LibCall(com, "RegExp", "groupValue", t, [ thisArg.Value ], ?loc = r)
            |> Some
        else
            emitExpr r t [ thisArg.Value ] "$0?.[0] ?? \"\"" |> Some
    | "get_Length" ->
        if isGroup then
            Helper.LibCall(com, "RegExp", "groupValue", String, [ thisArg.Value ])
            |> propStr "length"
            |> Some
        else
            emitExpr r t [ thisArg.Value ] "($0?.[0] ?? \"\").length" |> Some
    // Group
    | "get_Success" ->
        if isGroup then
            Helper.LibCall(com, "RegExp", "groupSuccess", t, [ thisArg.Value ], ?loc = r)
            |> Some
        else
            emitExpr r t [ thisArg.Value ] "$0?.[0] != null" |> Some
    // Match
    | "get_Groups" -> Helper.LibCall(com, "RegExp", "groups", t, [ thisArg.Value ], ?loc = r) |> Some
    // MatchCollection & GroupCollection
    | "get_Item" when i.DeclaringEntityFullName = Types.regexGroupCollection ->
        // can be group index or group name
        //        `m.Groups.[0]` `m.Groups.["name"]`
        match (args |> List.head).Type with
        | String ->
            Helper.LibCall(com, "RegExp", "groupByName", t, [ thisArg.Value; args.Head ], ?loc = r)
            |> Some
        | _ ->
            // index
            getExpr r t thisArg.Value args.Head |> Some
    | "get_Item" ->
        Helper.LibCall(com, "RegExp", "matchAt", t, thisArg.Value :: args, ?loc = r)
        |> Some
    | "get_Count" -> propStr "length" thisArg.Value |> Some
    | "GetEnumerator" -> getEnumerator com r t thisArg.Value |> Some
    | "get_Name" ->
        if isGroup then
            "Accessing name of Regex groups is not supported"
            |> addErrorAndReturnNull com ctx.InlinePath r
            |> Some
        else
            makeStrConst "0" |> Some
    | "Count"
    | "IsMatch"
    | "Match"
    | "Matches" as meth ->
        match thisArg, args with
        | Some thisArg, args ->
            if args.Length > 2 then
                $"Regex.%s{meth} doesn't support more than 2 arguments"
                |> addError com ctx.InlinePath r

            thisArg :: args |> Some
        | None, input :: pattern :: args ->
            let reg = createRegex None Any (pattern :: args)

            [ reg; input ] |> Some
        | _ -> None
        |> Option.map (fun args -> Helper.LibCall(com, "RegExp", Naming.lowerFirst meth, t, args, argTypes, ?loc = r))
    | "Escape"
    | "Unescape"
    | "Replace"
    | "Split"
    | "NextMatch"
    | "Result"
    | "GetGroupNames"
    | "GroupNameFromNumber"
    | "GroupNumberFromName" as meth ->
        Helper.LibCall(com, "RegExp", Naming.lowerFirst meth, t, args, argTypes, ?thisArg = thisArg, ?loc = r)
        |> Some
    | "GetGroupNumbers" ->
        let expr =
            Helper.LibCall(com, "RegExp", "getGroupNumbers", t, args, argTypes, ?thisArg = thisArg, ?loc = r)

        if com.Options.TypedArrays then
            expr |> Some
        else
            toArray r t expr |> Some
    | _ -> None

let regex (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let isTimeout =
        if args.Length = i.SignatureArgTypes.Length then
            i.SignatureArgTypes |> List.map isTimeSpan
        else
            args |> List.map (fun arg -> isTimeSpan arg.Type)

    let isInfiniteTimeout =
        function
        | TypeCast(Value(NumberConstant(NumberValue.Float64 -1., _), _), _) -> true
        | _ -> false

    let hasTimeoutCheck =
        List.zip isTimeout args
        |> List.exists (fun (isTimeout, arg) -> isTimeout && not (isInfiniteTimeout arg))

    let bindings, args =
        if hasTimeoutCheck then
            args
            |> List.map (fun arg ->
                if canHaveSideEffects com arg then
                    let ident = makeUniqueIdent com ctx arg.Type "arg"
                    Some(ident, arg), IdentExpr ident
                else
                    None, arg
            )
            |> List.unzip
        else
            [], args

    let timeouts, args =
        List.zip isTimeout args
        |> List.partition fst
        |> fun (timeouts, args) -> List.map snd timeouts, List.map snd args

    let argTypes = i.SignatureArgTypes |> List.filter (isTimeSpan >> not)

    let timeoutChecks =
        timeouts
        |> List.filter (isInfiniteTimeout >> not)
        |> List.map (fun timeout ->
            let ms =
                if com.Options.JsTemporal then
                    let t = Number(Float64, NumberInfo.Empty)
                    Helper.LibCall(com, timeSpanModule com, "totalMilliseconds", t, [ timeout ])
                else
                    timeout

            Helper.LibCall(com, "RegExp", "checkMatchTimeout", Unit, [ ms ], ?loc = r)
        )

    regexCall com ctx r t i thisArg args argTypes
    |> Option.map (fun call ->
        if List.isEmpty timeoutChecks then
            call
        else
            let body = Sequential(timeoutChecks @ [ call ])

            List.foldBack (fun (ident, value) body -> Let(ident, value, body)) (List.choose id bindings) body
    )

let encoding (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args.Length with
    | ("get_Unicode" | "get_UTF8"), _, _ ->
        Helper.LibCall(com, "Encoding", i.CompiledName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetBytes", Some callee, (1 | 3) ->
        let meth = Naming.lowerFirst i.CompiledName

        let expr = Helper.InstanceCall(callee, meth, t, args, i.SignatureArgTypes, ?loc = r)

        if com.Options.TypedArrays then
            expr |> Some
        else
            toArray r t expr |> Some // convert to dynamic array
    | "GetString", Some callee, (1 | 3) ->
        let meth = Naming.lowerFirst i.CompiledName

        Helper.InstanceCall(callee, meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | _ -> None

let enumerators (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg with
    | Some callee ->
        // Enumerators are mangled, use the fully qualified name
        let isGenericCurrent =
            i.CompiledName = "get_Current" && i.DeclaringEntityFullName <> Types.ienumerator

        let entityName =
            if isGenericCurrent then
                Types.ienumeratorGeneric
            else
                Types.ienumerator

        let methName = entityName + "." + i.CompiledName
        Helper.InstanceCall(callee, methName, t, args, ?loc = r) |> Some
    | _ -> None

let enumerables (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (_: Expr list) =
    match thisArg, i.CompiledName with
    // This property only belongs to Key and Value Collections
    | Some callee, "get_Count" -> Helper.LibCall(com, "Seq", "length", t, [ callee ], ?loc = r) |> Some
    | Some callee, "GetEnumerator" -> getEnumerator com r t callee |> Some
    | _ -> None

let events (com: ICompiler) (_ctx: Context) r (t: Type) (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg with
    | ".ctor", _ ->
        let className =
            match i.GenericArgs with
            | [ _ ] -> "Event"
            | _ -> "Event$2"

        Helper.LibCall(com, "Event", className, t, args, i.SignatureArgTypes, isConstructor = true, ?loc = r)
        |> Some
    | "get_Publish", Some x -> getFieldWith r t x "Publish" |> Some
    | meth, Some x -> Helper.InstanceCall(x, meth, t, args, i.SignatureArgTypes, ?loc = r) |> Some
    | meth, None ->
        Helper.LibCall(com, "Event", Naming.lowerFirst meth, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some

let observable (com: ICompiler) (ctx: Context) r (t: Type) (i: CallInfo) (_: Expr option) (args: Expr list) =
    Helper.LibCall(
        com,
        "Observable",
        Naming.lowerFirst i.CompiledName,
        t,
        args,
        i.SignatureArgTypes,
        genArgs = i.GenericArgs,
        ?loc = r
    )
    |> Some

let mailbox (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg with
    | None ->
        let args, argTypes = mailboxArgs i args

        match i.CompiledName with
        | ".ctor" ->
            Helper.LibCall(com, "MailboxProcessor", "default", t, args, argTypes, isConstructor = true, ?loc = r)
            |> Some
        | "Start" ->
            Helper.LibCall(com, "MailboxProcessor", "start", t, args, argTypes, genArgs = i.GenericArgs, ?loc = r)
            |> Some
        | _ -> None
    | Some callee ->
        match i.CompiledName with
        // `reply` belongs to AsyncReplyChannel
        | "Start"
        | "Receive"
        | "TryReceive"
        | "PostAndAsyncReply"
        | "Post" ->
            let memb =
                if i.CompiledName = "Start" then
                    "startInstance"
                else
                    Naming.lowerFirst i.CompiledName

            Helper.LibCall(com, "MailboxProcessor", memb, t, args, i.SignatureArgTypes, thisArg = callee, ?loc = r)
            |> Some
        | "Reply" ->
            Helper.InstanceCall(callee, "reply", t, args, i.SignatureArgTypes, ?loc = r)
            |> Some
        | "Dispose" -> Helper.InstanceCall(callee, "Dispose", t, [], ?loc = r) |> Some
        | _ -> None

let asyncBuilder (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg, i.CompiledName, args with
    | _, "Singleton", _ -> makeImportLib com t "singleton" "AsyncBuilder" |> Some
    // For Using we need to cast the argument to IDisposable
    | Some x, "Using", [ arg; f ] ->
        Helper.InstanceCall(x, "Using", t, [ arg; f ], i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | Some x, meth, _ ->
        Helper.InstanceCall(x, meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | None, meth, _ ->
        Helper.LibCall(
            com,
            "AsyncBuilder",
            Naming.lowerFirst meth,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some

let asyncs com (ctx: Context) r t (i: CallInfo) (_: Expr option) (args: Expr list) =
    match i.CompiledName with
    | "Start" ->
        WarningCodes.asyncStartBehavesAsStartImmediate
        |> addWarningWithCode com ctx.InlinePath r

        Helper.LibCall(com, "Async", "start", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    // Make sure cancellationToken is called as a function and not a getter
    | "get_CancellationToken" -> Helper.LibCall(com, "Async", "cancellationToken", t, [], ?loc = r) |> Some
    // `catch` cannot be used as a function name in JS
    | "Catch" ->
        Helper.LibCall(com, "Async", "catchAsync", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "RunSynchronously" -> None
    // Task<T> is Promise<T> in JS/TS
    | "AwaitTask" ->
        Helper.LibCall(com, "Async", "awaitTask", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    // Fable.Core extensions
    | meth ->
        Helper.LibCall(
            com,
            "Async",
            Naming.lowerFirst meth,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some

let taskBuilder (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg, i.CompiledName, args with
    | _, "Singleton", _ -> makeImportLib com t "singleton" "TaskBuilder" |> Some
    | Some x, "Using", [ arg; f ]
    | Some x, "TaskBuilderBase.Using", [ arg; f ] ->
        Helper.InstanceCall(x, "Using", t, [ arg; f ], i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | Some x, "TaskBuilderBase.Bind", [ arg; f ] ->
        Helper.InstanceCall(x, "Bind", t, [ arg; f ], i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | Some x, "TaskBuilderBase.ReturnFrom", [ arg ] ->
        Helper.InstanceCall(x, "ReturnFrom", t, [ arg ], i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | Some x, meth, _ ->
        Helper.InstanceCall(x, meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | None, meth, _ ->
        Helper.LibCall(
            com,
            "TaskBuilder",
            Naming.lowerFirst meth,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some

// .NET implements these overloads with Async.StartImmediateAsTask
let taskBuilderAsync (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let startAsPromise (computation: Expr) =
        Helper.LibCall(com, "Async", "startAsPromise", Any, [ computation ], ?loc = r)

    match i.CompiledName, args with
    | "TaskBuilderBase.Bind", [ computation; f ] -> taskBuilder com ctx r t i thisArg [ startAsPromise computation; f ]
    | "TaskBuilderBase.ReturnFrom", [ computation ] -> taskBuilder com ctx r t i thisArg [ startAsPromise computation ]
    | _ -> None

let tasks (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match thisArg, i.CompiledName with
    | Some x, "GetAwaiter" -> Some x
    | Some x, ("GetResult" | "get_Result" | "Result") ->
        WarningCodes.taskResultReturnsTask |> addWarningWithCode com ctx.InlinePath r

        Some x
    | None, "Delay" ->
        // Without Temporal, a TimeSpan is already a number of milliseconds
        let args =
            match args with
            | ExprType(Builtin BclTimeSpan) as delay :: rest when com.Options.JsTemporal ->
                Helper.LibCall(
                    com,
                    timeSpanModule com,
                    "totalMilliseconds",
                    Number(Float64, NumberInfo.Empty),
                    [ delay ]
                )
                :: rest
            | args -> args

        Helper.LibCall(com, "Task", "delay", t, args, ?loc = r) |> Some
    | None, "FromResult" ->
        Helper.LibCall(com, "Task", "fromResult", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | None, ".ctor" ->
        Helper.LibCall(
            com,
            "Task",
            "TaskCompletionSource",
            t,
            args,
            i.SignatureArgTypes,
            isConstructor = true,
            ?loc = r
        )
        |> Some
    // Like awaiting on .NET, awaiters see the first exception of the seq overloads
    | Some x, ("SetException" | "TrySetException" as meth) when
        (match i.SignatureArgTypes with
         | [ IEnumerable ] -> true
         | _ -> false)
        ->
        Helper.InstanceCall(x, meth + "s", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | Some x, meth ->
        Helper.InstanceCall(x, meth, t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | None, meth ->
        Helper.LibCall(
            com,
            "Task",
            Naming.lowerFirst meth,
            t,
            args,
            i.SignatureArgTypes,
            genArgs = i.GenericArgs,
            ?loc = r
        )
        |> Some

let guids
    (com: ICompiler)
    (ctx: Context)
    (r: SourceLocation option)
    t
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    let parseGuid (literalGuid: string) =
        try
            System.Guid.Parse(literalGuid) |> string<Guid> |> makeStrConst
        with e ->
            e.Message |> addErrorAndReturnNull com ctx.InlinePath r
        |> Some

    match i.CompiledName with
    | "NewGuid" -> Helper.LibCall(com, "Guid", "newGuid", t, []) |> Some
    | "CreateVersion7" when com.Options.JsTemporal ->
        // The Temporal DateTimeOffset is not a JS Date, so pass its Unix milliseconds instead
        let args =
            match args with
            | [ dto ] ->
                [
                    Helper.LibCall(
                        com,
                        "DateTimeOffsetTemporal",
                        "toUnixTimeMilliseconds",
                        Int64.Number,
                        [ dto ],
                        [ dto.Type ]
                    )
                ]
            | _ -> args

        Helper.LibCall(com, "Guid", "createVersion7", t, args) |> Some
    | "CreateVersion7" ->
        Helper.LibCall(com, "Guid", "createVersion7", t, args, i.SignatureArgTypes)
        |> Some
    | "Parse" ->
        match args with
        | [ StringConst literalGuid ] -> parseGuid literalGuid
        | _ -> Helper.LibCall(com, "Guid", "parse", t, args, i.SignatureArgTypes) |> Some
    | "TryParse" -> Helper.LibCall(com, "Guid", "tryParse", t, args, i.SignatureArgTypes) |> Some
    | "ToByteArray" ->
        Helper.LibCall(com, "Guid", "guidToArray", t, [ thisArg.Value ], [ thisArg.Value.Type ])
        |> Some
    | "ToString" when (args.Length = 0) -> thisArg.Value |> Some
    | "ToString" when (args.Length = 1) ->
        match args with
        | [ StringConst literalFormat ] ->
            match literalFormat with
            | "N"
            | "D"
            | "B"
            | "P"
            | "X" ->
                Helper.LibCall(com, "Guid", "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
                |> Some
            | _ ->
                "Guid.ToString doesn't support a custom format. It only handles \"N\", \"D\", \"B\", \"P\" and \"X\" format."
                |> addError com ctx.InlinePath r

                None
        | _ ->
            Helper.LibCall(com, "Guid", "toString", t, args, i.SignatureArgTypes, ?thisArg = thisArg, ?loc = r)
            |> Some
    | ".ctor" ->
        match args with
        | [] -> emptyGuid () |> Some
        | [ ExprType(Array _) ] -> Helper.LibCall(com, "Guid", "arrayToGuid", t, args, i.SignatureArgTypes) |> Some
        | [ StringConst literalGuid ] -> parseGuid literalGuid
        | [ ExprType String ] -> Helper.LibCall(com, "Guid", "parse", t, args, i.SignatureArgTypes) |> Some
        | _ -> None
    | _ -> None

let uris
    (com: ICompiler)
    (ctx: Context)
    (r: SourceLocation option)
    t
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    match i.CompiledName with
    | ".ctor" ->
        Helper.LibCall(com, "Uri", "Uri.create", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "TryCreate" ->
        Helper.LibCall(com, "Uri", "Uri.tryCreate", t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "UnescapeDataString" ->
        Helper.LibCall(com, "Util", "unescapeDataString", t, args, i.SignatureArgTypes)
        |> Some
    | "EscapeDataString" ->
        Helper.LibCall(com, "Util", "escapeDataString", t, args, i.SignatureArgTypes)
        |> Some
    | "EscapeUriString" ->
        Helper.LibCall(com, "Util", "escapeUriString", t, args, i.SignatureArgTypes)
        |> Some
    | "get_IsAbsoluteUri"
    | "get_Scheme"
    | "get_Host"
    | "get_Port"
    | "get_AbsolutePath"
    | "get_AbsoluteUri"
    | "get_PathAndQuery"
    | "get_Query"
    | "get_Fragment"
    | "get_IsDefaultPort"
    | "get_OriginalString" ->
        Naming.removeGetSetPrefix i.CompiledName
        |> Naming.lowerFirst
        |> getFieldWith r t thisArg.Value
        |> Some
    | _ -> None

let laziness (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match i.CompiledName, thisArg, args with
    | (".ctor" | "Create"), _, _ ->
        Helper.LibCall(com, "Util", "Lazy", t, args, i.SignatureArgTypes, isConstructor = true, ?loc = r)
        |> Some
    | "CreateFromValue", _, _ ->
        Helper.LibCall(com, "Util", "lazyFromValue", t, args, i.SignatureArgTypes, genArgs = i.GenericArgs, ?loc = r)
        |> Some
    | "Force", Some callee, _ -> getFieldWith r t callee "Value" |> Some
    | ("get_Value" | "get_IsValueCreated"), Some callee, _ ->
        Naming.removeGetSetPrefix i.CompiledName |> getFieldWith r t callee |> Some
    | _ -> None

let controlExtensions
    (com: ICompiler)
    (ctx: Context)
    (_: SourceLocation option)
    t
    (i: CallInfo)
    (thisArg: Expr option)
    (args: Expr list)
    =
    match i.CompiledName with
    | "AddToObservable" -> Some "add"
    | "SubscribeToObservable" -> Some "subscribe"
    | _ -> None
    |> Option.map (fun meth ->
        let args, argTypes =
            thisArg
            |> Option.map (fun thisArg -> thisArg :: args, thisArg.Type :: i.SignatureArgTypes)
            |> Option.defaultValue (args, i.SignatureArgTypes)
            |> fun (args, argTypes) -> List.rev args, List.rev argTypes

        Helper.LibCall(com, "Observable", meth, t, args, argTypes)
    )

let types (com: ICompiler) (ctx: Context) r t (i: CallInfo) (thisArg: Expr option) (args: Expr list) =
    let returnString r x = StringConstant x |> makeValue r |> Some

    let resolved =
        // Some optimizations when the type is known at compile time
        match thisArg with
        | Some(Value(TypeInfo(exprType, _), exprRange) as thisArg) ->
            match exprType with
            | GenericParam(name = name) -> genericTypeInfoError name |> addError com ctx.InlinePath exprRange
            | _ -> ()

            match i.CompiledName with
            | "GetInterface" ->
                match exprType, args with
                | DeclaredType(e, genArgs), [ StringConst name ] -> Some(e, genArgs, name, false)
                | DeclaredType(e, genArgs), [ StringConst name; BoolConst ignoreCase ] ->
                    Some(e, genArgs, name, ignoreCase)
                | _ -> None
                |> Option.map (fun (e, genArgs, name, ignoreCase) ->
                    let e = com.GetEntity(e)

                    let genMap =
                        List.zip (e.GenericParameters |> List.map (fun p -> p.Name)) genArgs |> Map

                    let comp =
                        if ignoreCase then
                            System.StringComparison.OrdinalIgnoreCase
                        else
                            System.StringComparison.Ordinal

                    e.AllInterfaces
                    |> Seq.tryPick (fun ifc ->
                        let ifcName = splitFullName ifc.Entity.FullName |> snd

                        if ifcName.Equals(name, comp) then
                            let genArgs =
                                ifc.GenericArgs
                                |> List.map (
                                    function
                                    | GenericParam(name = name) as gen ->
                                        Map.tryFind name genMap |> Option.defaultValue gen
                                    | gen -> gen
                                )

                            Some(ifc.Entity, genArgs)
                        else
                            None
                    )
                    |> function
                        | Some(ifcEnt, genArgs) ->
                            DeclaredType(ifcEnt, genArgs)
                            |> makeTypeInfo (changeRangeToCallSite ctx.InlinePath r)
                        | None -> Value(Null t, r)
                )
            | "get_FullName" -> getTypeFullName false exprType |> returnString r
            | "get_Namespace" -> getTypeNamespace exprType |> returnString r
            | "get_IsArray" ->
                match exprType with
                | Array _
                | MultiArray _ -> true
                | _ -> false
                |> BoolConstant
                |> makeValue r
                |> Some
            | "get_IsEnum" ->
                match exprType with
                | Number(_, NumberInfo.IsEnum _) -> true
                | _ -> false
                |> BoolConstant
                |> makeValue r
                |> Some
            | "GetElementType" ->
                match exprType with
                | Array(t, _)
                | MultiArray(t, _) -> makeTypeInfo (changeRangeToCallSite ctx.InlinePath r) t |> Some
                | _ -> Null t |> makeValue r |> Some
            | "get_IsGenericType" -> List.isEmpty exprType.Generics |> not |> BoolConstant |> makeValue r |> Some
            | "get_GenericTypeArguments"
            | "GetGenericArguments" ->
                let arVals =
                    exprType.Generics
                    |> List.map (makeTypeInfo (changeRangeToCallSite ctx.InlinePath r))

                NewArray(ArrayValues arVals, Any, MutableArray) |> makeValue r |> Some
            | "GetGenericTypeDefinition" ->
                let newGen = exprType.Generics |> List.map (fun _ -> Any)

                let exprType =
                    match exprType with
                    | Option(_, isStruct) -> Option(newGen.Head, isStruct)
                    | Array(_, kind) -> Array(newGen.Head, kind)
                    | List _ -> List newGen.Head
                    | LambdaType _ ->
                        let argTypes, returnType = List.splitLast newGen
                        LambdaType(argTypes.Head, returnType)
                    | DelegateType _ ->
                        let argTypes, returnType = List.splitLast newGen
                        DelegateType(argTypes, returnType)
                    | Tuple(_, isStruct) -> Tuple(newGen, isStruct)
                    | DeclaredType(ent, _) -> DeclaredType(ent, newGen)
                    | AnonymousRecordType(fieldNames, _, isStruct) -> AnonymousRecordType(fieldNames, newGen, isStruct)
                    | t -> t

                makeTypeInfo (changeRangeToCallSite ctx.InlinePath exprRange) exprType |> Some
            | _ -> None
        | _ -> None

    match resolved, thisArg with
    | Some _, _ -> resolved
    | None, Some thisArg ->
        match i.CompiledName with
        | "GetTypeInfo" -> Some thisArg
        | "get_GenericTypeArguments"
        | "GetGenericArguments" ->
            Helper.LibCall(com, "Reflection", "getGenerics", t, [ thisArg ], ?loc = r)
            |> Some
        | "MakeGenericType" ->
            Helper.LibCall(com, "Reflection", "makeGenericType", t, thisArg :: args, ?loc = r)
            |> Some
        | "get_FullName"
        | "get_Namespace"
        | "get_IsArray"
        | "GetElementType"
        | "get_IsGenericType"
        | "GetGenericTypeDefinition"
        | "get_IsEnum"
        | "GetEnumUnderlyingType"
        | "GetEnumValues"
        | "GetEnumNames"
        | "IsSubclassOf"
        | "IsInstanceOfType" ->
            let meth = Naming.removeGetSetPrefix i.CompiledName |> Naming.lowerFirst

            Helper.LibCall(com, "Reflection", meth, t, thisArg :: args, ?loc = r) |> Some
        | _ -> None
    | None, None -> None

let fsharpType com (ctx: Context) methName (r: SourceLocation option) t (i: CallInfo) (args: Expr list) =
    match methName with
    | "MakeTupleType" ->
        Helper.LibCall(com, "Reflection", "tuple_type", t, args, i.SignatureArgTypes, hasSpread = true, ?loc = r)
        |> Some
    // Prevent name clash with FSharpValue.GetRecordFields
    | "GetRecordFields" ->
        // Drop the trailing `allowAccessToPrivateRepresentation` flag (no meaning in JS/TS)
        if List.length args > 1 then
            WarningCodes.privateRepresentationFlagIgnored
            |> addWarningWithCode com ctx.InlinePath r

        Helper.LibCall(com, "Reflection", "getRecordElements", t, List.truncate 1 args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetUnionCases"
    | "GetTupleElements"
    | "GetFunctionElements"
    | "IsUnion"
    | "IsRecord"
    | "IsTuple"
    | "IsFunction" ->
        if List.length args > 1 then
            WarningCodes.privateRepresentationFlagIgnored
            |> addWarningWithCode com ctx.InlinePath r

        let args = [ List.head args ]

        Helper.LibCall(com, "Reflection", Naming.lowerFirst methName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "IsExceptionRepresentation"
    | "GetExceptionFields" -> None // TODO!!!
    | _ -> None

let fsharpValue com methName (r: SourceLocation option) t (i: CallInfo) (args: Expr list) =
    match methName with
    | "GetUnionFields"
    | "GetRecordFields"
    | "GetRecordField"
    | "GetTupleFields"
    | "GetTupleField"
    | "MakeUnion"
    | "MakeRecord"
    | "MakeTuple" ->
        // Drop the trailing `allowAccessToPrivateRepresentation` flag, a .NET-only
        // concept the runtime helpers don't accept.
        let args =
            match methName with
            | "GetRecordFields" ->
                let recordArg = List.head args
                // For anonymous records, None fields are omitted from the JS object so
                // Object.keys cannot enumerate them. Pass the TypeInfo so the runtime can
                // use field names from the type instead of from the object's own keys.
                let (MaybeCasted innerArg) = recordArg
                [ recordArg; makeTypeInfo r innerArg.Type ]
            | "GetUnionFields"
            | "MakeUnion"
            | "MakeRecord" -> List.truncate 2 args
            | _ -> args

        Helper.LibCall(com, "Reflection", Naming.lowerFirst methName, t, args, i.SignatureArgTypes, ?loc = r)
        |> Some
    | "GetExceptionFields" -> None // TODO!!!
    | _ -> None

let makeGenericTypeInfo r t =
    TypeInfo(t, [ "allow-generics" ]) |> makeValue r

let makeMethodInfo com r (name: string) (parameters: (string * Type) list) (returnType: Type) =
    let t = Any // TODO: Proper type

    let args =
        [
            makeStrConst name
            parameters
            |> List.map (fun (name, t) -> makeTuple None false [ makeStrConst name; makeGenericTypeInfo None t ])
            |> makeArray Any
            makeGenericTypeInfo None returnType
        ]

    Helper.LibCall(com, "Reflection", "MethodInfo", t, args, isConstructor = true, ?loc = r)

let tryField com returnTyp ownerTyp fieldName =
    match ownerTyp, fieldName with
    | Number(Decimal, _), _ -> Helper.LibValue(com, "Decimal", "get_" + fieldName, returnTyp) |> Some
    | Char, ("MinValue" | "MaxValue") -> Helper.LibValue(com, "Char", Naming.lowerFirst fieldName, returnTyp) |> Some
    | String, "Empty" -> makeStrConst "" |> Some
    | Builtin BclGuid, "Empty" -> emptyGuid () |> Some
    | Builtin BclTimeSpan, "Zero" when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "zero", returnTyp, []) |> Some
    | Builtin BclTimeSpan, "Zero" -> TypeCast(makeIntConst 0, returnTyp) |> Some
    | Regex, "InfiniteMatchTimeout" when com.Options.JsTemporal ->
        Helper.LibCall(com, "TimeSpanTemporal", "fromMilliseconds", returnTyp, [ makeFloatConst -1. ])
        |> Some
    | Regex, "InfiniteMatchTimeout" -> TypeCast(makeFloatConst -1., returnTyp) |> Some
    | Builtin BclDateOnly, ("MaxValue" | "MinValue") ->
        Helper.LibCall(com, dateOnlyModule com, Naming.lowerFirst fieldName, returnTyp, [])
        |> Some
    | Builtin BclTimeOnly, ("MaxValue" | "MinValue") ->
        Helper.LibCall(com, timeOnlyModule com, Naming.lowerFirst fieldName, returnTyp, [])
        |> Some
    | Builtin BclDateTime, ("MaxValue" | "MinValue") ->
        Helper.LibCall(com, dateTimeModule com, Naming.lowerFirst fieldName, returnTyp, [])
        |> Some
    | Builtin BclDateTimeOffset, ("MaxValue" | "MinValue") ->
        Helper.LibCall(com, dateTimeOffsetModule com, Naming.lowerFirst fieldName, returnTyp, [])
        |> Some
    | Builtin BclTimeSpan, ("MaxValue" | "MinValue") ->
        let ticks =
            if fieldName = "MaxValue" then
                System.Int64.MaxValue
            else
                System.Int64.MinValue

        Helper.LibCall(com, timeSpanModule com, "fromTicks", returnTyp, [ makeTypeConst None Int64.Number ticks ])
        |> Some
    | Builtin BclDateTime, "UnixEpoch" ->
        let args = [ makeTypeConst None Int64.Number 621355968000000000L; makeIntConst 1 ]

        Helper.LibCall(com, dateTimeModule com, "fromTicks", returnTyp, args) |> Some
    | Builtin BclDateTimeOffset, "UnixEpoch" ->
        let args = [ makeTypeConst None Int64.Number 0L ]

        Helper.LibCall(com, dateTimeOffsetModule com, "fromUnixTimeMilliseconds", returnTyp, args)
        |> Some
    | DeclaredType(ent, genArgs), fieldName ->
        match ent.FullName with
        | "System.BitConverter" ->
            Helper.LibCall(com, "BitConverter", Naming.lowerFirst fieldName, returnTyp, [])
            |> Some
        | "System.Diagnostics.Stopwatch" when fieldName = "Frequency" || fieldName = "IsHighResolution" ->
            Helper.LibCall(com, "Stopwatch", Naming.lowerFirst fieldName, returnTyp, [])
            |> Some
        | _ -> None
    | _ -> None

let private replacedModules =
    dict
        [
            "System.Math", operators
            "System.MathF", operators
            "Microsoft.FSharp.Core.Operators", operators
            "Microsoft.FSharp.Linq.NullableModule", nullableModule
            "Microsoft.FSharp.Core.Operators.Checked", operators
            "Microsoft.FSharp.Core.Operators.Unchecked", unchecked
            "Microsoft.FSharp.Core.Operators.OperatorIntrinsics", intrinsicFunctions
            "Microsoft.FSharp.Core.ExtraTopLevelOperators", operators
            "Microsoft.FSharp.Core.LanguagePrimitives.IntrinsicFunctions", intrinsicFunctions
            "Microsoft.FSharp.Core.LanguagePrimitives", languagePrimitives
            "Microsoft.FSharp.Core.LanguagePrimitives.HashCompare", languagePrimitives
            "Microsoft.FSharp.Core.LanguagePrimitives.IntrinsicOperators", operators
            "System.Runtime.CompilerServices.RuntimeHelpers", runtimeHelpers
            "System.Runtime.ExceptionServices.ExceptionDispatchInfo", exceptionDispatchInfo
            Types.char, chars
            Types.string, strings
            "Microsoft.FSharp.Core.StringModule", stringModule
            "System.FormattableString", formattableString
            "System.Runtime.CompilerServices.FormattableStringFactory", formattableString
            "System.Text.StringBuilder", bclType
            Types.array, arrays
            Types.list, lists
            // JS cannot parallelize synchronous actions so for now redirect to "standard" array module
            // TODO: Other languages may want to implement it
            "Microsoft.FSharp.Collections.ArrayModule.Parallel", arrayModule
            "Microsoft.FSharp.Collections.ArrayModule", arrayModule
            "Microsoft.FSharp.Collections.ListModule", listModule
            "Microsoft.FSharp.Collections.HashIdentity", fsharpModule
            "Microsoft.FSharp.Collections.ComparisonIdentity", fsharpModule
            "Microsoft.FSharp.Core.CompilerServices.ListCollector`1", listCollector
            "Microsoft.FSharp.Core.CompilerServices.RuntimeHelpers", seqModule
            "Microsoft.FSharp.Collections.SeqModule", seqModule
            Types.keyValuePair, keyValuePairs
            "System.Collections.Generic.Comparer`1", bclType
            "System.Collections.Generic.EqualityComparer`1", bclType
            Types.dictionary, dictionaries
            Types.idictionary, dictionaries
            Types.ireadonlydictionary, dictionaries
            Types.conditionalWeakTable, conditionalWeakTable
            Types.ienumerableGeneric, enumerables
            Types.ienumerable, enumerables
            "System.Collections.Generic.Dictionary`2.Enumerator", enumerators
            "System.Collections.Generic.Dictionary`2.ValueCollection.Enumerator", enumerators
            "System.Collections.Generic.Dictionary`2.KeyCollection.Enumerator", enumerators
            "System.Collections.Generic.List`1.Enumerator", enumerators
            "System.Collections.Generic.HashSet`1.Enumerator", enumerators
            "System.CharEnumerator", enumerators
            Types.resizeArray, resizeArrays
            "System.Collections.Generic.IList`1", resizeArrays
            "System.Collections.IList", resizeArrays
            Types.valueCollection, collections
            Types.keyCollection, collections
            Types.ireadonlycollection, collections
            Types.ireadonlylist, collections
            Types.icollectionGeneric, collections
            Types.icollection, collections
            "System.Collections.Generic.CollectionExtensions", collectionExtensions
            "System.ReadOnlySpan`1", readOnlySpans
            Types.hashset, hashSets
            Types.stack, bclType
            Types.queue, bclType
            Types.iset, hashSets
            Types.idisposable, disposables
            Types.option, options false
            Types.valueOption, options true
            Types.nullable, nullables
            "Microsoft.FSharp.Core.OptionModule", optionModule false
            "Microsoft.FSharp.Core.ValueOption", optionModule true
            "Microsoft.FSharp.Core.ResultModule", results
            Types.bigint, bigints
            "Microsoft.FSharp.Core.NumericLiterals.NumericLiteralI", bigints
            Types.refCell, refCells
            Types.object, objects
            Types.valueType, valueTypes
            Types.enum_, enums
            "System.BitConverter", bitConvert
            Types.bool, parseBool
            Types.int8, parseNum
            Types.uint8, parseNum
            Types.int16, parseNum
            Types.uint16, parseNum
            Types.int32, parseNum
            Types.uint32, parseNum
            Types.int64, parseNum
            Types.uint64, parseNum
            Types.int128, parseNum
            Types.uint128, parseNum
            Types.float16, parseNum
            Types.float32, parseNum
            Types.float64, parseNum
            Types.decimal, decimals
            "System.Convert", convert
            "System.Console", console
            "System.Diagnostics.Debug", debug
            "System.Diagnostics.Stopwatch", stopwatch
            "System.Diagnostics.Debugger", debug
            Types.datetime, dateTime
            Types.datetimeOffset, dateTimeOffset
            Types.dateOnly, dateOnly
            Types.timeOnly, timeOnly
            Types.timespan, timeSpans
            Types.timer, timers
            "System.IO.File", files
            "System.IO.Directory", directories
            "System.IO.Path", paths
            "System.IO.TextWriter", textWriter
            "System.Environment", systemEnv
            "System.Globalization.CultureInfo", globalization
            Types.random, random
            "System.Threading.CancellationToken", cancels
            "System.Threading.CancellationTokenSource", cancels
            "System.Threading.CancellationTokenRegistration", cancels
            "System.Threading.Monitor", monitor
            "System.Activator", activator
            "System.Text.Encoding", encoding
            "System.Text.UnicodeEncoding", encoding
            "System.Text.UTF8Encoding", encoding
            Types.regexCapture, regex
            Types.regexMatch, regex
            Types.regexGroup, regex
            Types.regexMatchCollection, regex
            Types.regexGroupCollection, regex
            Types.regex, regex
            Types.fsharpSet, sets
            "Microsoft.FSharp.Collections.SetModule", setModule
            Types.fsharpMap, maps
            "Microsoft.FSharp.Collections.MapModule", mapModule
            "Microsoft.FSharp.Control.FSharpMailboxProcessor`1", mailbox
            "Microsoft.FSharp.Control.FSharpAsyncReplyChannel`1", mailbox
            "Microsoft.FSharp.Control.FSharpAsyncBuilder", asyncBuilder
            "Microsoft.FSharp.Control.AsyncActivation`1", asyncBuilder
            "Microsoft.FSharp.Control.FSharpAsync", asyncs
            "Microsoft.FSharp.Control.AsyncPrimitives", asyncs
            Types.task, tasks
            Types.taskGeneric, tasks
            "System.Threading.Tasks.TaskCompletionSource", tasks
            "System.Threading.Tasks.TaskCompletionSource`1", tasks
            "System.Runtime.CompilerServices.TaskAwaiter`1", tasks
            "Microsoft.FSharp.Control.TaskBuilder", taskBuilder
            "Microsoft.FSharp.Control.TaskBuilderBase", taskBuilder
            "Microsoft.FSharp.Control.TaskBuilderModule", taskBuilder
            "Microsoft.FSharp.Control.TaskBuilderExtensions.HighPriority", taskBuilder
            "Microsoft.FSharp.Control.TaskBuilderExtensions.MediumPriority", taskBuilderAsync
            "Microsoft.FSharp.Control.TaskBuilderExtensions.LowPriority", taskBuilder
            Types.guid, guids
            "System.Uri", uris
            "System.Lazy`1", laziness
            "Microsoft.FSharp.Control.Lazy", laziness
            "Microsoft.FSharp.Control.LazyExtensions", laziness
            "Microsoft.FSharp.Control.CommonExtensions", controlExtensions
            "Microsoft.FSharp.Control.FSharpEvent`1", events
            "Microsoft.FSharp.Control.FSharpEvent`2", events
            "Microsoft.FSharp.Control.EventModule", events
            "Microsoft.FSharp.Control.ObservableModule", observable
            Types.type_, types
            "System.Reflection.TypeInfo", types
        ]

let tryCall (com: ICompiler) (ctx: Context) r t (info: CallInfo) (thisArg: Expr option) (args: Expr list) =
    match info.DeclaringEntityFullName with
    | Array2DCall info thisArg args (meth, args) -> array2D com ctx r t info meth args
    | Patterns.DicContains replacedModules replacement -> replacement com ctx r t info thisArg args
    | "Microsoft.FSharp.Core.LanguagePrimitives.ErrorStrings" -> errorStrings info.CompiledName
    | Types.printfModule
    | Naming.StartsWith Types.printfFormat _ -> fsFormat com ctx r t info thisArg args
    | Naming.StartsWith "Fable.Core." _ -> fableCoreLib com ctx r t info thisArg args
    | Naming.EndsWith "Exception" _ -> exceptions com ctx r t info thisArg args
    | "System.Timers.ElapsedEventArgs" -> thisArg // only signalTime is available here
    | Naming.StartsWith "System.Tuple" _
    | Naming.StartsWith "System.ValueTuple" _ -> tuples com ctx r t info thisArg args
    | "System.Delegate"
    | Naming.StartsWith "System.Action" _
    | Naming.StartsWith "System.Func" _
    | Naming.StartsWith "Microsoft.FSharp.Core.FSharpFunc" _
    | Naming.StartsWith "Microsoft.FSharp.Core.OptimizedClosures.FSharpFunc" _ -> funcs com ctx r t info thisArg args
    | "Microsoft.FSharp.Reflection.FSharpType" -> fsharpType com ctx info.CompiledName r t info args
    | "Microsoft.FSharp.Reflection.FSharpValue" -> fsharpValue com info.CompiledName r t info args
    | "Microsoft.FSharp.Reflection.FSharpReflectionExtensions" ->
        // In netcore F# Reflection methods become extensions
        // with names like `FSharpType.GetExceptionFields.Static`
        let isFSharpType =
            info.CompiledName.StartsWith("FSharpType", StringComparison.Ordinal)

        let methName = info.CompiledName |> Naming.extensionMethodName

        if isFSharpType then
            fsharpType com ctx methName r t info args
        else
            fsharpValue com methName r t info args
    | "Microsoft.FSharp.Reflection.UnionCaseInfo"
    | "System.Reflection.PropertyInfo"
    | "System.Reflection.ParameterInfo"
    | "System.Reflection.MethodBase"
    | "System.Reflection.MethodInfo"
    | "System.Reflection.MemberInfo" ->
        match thisArg, info.CompiledName with
        | Some c, "get_Tag" -> makeStrConst "tag" |> getExpr r t c |> Some
        | Some c, "get_ReturnType" -> makeStrConst "returnType" |> getExpr r t c |> Some
        | Some c, "GetParameters" -> makeStrConst "parameters" |> getExpr r t c |> Some
        | Some c, ("get_PropertyType" | "get_ParameterType") -> makeIntConst 1 |> getExpr r t c |> Some
        | Some c, "GetFields" ->
            Helper.LibCall(com, "Reflection", "getUnionCaseFields", t, [ c ], ?loc = r)
            |> Some
        | Some c, "GetValue" -> Helper.LibCall(com, "Reflection", "getValue", t, c :: args, ?loc = r) |> Some
        | Some c, "get_Name" ->
            match c with
            | Value(TypeInfo(exprType, _), loc) ->
                getTypeName com ctx loc exprType |> StringConstant |> makeValue r |> Some
            | c -> Helper.LibCall(com, "Reflection", "name", t, [ c ], ?loc = r) |> Some
        | _ -> None
    // F# Quotations
    | typeName -> Quotations.tryQuotationCall "quotation" com ctx r t info thisArg args typeName

let tryBaseConstructor com ctx (ent: EntityRef) (argTypes: Lazy<Type list>) genArgs args =
    match ent.FullName with
    | Types.exception_ -> Some(makeImportLib com Any "Exception" "Util", args)
    | Types.attribute -> Some(makeImportLib com Any "Attribute" "Types", args)
    | fullName when
        fullName.StartsWith("Fable.Core.", StringComparison.Ordinal)
        && fullName.EndsWith("Attribute", StringComparison.Ordinal)
        ->
        Some(makeImportLib com Any "Attribute" "Types", args)
    | Types.dictionary ->
        let args =
            match argTypes.Value, args with
            | ([] | [ Number _ ]), _ -> [ makeArray Any []; makeDefaultEqualityComparer com ctx (Seq.head genArgs) ]
            | [ IDictionary ], [ arg ] -> [ arg; makeDefaultEqualityComparer com ctx (Seq.head genArgs) ]
            | [ IDictionary; IEqualityComparer ], [ arg; eqComp ] -> [ arg; makeComparerFromEqualityComparer eqComp ]
            | [ IEqualityComparer ], [ eqComp ]
            | [ Number _; IEqualityComparer ], [ _; eqComp ] ->
                [ makeArray Any []; makeComparerFromEqualityComparer eqComp ]
            | _ -> FableError "Unexpected dictionary constructor" |> raise

        let entityName = FSharp2Fable.Helpers.cleanNameAsJsIdentifier "Dictionary"

        Some(makeImportLib com Any entityName "MutableMap", args)
    | Types.hashset ->
        let args =
            match argTypes.Value, args with
            | ([] | [ Number _ ]), _ -> [ makeArray Any []; makeDefaultEqualityComparer com ctx (Seq.head genArgs) ]
            | [ IEnumerable ], [ arg ] -> [ arg; makeDefaultEqualityComparer com ctx (Seq.head genArgs) ]
            | [ IEnumerable; IEqualityComparer ], [ arg; eqComp ] -> [ arg; makeComparerFromEqualityComparer eqComp ]
            | [ IEqualityComparer ], [ eqComp ]
            | [ Number _; IEqualityComparer ], [ _; eqComp ] ->
                [ makeArray Any []; makeComparerFromEqualityComparer eqComp ]
            | _ -> FableError "Unexpected hashset constructor" |> raise

        let entityName = FSharp2Fable.Helpers.cleanNameAsJsIdentifier "HashSet"
        Some(makeImportLib com Any entityName "MutableSet", args)
    | Types.stack ->
        match argTypes.Value, args with
        | [], _ ->
            let args = []

            let entityName = FSharp2Fable.Helpers.cleanNameAsJsIdentifier "Stack"

            Some(makeImportLib com Any entityName "Stack", args)
        | _ -> None
    | Types.queue ->
        match argTypes.Value, args with
        | [], _ ->
            let args = []

            let entityName = FSharp2Fable.Helpers.cleanNameAsJsIdentifier "Queue"

            Some(makeImportLib com Any entityName "Queue", args)
        | _ -> None
    | _ -> None

let tryType typ =
    match typ with
    | Boolean -> Some(Types.bool, parseBool, [])
    | Number(kind, info) ->
        let f =
            match kind with
            | Decimal -> decimals
            | BigInt -> bigints
            | _ -> parseNum

        Some(getNumberFullName false kind info, f, [])
    | String -> Some(Types.string, strings, [])
    | Tuple(genArgs, _) as t -> Some(getTypeFullName false t, tuples, genArgs)
    | Option(genArg, isStruct) ->
        if isStruct then
            Some(Types.valueOption, options true, [ genArg ])
        else
            Some(Types.option, options false, [ genArg ])
    | Array(genArg, _) -> Some(Types.array, arrays, [ genArg ])
    | List genArg -> Some(Types.list, lists, [ genArg ])
    | Builtin kind ->
        match kind with
        | BclRune -> None
        | BclGuid -> Some(Types.guid, guids, [])
        | BclDateTime -> Some(Types.datetime, dateTime, [])
        | BclDateTimeOffset -> Some(Types.datetimeOffset, dateTimeOffset, [])
        | BclDateOnly -> Some(Types.dateOnly, dateOnly, [])
        | BclTimeOnly -> Some(Types.timeOnly, timeOnly, [])
        | BclTimer -> Some(Types.timer, timers, [])
        | BclTimeSpan -> Some(Types.timespan, timeSpans, [])
        | BclHashSet genArg -> Some(Types.hashset, hashSets, [ genArg ])
        | BclDictionary(key, value) -> Some(Types.dictionary, dictionaries, [ key; value ])
        | BclKeyValuePair(key, value) -> Some(Types.keyValuePair, keyValuePairs, [ key; value ])
        | FSharpMap(key, value) -> Some(Types.fsharpMap, maps, [ key; value ])
        | FSharpSet genArg -> Some(Types.fsharpSet, sets, [ genArg ])
        | FSharpResult(genArg1, genArg2) -> Some(Types.result, results, [ genArg1; genArg2 ])
        | FSharpChoice genArgs -> Some($"%s{Types.choiceNonGeneric}`%d{List.length genArgs}", results, genArgs)
        | FSharpReference genArg -> Some(Types.refCell, refCells, [ genArg ])
    | _ -> None
