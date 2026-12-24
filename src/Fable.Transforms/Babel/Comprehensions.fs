module Fable.Transforms.Babel.Comprehensions

open Fable
open Fable.AST
open Fable.AST.Fable
open Fable.Transforms
open Fable.Transforms.Replacements.Util

type private LibPaths =
    {
        Seq: string
        List: string
        Range: string
    }

[<NoComparison; NoEquality>]
type private Context =
    {
        Compiler: Compiler
        Paths: LibPaths
        GetUniqueName: string -> string
        Add: Expr -> Expr
        AddMany: Expr -> Expr
        /// Items added before an exception remain in the result
        IsInTryWith: bool
        IsAppendEager: bool
    }

[<RequireQualifiedAccess>]
type private Step =
    | Yield of Expr
    | Statement of Expr

[<return: Struct>]
let (|LibImportCall|_|) expr =
    match expr with
    | Call(Import({
                      Selector = selector
                      Path = path
                      Kind = LibraryImport _
                  },
                  _,
                  _),
           info,
           _,
           _) -> ValueSome(path, selector, info.Args)
    | _ -> ValueNone

[<return: Struct>]
let private (|SeqCall|_|) paths expr =
    match expr with
    | MaybeCasted(LibImportCall(path, selector, args)) when path = paths.Seq -> ValueSome(selector, args)
    | _ -> ValueNone

[<return: Struct>]
let private (|Thunk|_|) expr =
    match expr with
    | Delegate([], body, _, _) -> ValueSome body
    | Lambda(arg, body, _)
    | Delegate([ arg ], body, _, _) when arg.Type = Unit && (arg.IsCompilerGenerated || not (isIdentUsed arg.Name body)) ->
        ValueSome body
    | _ -> ValueNone

[<return: Struct>]
let private (|Function1|_|) expr =
    match expr with
    | Lambda(arg, body, _)
    | Delegate([ arg ], body, _, _) -> ValueSome(arg, body)
    | _ -> ValueNone

[<return: Struct>]
let private (|Delay|_|) paths expr =
    match expr with
    | SeqCall paths ("delay", [ Thunk body ]) -> ValueSome body
    | _ -> ValueNone

/// Only a `seq { ... }` of the source code has a cast (see `CreateSequence` in Replacements)
let private isUserDelay expr =
    match expr with
    | TypeCast _ -> false
    | _ -> true

/// FCS represents `[ ... ]` as `Seq.toList(Seq.delay(...))` and `[| ... |]` as `Seq.toArray(Seq.delay(...))`
[<return: Struct>]
let private (|EagerDelay|_|) paths expr =
    match expr with
    | MaybeCasted(LibImportCall(path, ("toList" | "toArray"), [ Delay paths body ])) when path = paths.Seq ->
        ValueSome(body, false)
    | MaybeCasted(LibImportCall(path, "ofSeq", [ Delay paths body as delay ])) when path = paths.List ->
        ValueSome(body, isUserDelay delay)
    | _ -> ValueNone

[<return: Struct>]
let private (|Int32CompatibleValue|_|) value =
    match value with
    | NumberValue.Int8 x -> ValueSome(int64 x)
    | NumberValue.UInt8 x -> ValueSome(int64 x)
    | NumberValue.Int16 x -> ValueSome(int64 x)
    | NumberValue.UInt16 x -> ValueSome(int64 x)
    | NumberValue.Int32 x -> ValueSome(int64 x)
    | NumberValue.UInt32 x -> ValueSome(int64 x)
    | _ -> ValueNone

[<return: Struct>]
let private (|IntRange|_|) paths (item: Ident) expr =
    match item.Type, expr with
    | Number((Int8 | UInt8 | Int16 | UInt16 | Int32 | UInt32), _),
      MaybeCasted(LibImportCall(path,
                                "rangeDouble",
                                [ start; Value(NumberConstant(Int32CompatibleValue step, _), _); stop ])) when
        step <> 0L && path = paths.Range
        ->
        ValueSome(start, step, stop)
    | _ -> ValueNone

let private unitValue = Value(UnitConstant, None)
let private int32 = Number(Int32, NumberInfo.Empty)
let private itemArgTypes = [ GenericParam("T", false, []) ]

let private bindUnlessStable ctx name expr (makeBody: Expr -> Expr) =
    match expr with
    | IdentExpr i when not i.IsMutable -> makeBody expr
    | Value(NumberConstant _, _) -> makeBody expr
    | _ ->
        let ident = ctx.GetUniqueName name |> makeTypedIdent expr.Type
        Let(ident, expr, makeBody (IdentExpr ident))

let private bindItem (item: Ident) value body =
    if isIdentUsed item.Name body then
        Let(item, value, body)
    else
        body

let private makeArrayLoop ctx (item: Ident) source body =
    bindUnlessStable
        ctx
        "source"
        source
        (fun source ->
            let idx = ctx.GetUniqueName "idx" |> makeTypedIdent int32
            let length = getFieldWith None int32 source "length"
            let last = makeBinOp None int32 length (makeIntConst 1) BinaryMinus

            bindItem item (getExpr None item.Type source (IdentExpr idx)) body
            |> makeForLoop None true idx (makeIntConst 0) last
        )

// F# accepts a body that changes the length, but .NET throws at the next iteration
let private makeResizeArrayLoop ctx (item: Ident) source body =
    bindUnlessStable
        ctx
        "source"
        source
        (fun source ->
            let idx = { makeTypedIdent int32 (ctx.GetUniqueName "idx") with IsMutable = true }

            let idxExpr = IdentExpr idx
            let length = getFieldWith None int32 source "length"
            let next = makeBinOp None int32 idxExpr (makeIntConst 1) BinaryPlus

            Let(
                idx,
                makeIntConst 0,
                WhileLoop(
                    makeEqOp None idxExpr length BinaryLess,
                    Sequential
                        [
                            bindItem item (getExpr None item.Type source idxExpr) body
                            Set(idxExpr, ValueSet, int32, next, None)
                        ],
                    None
                )
            )
        )

let private makeListLoop ctx (item: Ident) (source: Expr) body =
    let rest =
        { makeTypedIdent source.Type (ctx.GetUniqueName "rest") with IsMutable = true }

    let restExpr = IdentExpr rest

    Let(
        rest,
        source,
        WhileLoop(
            Test(restExpr, ListTest true, None),
            Sequential
                [
                    bindItem item (Get(restExpr, ListHead, item.Type, None)) body
                    Set(restExpr, ValueSet, source.Type, Get(restExpr, ListTail, source.Type, None), None)
                ],
            None
        )
    )

let private makeSeqLoop ctx (item: Ident) (source: Expr) body =
    let enumerator =
        ctx.GetUniqueName "enumerator"
        |> makeTypedIdent (makeRuntimeType [ item.Type ] Types.ienumeratorGeneric)

    let call entityName memberName typ =
        Helper.InstanceCall(IdentExpr enumerator, entityName + "." + memberName, typ, [])

    Let(
        enumerator,
        JS.Replacements.getEnumerator ctx.Compiler None enumerator.Type source,
        TryCatch(
            WhileLoop(
                call Types.ienumerator "MoveNext" Boolean,
                Let(item, call Types.ienumeratorGeneric "get_Current" item.Type, body),
                None
            ),
            None,
            Some(Helper.LibCall(ctx.Compiler, "Util", "disposeSafe", Unit, [ IdentExpr enumerator ])),
            None
        )
    )

let private makeRangeLoop ctx (item: Ident) start step stop body =
    match step with
    | 1L
    | -1L ->
        let isUp = step = 1L

        // `Fable2Babel` evaluates this kind of limit again for each iteration
        if isReReadForLoopLimit ctx.Compiler isUp stop then
            makeForLoopWithBoundLimit ctx.GetUniqueName None isUp item start stop body
        else
            makeForLoop None isUp item start stop body
    | _ ->
        bindUnlessStable
            ctx
            "start"
            start
            (fun start ->
                let idx = ctx.GetUniqueName "idx" |> makeTypedIdent int32

                let step = makeFloatConst (float step)

                let last = emitExpr None int32 [ stop; start; step ] "($0 - $1) / $2"

                let value = emitExpr None item.Type [ start; IdentExpr idx; step ] "$0 + $1 * $2"

                bindItem item value body |> makeForLoop None true idx (makeIntConst 0) last
            )

let private makeForEach ctx item source body =
    match source with
    | IntRange ctx.Paths item (start, step, stop) -> makeRangeLoop ctx item start step stop body
    | ArrayOrListLiteral(items, itemType) ->
        let source = Value(NewArray(ArrayValues items, itemType, ResizeArray), None)
        makeArrayLoop ctx item source body
    | MaybeCasted uncastSource ->
        match uncastSource.Type with
        | Array(_, ResizeArray) -> makeResizeArrayLoop ctx item uncastSource body
        | String
        | Array _ -> makeArrayLoop ctx item uncastSource body
        | List _ -> makeListLoop ctx item uncastSource body
        | _ -> makeSeqLoop ctx item source body

let private toExprs ctx steps =
    steps
    |> List.map (
        function
        | Step.Yield item -> ctx.Add item
        | Step.Statement e -> e
    )

let private toExpr ctx steps =
    match toExprs ctx steps with
    | [] -> unitValue
    | [ e ] -> e
    | es -> Sequential es

let rec private transform ctx (expr: Expr) : Step list =
    let paths = ctx.Paths
    let transformToExpr ctx = transform ctx >> toExpr ctx
    let (MaybeCasted uncastExpr) = expr

    match uncastExpr with
    | LibImportCall(path, selector, args) when path = paths.Seq ->
        match selector, args, expr with
        // F# compiles a `seq { ... }` alone
        | "delay", [ Thunk body ], TypeCast _ -> transform { ctx with IsAppendEager = false } body
        | "delay", [ Thunk body ], _ -> transform ctx body
        | ("toList" | "toArray"), [ Delay paths body ], _ when not ctx.IsInTryWith ->
            transform { ctx with IsAppendEager = false } body

        | "empty", [], _ -> []
        | "singleton", [ item ], _ -> [ Step.Yield item ]
        | "append", [ first; Delay paths _ as second ], _ -> transform ctx first @ transform ctx second
        // Without `Delay` the call comes from user code, where F# evaluates the second sequence after the items of the first one, except in `try ... with` and in `List.ofSeq` or `Array.ofSeq` of a `Seq.delay`
        | "append", [ first; second ], _ when not ctx.IsAppendEager -> transform ctx first @ transform ctx second

        | "map", [ Function1(item, body); source ], _ ->
            [ makeForEach ctx item source (ctx.Add body) |> Step.Statement ]

        | "collect", [ Function1(item, body); source ], _ ->
            [ transformToExpr ctx body |> makeForEach ctx item source |> Step.Statement ]

        | "enumerateWhile", [ Thunk guard; Delay paths _ as body ], _ ->
            [ WhileLoop(guard, transformToExpr ctx body, None) |> Step.Statement ]

        | "enumerateUsing", [ resource; Function1(ident, body) ], _ ->
            let dispose =
                Helper.LibCall(ctx.Compiler, "Util", "disposeSafe", Unit, [ IdentExpr ident ])

            [
                Let(ident, resource, TryCatch(transformToExpr ctx body, None, Some dispose, None))
                |> Step.Statement
            ]

        | "enumerateThenFinally", [ Delay paths _ as body; Thunk finalizer ], _ ->
            [
                TryCatch(transformToExpr ctx body, None, Some finalizer, None) |> Step.Statement
            ]

        | "enumerateTryWith", [ Delay paths _ as body; Function1(filterArg, filter); Function1(handlerArg, handler) ], _ ->
            let handler = transformToExpr { ctx with IsAppendEager = true } handler

            let handler =
                match filter with
                | Value(NumberConstant(NumberValue.Int32 1, _), _) -> handler
                | _ ->
                    let filter =
                        FableTransforms.replaceValues (Map [ filterArg.Name, IdentExpr handlerArg ]) filter

                    IfThenElse(
                        makeEqOp None filter (makeIntConst 1) BinaryEqual,
                        handler,
                        Extended(Throw(Some(IdentExpr handlerArg), Unit), None),
                        None
                    )

            let body =
                transformToExpr
                    { ctx with
                        IsInTryWith = true
                        IsAppendEager = true
                    }
                    body

            [ TryCatch(body, Some(handlerArg, handler), None, None) |> Step.Statement ]

        | _ -> [ ctx.AddMany expr |> Step.Statement ]

    | LibImportCall(path, "ofSeq", [ Delay paths body as delay ]) when path = paths.List && not ctx.IsInTryWith ->
        transform { ctx with IsAppendEager = isUserDelay delay } body
    | ArrayOrListLiteral(items, _) when not ctx.IsInTryWith -> List.map Step.Yield items

    | Let(ident, value, body) -> [ Let(ident, value, transformToExpr ctx body) |> Step.Statement ]
    | LetRec(bindings, body) -> [ LetRec(bindings, transformToExpr ctx body) |> Step.Statement ]
    | Sequential exprs when not (List.isEmpty exprs) ->
        let statements, last = List.splitLast exprs
        List.map Step.Statement statements @ transform ctx last
    | IfThenElse(guard, thenExpr, elseExpr, r) ->
        [
            IfThenElse(guard, transformToExpr ctx thenExpr, transformToExpr ctx elseExpr, r)
            |> Step.Statement
        ]
    | DecisionTree(tree, targets) ->
        let targets = targets |> List.map (fun (idents, e) -> idents, transformToExpr ctx e)

        [ DecisionTree(transformToExpr ctx tree, targets) |> Step.Statement ]
    | DecisionTreeSuccess(index, values, _) -> [ DecisionTreeSuccess(index, values, Unit) |> Step.Statement ]
    | Extended(Throw(e, _), r) -> [ Extended(Throw(e, Unit), r) |> Step.Statement ]

    | _ -> [ ctx.AddMany expr |> Step.Statement ]

let rec hasStatements expr =
    match expr with
    | ForLoop _
    | WhileLoop _
    | TryCatch _
    | Extended(Throw _, _) -> true
    | Let(_, _, body)
    | LetRec(_, body) -> hasStatements body
    | Sequential exprs -> List.exists hasStatements exprs
    | IfThenElse(_, thenExpr, elseExpr, _) -> hasStatements thenExpr || hasStatements elseExpr
    | DecisionTree(tree, targets) -> hasStatements tree || List.exists (snd >> hasStatements) targets
    | _ -> false

let private makeContext com paths getUniqueName isAppendEager add addMany =
    {
        Compiler = com
        Paths = paths
        GetUniqueName = getUniqueName
        Add = add
        AddMany = addMany
        IsInTryWith = false
        IsAppendEager = isAppendEager
    }

let private makeArray com paths getUniqueName isAppendEager itemType body =
    let result = getUniqueName "result" |> makeTypedIdent (Array(itemType, ResizeArray))

    let ctx =
        makeContext
            com
            paths
            getUniqueName
            isAppendEager
            (fun item -> Helper.InstanceCall(IdentExpr result, "push", Unit, [ item ], argTypes = itemArgTypes))
            (fun items ->
                Helper.LibCall(
                    com,
                    "FSharp.Core.CompilerServices",
                    "Collector_addToArray",
                    Unit,
                    [ items; IdentExpr result ]
                )
            )

    let rec splitYields acc steps =
        match steps with
        | Step.Yield item :: steps -> splitYields (item :: acc) steps
        | steps -> List.rev acc, steps

    let firstItems, rest = transform ctx body |> splitYields []

    let firstItems =
        Value(NewArray(ArrayValues firstItems, itemType, ResizeArray), None)

    match rest with
    | [] -> firstItems
    | rest -> Let(result, firstItems, Sequential(toExprs ctx rest @ [ IdentExpr result ]))

let private makeList com paths getUniqueName isAppendEager itemType body =
    let collectorType =
        makeFSharpCoreType [ itemType ] "Microsoft.FSharp.Core.CompilerServices.ListCollector`1"

    let result = getUniqueName "result" |> makeTypedIdent collectorType

    let callResult memberName typ args =
        Helper.InstanceCall(IdentExpr result, memberName, typ, args, argTypes = itemArgTypes)

    let ctx =
        makeContext
            com
            paths
            getUniqueName
            isAppendEager
            (fun item -> callResult "Add" Unit [ item ])
            (fun items -> callResult "AddMany" Unit [ items ])

    let steps = transform ctx body

    let newCollector =
        Helper.LibCall(com, "FSharp.Core.CompilerServices", "ListCollector$1", collectorType, [], isConstructor = true)

    Let(result, newCollector, Sequential(toExprs ctx steps @ [ callResult "Close" (List itemType) [] ]))

let private makeLibPaths com =
    {
        Seq = getLibPath com "Seq"
        List = getLibPath com "List"
        Range = getLibPath com "Range"
    }

let tryTransformToArray (com: Compiler) getUniqueName itemType expr : Expr option =
    let paths = makeLibPaths com

    match expr with
    | EagerDelay paths (body, isAppendEager) -> makeArray com paths getUniqueName isAppendEager itemType body |> Some
    | Delay paths body -> makeArray com paths getUniqueName (isUserDelay expr) itemType body |> Some
    | _ -> None

let tryTransform (com: Compiler) getUniqueName (expr: Expr) : Expr option =
    let make =
        match expr.Type with
        | List itemType -> ValueSome(makeList, itemType)
        | Array(itemType, _) -> ValueSome(makeArray, itemType)
        | _ -> ValueNone

    match make, expr with
    | ValueSome(make, itemType), LibImportCall(_, ("toList" | "toArray" | "ofSeq"), [ _ ]) ->
        let paths = makeLibPaths com

        match expr with
        | EagerDelay paths (body, isAppendEager) -> make com paths getUniqueName isAppendEager itemType body |> Some
        | _ -> None
    | _ -> None
