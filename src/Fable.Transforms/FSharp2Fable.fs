module rec Fable.Transforms.FSharp2Fable.Compiler

open System
open System.Collections.Generic
open FSharp.Compiler.Symbols

open Fable
open Fable.AST
open Fable.Transforms

open MonadicTrampoline
open Patterns
open TypeHelpers
open Identifiers
open Helpers
open Util

let private transformExprList com ctx xs =
    trampolineListMap (transformExpr com ctx []) xs

let private transformExprOpt com ctx opt =
    trampolineOptionMap (transformExpr com ctx []) opt

let private transformAddressedValue (com: IFableCompiler) (ctx: Context) (fsExpr: FSharpExpr) =
    trampoline {
        match fsExpr with
        | ArrayElementAddress(elementType, arrayExpr, indexExpr) ->
            let! arrayExpr = transformExpr com ctx [] arrayExpr
            let! indexExpr = transformExpr com ctx [] indexExpr
            let typ = makeType ctx.GenericArgs elementType
            return Replacements.Api.getArrayElement com ctx (makeRangeFrom fsExpr) typ arrayExpr indexExpr
        | _ -> return! transformExpr com ctx [] fsExpr
    }

let private transformBaseConsCall
    com
    ctx
    r
    (baseEnt: FSharpEntity)
    (baseCons: FSharpMemberOrFunctionOrValue)
    genArgs
    baseArgs
    =
    let baseEntRef = FsEnt.Ref(baseEnt)
    let argTypes = lazy getArgTypes com baseCons
    let baseArgs = transformExprList com ctx baseArgs |> run
    let genArgs = genArgs |> List.map (makeType ctx.GenericArgs)

    match Replacements.Api.tryBaseConstructor com ctx baseEntRef argTypes genArgs baseArgs with
    | Some(baseRef, args) ->
        let callInfo =
            Fable.CallInfo.Create(args = args, sigArgTypes = getArgTypes com baseCons)

        makeCall r Fable.Unit callInfo baseRef
    | None ->
        if not baseCons.IsImplicitConstructor && not (com.Options.Language = Rust) then
            WarningCodes.nonPrimaryBaseConstructor |> addWarningWithCode com [] r

        match makeCallFrom com ctx r Fable.Unit genArgs None baseArgs baseCons with
        | Fable.Call(_baseExpr, info, t, r) when not (com.Options.Language = Rust) ->
            // The baseExpr will be the exposed constructor function,
            // replace with a direct reference to the entity
            let baseExpr =
                match tryGlobalOrImportedFSharpEntity com baseEnt with
                | Some baseExpr -> baseExpr
                | None -> FsEnt.Ref baseEnt |> entityIdent com

            Fable.Call(baseExpr, info, t, r)
        // Other cases, like Emit will call directly the base expression
        | e -> e

/// A `[<StringEnum>]` case as an Erlang atom.
///
/// `[<StringEnum>]` means "a closed set of string-literal constants for interop", and the Beam
/// analogue of a JS string literal is an atom, not a binary: the OTP functions such a binding
/// targets (ETS table types, `logger` levels, `gen_server` names, ...) pattern-match atoms and
/// reject binaries. This is the representation a plain nullary DU already gets on Beam, so after
/// this the two spellings are equivalent there.
///
/// `[<CompiledValue>]` cases are genuine bool/int/float constants rather than tags and keep their
/// literal, and an explicit `[<Emit>]` on the case still wins — both fall through to the shared path.
let private transformStringEnumAsAtom (rule: Fable.Core.CaseRules) (unionCase: FSharpUnionCase) =
    let atom name =
        let emitInfo: Fable.EmitInfo =
            {
                // Quoted unless it already matches Erlang's unquoted atom syntax: a case rule or a
                // `[<CompiledName>]` can produce text (`content-box`, `Horizontal`) that needs it.
                Macro = Fable.Beam.Naming.quoteErlangAtom name
                IsStatement = false
                CallInfo = Fable.CallInfo.Create()
            }

        Fable.Emit(emitInfo, Fable.Any, None)

    match FsUnionCase.CompiledName unionCase, FsUnionCase.CompiledValue unionCase with
    | Some name, _ -> atom name
    | _, Some _ -> transformStringEnum rule unionCase
    | None, None ->
        match unionCase.Attributes |> tryFindAttrib Atts.emitAttr with
        | Some _ -> transformStringEnum rule unionCase
        | None -> Naming.applyCaseRule rule unionCase.Name |> atom

/// The value a `[<StringEnum>]` case compiles to: an atom on Beam, a string literal everywhere else.
let private transformStringEnumCase (com: Compiler) (rule: Fable.Core.CaseRules) (unionCase: FSharpUnionCase) =
    match com.Options.Language with
    | Beam -> transformStringEnumAsAtom rule unionCase
    | _ -> transformStringEnum rule unionCase

let private transformNewUnion
    (com: IFableCompiler)
    (ctx: Context)
    r
    fsType
    (unionCase: FSharpUnionCase)
    (argExprs: Fable.Expr list)
    =
    match getUnionPattern fsType unionCase with
    | ErasedUnionCase -> makeTuple r false argExprs

    | ErasedUnion(tdef, _genArgs, rule) ->
        match argExprs with
        | [] -> transformStringEnum rule unionCase
        | [ argExpr ] when com.Options.Language = JavaScript || com.Options.Language = TypeScript ->
            Fable.TypeCast(argExpr, makeType ctx.GenericArgs fsType)
        | [ argExpr ] -> argExpr
        | _ when tdef.UnionCases.Count > 1 ->
            "Erased unions with multiple cases must have one single field: "
            + (getFsTypeFullName fsType)
            |> addErrorAndReturnNull com ctx.InlinePath r
        | argExprs -> makeTuple r false argExprs

    | TypeScriptTaggedUnion(_, _, tagName, rule) ->
        match tryInlinedTaggedUnionCase com unionCase, argExprs with
        | Some _, [ argExpr ] -> Fable.TypeCast(argExpr, makeType ctx.GenericArgs fsType)
        | _ ->
            let isCompiledValue, tagExpr =
                match FsUnionCase.CompiledValue unionCase with
                | None -> false, transformStringEnum rule unionCase
                | Some(CompiledValue.Integer i) -> false, makeIntConst i
                | Some(CompiledValue.Float f) -> false, makeFloatConst f
                | Some(CompiledValue.Boolean b) -> false, makeBoolConst b

            match isCompiledValue, com.Options.Language with
            | true, TypeScript ->
                "CompileValue attribute is not supported in TypeScript"
                |> addErrorAndReturnNull com ctx.InlinePath r
            | _ ->
                let fieldNames, fieldTypes =
                    unionCase.Fields
                    |> Seq.map (fun fi -> fi.Name, fi.FieldType)
                    |> Seq.toArray
                    |> Array.unzip

                let fieldTypes = makeTypeGenArgs ctx.GenericArgs fieldTypes

                let expr =
                    Fable.NewAnonymousRecord(
                        tagExpr :: argExprs,
                        Array.append [| tagName |] fieldNames,
                        tagExpr.Type :: fieldTypes,
                        false
                    )
                    |> makeValue r

                Fable.TypeCast(expr, makeType ctx.GenericArgs fsType)

    | StringEnum(tdef, rule) ->
        match argExprs with
        | [] -> transformStringEnumCase com rule unionCase
        | _ ->
            $"StringEnum types cannot have fields: %O{tdef.TryFullName}"
            |> addErrorAndReturnNull com ctx.InlinePath r

    | OptionUnion(typ, isStruct) ->
        let typ = makeType ctx.GenericArgs typ

        let expr =
            match argExprs with
            | [] -> None
            | [ expr ] -> Some expr
            | _ -> failwith "Unexpected args for Option constructor"

        Fable.NewOption(expr, typ, isStruct) |> makeValue r

    | ListUnion typ ->
        let typ = makeType ctx.GenericArgs typ

        let headAndTail =
            match argExprs with
            | [] -> None
            | [ head; tail ] -> Some(head, tail)
            | _ -> failwith "Unexpected args for List constructor"

        Fable.NewList(headAndTail, typ) |> makeValue r

    | DiscriminatedUnion(tdef, genArgs) ->
        let genArgs = makeTypeGenArgs ctx.GenericArgs genArgs
        let tag = unionCaseTag com tdef unionCase
        Fable.NewUnion(argExprs, tag, FsEnt.Ref tdef, genArgs) |> makeValue r

let private transformTraitCall
    com
    (ctx: Context)
    r
    typ
    (sourceTypes: Fable.Type list)
    traitName
    isInstance
    (argTypes: Fable.Type list)
    (argExprs: Fable.Expr list)
    =
    let makeCallInfo traitName entityFullName argTypes genArgs : Fable.ReplaceCallInfo =
        {
            SignatureArgTypes = argTypes
            DeclaringEntityFullName = entityFullName
            HasSpread = false
            IsModuleValue = false
            // We only need this for types with own entries in Fable AST
            // (no interfaces, see below) so it's safe to set this to false
            IsInterface = false
            CompiledName = traitName
            OverloadSuffix = ""
            GenericArgs = genArgs
        }

    let thisArg, args, argTypes =
        match argExprs, argTypes with
        | thisArg :: args, _ :: argTypes when isInstance -> Some thisArg, args, argTypes
        | args, argTypes -> None, args, argTypes

    let rec matchGenericType (genArgs: Map<string, Fable.Type>) (signatureType: Fable.Type, concreteType: Fable.Type) =
        match signatureType with
        | Fable.GenericParam(name = name) when not (genArgs.ContainsKey(name)) -> Map.add name concreteType genArgs
        | signatureType ->
            let signatureTypeGenerics = signatureType.Generics

            if List.isEmpty signatureTypeGenerics then
                genArgs
            else
                let concreteTypeGenerics = concreteType.Generics

                if List.sameLength signatureTypeGenerics concreteTypeGenerics then
                    (genArgs, List.zip signatureTypeGenerics concreteTypeGenerics)
                    ||> List.fold matchGenericType
                else
                    genArgs // Unexpected, error?

    let resolveMemberCall
        (entity: Fable.Entity)
        (entGenArgs: Fable.Type list)
        membCompiledName
        isInstance
        argTypes
        thisArg
        args
        =
        let entGenParamNames = entity.GenericParameters |> List.map (fun x -> x.Name)

        let entGenArgsMap = List.zip entGenParamNames entGenArgs |> Map

        tryFindMember entity entGenArgsMap membCompiledName isInstance argTypes
        |> Option.map (fun memb ->
            // Resolve method generic args before making the call, see #2135
            let genArgsMap =
                let membParamTypes =
                    memb.CurriedParameterGroups
                    |> Seq.collect (fun group -> group |> Seq.map (fun p -> p.Type))
                    |> Seq.toList

                if List.sameLength argTypes membParamTypes then
                    let argTypes = argTypes @ [ typ ]

                    let membParamTypes = membParamTypes @ [ memb.ReturnParameter.Type ]

                    (entGenArgsMap, List.zip membParamTypes argTypes)
                    ||> List.fold (fun genArgs (paramType, argType) ->
                        let paramType = makeType Map.empty paramType
                        matchGenericType genArgs (paramType, argType)
                    )
                else
                    Map.empty // Unexpected, error?

            let genArgs =
                memb.GenericParameters
                |> Seq.mapToList (fun p ->
                    let name = genParamName p

                    match Map.tryFind name genArgsMap with
                    | Some t -> t
                    | None ->
                        Fable.GenericParam(name, p.IsMeasure, p.Constraints |> Seq.chooseToList FsGenParam.Constraint)
                )

            makeCallFrom com ctx r typ (entGenArgs @ genArgs) thisArg args memb
        )

    sourceTypes
    |> List.tryPick (fun t ->
        let typeOpt = Replacements.Api.tryType com t

        match typeOpt with
        | Some(entityFullName, makeCall, genArgs) ->
            let info = makeCallInfo traitName entityFullName argTypes genArgs
            makeCall com ctx r typ info thisArg args
        | None ->
            match t with
            | Fable.DeclaredType(entity, entGenArgs) ->
                let entity = com.GetEntity(entity)
                // SRTP only works for records if there are no arguments
                if
                    isInstance
                    && entity.IsFSharpRecord
                    && List.isEmpty args
                    && Option.isSome thisArg
                then
                    let fieldName = Naming.removeGetSetPrefix traitName

                    entity.FSharpFields
                    |> List.tryPick (fun fi ->
                        if fi.Name = fieldName then
                            let kind =
                                Fable.FieldInfo.Create(fi.Name, fieldType = fi.FieldType, isMutable = fi.IsMutable)

                            Fable.Get(thisArg.Value, kind, typ, r) |> Some
                        else
                            None
                    )
                    |> Option.orElseWith (fun () ->
                        resolveMemberCall entity entGenArgs traitName isInstance argTypes thisArg args
                    )
                else
                    resolveMemberCall entity entGenArgs traitName isInstance argTypes thisArg args
                    |> Option.orElseWith (fun () ->
                        tryFindStaticInterfaceImplName
                            entity
                            (fun ifcName slotName -> ifcName + "." + slotName = traitName)
                        |> Option.bind (fun implName ->
                            resolveMemberCall entity entGenArgs implName isInstance argTypes thisArg args
                        )
                    )
            | Fable.AnonymousRecordType(sortedFieldNames, entGenArgs, _isStruct) when
                isInstance && List.isEmpty args && Option.isSome thisArg
                ->
                let fieldName = Naming.removeGetSetPrefix traitName

                Seq.zip sortedFieldNames entGenArgs
                |> Seq.tryPick (fun (fi, fiType) ->
                    if fi = fieldName then
                        Fable.Get(thisArg.Value, Fable.FieldInfo.Create(fi, fieldType = fiType), typ, r)
                        |> Some
                    else
                        None
                )
            | _ -> None
    )
    |> Option.defaultWith (fun () ->
        "Cannot resolve trait call " + traitName
        |> addErrorAndReturnNull com ctx.InlinePath r
    )

let private transformCallee com ctx callee (calleeType: FSharpType) =
    trampoline {
        let! callee = transformExprOpt com ctx callee

        let callee =
            match callee with
            | Some callee -> callee
            | None -> FsEnt.Ref calleeType.TypeDefinition |> entityIdent com

        return callee
    }

let private resolveImportMemberBinding (ident: Fable.Ident) (info: Fable.ImportInfo) =
    if info.Selector = Naming.placeholder then
        { info with Selector = ident.Name }
    else
        info

type private SignatureInfo =
    {|
        name: string
        isMangled: bool
        memberRef: Fable.MemberRef
    |}

let private sameNameMemberError (com: Compiler) entityKind (ent: FSharpEntity) memberName implementationKind =
    let advice =
        match com.Options.Language with
        | Dart
        | Rust -> "Rename one of the members."
        | _ when ent.IsInterface -> "Add [<Mangle>] to the interface or rename one of the members."
        | _ -> "Rename one of the members."

    $"Member %s{memberName} of %s{entityKind} %s{ent.DisplayName} has the same name as another member of the %s{implementationKind}. %s{advice}"

let private getImplementedSignatureInfo
    com
    ctx
    r
    nonMangledNameConflicts
    nonMangledNameConflictsWithKind
    (implementingEntity: FSharpEntity option)
    (sign: FSharpAbstractSignature)
    isInstance
    =
    let implementingEntityFields = HashSet<_>()

    let implementingEntityName =
        match implementingEntity with
        | Some e ->
            e.FSharpFields
            |> Seq.iter (fun x -> implementingEntityFields.Add(x.Name) |> ignore)

            e.FullName
        | None -> ""

    // Don't use the type from the arguments as the override may come from another type, like ToString()
    tryDefinition sign.DeclaringType
    |> Option.bind (fun (ent, _entFullName) ->
        // Only compare param types for overloads (single curried parameter group)
        let paramTypes =
            if sign.AbstractArguments.Count = 1 then
                sign.AbstractArguments[0]
                |> Seq.map (fun p -> makeType Map.empty p.Type)
                |> Seq.toArray
                |> Some
            else
                None

        let returnType = makeType Map.empty sign.AbstractReturnType |> Some

        tryFindAbstractMember com ent sign.Name isInstance paramTypes returnType
        |> Option.map (fun m -> ent, m)
    )
    |> Option.map (fun (ent, memb) ->
        let info = getAbstractMemberInfo com ent memb
        // Setters can have same name as getters, assume there will always be a getter
        if
            not info.isMangled
            && not info.isSetter
            && (nonMangledNameConflicts implementingEntityName info.name
                || implementingEntityFields.Contains(info.name))
        then
            if
                hasAttrib Atts.allowOverloadOnReturnType memb.Attributes
                && (implementingEntityFields.Contains(info.name)
                    || nonMangledNameConflictsWithKind implementingEntityName info.name isInstance)
            then
                let entityKind =
                    if ent.IsInterface then
                        "interface"
                    else
                        "abstract class"

                let implementationKind =
                    if Option.isSome implementingEntity then
                        "type"
                    else
                        "object expression"

                sameNameMemberError com entityKind ent info.name implementationKind
                |> addError com ctx.InlinePath r
            else
                $"Member %s{info.name} is duplicated, use Mangle attribute to prevent conflicts with interfaces"
                // TODO: Temporarily emitting a warning, because this errors in old libraries, like Fable.React.HookBindings
                |> addWarning com ctx.InlinePath r

        {|
            name = info.name
            isMangled = info.isMangled
            memberRef = getFunctionMemberRef memb
        |}
    )
    |> Option.defaultWith (fun () ->
        let isGetter =
            sign.Name.StartsWith("get_", StringComparison.Ordinal)
            && countNonCurriedParamsForSignature sign = 0

        let isSetter =
            not isGetter
            && sign.Name.StartsWith("set_", StringComparison.Ordinal)
            && countNonCurriedParamsForSignature sign = 1

        let name =
            if (isGetter || isSetter) && not (com.Options.Language = Rust) then
                Naming.removeGetSetPrefix sign.Name
            else
                sign.Name

        let generatedMember =
            if isGetter then
                Fable.GeneratedMember.Getter(name, makeType Map.empty sign.AbstractReturnType)
            elif isSetter then
                Fable.GeneratedMember.Setter(name, makeType Map.empty (sign.AbstractArguments[0].[1].Type))
            else
                Fable.GeneratedMember.Function(
                    name,
                    sign.AbstractArguments
                    |> Seq.concat
                    |> Seq.mapToList (fun p -> makeType Map.empty p.Type),
                    makeType Map.empty sign.AbstractReturnType
                )

        {|
            name = name
            isMangled = false
            memberRef = generatedMember
        |}
    )

/// When a generic interface method is implemented (by an object expression or a class),
/// the implementation may name the method's type parameters differently from the
/// signature — either compiler-generated names (e.g. `$a`) or just another user name.
/// The TypeScript type-parameter declaration is emitted from the signature, so map the
/// implementation's method type parameters to the signature's names in the context, so
/// the generated argument/return/body type annotations line up with it. See #3586.
let private addImplementedSignatureGenericArgs
    (ctx: Context)
    (implGenParams: FSharpGenericParameter seq)
    (signGenParams: FSharpGenericParameter seq)
    =
    let signCount = Seq.length signGenParams
    let implParams = Seq.toList implGenParams

    if signCount > 0 && List.length implParams >= signCount then
        // A generic method's own type parameters come after the declaring type's.
        let implMethodParams = implParams |> List.skip (List.length implParams - signCount)

        (ctx, Seq.zip implMethodParams signGenParams)
        ||> Seq.fold (fun ctx (implParam, signParam) ->
            let resolved =
                Fable.GenericParam(
                    genParamName signParam,
                    signParam.IsMeasure,
                    signParam.Constraints |> Seq.chooseToList FsGenParam.Constraint
                )

            { ctx with GenericArgs = Map.add (genParamName implParam) resolved ctx.GenericArgs }
        )
    else
        ctx

let private transformObjExpr
    (com: IFableCompiler)
    (ctx: Context)
    (objType: FSharpType)
    baseCallExpr
    (overrides: FSharpObjectExprOverride list)
    otherOverrides
    =

    let nonMangledMemberNames = HashSet()
    let nonMangledNameConflicts _ name = nonMangledMemberNames.Add(name) |> not

    let mapOverride (over: FSharpObjectExprOverride) : Thunk<Fable.ObjectExprMember> =
        trampoline {
            let signature = over.Signature
            let r = makeRangeFrom over.Body

            let info =
                getImplementedSignatureInfo com ctx r nonMangledNameConflicts (fun _ _ _ -> true) None signature true

            let ctx =
                addImplementedSignatureGenericArgs ctx over.GenericParameters signature.MethodGenericParameters

            let ctx, args = bindMemberArgs com ctx over.CurriedParameterGroups
            let! body = transformExpr com ctx [] over.Body

            return
                {
                    Name = info.name
                    Args = args
                    Body = body
                    IsMangled = info.isMangled
                    MemberRef = info.memberRef
                }
        }

    trampoline {
        let! baseCall =
            trampoline {
                match baseCallExpr with
                // TODO: For interface implementations this should be FSharpExprPatterns.NewObject
                // but check the baseCall.DeclaringEntity name just in case
                | FSharpExprPatterns.Call(None, baseCall, genArgs1, genArgs2, baseArgs) ->
                    match baseCall.DeclaringEntity with
                    | Some baseEnt when baseEnt.TryFullName <> Some Types.object ->
                        let r = makeRangeFrom baseCallExpr
                        checkSelfConstructorBase com ctx r baseEnt
                        let genArgs = genArgs1 @ genArgs2

                        return transformBaseConsCall com ctx r baseEnt baseCall genArgs baseArgs |> Some
                    | _ -> return None
                | _ -> return None
            }

        let! members =
            (objType, overrides) :: otherOverrides
            |> trampolineListMap (fun (_typ, overrides) -> overrides |> trampolineListMap mapOverride)

        return Fable.ObjectExpr(members |> List.concat, makeType ctx.GenericArgs objType, baseCall)
    }

let private transformDelegate com ctx (delegateType: FSharpType) expr =
    trampoline {
        let! expr = transformExpr com ctx [] expr

        // For some reason, when transforming to Func<'T> (no args) the F# compiler
        // applies a unit arg to the expression, see #2400
        let expr =
            match tryDefinition delegateType with
            | Some(_, Some _fullName) ->
                match expr with
                | Fable.CurriedApply(expr2, [ Fable.Value(Fable.UnitConstant, _) ], _, _) -> expr2
                | Fable.Call(expr2, { Args = [ Fable.Value(Fable.UnitConstant, _) ] }, _, _) -> // expr2
                    Fable.Delegate([], expr, None, Fable.Tags.empty)
                | _ -> expr
            | _ -> expr

        match makeType ctx.GenericArgs delegateType with
        | Fable.DelegateType(argTypes, _) ->
            let arity = List.length argTypes |> max 1

            match expr with
            | LambdaUncurriedAtCompileTime (Some arity) lambda -> return lambda
            | _ when arity > 1 -> return Replacements.Api.uncurryExprAtRuntime com arity expr
            | _ -> return expr
        | _ -> return expr
    }

let private makeDerivedCaseTest r (unionExpr: Fable.Expr) (test: DerivedCaseTest) =
    match test with
    | DerivedCaseTest.HasField name -> emitExpr r Fable.Boolean [ makeStrConst name; unionExpr ] "$0 in $1"
    | DerivedCaseTest.LacksField name -> emitExpr r Fable.Boolean [ makeStrConst name; unionExpr ] "!($0 in $1)"
    | DerivedCaseTest.FieldOfType(name, typ) ->
        let field =
            Fable.Get(unionExpr, Fable.FieldInfo.Create(name, fieldType = typ), typ, r)

        Fable.Test(field, Fable.TypeTest typ, r)
    | DerivedCaseTest.NotOfType typ -> makeUnOp r Fable.Boolean (Fable.Test(unionExpr, Fable.TypeTest typ, r)) UnaryNot
    | DerivedCaseTest.NotCaseTest macro -> emitExpr r Fable.Boolean [ unionExpr ] $"!(%s{macro})"

let private transformUnionCaseTest
    (com: IFableCompiler)
    (ctx: Context)
    r
    unionExpr
    fsType
    (unionCase: FSharpUnionCase)
    =
    trampoline {
        let! unionExpr = transformAddressedValue com ctx unionExpr
        let unionPattern = getUnionPattern fsType unionCase

        match unionPattern with
        | ErasedUnionCase -> return "Cannot test erased union cases" |> addErrorAndReturnNull com ctx.InlinePath r

        | ErasedUnion(tdef, genArgs, rule) ->
            let payloadType (uc: FSharpUnionCase) =
                match uc.Fields.Count with
                | 1 ->
                    let fi = uc.Fields[0]

                    let typ =
                        if fi.FieldType.IsGenericParameter then
                            let name = genParamName fi.FieldType.GenericParameter

                            let index =
                                tdef.GenericParameters |> Seq.findIndex (fun arg -> genParamName arg = name)

                            genArgs[index]
                        else
                            fi.FieldType

                    makeType ctx.GenericArgs typ |> Some
                | _ -> None

            let supportsCaseTest =
                match com.Options.Language with
                | JavaScript
                | TypeScript -> not (isReplacementCandidate (FsEnt.Ref tdef))
                | _ -> false

            match unionCase.Fields.Count with
            | 0 -> return makeEqOp r unionExpr (transformStringEnum rule unionCase) BinaryEqual
            | 1 ->
                let fableType = (payloadType unionCase).Value

                let typeTest unionExpr =
                    Fable.Test(unionExpr, Fable.TypeTest fableType, r)

                let anyError =
                    $"Erased union case '%s{unionCase.Name}' is typed as 'obj' which cannot be tested at runtime (type test always evaluates to true). Use a more specific type or TypeScriptTaggedUnion instead."

                let tests: Result<(Fable.Expr -> Fable.Expr) list, string> =
                    match FsUnionCase.CaseTest unionCase, fableType with
                    | _, Fable.Any when not supportsCaseTest -> Error anyError
                    | _, _ when not supportsCaseTest -> Ok [ typeTest ]
                    | Some macro, _ ->
                        let caseTest unionExpr =
                            emitExpr r Fable.Boolean [ unionExpr ] macro

                        if isUntestableType com fableType then
                            Ok [ caseTest ]
                        else
                            Ok [ typeTest; caseTest ]
                    | None, Fable.Any -> Error anyError
                    | None, _ ->
                        match deriveErasedUnionCaseTests com tdef unionCase payloadType with
                        | ErasedUnionCaseTests.Untestable reason ->
                            Error
                                $"Case '%s{unionCase.Name}' of '%s{tdef.DisplayName}' cannot be tested at runtime: %s{reason}. Add a CaseTest attribute to '%s{unionCase.Name}'."
                        | ErasedUnionCaseTests.Ambiguous(other, reason) ->
                            Error
                                $"Cases '%s{unionCase.Name}' and '%s{other.Name}' of '%s{tdef.DisplayName}' cannot be told apart at runtime: %s{reason}. Add a CaseTest attribute to '%s{unionCase.Name}' or '%s{other.Name}'."
                        | ErasedUnionCaseTests.Tests derived ->
                            let derived =
                                derived |> List.map (fun test unionExpr -> makeDerivedCaseTest r unionExpr test)

                            if isUntestableType com fableType then
                                Ok derived
                            else
                                Ok(typeTest :: derived)

                match tests with
                | Error msg -> return addErrorAndReturnNull com ctx.InlinePath r msg
                | Ok [] -> return makeBoolConst true
                | Ok [ test ] -> return test unionExpr
                | Ok tests ->
                    let makeTest unionExpr =
                        tests
                        |> List.map (fun test -> test unionExpr)
                        |> List.reduce (fun acc test -> makeLogOp r acc test LogicalAnd)

                    if canHaveSideEffects com unionExpr then
                        let ident = getIdentUniqueName com ctx "unionValue" |> makeTypedIdent unionExpr.Type
                        return Fable.Let(ident, unionExpr, makeTest (Fable.IdentExpr ident))
                    else
                        return makeTest unionExpr
            | _ ->
                return
                    "Erased unions with multiple cases cannot have more than one field: "
                    + (getFsTypeFullName fsType)
                    |> addErrorAndReturnNull com ctx.InlinePath r

        | TypeScriptTaggedUnion(tdef, _, tagName, rule) ->
            let isCompiledValue, value =
                match FsUnionCase.CompiledValue unionCase with
                | None -> false, transformStringEnum rule unionCase
                | Some(CompiledValue.Integer i) -> true, makeIntConst i
                | Some(CompiledValue.Float f) -> true, makeFloatConst f
                | Some(CompiledValue.Boolean b) -> true, makeBoolConst b

            match isCompiledValue, com.Options.Language with
            | true, TypeScript ->
                return
                    "CompileValue attribute is not supported in TypeScript"
                    |> addErrorAndReturnNull com ctx.InlinePath r
            | _ ->
                let makeTagTest unionExpr =
                    let getTag = Fable.Get(unionExpr, Fable.FieldInfo.Create(tagName), value.Type, r)
                    makeEqOp r getTag value BinaryEqual

                let caseTests: (Fable.Expr -> Fable.Expr) list =
                    match FsUnionCase.CaseTest unionCase with
                    | Some macro -> [ fun unionExpr -> emitExpr r Fable.Boolean [ unionExpr ] macro ]
                    | None ->
                        match deriveDerivedCaseTests com tdef rule unionCase with
                        | Ok tests -> tests |> List.map (fun test unionExpr -> makeDerivedCaseTest r unionExpr test)
                        | Error(other, reason) ->
                            let tag = taggedUnionTagDisplay rule unionCase

                            $"Cases '%s{unionCase.Name}' and '%s{other.Name}' of '%s{tdef.DisplayName}' share the tag value %s{tag} and %s{reason}. Add a CaseTest attribute to '%s{unionCase.Name}' or '%s{other.Name}'."
                            |> addError com ctx.InlinePath r

                            []

                let makeTest unionExpr =
                    (makeTagTest unionExpr, caseTests)
                    ||> List.fold (fun acc test -> makeLogOp r acc (test unionExpr) LogicalAnd)

                // The union value is read once per test, so bind it first if it is not a plain value
                if canHaveSideEffects com unionExpr && not (List.isEmpty caseTests) then
                    let ident = getIdentUniqueName com ctx "unionValue" |> makeTypedIdent unionExpr.Type
                    return Fable.Let(ident, unionExpr, makeTest (Fable.IdentExpr ident))
                else
                    return makeTest unionExpr

        | OptionUnion _ ->
            let kind =
                Fable.OptionTest(unionCase.Name <> "None" && unionCase.Name <> "ValueNone")

            return Fable.Test(unionExpr, kind, r)

        | ListUnion _ ->
            let kind = Fable.ListTest(unionCase.CompiledName <> "Empty")
            return Fable.Test(unionExpr, kind, r)

        | StringEnum(_, rule) -> return makeEqOp r unionExpr (transformStringEnumCase com rule unionCase) BinaryEqual

        | DiscriminatedUnion(tdef, _) ->
            let tag = unionCaseTag com tdef unionCase
            return Fable.Test(unionExpr, Fable.UnionCaseTest(tag), r)
    }

let private withDefaultValueFields (com: IFableCompiler) (ctx: Context) (fsType: FSharpType) (args: Fable.Expr list) =
    let ent = fsType.TypeDefinition

    let isDefaultValueField (field: FSharpField) =
        not field.IsStatic && hasAttrib Atts.defaultValue field.FieldAttributes

    let fields =
        ent.FSharpFields |> Seq.filter (fun field -> not field.IsStatic) |> List.ofSeq

    if not ctx.CapturingQuotation && fields |> List.exists isDefaultValueField then
        let genArgs =
            Seq.zip ent.GenericParameters (getGenericArguments fsType)
            |> Seq.map (fun (param, typ) -> genParamName param, makeType ctx.GenericArgs typ)
            |> Map.ofSeq

        let rec fill (fields: FSharpField list) args =
            match fields, args with
            | field :: fields, _ when isDefaultValueField field ->
                let value =
                    makeType genArgs field.FieldType |> Replacements.Api.defaultof com ctx None

                value :: fill fields args
            | _ :: fields, arg :: args -> arg :: fill fields args
            | _, args -> args

        fill fields args
    else
        args

let private derefByRefCallee
    (com: IFableCompiler)
    (ctx: Context)
    r
    (callee: FSharpExpr)
    (calleeType: FSharpType)
    (transformedCallee: Fable.Expr)
    =
    match callee with
    | FSharpExprPatterns.Value var when
        com.Options.Language <> Rust
        && isByRefType callee.Type
        && isByRefValue var
        // An inref argument is passed as the value itself when its source is immutable
        && not (isInRefType var.FullType)
        && not (isCompilerGeneratedByRefLocal var)
        ->
        Replacements.Api.getRefCell com r (makeType ctx.GenericArgs calleeType) transformedCallee
    | _ -> transformedCallee

let rec private transformDecisionTargets
    (com: IFableCompiler)
    (ctx: Context)
    acc
    (xs: (FSharpMemberOrFunctionOrValue list * FSharpExpr) list)
    =
    trampoline {
        match xs with
        | [] -> return List.rev acc
        | (idents, expr) :: tail ->
            let ctx, idents =
                (idents, (ctx, []))
                ||> List.foldBack (fun ident (ctx, idents) ->
                    let ctx, ident = putIdentInScope com ctx ident None
                    ctx, ident :: idents
                )

            let! expr = transformExpr com ctx [] expr

            return! transformDecisionTargets com ctx ((idents, expr) :: acc) tail
    }


// F# omits the `init@` field it adds for `new() as x` from the record expression of the constructor
let private withOmittedFieldDefaults (com: IFableCompiler) (ctx: Context) (fsType: FSharpType) (args: Fable.Expr list) =
    let ent = fsType.TypeDefinition

    if hasCompilerGeneratedConstructor ent then
        let genArgs =
            getGenericArguments fsType |> Seq.map (makeType ctx.GenericArgs) |> List.ofSeq

        let genArgs =
            Seq.zip ent.GenericParameters genArgs
            |> Seq.map (fun (param, typ) -> genParamName param, typ)
            |> Map.ofSeq

        let fields =
            ent.FSharpFields |> Seq.filter (fun field -> not field.IsStatic) |> List.ofSeq

        let omitted =
            List.skip (min args.Length fields.Length) fields
            |> List.map (fun field -> makeType genArgs field.FieldType |> Replacements.Api.defaultof com ctx None)

        args @ omitted
    else
        args

let private (|LoadSelf|_|) (e: FSharpExpr) =
    match e with
    | FSharpExprPatterns.ILAsm(("[I_ldarg 0us]" | "[I_ldarg 0]"), [], []) -> Some()
    | _ -> None

// FCS writes `init@` on self in every constructor of a class with a self identifier
let rec private loadsSelf skipInitWrite (e: FSharpExpr) =
    match e with
    | LoadSelf -> true
    | FSharpExprPatterns.FSharpFieldSet(Some LoadSelf, _, field, value) when
        skipInitWrite && field.Name.StartsWith("init@")
        ->
        loadsSelf skipInitWrite value
    | e -> e.ImmediateSubExpressions |> List.exists (loadsSelf skipInitWrite)

let private hasSelfConstructor (com: IFableCompiler) (ent: FSharpEntity) =
    let constructors =
        ent.MembersFunctionsAndValues |> Seq.filter (fun memb -> memb.IsConstructor)

    let hasPrimaryConstructor =
        constructors |> Seq.exists (fun memb -> memb.IsImplicitConstructor)

    let hasExplicitConstructor =
        constructors |> Seq.exists (fun memb -> not memb.IsImplicitConstructor)

    if
        (FsEnt.Ref ent).SourcePath.IsNone
        || isGlobalOrImportedFSharpEntity ent
        || not hasExplicitConstructor
    then
        false
    else
        let file = Path.normalizePathAndEnsureFsExtension ent.DeclarationLocation.FileName

        let rec exists decls =
            decls
            |> List.exists (
                function
                | FSharpImplementationFileDeclaration.Entity(_, sub) -> exists sub
                | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(memb, _, body) ->
                    memb.IsConstructor
                    && not memb.IsImplicitConstructor
                    && memb.DeclaringEntity
                       |> Option.exists (fun declaring -> declaring.TryFullName = ent.TryFullName)
                    && loadsSelf hasPrimaryConstructor body
                | FSharpImplementationFileDeclaration.InitAction _ -> false
            )

        let decls =
            try
                Some(com.GetImplementationFile(file))
            with _ ->
                None

        match decls with
        | Some decls ->
            com.AddWatchDependency(file)
            exists decls
        // Precompiled libraries keep the `init@` field of such a class, but not the constructor bodies
        | None ->
            ent.FSharpFields
            |> Seq.exists (fun field -> not field.IsStatic && field.Name.StartsWith("init@"))

let private checkSelfConstructorBase (com: IFableCompiler) (ctx: Context) r (baseEnt: FSharpEntity) =
    if hasSelfConstructor com baseEnt then
        $"%s{baseEnt.FullName} has a constructor with a self identifier (`new() as x`), which Fable does not support inheriting from."
        |> addError com ctx.InlinePath r

// F# emits `new() = { ... } then body` as sequences nested after the created object
let private (|ExplicitConstructorThen|_|) com (ctx: Context) (fsExpr: FSharpExpr) =
    match ctx.EnclosingMember with
    | Some m when
        m.IsConstructor
        && not m.IsImplicitConstructor
        && supportsCompilerGeneratedBaseCall com
        && m.DeclaringEntity
           |> Option.exists (fun ent -> (tryGetBaseEntity ent).IsNone && not (isAttachMembersEntity com ent))
        ->
        let isCreated (e: FSharpExpr) =
            e.Type.HasTypeDefinition
            && m.DeclaringEntity |> Option.exists (fun ent -> ent = e.Type.TypeDefinition)

        let rec split (e: FSharpExpr) =
            match e with
            | FSharpExprPatterns.Sequential(first, second) when isCreated first ->
                let created, rest = split first
                created, rest @ [ second ]
            | _ -> e, []

        match fsExpr with
        | FSharpExprPatterns.Sequential(first, _) when isCreated fsExpr && isCreated first -> Some(split fsExpr)
        | _ -> None
    | _ -> None

let private transformExpr (com: IFableCompiler) (ctx: Context) appliedGenArgs fsExpr =
    trampoline {
        match fsExpr with
        // TryGetValue-style out args: pass a value cell and read it back, instead of a cell
        // wrapping the local in a getter and a setter closure
        | ByrefArgToTuple(callee, memb, ownerGenArgs, membGenArgs, membArgs) when
            com.Options.Language = JavaScript || com.Options.Language = TypeScript
            ->
            let r = makeRangeFrom fsExpr
            let! callee = transformExprOpt com ctx callee
            let! args = transformExprList com ctx membArgs
            let args, def = List.splitLast args
            let cellValue = Replacements.Api.makeRefCellFromValue com r def
            let cellIdent = getIdentUniqueName com ctx "cell" |> makeTypedIdent cellValue.Type
            let cellExpr = Fable.IdentExpr cellIdent
            let genArgs = ownerGenArgs @ membGenArgs |> List.map (makeType ctx.GenericArgs)
            let returnType = makeType ctx.GenericArgs fsExpr.Type.GenericArguments[0]

            let callExpr =
                makeCallFrom com ctx r returnType genArgs callee (args @ [ cellExpr ]) memb

            let readBack = Replacements.Api.getRefCell com r def.Type cellExpr
            return Fable.Let(cellIdent, cellValue, Fable.Value(Fable.NewTuple([ callExpr; readBack ], false), r))
        // | ByrefArgToTuple (callee, memb, ownerGenArgs, membGenArgs, membArgs) ->
        //     let! callee = transformExprOpt com ctx callee
        //     let! args = transformExprList com ctx membArgs
        //     let genArgs = ownerGenArgs @ membGenArgs |> Seq.map (makeType ctx.GenericArgs)
        //     let typ = makeType ctx.GenericArgs fsExpr.Type
        //     return makeCallFrom com ctx (makeRangeFrom fsExpr) typ genArgs callee args memb

        // | ByrefArgToTupleOptimizedIf (outArg, callee, memb, ownerGenArgs, membGenArgs, membArgs, thenExpr, elseExpr) ->
        //     let ctx, ident = putArgInScope com ctx outArg
        //     let! callee = transformExprOpt com ctx callee
        //     let! args = transformExprList com ctx membArgs
        //     let genArgs = ownerGenArgs @ membGenArgs |> Seq.map (makeType ctx.GenericArgs)
        //     let byrefType = makeType ctx.GenericArgs (List.last membArgs).Type
        //     let tupleType = [Fable.Boolean; byrefType] |> Fable.Tuple
        //     let tupleIdent = getIdentUniqueName com ctx "tuple" |> makeIdent
        //     let tupleIdentExpr = Fable.IdentExpr tupleIdent
        //     let tupleExpr = makeCallFrom com ctx None tupleType genArgs callee args memb
        //     let identExpr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 1, tupleType, None)
        //     let guardExpr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 0, tupleType, None)
        //     let! thenExpr = transformExpr com ctx [] thenExpr
        //     let! elseExpr = transformExpr com ctx [] elseExpr
        //     let ifThenElse = Fable.IfThenElse(guardExpr, thenExpr, elseExpr, None)
        //     return Fable.Let([tupleIdent, tupleExpr], Fable.Let([ident, identExpr], ifThenElse))

        // | ByrefArgToTupleOptimizedIf (outArg, callee, memb, ownerGenArgs, membGenArgs, membArgs, thenExpr, elseExpr) ->
        //     let ctx, ident = putArgInScope com ctx outArg
        //     let! callee = transformExprOpt com ctx callee
        //     let! args = transformExprList com ctx membArgs
        //     let genArgs = ownerGenArgs @ membGenArgs |> Seq.map (makeType ctx.GenericArgs)
        //     let byrefType = makeType ctx.GenericArgs (List.last membArgs).Type
        //     let tupleType = [Fable.Boolean; byrefType] |> Fable.Tuple
        //     let tupleIdent = getIdentUniqueName com ctx "tuple" |> makeIdent
        //     let tupleIdentExpr = Fable.IdentExpr tupleIdent
        //     let tupleExpr = makeCallFrom com ctx None tupleType genArgs callee args memb
        //     let identExpr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 1, tupleType, None)
        //     let guardExpr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 0, tupleType, None)
        //     let! thenExpr = transformExpr com ctx [] thenExpr
        //     let! elseExpr = transformExpr com ctx [] elseExpr
        //     let ifThenElse = Fable.IfThenElse(guardExpr, thenExpr, elseExpr, None)
        //     return Fable.Let([tupleIdent, tupleExpr], Fable.Let([ident, identExpr], ifThenElse))

        // | ByrefArgToTupleOptimizedTree (outArg, callee, memb, ownerGenArgs, membGenArgs, membArgs, thenExpr, elseExpr, targetsExpr) ->
        //     let ctx, ident = putArgInScope com ctx outArg
        //     let! callee = transformExprOpt com ctx callee
        //     let! args = transformExprList com ctx membArgs
        //     let genArgs = ownerGenArgs @ membGenArgs |> Seq.map (makeType ctx.GenericArgs)
        //     let byrefType = makeType ctx.GenericArgs (List.last membArgs).Type
        //     let tupleType = [Fable.Boolean; byrefType] |> Fable.Tuple
        //     let tupleIdentExpr = Fable.IdentExpr ident
        //     let tupleExpr = makeCallFrom com ctx None tupleType genArgs callee args memb
        //     let guardExpr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 0, tupleType, None)
        //     let! thenExpr = transformExpr com ctx [] thenExpr
        //     let! elseExpr = transformExpr com ctx [] elseExpr
        //     let! targetsExpr = transformDecisionTargets com ctx [] targetsExpr
        //     let ifThenElse = Fable.IfThenElse(guardExpr, thenExpr, elseExpr, None)
        //     return Fable.Let([ident, tupleExpr], Fable.DecisionTree(ifThenElse, targetsExpr))

        // | ByrefArgToTupleOptimizedLet (id1, id2, callee, memb, ownerGenArgs, membGenArgs, membArgs, restExpr) ->
        //     let ctx, ident1 = putArgInScope com ctx id1
        //     let ctx, ident2 = putArgInScope com ctx id2
        //     let! callee = transformExprOpt com ctx callee
        //     let! args = transformExprList com ctx membArgs
        //     let genArgs = ownerGenArgs @ membGenArgs |> Seq.map (makeType ctx.GenericArgs)
        //     let byrefType = makeType ctx.GenericArgs (List.last membArgs).Type
        //     let tupleType = [Fable.Boolean; byrefType] |> Fable.Tuple
        //     let tupleIdent = getIdentUniqueName com ctx "tuple" |> makeIdent
        //     let tupleIdentExpr = Fable.IdentExpr tupleIdent
        //     let tupleExpr = makeCallFrom com ctx None tupleType genArgs callee args memb
        //     let id1Expr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 0, tupleType, None)
        //     let id2Expr = Fable.Get(tupleIdentExpr, Fable.TupleIndex 1, tupleType, None)
        //     let! restExpr = transformExpr com ctx [] restExpr
        //     let body = Fable.Let([ident1, id1Expr], Fable.Let([ident2, id2Expr], restExpr))
        //     return Fable.Let([tupleIdent, tupleExpr], body)

        // | ForOf (PutArgInScope com ctx (newContext, ident), value, body) ->
        //     let! value = transformExpr com ctx [] value
        //     let! body = transformExpr com newContext body
        //     return Replacements.iterate com (makeRangeFrom fsExpr) ident body value

        // work-around for optimized "for x in list" (erases this sequential)
        // | FSharpExprPatterns.Sequential (FSharpExprPatterns.ValueSet (current, FSharpExprPatterns.Value next1),
        //                             (FSharpExprPatterns.ValueSet (next2, FSharpExprPatterns.UnionCaseGet
        //                                 (_value, typ, unionCase, field))))
        //         when next1.FullName = "next" && next2.FullName = "next"
        //             && current.FullName = "current" && (getFsTypeFullName typ) = Types.list
        //             && unionCase.Name = "op_ColonColon" && field.Name = "Tail" ->
        //     // replace with nothing
        //     return Fable.UnitConstant |> makeValue None

        | OptimizedOperator com (memb, comp, opName, argTypes, argExprs) ->
            let r, typ = makeRangeFrom fsExpr, makeType ctx.GenericArgs fsExpr.Type

            let argTypes = argTypes |> List.map (makeType ctx.GenericArgs)
            let! args = transformExprList com ctx argExprs

            let entity: Fable.Entity =
                match comp with
                | Some comp -> upcast FsEnt comp.DeclaringEntity.Value
                | None -> upcast FsEnt memb.DeclaringEntity.Value

            let membOpt = tryFindMember entity ctx.GenericArgs opName false argTypes

            return
                (match membOpt with
                 | Some memb -> makeCallFrom com ctx r typ argTypes None args memb
                 | None -> failwith $"Cannot find member %s{entity.FullName}.%s{opName}")

        | FSharpExprPatterns.Coerce(targetType, inpExpr) ->
            let! (inpExpr: Fable.Expr) = transformExpr com ctx [] inpExpr
            let t = makeType ctx.GenericArgs targetType
            return Fable.TypeCast(inpExpr, t)

        // TypeLambda is a local generic lambda
        // e.g, member x.Test() = let typeLambda x = x in typeLambda 1, typeLambda "A"
        // Sometimes these must be inlined, but that's resolved in FSharpExprPatterns.Let (see below)
        | FSharpExprPatterns.TypeLambda(genArgs, lambda) ->
            let ctx = resolveTypeLambdaGenArgs ctx genArgs lambda
            let! lambda = transformExpr com ctx [] lambda
            return lambda

        | ForInMutableArray(start, limit, arrExpr, idxVar, elemVar, elemExpr, rest) ->
            let r = makeRangeFrom fsExpr
            let! arr = transformExpr com ctx [] arrExpr
            let arrIdent = getIdentUniqueName com ctx "arr" |> makeTypedIdent arr.Type
            let! start = transformExpr com ctx [] start
            let! limit = transformExpr com ctx [] limit
            let limit = replaceValueRead arr (Fable.IdentExpr arrIdent) limit
            let loopCtx, ident = putIdentInScope com ctx idxVar None
            let! elem = transformExpr com loopCtx [] elemExpr
            let elem = replaceValueRead arr (Fable.IdentExpr arrIdent) elem
            let bodyCtx, elemIdent = putIdentInScope com loopCtx elemVar (Some elem)
            let! rest = transformExpr com bodyCtx [] rest
            let body = Fable.Let(elemIdent, elem, rest)
            return Fable.Let(arrIdent, arr, makeForLoop r true ident start limit body)

        | FSharpExprPatterns.FastIntegerForLoop(start, fsLimit, body, isUp, _, _) ->
            let r = makeRangeFrom fsExpr

            match body with
            | FSharpExprPatterns.Lambda(PutIdentInScope com ctx (newContext, ident), body) ->
                let! start = transformExpr com ctx [] start
                let! limit = transformExpr com ctx [] fsLimit
                let! body = transformExpr com newContext [] body

                match fsLimit with
                | MutableArrayLengthMinusOne(_, _, false) when isUp ->
                    return makeForLoopWithBoundLimit (getIdentUniqueName com ctx) r isUp ident start limit body
                | _ -> return makeForLoop r isUp ident start limit body
            | _ -> return failwithf $"Unexpected loop %O{r}: %A{fsExpr}"

        | FSharpExprPatterns.WhileLoop(guardExpr, bodyExpr, _) ->
            let! guardExpr = transformExpr com ctx [] guardExpr
            let! bodyExpr = transformExpr com ctx [] bodyExpr

            return (guardExpr, bodyExpr) ||> makeWhileLoop (makeRangeFrom fsExpr)

        | FSharpExprPatterns.Const(value, typ) ->
            let typ = makeType ctx.GenericArgs typ

            // Enum cases reach Fable as their numeric value, so files using them must follow the enum declaration
            do
                match typ with
                | Fable.Number(_, Fable.NumberInfo.IsEnum entRef) ->
                    entRef.SourcePath |> Option.iter com.AddSignatureDependency
                | _ -> ()

            let expr = makeTypeConst (makeRangeFrom fsExpr) typ value
            return expr

        | FSharpExprPatterns.BaseValue typ ->
            let r = makeRangeFrom fsExpr
            let typ = makeType Map.empty typ
            return Fable.Value(Fable.BaseValue(ctx.BoundMemberThis, typ), r)

        // F# compiler doesn't represent `this` in non-constructors as FSharpExprPatterns.ThisValue (but FSharpExprPatterns.Value)
        | FSharpExprPatterns.ThisValue typ ->
            let r = makeRangeFrom fsExpr

            return
                match typ, ctx.BoundConstructorThis with
                // When it's ref type, this is the x in `type C() as x =`
                | RefType _, _ ->
                    tryGetIdentFromScopeIf ctx r None (fun fsRef -> fsRef.IsConstructorThisValue)
                    |> Option.defaultWith (fun () ->
                        "Cannot find ConstructorThisValue" |> addErrorAndReturnNull com ctx.InlinePath r
                    )
                // Check if `this` has been bound previously to avoid conflicts with an object expression
                | _, Some i -> identWithRange r i |> Fable.IdentExpr
                | _, None -> Fable.Value(makeType Map.empty typ |> Fable.ThisValue, r)

        // The `x` of `new() as x` is read through an IL `this` load, printed `0us` by FCS on .NET and `0` by FCS on JS
        | FSharpExprPatterns.ILAsm(("[I_ldarg 0us]" | "[I_ldarg 0]"), [], []) ->
            let r = makeRangeFrom fsExpr

            return
                match ctx.BoundConstructorThis with
                | Some i -> identWithRange r i |> Fable.IdentExpr
                | None ->
                    "This explicit constructor uses a self identifier (`new() as x`), which Fable only supports on JavaScript, TypeScript and Python, in a class with no base class and without [<AttachMembers>]."
                    |> addErrorAndReturnNull com ctx.InlinePath r

        | ArrayElementAddress _ ->
            return
                "Taking the address of an array element is not supported"
                |> addErrorAndReturnNull com ctx.InlinePath (makeRangeFrom fsExpr)

        | FSharpExprPatterns.Value var ->
            let r = makeRangeFrom fsExpr

            let ctx =
                List.map (makeType ctx.GenericArgs) appliedGenArgs
                |> addGenArgsToContext ctx var

            if isInline var then
                let r = makeRangeFrom fsExpr

                match ctx.ScopeInlineValues |> List.tryFind (fun (v, _) -> obj.Equals(v, var)) with
                | Some(_, fsExpr) -> return! transformExpr com ctx [] fsExpr
                | None ->
                    return
                        "Cannot resolve locally inlined value: " + var.DisplayName
                        |> addErrorAndReturnNull com ctx.InlinePath r
            elif isScopeInlineValue ctx var then
                let _, value = ctx.ScopeInlineValues |> List.find (fun (v, _) -> obj.Equals(v, var))
                return! transformExpr com ctx [] value
            else
                let v = makeValueFrom com ctx r var

                if
                    isByRefValue var
                    &&
                    // The replacement only needs to happen when var.FullType = byref<fsExpr.Type>
                    fsExpr.Type = var.FullType.GenericArguments.[0]
                    && not (com.Options.Language = Rust)
                then
                    // Getting byref value is compiled as FSharpRef op_Dereference
                    return Replacements.Api.getRefCell com r (List.head v.Type.Generics) v
                else
                    return v

        // This is usually used to fill missing [<Optional>] arguments.
        // Unchecked.defaultof<'T> is resolved in Replacements instead.
        | FSharpExprPatterns.DefaultValue(FableType com ctx typ) ->
            let r = makeRangeFrom fsExpr

            match com.Options.Language with
            // In Dart we don't want the compiler to pass default values other than null to [<Optional>] args
            | Dart -> return Fable.Value(Fable.Null typ, r)
            | _ -> return Replacements.Api.defaultof com ctx r typ

        // `for i in start .. ±1 .. stop do` does not get F#'s fast counted-loop
        // lowering (only `to`/`downto` do), so it would allocate a range sequence +
        // enumerator. Emit a plain `Fable.ForLoop` instead, as `to`/`downto` produce.
        | ForOfConstStepRange(var, startExpr, step, stopExpr, bodyExpr) ->
            let r = makeRangeFrom fsExpr
            let! start = transformExpr com ctx [] startExpr
            let! limit = transformExpr com ctx [] stopExpr
            let ctx, ident = putIdentInScope com ctx var None
            let! body = transformExpr com ctx [] bodyExpr

            match stopExpr with
            | MutableArrayLengthMinusOne _ when step = 1 ->
                return makeForLoopWithBoundLimit (getIdentUniqueName com ctx) r true ident start limit body
            | _ -> return makeForLoop r (step = 1) ident start limit body

        | FSharpExprPatterns.Let((var, value, _), body) ->
            match value with

            | CreateEvent(value, event) as createEvent ->
                let! value = transformExpr com ctx [] value
                let typ = makeType ctx.GenericArgs createEvent.Type

                let value =
                    makeCallFrom com ctx (makeRangeFrom createEvent) typ [] (Some value) [] event

                let ctx, ident = putIdentInScope com ctx var (Some value)
                let! body = transformExpr com ctx [] body
                return Fable.Let(ident, value, body)

            // Because in Dart we compile DefaultValue as null when it's passed to optional arguments,
            // check if it's directly assigned in a binding and use the actual default value in that case
            // (This is necessary to properly initialize the out arg in `TryParse` methods)
            | FSharpExprPatterns.DefaultValue(FableType com ctx typ) ->
                let r = makeRangeFrom fsExpr
                let value = Replacements.Api.defaultof com ctx r typ
                let ctx, ident = putIdentInScope com ctx var (Some value)
                let! body = transformExpr com ctx [] body
                return Fable.Let(ident, value, body)

            // F# compiler generates a tuple when matching against multiple values,
            // we replace with immutable bindings instead which generates better code
            // and increases the chances of the tuple being removed in beta reduction
            | FSharpExprPatterns.NewTuple(tupleType, tupleValues) as tupleExpr when
                var.IsCompilerGenerated
                && (var.CompiledName = "matchValue" || var.CompiledName = "patternInput")
                ->

                let! tupleValues = transformExprList com ctx tupleValues

                let bindings, tupleValues =
                    (([], []), tupleValues)
                    ||> List.fold (fun (bindings, tupleValues) value ->
                        match value with
                        | Fable.IdentExpr id ->
                            if not id.IsMutable then
                                bindings, value :: tupleValues
                            else
                                let i = getIdentUniqueName com ctx id.Name |> makeTypedIdent id.Type

                                (i, value) :: bindings, (Fable.IdentExpr i) :: tupleValues
                        | value ->
                            let i = getIdentUniqueName com ctx "matchValue" |> makeTypedIdent value.Type

                            (i, value) :: bindings, (Fable.IdentExpr i) :: tupleValues
                    )

                let value =
                    Fable.NewTuple(List.rev tupleValues, tupleType.IsStructTupleType)
                    |> makeValue (makeRangeFrom tupleExpr)

                let ctx, ident = putIdentInScope com ctx var (Some value)
                let! body = transformExpr com ctx [] body
                let expr = Fable.Let(ident, value, body)

                return (expr, bindings) ||> List.fold (fun e (i, v) -> Fable.Let(i, v, e))

            | FSharpExprPatterns.AddressOf inner when
                isCompilerGeneratedByRefLocal var
                && var.CompiledName = "spreadSrc"
                && com.Options.Language <> Rust
                && isMutablePlace inner
                ->
                let ctx = { ctx with ScopeInlineValues = (var, inner) :: ctx.ScopeInlineValues }

                return! transformExpr com ctx [] body

            | FSharpExprPatterns.AddressOf inner when
                var.IsCompilerGenerated
                && (var.CompiledName = "inputRecord" || var.CompiledName = "spreadSrc")
                && com.Options.Language <> Rust
                ->
                let! value = transformExpr com ctx [] inner
                let ctx, ident = putIdentInScope com ctx var (Some value)
                let ident = { ident with Type = value.Type }
                let! body = transformExpr com ctx [] body
                return Fable.Let(ident, value, body)

            | _ when isInline var ->
                let ctx = { ctx with ScopeInlineValues = (var, value) :: ctx.ScopeInlineValues }

                return! transformExpr com ctx [] body

            | _ ->
                let ctx, value =
                    match value with
                    | FSharpExprPatterns.TypeLambda(genArgs, lambda) ->
                        let ctx = resolveTypeLambdaGenArgs ctx genArgs lambda
                        ctx, lambda
                    | _ -> ctx, value

                let! value = transformExpr com ctx [] value
                let ctx, ident = putIdentInScope com ctx var (Some value)
                let! body = transformExpr com ctx [] body

                match value with
                | Fable.Import(info, t, r) when not info.IsCompilerGenerated ->
                    return Fable.Let(ident, Fable.Import(resolveImportMemberBinding ident info, t, r), body)
                // Unwrap lambdas for user-generated imports, as in: `let add (x:int) (y:int): int = importMember "./util.js"`
                | AST.NestedLambda(args, Fable.Import(info, _, r), _) when not info.IsCompilerGenerated ->
                    let t = value.Type
                    let info = resolveImportMemberBinding ident info

                    return
                        Fable.Let(
                            ident,
                            Fable.Extended(Fable.Curry(Fable.Import(info, t, r), List.length args), r),
                            body
                        )
                | _ -> return Fable.Let(ident, value, body)

        | FSharpExprPatterns.LetRec(recBindings, body) ->
            // First get a context containing all idents and use it compile the values
            let ctx, idents =
                (recBindings, (ctx, []))
                ||> List.foldBack (fun (ident, _, _) (ctx, idents) ->
                    let ctx, ident = putIdentInScope com ctx ident None
                    ctx, ident :: idents
                )

            let _, bindingExprs, _ = List.unzip3 recBindings
            let! exprs = transformExprList com ctx bindingExprs
            let bindings = List.zip idents exprs
            let! body = transformExpr com ctx [] body

            match bindings with
            // If there's only one binding compile as Let to play better with optimizations
            | [ ident, value ] -> return Fable.Let(ident, value, body)
            | bindings -> return Fable.LetRec(bindings, body)

        // `argTypes2` is always empty
        | FSharpExprPatterns.TraitCall(sourceTypes, traitName, flags, argTypes, _argTypes2, argExprs) ->
            let r = makeRangeFrom fsExpr
            let typ = makeType ctx.GenericArgs fsExpr.Type
            let! argExprs = transformExprList com ctx argExprs
            let argTypes = List.map (makeType ctx.GenericArgs) argTypes

            match ctx.PrecompilingInlineFunction with
            | Some _ ->
                let sourceTypes = List.map (makeType ctx.GenericArgs) sourceTypes

                let e =
                    Fable.UnresolvedTraitCall(sourceTypes, traitName, flags.IsInstance, argTypes, argExprs)

                return Fable.Unresolved(e, typ, r)
            | None ->
                let sourceTypes = List.map (makeType ctx.GenericArgs) sourceTypes

                match tryFindWitnessWithSourceTypes ctx sourceTypes argTypes flags.IsInstance traitName with
                | None ->
                    return transformTraitCall com ctx r typ sourceTypes traitName flags.IsInstance argTypes argExprs
                | Some w ->
                    let callInfo = makeCallInfo None argExprs argTypes
                    return makeCall r typ callInfo w.Expr

        | StringConcatCall pieces when not ctx.CapturingQuotation ->
            let parts, holes =
                (([ "" ], []), pieces)
                ||> List.fold (fun (parts, holes) piece ->
                    match piece with
                    | FSharpExprPatterns.Const(value, _) ->
                        let text =
                            match value with
                            | :? string as text -> text
                            | _ -> ""

                        (List.head parts + text) :: List.tail parts, holes
                    | StringOperatorCall hole when piece.Range = fsExpr.Range -> "" :: parts, hole :: holes
                    | hole -> "" :: parts, hole :: holes
                )

            let! values = transformExprList com ctx (List.rev holes)
            let r = makeRangeFrom fsExpr

            match values with
            | [] -> return Fable.Value(Fable.StringConstant(List.head parts), r)
            | values -> return Fable.Value(Fable.StringTemplate(None, List.rev parts, values), r)

        | StringOperatorCall hole when not ctx.CapturingQuotation ->
            let! value = transformExpr com ctx [] hole
            return Fable.Value(Fable.StringTemplate(None, [ ""; "" ], [ value ]), makeRangeFrom fsExpr)

        | FSharpExprPatterns.CallWithWitnesses(callee, memb, ownerGenArgs, membGenArgs, witnesses, args) ->
            let typ = makeType ctx.GenericArgs fsExpr.Type
            let callGenArgs = ownerGenArgs @ membGenArgs |> List.map (makeType ctx.GenericArgs)
            let! args = transformExprList com ctx args

            // Sometimes args may include local generics (e.g. an identifier referencing a local generic function)
            // so we try to match extract them by comparing the arg types with the expected types (from the member signature)
            let args =
                let expectedArgTypes =
                    let ctx = addGenArgsToContext ctx memb callGenArgs

                    Seq.concat memb.CurriedParameterGroups
                    |> Seq.map (fun x -> makeType ctx.GenericArgs x.Type)
                    |> Seq.toList

                if List.sameLength args expectedArgTypes then
                    List.zip args expectedArgTypes
                    |> List.map (fun (argExpr, expectedArgType) ->
                        extractGenericArgs argExpr expectedArgType |> replaceGenericArgs argExpr
                    )
                else
                    args

            // Fix the mistyped fallback FCS generates for filtered try/with handlers in seq expressions
            let args = fixEnumerateTryWithHandler memb args

            match callee, memb with
            | Some(CreateEvent(callee, event) as createEvent), _ ->
                let! callee = transformExpr com ctx [] callee
                let eventType = makeType ctx.GenericArgs createEvent.Type

                let callee =
                    makeCallFrom com ctx (makeRangeFrom createEvent) eventType [] (Some callee) [] event

                return makeCallFrom com ctx (makeRangeFrom fsExpr) typ callGenArgs (Some callee) args memb

            | Some unionExpr, UnionCaseTesterFor unionCase ->
                return! transformUnionCaseTest com ctx (makeRangeFrom fsExpr) unionExpr unionExpr.Type unionCase

            | callee, _ ->
                let r = makeRangeFrom fsExpr
                let! callee = transformExprOpt com ctx callee

                let! ctx =
                    trampoline {
                        match witnesses with
                        | [] -> return ctx
                        | witnesses ->
                            // Build a map from entity full name -> generic param name.
                            // Each membGenArg corresponds to a GenericParameter at the same index.
                            // When a concrete type (e.g. TestTypeA) satisfies a constraint for 'a,
                            // membGenArgs contains TestTypeA's FSharpType at the position of 'a in
                            // memb.GenericParameters. This lets us look up the param name from the
                            // declaring entity of the called member inside the witness body,
                            // without relying on witness ordering.
                            let entityFullNameToParamName =
                                (Map.empty, Seq.zip memb.GenericParameters membGenArgs)
                                ||> Seq.fold (fun map (gp, fsType) ->
                                    if fsType.HasTypeDefinition then
                                        // Protect against primitive types (e.g. int) throwing when accessing FullName
                                        match fsType.TypeDefinition.TryFullName with
                                        | Some fullName -> Map.add fullName gp.Name map
                                        | None -> map
                                    else
                                        map
                                )

                            let witnesses =
                                witnesses
                                |> List.choose (fun w ->
                                    match w with
                                    // WitnessArg entries are pass-throughs from an outer scope;
                                    // skip them so they are inherited from ctx.Witnesses as-is.
                                    // | FSharpExprPatterns.WitnessArg _idx -> None
                                    | NestedLambda(args, body) ->
                                        match body with
                                        | FSharpExprPatterns.Call(callee, calledMemb, _, _, _args) ->
                                            let genParamName =
                                                calledMemb.DeclaringEntity
                                                |> Option.bind (fun ent ->
                                                    Map.tryFind ent.FullName entityFullNameToParamName
                                                )

                                            Some(
                                                calledMemb.CompiledName,
                                                Option.isSome callee,
                                                args,
                                                body,
                                                genParamName
                                            )
                                        | FSharpExprPatterns.AnonRecordGet(_, calleeType, fieldIndex) ->
                                            let fieldName =
                                                calleeType.AnonRecordTypeDetails.SortedFieldNames[fieldIndex]

                                            Some("get_" + fieldName, true, args, body, None)
                                        | FSharpExprPatterns.FSharpFieldGet(_, _, field) ->
                                            Some("get_" + field.Name, true, args, body, None)
                                        | _ -> None
                                    | _ -> None
                                )

                            // Seems witness act like a stack (that's why we reverse them)
                            // so a witness may need other witnesses to be resolved
                            return!
                                (ctx, List.rev witnesses)
                                ||> trampolineListFold (fun ctx (traitName, isInstance, args, body, genParamName) ->
                                    trampoline {
                                        let ctx, args = makeFunctionArgs com ctx args

                                        let! body = transformExpr com ctx [] body

                                        let w: Fable.Witness =
                                            {
                                                TraitName = traitName
                                                IsInstance = isInstance
                                                FileName = com.CurrentFile
                                                Expr = Fable.Delegate(args, body, None, Fable.Tags.empty)
                                                GenericParamName = genParamName
                                            }

                                        return { ctx with Witnesses = w :: ctx.Witnesses }
                                    }
                                )
                    }

                return makeCallFrom com ctx r typ callGenArgs callee args memb

        // TODO: We may need to resolve local generics in args as we do in CallWithWitnesses
        | FSharpExprPatterns.Application(applied, genArgs, args) ->
            match applied, args with
            // Why do application without arguments happen? So far I've seen it
            // to access None or struct values (like the Result type)
            | _, [] -> return! transformExpr com ctx genArgs applied

            // When using Fable dynamic operator, we must untuple arguments
            // Note F# compiler wraps the value in a closure if it detects it's a lambda
            | FSharpExprPatterns.Let((_, FSharpExprPatterns.Call(None, m, _, _, [ e1; e2 ]), _), _), args when
                m.FullName = "Fable.Core.JsInterop.(?)"
                || m.FullName = "Fable.Core.PyInterop.(?)"
                ->
                let! e1 = transformExpr com ctx genArgs e1
                let! e2 = transformExpr com ctx [] e2
                let e = Fable.Get(e1, Fable.ExprGet e2, Fable.Any, e1.Range)
                let! args = transformExprList com ctx args
                let args = destructureTupleArgs args
                let typ = makeType ctx.GenericArgs fsExpr.Type
                let r = makeRangeFrom fsExpr
                // Convert this to emit so auto-uncurrying is applied
                return emitExpr r typ (e :: args) "$0($1...)"

            // Some instance members such as Option.get_IsSome are compiled as static members, and the F# compiler
            // wraps calls with an application. But in Fable they will be replaced so the application is not needed
            | FSharpExprPatterns.Call(Some _, memb, _, [], []) as call, [ FSharpExprPatterns.Const(null, _) ] when
                memb.IsInstanceMember && not memb.IsInstanceMemberInCompiledCode
                ->
                return! transformExpr com ctx [] call

            | applied, args ->
                let! applied = transformExpr com ctx genArgs applied
                let! args = transformExprList com ctx args
                let typ = makeType ctx.GenericArgs fsExpr.Type

                return Fable.CurriedApply(applied, args, typ, makeRangeFrom fsExpr)

        | FSharpExprPatterns.IfThenElse(guardExpr, thenExpr, elseExpr) ->
            let! guardExpr = transformExpr com ctx [] guardExpr

            match guardExpr with
            // Skip translating the unreachable branch (e.g. Compiler.isXxx), so target-specific
            // calls there can't fail. Not for quotations: they must keep the literal structure.
            | Fable.Value(Fable.BoolConstant value, _) when not ctx.CapturingQuotation ->
                return!
                    transformExpr
                        com
                        ctx
                        []
                        (if value then
                             thenExpr
                         else
                             elseExpr)
            | _ ->
                let! thenExpr = transformExpr com ctx [] thenExpr
                let! fableElseExpr = transformExpr com ctx [] elseExpr

                let altElseExpr =
                    match elseExpr with
                    | RaisingMatchFailureExpr _infoWhereErrorOccurs ->
                        let errorMessage = "Match failure"
                        let rangeOfElseExpr = makeRangeFrom elseExpr

                        let errorExpr =
                            Fable.Value(Fable.StringConstant errorMessage, None)
                            |> Replacements.Api.error com

                        makeThrow rangeOfElseExpr Fable.Any errorExpr
                    | _ -> fableElseExpr

                return Fable.IfThenElse(guardExpr, thenExpr, altElseExpr, makeRangeFrom fsExpr)

        | FSharpExprPatterns.TryFinally(body, finalBody, _, _) ->
            let r = makeRangeFrom fsExpr

            match body with
            | FSharpExprPatterns.TryWith(body, _, _, catchVar, catchBody, _, _) ->
                return makeTryCatch com ctx r body (Some(catchVar, catchBody)) (Some finalBody)
            | _ -> return makeTryCatch com ctx r body None (Some finalBody)

        | FSharpExprPatterns.TryWith(body, _, _, catchVar, catchBody, _, _) ->
            return makeTryCatch com ctx (makeRangeFrom fsExpr) body (Some(catchVar, catchBody)) None

        | FSharpExprPatterns.NewDelegate(delegateType, fsExpr) -> return! transformDelegate com ctx delegateType fsExpr

        | FSharpExprPatterns.Lambda(arg, body) ->
            let ctx, args = makeFunctionArgs com ctx [ arg ]

            match args with
            | [ arg ] ->
                let! body = transformExpr com ctx [] body
                let body = flattenLambdaBodyWithTupleArgs arg body
                return Fable.Lambda(arg, body, None)
            | _ -> return failwith "makeFunctionArgs returns args with different length"

        // Getters and Setters
        | FSharpExprPatterns.AnonRecordGet(callee, calleeType, fieldIndex) ->
            let r = makeRangeFrom fsExpr

            let callee =
                match callee with
                | IgnoreAddressOf inner when com.Options.Language <> Rust -> inner
                | _ -> callee

            let! transformedCallee = transformAddressedValue com ctx callee
            let callee = derefByRefCallee com ctx r callee calleeType transformedCallee

            let fieldName = calleeType.AnonRecordTypeDetails.SortedFieldNames[fieldIndex]

            let typ = makeType ctx.GenericArgs fsExpr.Type
            // Don't use generics from the inlined context for the field type as this is used for uncurrying
            let fieldType = makeType Map.empty fsExpr.Type

            return Fable.Get(callee, Fable.FieldInfo.Create(fieldName, fieldType = fieldType), typ, r)

        | FSharpExprPatterns.FSharpFieldGet(callee, calleeType, field) ->
            let r = makeRangeFrom fsExpr

            let callee =
                match callee with
                | Some(IgnoreAddressOf inner) when com.Options.Language <> Rust -> Some inner
                | callee -> callee

            let! transformedCallee = transformCallee com ctx callee calleeType

            let callee =
                match callee with
                | Some callee -> derefByRefCallee com ctx r callee calleeType transformedCallee
                | None -> transformedCallee

            // let typ = makeType ctx.GenericArgs fsExpr.Type // Doesn't always work
            let typ = resolveFieldType ctx calleeType field.FieldType

            let kind =
                Fable.FieldInfo.Create(
                    FsField.FSharpFieldName field,
                    fieldType = makeType Map.empty field.FieldType,
                    isMutable = field.IsMutable
                )

            return Fable.Get(callee, kind, typ, r)

        | FSharpExprPatterns.TupleGet(tupleType, tupleElemIndex, IgnoreAddressOf tupleExpr) ->
            // F# compiler generates a tuple when matching against multiple values,
            // if the TupleGet accesses an immutable ident in scope we use the ident directly
            // to increase the chances of the tuple being removed in beta reduction
            let tupleElemValue =
                match tupleExpr with
                | FSharpExprPatterns.Value tupleIdent when
                    tupleIdent.IsCompilerGenerated
                    && (tupleIdent.CompiledName = "matchValue"
                        || tupleIdent.CompiledName = "patternInput")
                    ->
                    tryGetValueFromScope ctx tupleIdent
                    |> Option.bind (
                        function
                        | Fable.Value(Fable.NewTuple(values, _), _) -> List.tryItem tupleElemIndex values
                        | _ -> None
                    )
                | _ -> None

            match tupleElemValue with
            | Some(Fable.IdentExpr id as e) when not id.IsMutable -> return e
            | _ ->
                let! tupleExpr = transformAddressedValue com ctx tupleExpr
                //            let typ = makeType ctx.GenericArgs fsExpr.Type // Doesn't always work
                let typ =
                    Seq.item tupleElemIndex tupleType.GenericArguments |> makeType ctx.GenericArgs

                return Fable.Get(tupleExpr, Fable.TupleIndex tupleElemIndex, typ, makeRangeFrom fsExpr)

        | FSharpExprPatterns.UnionCaseGet(IgnoreAddressOf unionExpr, unionType, unionCase, field) ->
            let r = makeRangeFrom fsExpr
            // let fieldType = makeType ctx.GenericArgs fsExpr.Type // Doesn't always work
            let fieldType = resolveFieldType ctx unionType field.FieldType
            let! unionExpr = transformAddressedValue com ctx unionExpr

            match getUnionPattern unionType unionCase with
            | ErasedUnionCase ->
                let index = unionCase.Fields |> Seq.findIndex (fun x -> x.Name = field.Name)

                return Fable.Get(unionExpr, Fable.TupleIndex(index), fieldType, r)
            | ErasedUnion _ ->
                if unionCase.Fields.Count = 1 then
                    if unionExpr.Type = fieldType then
                        return unionExpr
                    else
                        return Fable.TypeCast(unionExpr, fieldType)
                else
                    let index = unionCase.Fields |> Seq.findIndex (fun x -> x.Name = field.Name)

                    return Fable.Get(unionExpr, Fable.TupleIndex index, fieldType, r)
            | TypeScriptTaggedUnion _ ->
                match tryInlinedTaggedUnionCase com unionCase with
                | Some _ -> return Fable.TypeCast(unionExpr, fieldType)
                | None ->
                    let kind =
                        Fable.FieldInfo.Create(
                            FsField.FSharpFieldName field,
                            fieldType = makeType Map.empty field.FieldType
                        )

                    return Fable.Get(unionExpr, kind, fieldType, r)
            | StringEnum _ ->
                return
                    "StringEnum types cannot have fields"
                    |> addErrorAndReturnNull com ctx.InlinePath r
            | OptionUnion(t, _) -> return Fable.Get(unionExpr, Fable.OptionValue, makeType ctx.GenericArgs t, r)
            | ListUnion t ->
                let t = makeType ctx.GenericArgs t

                let kind, t =
                    if field.Name = "Head" then
                        Fable.ListHead, t
                    else
                        Fable.ListTail, Fable.List t

                return Fable.Get(unionExpr, kind, t, r)
            | DiscriminatedUnion(tdef, genArgs) ->
                let caseIndex = unionCaseTag com tdef unionCase

                let fieldIndex = unionCase.Fields |> Seq.findIndex (fun fi -> fi.Name = field.Name)

                let kind =
                    Fable.UnionFieldInfo.Create(
                        entity = FsEnt.Ref tdef,
                        genArgs = makeTypeGenArgs ctx.GenericArgs genArgs,
                        caseIndex = caseIndex,
                        fieldIndex = fieldIndex
                    )

                return Fable.Get(unionExpr, kind, fieldType, r)

        | FSharpExprPatterns.FSharpFieldSet(callee, calleeType, field, value) ->
            let r = makeRangeFrom fsExpr
            let t = makeType Map.empty field.FieldType
            let! callee = transformCallee com ctx callee calleeType
            let! value = transformExpr com ctx [] value

            return Fable.Set(callee, Fable.FieldSet(FsField.FSharpFieldName field), t, value, r)

        | FSharpExprPatterns.UnionCaseTag(IgnoreAddressOf unionExpr, unionType) ->
            // TODO: This is an inconsistency. For new unions and union tests we calculate
            // the tag in this step but here we delay the calculation until Fable2Babel
            do
                tryDefinition unionType
                |> Option.iter (fun (tdef, _) -> com.AddWatchDependency(FsEnt.SourcePath tdef))

            let! unionExpr = transformExpr com ctx [] unionExpr

            return Fable.Get(unionExpr, Fable.UnionTag, Fable.Any, makeRangeFrom fsExpr)

        | FSharpExprPatterns.UnionCaseSet(_unionExpr, _type, _case, _caseField, _valueExpr) ->
            return
                "Unexpected UnionCaseSet"
                |> addErrorAndReturnNull com ctx.InlinePath (makeRangeFrom fsExpr)

        | FSharpExprPatterns.ValueSet(valToSet, valueExpr) ->
            let r = makeRangeFrom fsExpr
            let! valueExpr = transformExpr com ctx [] valueExpr

            match valToSet.DeclaringEntity with
            | Some ent when ent.IsFSharpModule && com.Options.Language = Rust ->
                // For Rust mutable module values are compiled as functions returning refcells
                let typ = makeType ctx.GenericArgs valToSet.FullType

                let memberRef =
                    Fable.GeneratedMember.Function(valToSet.CompiledName, [], typ, entRef = FsEnt.Ref(ent))

                let callInfo = Fable.CallInfo.Create(memberRef = memberRef)
                let valToSet = makeValueFrom com ctx r valToSet
                let callExpr = makeCall r valToSet.Type callInfo valToSet

                return Fable.Set(callExpr, Fable.ValueSet, valueExpr.Type, valueExpr, r)
            | Some ent when ent.IsFSharpModule && isModuleValueCompiledAsFunction com valToSet ->
                // Mutable and public module values are compiled as functions, because
                // values imported from ES2015 modules cannot be modified (see #986)
                let valToSet = makeValueFrom com ctx r valToSet
                let args = [ valueExpr ]

                let info = makeCallInfo None args [ valToSet.Type; Fable.Boolean ]

                return makeCall r Fable.Unit info valToSet
            | _ ->
                let valToSet = makeValueFrom com ctx r valToSet
                // It can happen that we're assigning to a value of unit type
                // and Fable replaces it with unit constant, see #2548
                return
                    match valToSet.Type with
                    | Fable.Unit -> valueExpr
                    | _ -> Fable.Set(valToSet, Fable.ValueSet, valueExpr.Type, valueExpr, r)

        | FSharpExprPatterns.NewArray(FableType com ctx elTyp, argExprs) ->
            let! argExprs = transformExprList com ctx argExprs
            return makeArray elTyp argExprs

        | FSharpExprPatterns.NewTuple(tupleType, argExprs) ->
            let! argExprs = transformExprList com ctx argExprs

            return
                Fable.NewTuple(argExprs, tupleType.IsStructTupleType)
                |> makeValue (makeRangeFrom fsExpr)

        | FSharpExprPatterns.ObjectExpr(objType, baseCall, overrides, otherOverrides) ->
            match ctx.EnclosingMember with
            | Some m when m.IsImplicitConstructor ->
                let thisArg = getIdentUniqueName com ctx "_this" |> makeIdent
                let thisValue = Fable.Value(Fable.ThisValue Fable.Any, None)
                let ctx = { ctx with BoundConstructorThis = Some thisArg }

                let! objExpr = transformObjExpr com ctx objType baseCall overrides otherOverrides

                return Fable.Let(thisArg, thisValue, objExpr)
            | _ -> return! transformObjExpr com ctx objType baseCall overrides otherOverrides

        | FSharpExprPatterns.NewObject(memb, genArgs, args) ->
            let! args = transformExprList com ctx args
            let genArgs = List.map (makeType ctx.GenericArgs) genArgs
            let typ = makeType ctx.GenericArgs fsExpr.Type

            return makeCallFrom com ctx (makeRangeFrom fsExpr) typ genArgs None args memb

        | FSharpExprPatterns.Sequential(ConstructorCall(baseCons, _, _) as first,
                                        FSharpExprPatterns.NewRecord(fsType, ownArgs)) when
            ctx.CaptureBaseConsCall.IsNone
            && supportsCompilerGeneratedBaseCall com
            && fsType.HasTypeDefinition
            && (
                match baseCons.DeclaringEntity, tryGetBaseEntity fsType.TypeDefinition with
                | Some callee, Some(baseEnt, _) -> callee = baseEnt
                | _ -> false
            )
            && (tryGetCompilerGeneratedBases fsType.TypeDefinition
                |> Option.exists (List.isEmpty >> not))
            ->
            let r = makeRangeFrom fsExpr
            let! baseValue = transformExpr com ctx [] first
            let! ownArgs = transformExprList com ctx ownArgs
            let ownArgs = withDefaultValueFields com ctx fsType ownArgs

            let baseIdent = getIdentUniqueName com ctx "base" |> makeTypedIdent baseValue.Type

            let inheritedArgs =
                getInheritedValFields fsType.TypeDefinition ctx.GenericArgs
                |> List.map (fun (field, typ) -> getFieldWith None typ (Fable.IdentExpr baseIdent) field.Name)

            let genArgs = makeTypeGenArgs ctx.GenericArgs (getGenericArguments fsType)
            let entRef = FsEnt.Ref fsType.TypeDefinition
            entRef.SourcePath |> Option.iter com.AddSignatureDependency

            let newRecord =
                Fable.NewRecord(inheritedArgs @ ownArgs, entRef, genArgs) |> makeValue r

            return Fable.Let(baseIdent, baseValue, newRecord)

        | ExplicitConstructorThen com ctx (created, rest) when ctx.BoundConstructorThis.IsNone ->
            let! created = transformExpr com ctx [] created
            let thisIdent = getIdentUniqueName com ctx "this" |> makeTypedIdent created.Type

            let! rest =
                transformExprList com { ctx with BoundConstructorThis = Some thisIdent } rest

            return Fable.Let(thisIdent, created, Fable.Sequential(rest @ [ Fable.IdentExpr thisIdent ]))

        | FSharpExprPatterns.Sequential(first, second) ->
            let exprs =
                match ctx.CaptureBaseConsCall with
                | Some(baseEnt, captureBaseCall) ->
                    match first with
                    | ConstructorCall(call, genArgs, args)
                    // This pattern occurs in constructors that define a this value: `type C() as this`
                    // We're discarding the bound `this` value, it "shouldn't" be used in the base constructor arguments
                    | FSharpExprPatterns.Let(_, (ConstructorCall(call, genArgs, args))) ->
                        match call.DeclaringEntity with
                        | Some ent when ent = baseEnt ->
                            let r = makeRangeFrom first

                            transformBaseConsCall com ctx r baseEnt call genArgs args |> captureBaseCall

                            [ second ]
                        | _ -> [ first; second ]
                    | _ -> [ first; second ]
                | _ -> [ first; second ]

            let! exprs = transformExprList com ctx exprs
            return Fable.Sequential exprs

        | FSharpExprPatterns.NewRecord(fsType, argExprs) ->
            let r = makeRangeFrom fsExpr
            let! argExprs = transformExprList com ctx argExprs

            let argExprs =
                withDefaultValueFields com ctx fsType argExprs
                |> withOmittedFieldDefaults com ctx fsType

            let genArgs = makeTypeGenArgs ctx.GenericArgs (getGenericArguments fsType)
            let entRef = FsEnt.Ref fsType.TypeDefinition
            // Record fields are passed by position, so a field reordering in the declaring file changes this call
            entRef.SourcePath |> Option.iter com.AddSignatureDependency

            return Fable.NewRecord(argExprs, entRef, genArgs) |> makeValue r

        | FSharpExprPatterns.NewAnonRecord(fsType, argExprs) ->
            let r = makeRangeFrom fsExpr
            let! argExprs = transformExprList com ctx argExprs
            let fieldNames = fsType.AnonRecordTypeDetails.SortedFieldNames

            let genArgs = makeTypeGenArgs ctx.GenericArgs (getGenericArguments fsType)

            let isStruct =
                match fsType.BaseType with
                | Some typ -> (getFsTypeFullName typ) = Types.valueType
                | None -> false

            return Fable.NewAnonymousRecord(argExprs, fieldNames, genArgs, isStruct) |> makeValue r

        | FSharpExprPatterns.NewUnionCase(fsType, unionCase, argExprs) ->
            let! argExprs = transformExprList com ctx argExprs

            return argExprs |> transformNewUnion com ctx (makeRangeFrom fsExpr) fsType unionCase

        | FSharpExprPatterns.TypeTest(FableType com ctx typ, expr) ->
            let! expr = transformExpr com ctx [] expr
            return Fable.Test(expr, Fable.TypeTest typ, makeRangeFrom fsExpr)

        | FSharpExprPatterns.UnionCaseTest(IgnoreAddressOf unionExpr, fsType, unionCase) ->
            return! transformUnionCaseTest com ctx (makeRangeFrom fsExpr) unionExpr fsType unionCase

        // Pattern Matching
        | FSharpExprPatterns.DecisionTree(IgnoreAddressOf decisionExpr, decisionTargets) ->
            let! fableDecisionExpr = transformExpr com ctx [] decisionExpr

            let! fableDecisionTargets = transformDecisionTargets com ctx [] decisionTargets

            // rewrite last decision target if it throws MatchFailureException
            let compiledFableTargets =
                match snd (List.last decisionTargets) with
                | RaisingMatchFailureExpr _infoWhereErrorOccurs ->
                    match decisionExpr with
                    | FSharpExprPatterns.IfThenElse(FSharpExprPatterns.UnionCaseTest(_unionValue,
                                                                                     unionType,
                                                                                     _unionCaseInfo),
                                                    _,
                                                    _) ->
                        let rangeOfLastDecisionTarget = makeRangeFrom (snd (List.last decisionTargets))

                        let errorMessage = "Match failure: " + unionType.TypeDefinition.FullName

                        let errorExpr =
                            Fable.Value(Fable.StringConstant errorMessage, None)
                            |> Replacements.Api.error com
                        // Creates a "throw Error({errorMessage})" expression
                        let throwExpr = makeThrow rangeOfLastDecisionTarget Fable.Any errorExpr

                        fableDecisionTargets |> List.replaceLast (fun _lastExpr -> [], throwExpr)

                    | _ ->
                        // TODO: rewrite other `MatchFailureException` to `failwith "The match cases were incomplete"`
                        fableDecisionTargets

                | _ -> fableDecisionTargets

            return Fable.DecisionTree(fableDecisionExpr, compiledFableTargets)

        | FSharpExprPatterns.DecisionTreeSuccess(targetIndex, boundValues) ->
            let! boundValues = transformExprList com ctx boundValues
            let typ = makeType ctx.GenericArgs fsExpr.Type
            return Fable.DecisionTreeSuccess(targetIndex, boundValues, typ)

        | FSharpExprPatterns.ILFieldGet(None, ownerTyp, fieldName) ->
            let ownerTyp = makeType ctx.GenericArgs ownerTyp
            let typ = makeType ctx.GenericArgs fsExpr.Type

            match Replacements.Api.tryField com typ ownerTyp fieldName with
            | Some expr -> return expr
            | None ->
                return
                    $"Cannot compile ILFieldGet(%A{ownerTyp}, %s{fieldName})"
                    |> addErrorAndReturnNull com ctx.InlinePath (makeRangeFrom fsExpr)

        | FSharpExprPatterns.Quote quotedExpr ->
            // Capturing mode: member calls keep their .NET metadata instead of being replaced/emitted/inlined.
            let! body = transformExpr com { ctx with CapturingQuotation = true } [] quotedExpr
            let exprType = fsExpr.Type
            let isTyped = exprType.GenericArguments.Count > 0
            return Fable.Quote(body, isTyped, makeRangeFrom fsExpr)

        | FSharpExprPatterns.AddressOf expr ->
            let r = makeRangeFrom fsExpr

            match expr with
            // This matches passing variables by reference
            | FSharpExprPatterns.Call(None, memb, _, _, _)
            | FSharpExprPatterns.Value memb ->
                let value = makeValueFrom com ctx r memb

                if memb.IsMutable || isByRefValue memb then
                    match memb.DeclaringEntity with
                    // TODO: check if it works for mutable module let bindings
                    | Some ent when ent.IsFSharpModule && isNotPrivate memb ->
                        return Replacements.Api.makeRefFromMutableFunc com ctx r value.Type value
                    | _ -> return Replacements.Api.makeRefFromMutableValue com ctx r value.Type value
                else if com.Options.Language = Rust then
                    return Replacements.Api.makeRefFromMutableValue com ctx r value.Type value
                else
                    return value // Replacements.Api.makeRefCellFromValue com r value
            // This matches passing fields by reference
            | FSharpExprPatterns.FSharpFieldGet(callee, calleeType, field) ->
                let r = makeRangeFrom fsExpr
                let! callee = transformCallee com ctx callee calleeType
                let typ = makeType ctx.GenericArgs expr.Type
                let key = FsField.FSharpFieldName field

                return Replacements.Api.makeRefFromMutableField com ctx r typ callee key
            | _ ->
                // ignore AddressOf, pass by value
                return! transformExpr com ctx [] expr

        | FSharpExprPatterns.AddressSet expr ->
            let r = makeRangeFrom fsExpr

            match expr with
            | FSharpExprPatterns.Value valToSet, valueExpr when isByRefValue valToSet ->
                // Setting byref value is compiled as FSharpRef op_ColonEquals
                let! value = transformExpr com ctx [] valueExpr
                let valToSet = makeValueFrom com ctx r valToSet
                return Replacements.Api.setRefCell com r valToSet value
            | _ ->
                return
                    "Mutating this argument passed by reference is not supported"
                    |> addErrorAndReturnNull com ctx.InlinePath r

        // | FSharpExprPatterns.ILFieldSet _
        // | FSharpExprPatterns.ILAsm _
        | expr ->
            return
                $"Cannot compile expression %A{expr}"
                |> addErrorAndReturnNull com ctx.InlinePath (makeRangeFrom fsExpr)
    }

let private isIgnoredNonAttachedMember (memb: FSharpMemberOrFunctionOrValue) =
    Option.isSome memb.LiteralValue
    || memb.Attributes
       |> Seq.exists (fun att ->
           match att.AttributeType.TryFullName with
           | Some(Atts.global_ | Naming.StartsWith Atts.import _ | Naming.StartsWith Atts.emit _) -> true
           | _ -> false
       )
    || (
        match memb.DeclaringEntity with
        | Some ent -> isGlobalOrImportedFSharpEntity ent || isPojoDefinedByConsArgsFSharpEntity ent
        | None -> false
    )

let private isUnionCaseTester (memb: FSharpMemberOrFunctionOrValue) =
    // memb.IsUnionCaseTester // TODO: this currently fails, use when fixed
    match memb with
    | UnionCaseTesterFor _ -> true
    | _ -> false

let private isCompilerGenerated (memb: FSharpMemberOrFunctionOrValue) (args: FSharpMemberOrFunctionOrValue list list) =
    memb.IsCompilerGenerated
    && memb.IsInstanceMember
    // memb.IsCompilerGenerated is true for local functions in constructors
    // turned into methods, but we shouldn't ignore them. Example:
    //     type MyClass(x: int) =
    //         let f y = x + y
    //         member _.Add(y) = f y
    && not (
        List.tryHead args
        |> Option.bind List.tryHead
        |> Option.map (fun x -> x.IsConstructorThisValue)
        |> Option.defaultValue false
    )

let private transformPrimaryConstructor
    (com: FableCompiler)
    (ctx: Context)
    (memb: FSharpMemberOrFunctionOrValue)
    args
    (body: FSharpExpr)
    =
    match memb.DeclaringEntity with
    | None ->
        "Unexpected constructor without declaring entity: " + memb.FullName
        |> addError com ctx.InlinePath None

        []
    | Some ent ->
        let mutable baseCall = None

        let captureBaseCall =
            tryGetBaseEntity ent
            |> Option.map (fun (ent, _) -> ent, (fun c -> baseCall <- Some c))

        let bodyCtx, args = bindMemberArgs com ctx args
        let bodyCtx = { bodyCtx with CaptureBaseConsCall = captureBaseCall }
        let body = transformExpr com bodyCtx [] body |> run
        let consName, _ = getMemberDeclarationName com memb

        let cons: Fable.MemberDecl =
            {
                Name = consName
                Args = args
                Body = body
                UsedNames = set ctx.UsedNamesInDeclarationScope
                IsMangled = false
                MemberRef = getFunctionMemberRef memb
                ImplementedSignatureRef = None
                Tags = Fable.Tags.empty
                XmlDoc = tryGetXmlDoc memb.XmlDoc
            }

        com.AddConstructor(ent.FullName, cons, baseCall)
        []

/// When using `importMember`, uses the member display name as selector
let private importExprSelector (memb: FSharpMemberOrFunctionOrValue) selector =
    match selector with
    | Naming.placeholder -> getMemberDisplayName memb
    | _ -> selector

let private transformImport _com r typ name args memberRef selector path =
    [
        Fable.MemberDeclaration
            {
                Name = name
                Args = args
                Body = makeImportUserGenerated r typ selector path
                UsedNames = Set.empty
                IsMangled = true
                MemberRef = memberRef
                ImplementedSignatureRef = None
                Tags = Fable.Tags.empty
                XmlDoc = None
            }
    ]

let private transformImportValue com r typ name (memb: FSharpMemberOrFunctionOrValue) selector path =
    if memb.IsMutable && isNotPrivate memb then // See #1314
        "Imported members cannot be mutable and public, please make it private: " + name
        |> addError com [] None

    let memberRef = Fable.GeneratedMember.Value(name, typ, isMutable = memb.IsMutable)
    transformImport com r typ name [] memberRef selector path

let private transformMemberValue
    (com: IFableCompiler)
    ctx
    name
    (memb: FSharpMemberOrFunctionOrValue)
    (value: FSharpExpr)
    =
    let value = transformExpr com ctx [] value |> run

    match value with
    // Accept import expressions, e.g. let foo = import "foo" "myLib"
    | Fable.Import(info, typ, r) when not info.IsCompilerGenerated ->
        match typ with
        | Fable.LambdaType(_, Fable.LambdaType _) ->
            "Change declaration of member: "
            + name
            + "\n"
            + "Importing functions with multiple arguments as `let add: int->int->int` won't uncurry parameters."
            + "\n"
            + "Use following syntax: `let add (x:int) (y:int): int = import ...`"
            |> addError com ctx.InlinePath None
        | _ -> ()

        let selector = importExprSelector memb info.Selector
        transformImportValue com r typ name memb selector info.Path
    | fableValue ->
        // Mutable public values must be compiled as functions (see #986)
        // because values imported from ES2015 modules cannot be modified
        let fableValue =
            if memb.IsMutable && isNotPrivate memb then
                Replacements.Api.createMutablePublicValue com fableValue
            else
                fableValue

        [
            Fable.MemberDeclaration
                {
                    Name = name
                    Args = [] //Kind = Fable.MemberValue(memb.IsMutable)
                    Body = fableValue
                    IsMangled = true
                    MemberRef = getValueMemberRef memb
                    ImplementedSignatureRef = None
                    UsedNames = set ctx.UsedNamesInDeclarationScope
                    Tags = Fable.Tags.empty
                    XmlDoc = tryGetXmlDoc memb.XmlDoc
                }
        ]

// TODO: This should be moved to Fable2Babel/Fable2Python
let private applyJsPyDecorators
    (com: IFableCompiler)
    (_ctx: Context)
    name
    (memb: FSharpMemberOrFunctionOrValue)
    (args: Fable.Ident list)
    (body: Fable.Expr)
    =
    let methodInfo =
        lazy
            let returnType = makeType Map.empty memb.ReturnParameter.Type

            let parameters =
                memb.CurriedParameterGroups
                |> Seq.collect id
                |> Seq.mapi (fun i p -> defaultArg p.Name $"arg%d{i}", makeType Map.empty p.Type)
                |> Seq.toList

            Replacements.Api.makeMethodInfo com None name parameters returnType

    let newDecorator (ent: FSharpEntity) (args: IList<FSharpType * obj>) =
        let args =
            args
            |> Seq.map (fun (typ, value) ->
                let typ = makeType Map.empty typ
                makeTypeConst None typ value
            )
            |> Seq.toList

        let callInfo = Fable.CallInfo.Create(args = args, isCons = true)
        FsEnt.Ref(ent) |> entityIdent com |> makeCall None Fable.Any callInfo

    let applyDecorator
        (body: Fable.Expr)
        (attr:
            {|
                Entity: FSharpEntity
                Args: IList<FSharpType * obj>
                MethodInfo: bool
            |})
        =
        let extraArgs =
            if attr.MethodInfo then
                [ methodInfo.Value ]
            else
                []

        let callInfo = makeCallInfo None (body :: extraArgs) []
        let newAttr = newDecorator attr.Entity attr.Args

        getExpr None Fable.Any newAttr (makeStrConst "Decorate")
        |> makeCall None body.Type callInfo

    memb.Attributes
    |> Seq.choose (fun att ->
        let attEnt = nonAbbreviatedDefinition att.AttributeType

        match attEnt.BaseType with
        | Some tbase when tbase.HasTypeDefinition ->
            match tbase.TypeDefinition.TryFullName with
            | Some(Atts.jsDecorator | Atts.pyDecorator) ->
                Some
                    {|
                        Entity = attEnt
                        Args = att.ConstructorArguments
                        MethodInfo = false
                    |}
            | Some(Atts.jsReflectedDecorator | Atts.pyReflectedDecorator) ->
                Some
                    {|
                        Entity = attEnt
                        Args = att.ConstructorArguments
                        MethodInfo = true
                    |}
            | _ -> None
        | _ -> None
    )
    |> Seq.rev
    |> Seq.toList
    |> function
        | [] -> None
        | decorators ->
            // This must be compiled as JS `function` (not arrow) so we don't have issues with bound this
            let body = Fable.Delegate(args, body, None, [ "not-arrow" ])
            List.fold applyDecorator body decorators |> Some

let private transformMemberFunction
    (com: IFableCompiler)
    ctx
    (name: string)
    (memb: FSharpMemberOrFunctionOrValue)
    args
    (body: FSharpExpr)
    =
    let bodyCtx, args = bindMemberArgs com ctx args
    let body = transformExpr com bodyCtx [] body |> run

    match body with
    // Accept import expressions, e.g. let foo x y = import "foo" "myLib"
    | Fable.Import(info, _, r) when not info.IsCompilerGenerated ->
        // Use the full function type
        let typ = makeType Map.empty memb.FullType
        let selector = importExprSelector memb info.Selector

        let memberRef =
            // If this is a getter, it means the imported value is an object but Fable will call it as a function, see #2329
            if
                memb.IsPropertyGetterMethod // || (memb.IsFunction && com.Options.Language = Rust)
            then
                Fable.GeneratedMember.Function(name, [], typ)
            else
                Fable.GeneratedMember.Value(name, typ)

        transformImport com r typ name [] memberRef selector info.Path
    | body ->
        // If this is a static constructor, call it immediately
        if memb.CompiledName = ".cctor" then
            [
                Fable.ActionDeclaration
                    {
                        Body =
                            Fable.Delegate(args, body, Some name, Fable.Tags.empty)
                            |> makeCall None Fable.Unit (makeCallInfo None [] [])
                        UsedNames = set ctx.UsedNamesInDeclarationScope
                    }
            ]
        else
            let body, memberRef =
                match com.Options.Language with
                | JavaScript
                | TypeScript
                | Python ->
                    match applyJsPyDecorators com ctx name memb args body with
                    | Some body ->
                        body, Fable.GeneratedMember.Value(name, body.Type, isInstance = memb.IsInstanceMember)
                    | None -> body, getFunctionMemberRef memb
                | _ -> body, getFunctionMemberRef memb

            [
                Fable.MemberDeclaration
                    {
                        Name = name
                        Args = args
                        Body = body
                        UsedNames = set ctx.UsedNamesInDeclarationScope
                        IsMangled = true
                        MemberRef = memberRef
                        ImplementedSignatureRef = None
                        Tags = Fable.Tags.empty
                        XmlDoc = tryGetXmlDoc memb.XmlDoc
                    }
            ]

let private transformMemberFunctionOrValue
    (com: IFableCompiler)
    ctx
    (memb: FSharpMemberOrFunctionOrValue)
    args
    (body: FSharpExpr)
    =
    let name, _ = getMemberDeclarationName com memb
    let attributes = memb.Attributes |> Seq.map (fun x -> FsAtt(x) :> Fable.Attribute)

    match com, attributes with
    | ImportAtt(selector, path) ->
        let selector =
            if selector = Naming.placeholder then
                getMemberDisplayName memb
            else
                selector

        let typ = makeType Map.empty memb.FullType
        transformImportValue com None typ name memb selector path
    | _ ->
        if isModuleValueForDeclarations memb then
            transformMemberValue com ctx name memb body
        else
            transformMemberFunction com ctx name memb args body

let private transformImplementedSignature
    (com: FableCompiler)
    (ctx: Context)
    (implementingEntity: FSharpEntity)
    (signature: FSharpAbstractSignature)
    (memb: FSharpMemberOrFunctionOrValue)
    args
    (body: FSharpExpr)
    =
    let ctx =
        addImplementedSignatureGenericArgs ctx memb.GenericParameters signature.MethodGenericParameters

    let bodyCtx, args = bindMemberArgs com ctx args
    let body = transformExpr com bodyCtx [] body |> run
    let entFullName = implementingEntity.FullName

    let info =
        getImplementedSignatureInfo
            com
            ctx
            (body.Range |> Option.orElse (makeRange memb.DeclarationLocation |> Some))
            com.NonMangledAttachedMemberConflicts
            com.NonMangledAttachedMemberConflictsWithKind
            (Some implementingEntity)
            signature
            memb.IsInstanceMember

    com.AddAttachedMember(
        entFullName,
        isMangled = info.isMangled,
        isInstance = memb.IsInstanceMember,
        memb =
            {
                Name = info.name
                Args = args
                Body = body
                IsMangled = info.isMangled
                MemberRef = getFunctionMemberRef memb
                ImplementedSignatureRef = Some info.memberRef
                UsedNames = set ctx.UsedNamesInDeclarationScope
                Tags = Fable.Tags.empty
                XmlDoc = tryGetXmlDoc memb.XmlDoc
            }
    )

let private transformExplicitlyAttachedMember
    (com: FableCompiler)
    (ctx: Context)
    (declaringEntity: FSharpEntity)
    (memb: FSharpMemberOrFunctionOrValue)
    args
    (body: FSharpExpr)
    =
    let bodyCtx, args = bindMemberArgs com ctx args
    let body = transformExpr com bodyCtx [] body |> run
    let entFullName = declaringEntity.FullName

    let name, isMangled =
        match (com :> Compiler).Options.Language with
        | Rust -> getMemberDeclarationName com memb |> fst, true
        | _ -> FsMemberFunctionOrValue.CompiledName(memb), false

    if
        not isMangled
        && not memb.IsPropertyGetterMethod
        && not memb.IsPropertySetterMethod
        && hasAttrib Atts.allowOverloadOnReturnType memb.Attributes
        && com.NonMangledAttachedMemberConflictsWithKind entFullName name memb.IsInstanceMember
    then
        sameNameMemberError com "class" declaringEntity name "class"
        |> addError com ctx.InlinePath (makeRange memb.DeclarationLocation |> Some)

    com.AddAttachedMember(
        entFullName,
        isMangled = false,
        isInstance = memb.IsInstanceMember,
        memb =
            {
                Name = name
                Body = body
                Args = args
                IsMangled = isMangled
                UsedNames = set ctx.UsedNamesInDeclarationScope
                MemberRef = getFunctionMemberRef memb
                ImplementedSignatureRef = None
                Tags = Fable.Tags.empty
                XmlDoc = tryGetXmlDoc memb.XmlDoc
            }
    )

let private transformMemberDecl
    (com: FableCompiler)
    (ctx: Context)
    (memb: FSharpMemberOrFunctionOrValue)
    (args: FSharpMemberOrFunctionOrValue list list)
    (body: FSharpExpr)
    =
    let ctx =
        { ctx with
            EnclosingMember = Some memb
            UsedNamesInDeclarationScope = HashSet()
        }

    let isErasedPropertySetter (memb: FSharpMemberOrFunctionOrValue) =
        if memb.IsPropertySetterMethod then
            match memb.DeclaringEntity with
            | Some ent ->
                // Remove the "set_" prefix
                let logicalName = memb.LogicalName.Substring(4)

                ent.MembersFunctionsAndValues
                |> Seq.tryFind (fun (m: FSharpMemberOrFunctionOrValue) ->
                    m.LogicalName = logicalName && hasAttrib Atts.erase m.Attributes
                )
                |> Option.isSome
            | _ -> false
        else
            false

    if isIgnoredNonAttachedMember memb then
        if memb.IsMutable && isNotPrivate memb && hasAttrib Atts.global_ memb.Attributes then
            "Global members cannot be mutable and public, please make it private: "
            + memb.DisplayName
            |> addError com [] None

        []
    // for Rust, retain inlined functions that have [<CompiledName("...")>] attribute
    elif
        isInline memb
        && not (
            (com :> Compiler).Options.Language = Rust
            && (hasAttrib Atts.compiledName memb.Attributes)
        )
    then
        []
    elif memb.IsImplicitConstructor then
        transformPrimaryConstructor com ctx memb args body
    // ignore union case testers as they will be inlined
    elif isUnionCaseTester memb then
        []
    // Ignore members generated by the F# compiler (for comparison and equality)
    elif isCompilerGenerated memb args then
        []
    // Ignore members that are decorated with [<Erase>]
    elif
        hasAttrib Atts.erase memb.Attributes || isErasedPropertySetter memb
    // Attributes are not universally propagated so for setter properties we need
    // to check the declaring entity, https://github.com/fable-compiler/Fable/issues/3948
    then
        []
    elif
        memb.IsOverrideOrExplicitInterfaceImplementation
        && (memb.IsInstanceMember || (com :> Compiler).Options.Language <> Beam)
    then
        if not memb.IsCompilerGenerated then
            match memb.DeclaringEntity with
            | Some ent ->
                if isGlobalOrImportedFSharpEntity ent then
                    ()
                elif isErasedOrStringEnumFSharpEntity ent then
                    // Ignore abstract members for classes, see #2295
                    if ent.IsFSharpUnion || ent.IsFSharpRecord then
                        let r = makeRange memb.DeclarationLocation |> Some

                        "Erased unions/records cannot implement abstract members"
                        |> addError com ctx.InlinePath r
                else
                    // Not sure when it's possible that a member implements multiple abstract signatures
                    memb.ImplementedAbstractSignatures
                    |> Seq.tryHead
                    |> Option.iter (fun s -> transformImplementedSignature com ctx ent s memb args body)
            | None -> ()

        []
    else
        match memb.DeclaringEntity with
        | Some ent when (isAttachMembersEntity com ent && memb.CompiledName <> ".cctor") ->
            transformExplicitlyAttachedMember com ctx ent memb args body
            []
        | _ -> transformMemberFunctionOrValue com ctx memb args body

let private addUsedRootName (com: Compiler) name (usedRootNames: Set<string>) =
    if not (com.Options.Language = Rust) && Set.contains name usedRootNames then
        "Cannot have two module members with same name: " + name |> addError com [] None

    Set.add name usedRootNames

// Entities that are not output to other languages
let private isIgnoredLeafEntity (ent: FSharpEntity) =
    ent.IsEnum
    || ent.IsMeasure
    || ent.IsFSharpAbbreviation
    || ent.IsDelegate
    || ent.IsNamespace // Ignore empty namespaces
    || ent.Attributes
       |> hasAttrib "Microsoft.FSharp.Core.MeasureAnnotatedAbbreviationAttribute"

// In case this is a recursive module, do a first pass to get all entity and member names
let rec private getUsedRootNames (com: Compiler) (usedNames: Set<string>) decls =
    (usedNames, decls)
    ||> List.fold (fun usedNames decl ->
        match decl with
        | FSharpImplementationFileDeclaration.Entity(ent, sub) ->
            match sub with
            | [] when isIgnoredLeafEntity ent -> usedNames
            | [] ->
                let entRef = FsEnt.Ref ent
                let ent = com.GetEntity(entRef)

                if isErasedOrStringEnumEntity ent || isGlobalOrImportedEntity ent then
                    usedNames
                // Interfaces won't be output in JS code so prevent potential name conflicts, see #2864
                elif com.Options.Language = JavaScript && ent.IsInterface then
                    usedNames
                else
                    match getEntityDeclarationName com entRef with
                    | s when System.String.IsNullOrEmpty(s) -> usedNames
                    | entName ->
                        let reflectionSuffix =
                            match com.Options.Language with
                            | Python -> Fable.Py.Naming.reflectionSuffix
                            | _ -> Naming.reflectionSuffix

                        addUsedRootName com entName usedNames
                        // Fable will inject an extra declaration for reflection,
                        // so add also the name with the reflection suffix
                        |> addUsedRootName com (entName + reflectionSuffix)
            | sub -> getUsedRootNames com usedNames sub
        | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(memb, _, _) ->
            if
                memb.IsOverrideOrExplicitInterfaceImplementation
                || isInline memb
                || isEmittedOrImportedMember memb
            then
                usedNames
            else
                let memberName, _ = getMemberDeclarationName com memb
                addUsedRootName com memberName usedNames
        | FSharpImplementationFileDeclaration.InitAction _ -> usedNames
    )

let private warnIgnoredCaseTests (com: FableCompiler) ctx (ent: FSharpEntity) =
    let reason =
        if not ent.IsFSharpUnion || hasAttrib Atts.tsTaggedUnion ent.Attributes then
            None
        elif not (hasAttrib Atts.erase ent.Attributes) then
            Some "it is only supported on TypeScriptTaggedUnion and Erase union cases"
        else
            match (com :> Compiler).Options.Language with
            | JavaScript
            | TypeScript -> None
            | _ -> Some "on Erase union cases it only applies when targeting JavaScript or TypeScript"

    match reason with
    | None -> ()
    | Some reason ->
        for uci in ent.UnionCases do
            if (FsUnionCase.CaseTest uci).IsSome then
                WarningCodes.caseTestIgnored uci.Name reason
                |> addWarningWithCode (com :> Compiler) ctx.InlinePath (makeRange uci.DeclarationLocation |> Some)

/// Values built in F# only carry the tag if the interface of an inlined case declares the tag member
let private checkInlinedTaggedUnionCases (com: FableCompiler) ctx (ent: FSharpEntity) =
    let tagName =
        if ent.IsFSharpUnion then
            ent.Attributes
            |> tryFindAttrib Atts.tsTaggedUnion
            |> Option.bind (fun att ->
                match Seq.tryHead att.ConstructorArguments with
                | Some(_, (:? string as name)) -> Some name
                | _ -> None
            )
        else
            None

    match tagName with
    | None -> ()
    | Some tagName ->
        for uci in ent.UnionCases do
            match inlinedTaggedUnionCaseHasTag com tagName uci with
            | Some false ->
                let typeName =
                    uci.Fields[0].FieldType.Format(FSharpDisplayContext.Empty.WithShortTypeNames(true))

                $"Case '%s{uci.Name}' of '%s{ent.DisplayName}' compiles to its '%s{typeName}' value, so the interface must declare a '%s{tagName}' member to carry the tag. Add the member, or name the field to compile the case as an object holding the tag and the field."
                |> addError (com :> Compiler) ctx.InlinePath (makeRange uci.DeclarationLocation |> Some)
            | _ -> ()

let private warnDuplicateCompiledNames (com: FableCompiler) ctx (ent: FSharpEntity) =
    let compiledName (uci: FSharpUnionCase) =
        let stringEnumName rule =
            match transformStringEnum rule uci with
            | Fable.Value(Fable.StringConstant name, _) -> Some name
            | _ -> None

        match getUnionPattern (ent.AsType()) uci with
        | StringEnum(_, rule) -> stringEnumName rule
        | ErasedUnion(_, _, rule) when uci.Fields.Count = 0 -> stringEnumName rule
        | DiscriminatedUnion _ -> FsUnionCase.CompiledName uci |> Option.defaultValue uci.Name |> Some
        // TypeScriptTaggedUnion cases sharing a tag are supported and checked separately
        | _ -> None

    // Beam reports collisions on the Erlang atom itself, see `reportUnionCaseTagCollisions`
    if ent.IsFSharpUnion && (com :> Compiler).Options.Language <> Beam then
        ent.UnionCases
        |> Seq.choose (fun uci -> compiledName uci |> Option.map (fun name -> name, uci))
        |> Seq.groupBy fst
        |> Seq.iter (fun (name, cases) ->
            let _, first = Seq.head cases

            for _, uci in Seq.tail cases do
                WarningCodes.duplicateCompiledName ent.DisplayName uci.Name first.Name name
                |> addWarningWithCode com ctx.InlinePath (makeRange uci.DeclarationLocation |> Some)
        )

let rec private transformDeclarations (com: FableCompiler) ctx fsDecls =
    fsDecls
    |> List.collect (fun fsDecl ->
        match fsDecl with
        | FSharpImplementationFileDeclaration.Entity(fsEnt, sub) ->
            warnIgnoredCaseTests com ctx fsEnt
            checkInlinedTaggedUnionCases com ctx fsEnt
            warnDuplicateCompiledNames com ctx fsEnt

            if not (isGlobalOrImportedFSharpEntity fsEnt) then
                tryGetBaseEntity fsEnt
                |> Option.iter (fun (baseEnt, _) ->
                    checkSelfConstructorBase com ctx (Some(makeRange fsEnt.DeclarationLocation)) baseEnt
                )

            match sub with
            | [] when isIgnoredLeafEntity fsEnt -> []
            | [] ->
                let entRef = FsEnt.Ref fsEnt
                let ent = (com :> Compiler).GetEntity(entRef)

                if
                    (isErasedOrStringEnumEntity ent
                     && (com :> Compiler).Options.Language <> TypeScript
                     && (com :> Compiler).Options.Language <> Python)
                    || isGlobalOrImportedEntity ent
                then
                    []
                else
                    // If the file is empty F# creates a class for the module, but Fable clears the name
                    // because it matches the root module so it becomes invalid JS, see #2350
                    match getEntityDeclarationName com entRef with
                    | s when System.String.IsNullOrEmpty(s) -> []
                    | name ->
                        [
                            Fable.ClassDeclaration
                                {
                                    Name = name
                                    Entity = entRef
                                    Constructor = None
                                    BaseCall = tryMakeCompilerGeneratedBaseCall com fsEnt
                                    AttachedMembers = []
                                    Tags = Fable.Tags.empty
                                    XmlDoc = tryGetXmlDoc fsEnt.XmlDoc
                                }
                        ]
            // This adds modules in the AST for languages that support them (like Rust)
            | sub when
                (fsEnt.IsFSharpModule || fsEnt.IsNamespace)
                && (com :> Compiler).Options.Language = Rust
                ->
                let entRef = FsEnt.Ref fsEnt
                let members = transformDeclarations com ctx sub

                [
                    Fable.ModuleDeclaration
                        {
                            Name = fsEnt.CompiledName
                            Entity = entRef
                            Members = members
                            XmlDoc = tryGetXmlDoc fsEnt.XmlDoc
                        }
                ]
            | sub -> transformDeclarations com ctx sub
        | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(memb, args, body) ->
            transformMemberDecl com ctx memb args body
        | FSharpImplementationFileDeclaration.InitAction fe ->
            let ctx = { ctx with UsedNamesInDeclarationScope = HashSet() }
            let e = transformExpr com ctx [] fe |> run

            [
                Fable.ActionDeclaration
                    {
                        Body = e
                        UsedNames = set ctx.UsedNamesInDeclarationScope
                    }
            ]
    )

let rec getRootFSharpEntities (declarations: FSharpImplementationFileDeclaration list) =
    let rec getRootFSharpEntitiesInner decl =
        seq {
            match decl with
            | FSharpImplementationFileDeclaration.Entity(ent, nested) ->
                yield ent

                if ent.IsNamespace then
                    for d in nested do
                        yield! getRootFSharpEntitiesInner d
            | _ -> ()
        }

    Seq.collect getRootFSharpEntitiesInner declarations

let getRootModule (declarations: FSharpImplementationFileDeclaration list) : string * (FSharpXmlDoc option) =
    let rec getRootModuleInner outerEnt decls =
        match decls, outerEnt with
        | [ FSharpImplementationFileDeclaration.Entity(ent, decls) ], _ when ent.IsFSharpModule || ent.IsNamespace ->
            getRootModuleInner (Some ent) decls
        | CommonNamespace(ent, decls), _ -> getRootModuleInner (Some ent) decls
        | _, Some e -> FsEnt.FullName e, Some e.XmlDoc
        | _, None -> "", None

    getRootModuleInner None declarations

let resolveFieldType (ctx: Context) (entityType: FSharpType) (fieldType: FSharpType) =
    let entityGenArgs =
        match tryDefinition entityType with
        | Some(tdef, _) when tdef.GenericParameters.Count = entityType.GenericArguments.Count ->
            Seq.zip tdef.GenericParameters entityType.GenericArguments
            |> Seq.map (fun (p, a) -> genParamName p, makeType Map.empty a)
            |> Map
        | _ -> Map.empty

    let fieldType = makeType entityGenArgs fieldType

    if Map.isEmpty ctx.GenericArgs then
        fieldType
    else
        resolveInlineType ctx.GenericArgs fieldType

type InlineExprInfo =
    {
        FileName: string
        ScopeIdents: Set<string>
        ResolvedIdents: Dictionary<string, string>
        IsFileLocal: bool
    }

let resolveInlineIdent (ctx: Context) (info: InlineExprInfo) (ident: Fable.Ident) =
    if info.ScopeIdents.Contains ident.Name then
        let sanitizedName =
            match info.ResolvedIdents.TryGetValue(ident.Name) with
            | true, resolvedName -> resolvedName
            | false, _ ->
                let resolvedName = Naming.preventConflicts (isUsedName ctx) ident.Name

                ctx.UsedNamesInDeclarationScope.Add(resolvedName) |> ignore
                info.ResolvedIdents.Add(ident.Name, resolvedName)
                resolvedName

        { ident with
            Name = sanitizedName
            Type = resolveInlineType ctx.GenericArgs ident.Type
        }
    else
        ident

let checkInlinedPrivateAccess
    (com: IFableCompiler)
    (ctx: Context)
    (info: InlineExprInfo)
    (importInfo: Fable.ImportInfo)
    r
    =
    match importInfo.Kind, info.IsFileLocal with
    | Fable.MemberImport membRef, true ->
        match com.TryGetMember(membRef) with
        | Some memb when not memb.IsPublic ->
            let r =
                match r, ctx.InlinePath with
                | None, { ToRange = toRange } :: _ -> toRange
                | _ -> r

            $"The value '%s{memb.DisplayName}' was marked inline but its implementation makes use of an internal or private function which is not sufficiently accessible"
            |> addError com ctx.InlinePath r
        | _ -> ()
    | _ -> ()

let resolveInlinedCallInfo com (ctx: Context) info (callInfo: Fable.CallInfo) =
    { callInfo with
        ThisArg = Option.map (resolveInlineExpr com ctx info) callInfo.ThisArg
        Args = List.map (resolveInlineExpr com ctx info) callInfo.Args
        GenericArgs = List.map (resolveInlineType ctx.GenericArgs) callInfo.GenericArgs
        MemberRef = Option.map (resolveInlineMemberRef ctx.GenericArgs) callInfo.MemberRef
    }

let resolveInlineExpr (com: IFableCompiler) ctx info expr =
    match expr with
    | Fable.Let(i, v, b) ->
        let i = resolveInlineIdent ctx info i
        let v = resolveInlineExpr com ctx info v
        let ctx = { ctx with Scope = (None, i, Some v) :: ctx.Scope }
        Fable.Let(i, v, resolveInlineExpr com ctx info b)

    | Fable.LetRec(bindings, b) ->
        let ctx, bindings =
            ((ctx, []), bindings)
            ||> List.fold (fun (ctx, bindings) (i, e) ->
                let i = resolveInlineIdent ctx info i
                let e = resolveInlineExpr com ctx info e

                { ctx with Scope = (None, i, Some e) :: ctx.Scope }, (i, e) :: bindings
            )

        Fable.LetRec(List.rev bindings, resolveInlineExpr com ctx info b)

    | Fable.Call(callee, callInfo, typ, r) ->
        let callInfo = resolveInlinedCallInfo com ctx info callInfo

        Fable.Call(resolveInlineExpr com ctx info callee, callInfo, resolveInlineType ctx.GenericArgs typ, r)

    | Fable.Emit(emitInfo, typ, r) ->
        let emitInfo =
            { emitInfo with CallInfo = resolveInlinedCallInfo com ctx info emitInfo.CallInfo }

        Fable.Emit(emitInfo, resolveInlineType ctx.GenericArgs typ, r)

    | Fable.CurriedApply(callee, args, typ, r) ->
        let args = List.map (resolveInlineExpr com ctx info) args

        Fable.CurriedApply(resolveInlineExpr com ctx info callee, args, resolveInlineType ctx.GenericArgs typ, r)

    | Fable.Operation(kind, tags, t, r) ->
        let t = resolveInlineType ctx.GenericArgs t

        match kind with
        | Fable.Unary(operator, operand) ->
            Fable.Operation(Fable.Unary(operator, resolveInlineExpr com ctx info operand), tags, t, r)
        | Fable.Binary(op, left, right) ->
            Fable.Operation(
                Fable.Binary(op, resolveInlineExpr com ctx info left, resolveInlineExpr com ctx info right),
                tags,
                t,
                r
            )
        | Fable.Logical(op, left, right) ->
            Fable.Operation(
                Fable.Logical(op, resolveInlineExpr com ctx info left, resolveInlineExpr com ctx info right),
                tags,
                t,
                r
            )

    | Fable.Get(e, kind, t, r) ->
        let kind =
            match kind with
            | Fable.ExprGet e2 -> Fable.ExprGet(resolveInlineExpr com ctx info e2)
            | Fable.ListHead
            | Fable.ListTail
            | Fable.OptionValue
            | Fable.TupleIndex _
            | Fable.UnionTag
            | Fable.UnionField _
            | Fable.FieldGet _ -> kind

        Fable.Get(resolveInlineExpr com ctx info e, kind, resolveInlineType ctx.GenericArgs t, r)

    | Fable.Set(e, kind, t, v, r) ->
        let kind =
            match kind with
            | Fable.ExprSet e2 -> Fable.ExprSet(resolveInlineExpr com ctx info e2)
            | Fable.FieldSet _
            | Fable.ValueSet -> kind

        Fable.Set(
            resolveInlineExpr com ctx info e,
            kind,
            resolveInlineType ctx.GenericArgs t,
            resolveInlineExpr com ctx info v,
            r
        )

    | Fable.Test(e, kind, r) ->
        let kind =
            match kind with
            | Fable.TypeTest t -> Fable.TypeTest(resolveInlineType ctx.GenericArgs t)
            | Fable.OptionTest _
            | Fable.ListTest _
            | Fable.UnionCaseTest _ -> kind

        Fable.Test(resolveInlineExpr com ctx info e, kind, r)

    | Fable.Sequential exprs -> List.map (resolveInlineExpr com ctx info) exprs |> Fable.Sequential

    | Fable.IdentExpr i -> Fable.IdentExpr(resolveInlineIdent ctx info i)

    | Fable.Lambda(arg, b, n) -> Fable.Lambda(resolveInlineIdent ctx info arg, resolveInlineExpr com ctx info b, n)

    | Fable.Delegate(args, b, n, t) ->
        Fable.Delegate(List.map (resolveInlineIdent ctx info) args, resolveInlineExpr com ctx info b, n, t)

    | Fable.IfThenElse(cond, thenExpr, elseExpr, r) ->
        Fable.IfThenElse(
            resolveInlineExpr com ctx info cond,
            resolveInlineExpr com ctx info thenExpr,
            resolveInlineExpr com ctx info elseExpr,
            r
        )

    | Fable.DecisionTree(e, targets) ->
        let targets =
            targets
            |> List.map (fun (idents, e) ->
                List.map (resolveInlineIdent ctx info) idents, resolveInlineExpr com ctx info e
            )

        Fable.DecisionTree(resolveInlineExpr com ctx info e, targets)

    | Fable.DecisionTreeSuccess(idx, boundValues, t) ->
        let boundValues = List.map (resolveInlineExpr com ctx info) boundValues

        Fable.DecisionTreeSuccess(idx, boundValues, resolveInlineType ctx.GenericArgs t)

    | Fable.ForLoop(i, s, l, b, u, r) ->
        Fable.ForLoop(
            resolveInlineIdent ctx info i,
            resolveInlineExpr com ctx info s,
            resolveInlineExpr com ctx info l,
            resolveInlineExpr com ctx info b,
            u,
            r
        )

    | Fable.WhileLoop(e1, e2, r) ->
        Fable.WhileLoop(resolveInlineExpr com ctx info e1, resolveInlineExpr com ctx info e2, r)

    | Fable.TryCatch(b, c, d, r) ->
        Fable.TryCatch(
            resolveInlineExpr com ctx info b,
            (c
             |> Option.map (fun (i, e) -> resolveInlineIdent ctx info i, resolveInlineExpr com ctx info e)),
            (d |> Option.map (resolveInlineExpr com ctx info)),
            r
        )

    | Fable.TypeCast(e, t) -> Fable.TypeCast(resolveInlineExpr com ctx info e, resolveInlineType ctx.GenericArgs t)

    | Fable.ObjectExpr(members, t, baseCall) ->
        let members =
            members
            |> List.map (fun m ->
                { m with
                    Args = m.Args |> List.map (resolveInlineIdent ctx info)
                    Body = resolveInlineExpr com ctx info m.Body
                    MemberRef = resolveInlineMemberRef ctx.GenericArgs m.MemberRef
                }
            )

        Fable.ObjectExpr(
            members,
            resolveInlineType ctx.GenericArgs t,
            baseCall |> Option.map (resolveInlineExpr com ctx info)
        )

    | Fable.Import({ Kind = Fable.LibraryImport _ } as importInfo, t, r) ->
        let path = com.LibraryDir + "/" + Path.GetFileName(importInfo.Path)

        Fable.Import({ importInfo with Path = path }, resolveInlineType ctx.GenericArgs t, r)

    // TODO: add test
    | Fable.Import(importInfo, t, r) as e ->
        let t = resolveInlineType ctx.GenericArgs t

        if Path.isRelativePath importInfo.Path then
            // If it happens we're importing a member in the current file
            // use IdentExpr instead of Import
            let isImportToSameFile =
                Path.Combine(Path.GetDirectoryName(info.FileName), importInfo.Path)
                |> Path.normalizeFullPath
                |> (=) com.CurrentFile

            if isImportToSameFile then
                Fable.IdentExpr { makeTypedIdent t importInfo.Selector with Range = r }
            else
                checkInlinedPrivateAccess com ctx info importInfo r

                let path = fixImportedRelativePath com importInfo.Path info.FileName

                Fable.Import({ importInfo with Path = path }, t, r)
        else
            e

    | Fable.Value(kind, r) as e ->
        match kind with
        | Fable.UnitConstant
        | Fable.BoolConstant _
        | Fable.CharConstant _
        | Fable.StringConstant _
        | Fable.NumberConstant _
        | Fable.RegexConstant _ -> e
        | Fable.StringTemplate(tag, parts, exprs) ->
            Fable.StringTemplate(tag, parts, List.map (resolveInlineExpr com ctx info) exprs)
            |> makeValue r
        | Fable.NewOption(e, t, isStruct) ->
            Fable.NewOption(
                Option.map (resolveInlineExpr com ctx info) e,
                resolveInlineType ctx.GenericArgs t,
                isStruct
            )
            |> makeValue r
        | Fable.NewTuple(exprs, isStruct) ->
            Fable.NewTuple(List.map (resolveInlineExpr com ctx info) exprs, isStruct)
            |> makeValue r
        | Fable.NewArray(Fable.ArrayValues exprs, t, i) ->
            Fable.NewArray(
                List.map (resolveInlineExpr com ctx info) exprs |> Fable.ArrayValues,
                resolveInlineType ctx.GenericArgs t,
                i
            )
            |> makeValue r
        | Fable.NewArray(Fable.ArrayFrom expr, t, i) ->
            Fable.NewArray(
                resolveInlineExpr com ctx info expr |> Fable.ArrayFrom,
                resolveInlineType ctx.GenericArgs t,
                i
            )
            |> makeValue r
        | Fable.NewArray(Fable.ArrayAlloc expr, t, i) ->
            Fable.NewArray(
                resolveInlineExpr com ctx info expr |> Fable.ArrayAlloc,
                resolveInlineType ctx.GenericArgs t,
                i
            )
            |> makeValue r
        | Fable.NewList(ht, t) ->
            let ht =
                ht
                |> Option.map (fun (h, t) -> resolveInlineExpr com ctx info h, resolveInlineExpr com ctx info t)

            Fable.NewList(ht, resolveInlineType ctx.GenericArgs t) |> makeValue r
        | Fable.NewRecord(exprs, ent, genArgs) ->
            let genArgs = List.map (resolveInlineType ctx.GenericArgs) genArgs

            Fable.NewRecord(List.map (resolveInlineExpr com ctx info) exprs, ent, genArgs)
            |> makeValue r
        | Fable.NewAnonymousRecord(exprs, fields, genArgs, isStruct) ->
            let genArgs = List.map (resolveInlineType ctx.GenericArgs) genArgs

            Fable.NewAnonymousRecord(List.map (resolveInlineExpr com ctx info) exprs, fields, genArgs, isStruct)
            |> makeValue r
        | Fable.NewUnion(exprs, uci, ent, genArgs) ->
            let genArgs = List.map (resolveInlineType ctx.GenericArgs) genArgs

            Fable.NewUnion(List.map (resolveInlineExpr com ctx info) exprs, uci, ent, genArgs)
            |> makeValue r
        | Fable.ThisValue t -> Fable.ThisValue(resolveInlineType ctx.GenericArgs t) |> makeValue r
        | Fable.Null t -> Fable.Null(resolveInlineType ctx.GenericArgs t) |> makeValue r
        | Fable.BaseValue(i, t) ->
            Fable.BaseValue(Option.map (resolveInlineIdent ctx info) i, resolveInlineType ctx.GenericArgs t)
            |> makeValue r
        | Fable.TypeInfo(t, d) -> Fable.TypeInfo(resolveInlineType ctx.GenericArgs t, d) |> makeValue r

    | Fable.Quote(e, isTyped, r) -> Fable.Quote(resolveInlineExpr com ctx info e, isTyped, r)

    | Fable.Extended(kind, r) as e ->
        match kind with
        | Fable.Curry(e, arity) -> Fable.Extended(Fable.Curry(resolveInlineExpr com ctx info e, arity), r)
        | Fable.Throw(e, t) ->
            Fable.Extended(
                Fable.Throw(Option.map (resolveInlineExpr com ctx info) e, resolveInlineType ctx.GenericArgs t),
                r
            )
        | Fable.Debugger -> e

    | Fable.Unresolved(e, t, r) ->
        match e with
        | Fable.UnresolvedTraitCall(sourceTypes, traitName, isInstance, argTypes, argExprs) ->
            let t = resolveInlineType ctx.GenericArgs t

            let argTypes = argTypes |> List.map (resolveInlineType ctx.GenericArgs)

            let argExprs = argExprs |> List.map (resolveInlineExpr com ctx info)

            let sourceTypes = sourceTypes |> List.map (resolveInlineType ctx.GenericArgs)

            match tryFindWitnessWithSourceTypes ctx sourceTypes argTypes isInstance traitName with
            | None -> transformTraitCall com ctx r t sourceTypes traitName isInstance argTypes argExprs
            | Some w ->
                // As witnesses come from the context, idents may be duplicated, see #2855
                // The same witness can be inlined several times in one scope, see #3921
                let callee, declared = renameBoundIdentsAndGetNames ctx w.Expr

                let resolvedIdents = Dictionary()

                for name in declared do
                    resolvedIdents[name] <- name

                let info =
                    { info with
                        ScopeIdents = declared
                        ResolvedIdents = resolvedIdents
                        FileName = w.FileName
                    }

                let callee = resolveInlineExpr com ctx info callee

                let callInfo = makeCallInfo None argExprs argTypes
                makeCall r t callInfo callee

        | Fable.UnresolvedInlineCall(membUniqueName, witnesses, callee, callInfo) ->
            let t = resolveInlineType ctx.GenericArgs t
            let callee = callee |> Option.map (resolveInlineExpr com ctx info)
            let callInfo = resolveInlinedCallInfo com ctx info callInfo
            let ctx = { ctx with Witnesses = witnesses @ ctx.Witnesses }
            inlineExpr com ctx r t callee callInfo membUniqueName

        | Fable.UnresolvedReplaceCall(thisArg, args, callInfo, attachedCall) ->
            let typ = resolveInlineType ctx.GenericArgs t
            let thisArg = thisArg |> Option.map (resolveInlineExpr com ctx info)
            let args = args |> List.map (resolveInlineExpr com ctx info)

            let callInfo =
                { callInfo with GenericArgs = callInfo.GenericArgs |> List.map (resolveInlineType ctx.GenericArgs) }

            match com.TryReplace(ctx, r, typ, callInfo, thisArg, args) with
            | Some e -> e
            | None when callInfo.IsInterface ->
                match attachedCall with
                | Some e -> resolveInlineExpr com ctx info e
                | None ->
                    "Unexpected, missing attached call in unresolved replace call"
                    |> addErrorAndReturnNull com ctx.InlinePath r
            | None -> failReplace com ctx r callInfo thisArg

type private AttachedMembers =
    {|
        NonMangledNames: HashSet<string>
        NonMangledNamesWithKind: HashSet<struct (string * bool)>
        Members: ResizeArray<Fable.MemberDecl>
        Cons: Fable.MemberDecl option
        BaseCall: Fable.Expr option
    |}

type FableCompiler(com: Compiler) =
    let attachedMembers = Dictionary<string, AttachedMembers>()
    let onlyOnceWarnings = HashSet<string>()

    member _.ReplaceAttachedMembers(entityFullName, f) =
        match attachedMembers.TryGetValue entityFullName with
        | true, members -> attachedMembers[entityFullName] <- f members
        | false, _ ->
            let members =
                {|
                    NonMangledNames = HashSet()
                    NonMangledNamesWithKind = HashSet()
                    Members = ResizeArray()
                    Cons = None
                    BaseCall = None
                |}

            attachedMembers.Add(entityFullName, f members)

    member _.TryGetAttachedMembers(entityFullName) =
        match attachedMembers.TryGetValue(entityFullName) with
        | true, members -> Some members
        | false, _ -> None

    member this.AddConstructor(entityFullName, cons: Fable.MemberDecl, baseCall: Fable.Expr option) =
        this.ReplaceAttachedMembers(
            entityFullName,
            fun members ->
                {| members with
                    Cons = Some cons
                    BaseCall = baseCall
                |}
        )

    member this.AddAttachedMember(entityFullName, isMangled, isInstance: bool, memb: Fable.MemberDecl) =
        this.ReplaceAttachedMembers(
            entityFullName,
            fun members ->
                if not isMangled then
                    members.NonMangledNames.Add(memb.Name) |> ignore

                    members.NonMangledNamesWithKind.Add(struct (memb.Name, isInstance)) |> ignore

                members.Members.Add(memb)
                members
        )

    member this.NonMangledAttachedMemberConflicts entityFullName memberName =
        this.TryGetAttachedMembers(entityFullName)
        |> Option.map (fun members -> members.NonMangledNames.Contains(memberName))
        |> Option.defaultValue false

    member this.NonMangledAttachedMemberConflictsWithKind entityFullName memberName (isInstance: bool) =
        this.TryGetAttachedMembers(entityFullName)
        |> Option.map (fun members -> members.NonMangledNamesWithKind.Contains(struct (memberName, isInstance)))
        |> Option.defaultValue false

    member this.TryReplace(ctx, r, t, info, thisArg, args) =
        Replacements.Api.tryCall this ctx r t info thisArg args

    member this.ResolveInlineExpr(ctx: Context, inExpr: InlineExpr, args: Fable.Expr list) =
        let rec foldArgs acc =
            function
            | argIdent :: restArgIdents, argExpr :: restArgExprs ->
                foldArgs ((argIdent, argExpr) :: acc) (restArgIdents, restArgExprs)
            | (argIdent: Fable.Ident) :: restArgIdents, [] ->
                foldArgs
                    ((argIdent, Fable.Value(Fable.NewOption(None, argIdent.Type, false), None))
                     :: acc)
                    (restArgIdents, [])
            | [], _ -> List.rev acc

        let info: InlineExprInfo =
            {
                FileName = inExpr.FileName
                ScopeIdents = inExpr.ScopeIdents
                ResolvedIdents = Dictionary()
                IsFileLocal = inExpr.IsFileLocal
            }

        let ctx, bindings, forceInlineMap =
            (((ctx, [], Map.empty)), foldArgs [] (inExpr.Args, args))
            ||> List.fold (fun (ctx, bindings, forceInlineMap) (argId, arg) ->
                let argId = resolveInlineIdent ctx info argId
                // Change type and mark argId as compiler-generated so Fable also
                // tries to inline it in DEBUG mode (some patterns depend on this)
                let argId =
                    { argId with
                        Type = arg.Type
                        IsCompilerGenerated = true
                    }

                // If this parameter has [<InlineIfLambda>] and the argument is a lambda/delegate,
                // force-inline it directly into the body (duplicate at each call site) rather
                // than creating a Let binding that beta-reduction may refuse to inline.
                let isInlineIfLambda = argId.IsInlineIfLambda

                // Helper: try to find a non-inline module-level declaration by its Fable name and
                // reconstruct it as a Lambda/Delegate by binding its FSC args and transforming its body.
                let tryLambdaFromDeclarations (name: string) =
                    let decls = com.GetImplementationFile(com.CurrentFile)

                    let rec tryFindInDecls (decls: FSharpImplementationFileDeclaration list) =
                        decls
                        |> List.tryPick (fun decl ->
                            match decl with
                            | FSharpImplementationFileDeclaration.Entity(_, subDecls) -> tryFindInDecls subDecls
                            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(memb, membArgIds, fsBody) when
                                not (isInline memb)
                                ->
                                let declName, _ = getMemberDeclarationName (this :> Compiler) memb

                                if declName = name then
                                    let flatArgs = List.concat membArgIds

                                    match flatArgs with
                                    | [] ->
                                        // No args: transform body directly (may already be Lambda/Delegate)
                                        let fableBody = (this :> IFableCompiler).Transform(ctx, fsBody)

                                        match fableBody with
                                        | Fable.Lambda _
                                        | Fable.Delegate _ -> Some fableBody
                                        | _ -> None
                                    | _ ->
                                        // Has args: bind them and wrap transformed body in a lambda
                                        let bodyCtx, fableArgs = bindMemberArgs this ctx membArgIds
                                        let fableBody = (this :> IFableCompiler).Transform(bodyCtx, fsBody)

                                        match fableArgs with
                                        | [ singleArg ] -> Some(Fable.Lambda(singleArg, fableBody, None))
                                        | multiArgs ->
                                            Some(Fable.Delegate(multiArgs, fableBody, None, Fable.Tags.empty))
                                else
                                    None
                            | _ -> None
                        )

                    tryFindInDecls decls

                let effectiveArg, isScopeValue =
                    match arg with
                    | Fable.IdentExpr identRef ->
                        // First try local scope (covers anonymous lambda pre-bound by FSC, Case 1)
                        let fromScope =
                            ctx.Scope
                            |> List.tryPick (fun (_, scopeIdent, scopeValue) ->
                                if scopeIdent.Name = identRef.Name then
                                    scopeValue
                                else
                                    None
                            )

                        match fromScope with
                        | Some scopeValue -> scopeValue, true
                        | None ->
                            // Second, try module-level declarations (IdentExpr case when scope lookup fails)
                            if isInlineIfLambda then
                                tryLambdaFromDeclarations identRef.Name |> Option.defaultValue arg, false
                            else
                                arg, false
                    | Fable.Lambda(lambdaArg, Fable.Call(Fable.IdentExpr calleeIdent, callInfo, _, _), _) when
                        isInlineIfLambda
                        && callInfo.Args.Length = 1
                        && (
                            match callInfo.Args.[0] with
                            | Fable.IdentExpr a -> a.Name = lambdaArg.Name
                            | _ -> false
                        )
                        ->
                        // FSC may eta-expand a named function: `myAction` → `fun x -> myAction(x)`.
                        // Resolve the callee's body from declarations so we inline the real body.
                        tryLambdaFromDeclarations calleeIdent.Name |> Option.defaultValue arg, false
                    | _ -> arg, false

                let ctx = { ctx with Scope = (None, argId, Some arg) :: ctx.Scope }

                let isLambdaOrDelegate =
                    match effectiveArg with
                    | Fable.Lambda _
                    | Fable.Delegate _ -> true
                    | _ -> false

                if isInlineIfLambda && isLambdaOrDelegate then
                    (ctx, bindings, Map.add argId.Name (effectiveArg, isScopeValue) forceInlineMap)
                else
                    (ctx, (argId, arg) :: bindings, forceInlineMap)
            )

        let ctx =
            { ctx with
                CapturedBindings =
                    if isNull ctx.CapturedBindings then
                        HashSet()
                    else
                        ctx.CapturedBindings
            }

        let resolved = resolveInlineExpr this ctx info inExpr.Body

        // Substitute [<InlineIfLambda>] lambdas directly into the body at each use site
        let resolved =
            if Map.isEmpty forceInlineMap then
                resolved
            else
                let substituted = HashSet<string>()

                resolved
                |> visitFromInsideOut (
                    function
                    | Fable.IdentExpr id as e ->
                        match Map.tryFind id.Name forceInlineMap with
                        | Some(replacement, false) when substituted.Add(id.Name) -> replacement
                        | Some(replacement, _) -> renameBoundIdents ctx replacement
                        | None -> e
                    | e -> e
                )

        // Some patterns depend on inlined arguments being captured by "magic" Fable.Core functions like
        // importValueDynamic. If the value can have side effects, it won't be removed by beta binding
        // reduction, so we try to eliminate it here.
        bindings
        |> List.filter (fun (i, v) ->
            if ctx.CapturedBindings.Contains(i.Name) && canHaveSideEffects com v then
                if isIdentUsed i.Name resolved then
                    WarningCodes.inlinedArgumentDoubleEvaluation i.Name
                    |> addWarningWithCode com [] i.Range

                    true
                else
                    false
            else
                true
        ),
        resolved

    interface IFableCompiler with
        member _.WarnOnlyOnce(msg, ?range) =
            if onlyOnceWarnings.Add(msg) then
                addWarning com [] range msg

        member this.Transform(ctx, fsExpr) = transformExpr this ctx [] fsExpr |> run

        member this.TryReplace(ctx, r, t, info, thisArg, args) =
            this.TryReplace(ctx, r, t, info, thisArg, args)

        member this.ResolveInlineExpr(ctx, inExpr, args) =
            this.ResolveInlineExpr(ctx, inExpr, args)

    interface Compiler with
        member _.CurrentFile = com.CurrentFile
        member _.LibraryDir = com.LibraryDir
        member _.Options = com.Options
        member _.Plugins = com.Plugins
        member _.OutputDir = com.OutputDir
        member _.OutputType = com.OutputType
        member _.ProjectFile = com.ProjectFile
        member _.ProjectOptions = com.ProjectOptions
        member _.SourceFiles = com.SourceFiles
        member _.IncrementCounter() = com.IncrementCounter()
        member _.IsPrecompilingInlineFunction = com.IsPrecompilingInlineFunction

        member _.WillPrecompileInlineFunction(file) = com.WillPrecompileInlineFunction(file)

        member _.GetImplementationFile(fileName) = com.GetImplementationFile(fileName)

        member _.GetRootModule(fileName) = com.GetRootModule(fileName)
        member _.TryGetEntity(entRef) = com.TryGetEntity(entRef)
        member _.GetInlineExpr(fullName) = com.GetInlineExpr(fullName)
        member _.AddWatchDependency(fileName) = com.AddWatchDependency(fileName)
        member _.AddSignatureDependency(fileName) = com.AddSignatureDependency(fileName)

        member _.AddLog(msg, severity, ?range, ?fileName: string, ?tag: string, ?code: string) =
            com.AddLog(msg, severity, ?range = range, ?fileName = fileName, ?tag = tag, ?code = code)


let rec attachClassMembers (com: FableCompiler) =
    function
    | Fable.ModuleDeclaration decl ->
        { decl with Members = decl.Members |> List.map (attachClassMembers com) }
        |> Fable.ModuleDeclaration
    | Fable.ClassDeclaration decl as classDecl ->
        com.TryGetAttachedMembers(decl.Entity.FullName)
        |> Option.map (fun members ->
            { decl with
                Constructor = members.Cons
                BaseCall = members.BaseCall |> Option.orElse decl.BaseCall
                AttachedMembers = members.Members.ToArray() |> List.ofArray
            }
            |> Fable.ClassDeclaration
        )
        |> Option.defaultValue classDecl
    | decl -> decl

// Emit templates take the holes of a string template without the conversion of the `string` operator
let rec private formatStringTemplates (com: IFableCompiler) (ctx: Context) (expr: Fable.Expr) : Fable.Expr =
    let format = formatStringTemplates com ctx

    match expr with
    | Fable.Value(Fable.StringTemplate(None, parts, values), r) when
        not values.IsEmpty && parts.Length = values.Length + 1
        ->
        let holes =
            values
            |> List.map (
                function
                | Fable.Value(Fable.StringTemplate(None, _, _), _) as value -> format value, true
                | Fable.TypeCast(value, Fable.Any)
                | value -> format value, false
            )

        Replacements.Api.formatStringTemplate com ctx r parts holes
    | Fable.Quote(expr, isTyped, r) -> Fable.Quote(format expr, isTyped, r)
    | expr -> visit format expr

let rec private formatStringTemplatesInDeclaration (com: IFableCompiler) ctx decl =
    let format = formatStringTemplates com ctx
    let formatMember (m: Fable.MemberDecl) = { m with Body = format m.Body }

    match decl with
    | Fable.ModuleDeclaration decl ->
        { decl with Members = decl.Members |> List.map (formatStringTemplatesInDeclaration com ctx) }
        |> Fable.ModuleDeclaration
    | Fable.ActionDeclaration decl -> { decl with Body = format decl.Body } |> Fable.ActionDeclaration
    | Fable.MemberDeclaration decl -> formatMember decl |> Fable.MemberDeclaration
    | Fable.ClassDeclaration decl ->
        { decl with
            Constructor = decl.Constructor |> Option.map formatMember
            BaseCall = decl.BaseCall |> Option.map format
            AttachedMembers = decl.AttachedMembers |> List.map formatMember
        }
        |> Fable.ClassDeclaration

let getInlineExprs fileName (declarations: FSharpImplementationFileDeclaration list) =

    let rec getInlineExprsInner decls =
        decls
        |> List.collect (
            function
            | FSharpImplementationFileDeclaration.Entity(_, decls) -> getInlineExprsInner decls
            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(memb, argIds, body) when isInline memb ->
                [
                    getMemberUniqueName memb,
                    InlineExprLazy(fun com ->
                        let com =
                            com.WillPrecompileInlineFunction(fileName) |> FableCompiler :> IFableCompiler

                        let ctx =
                            { Context.Create() with
                                PrecompilingInlineFunction = Some memb
                                UsedNamesInDeclarationScope = HashSet()
                            }

                        let ctx, idents =
                            ((ctx, []), List.concat argIds)
                            ||> List.fold (fun (ctx, idents) argId ->
                                let ctx, ident = putIdentInScope com ctx argId None

                                ctx, ident :: idents
                            )

                        // CurriedParameterGroups is the authoritative source for parameter-level
                        // attributes like [<InlineIfLambda>]. The argIds (FSharpMemberOrFunctionOrValue)
                        // are body-level variables and may not carry parameter attributes on fsRef.Attributes.
                        // So we zip the built idents with the flattened CurriedParameterGroups and annotate.
                        // NOTE: for instance members the first ident is the `this` argument, which is NOT
                        // included in CurriedParameterGroups — skip it when indexing into flatParams.
                        let flatParams = memb.CurriedParameterGroups |> Seq.collect id |> Seq.toList

                        let thisOffset =
                            if memb.IsInstanceMember then
                                1
                            else
                                0

                        let args =
                            List.rev idents
                            |> List.mapi (fun i ident ->
                                match List.tryItem (i - thisOffset) flatParams with
                                | Some param when i >= thisOffset && hasAttrib Atts.inlineIfLambda param.Attributes ->
                                    { ident with IsInlineIfLambda = true }
                                | _ -> ident
                            )

                        // It looks as we don't need memb.DeclaringEntity.GenericParameters here
                        let genArgs = memb.GenericParameters |> Seq.mapToList (genParamName)

                        {
                            Args = args
                            Body = com.Transform(ctx, body)
                            FileName = fileName
                            GenericArgs = genArgs
                            ScopeIdents = set ctx.UsedNamesInDeclarationScope
                            IsFileLocal = not (isNotPrivate memb)
                        }
                    )
                ]
            | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue _
            | FSharpImplementationFileDeclaration.InitAction _ -> []
        )

    getInlineExprsInner declarations

let transformFile (com: Compiler) =
    let declarations = com.GetImplementationFile(com.CurrentFile)
    let usedRootNames = getUsedRootNames com Set.empty declarations
    let ctx = Context.Create(usedRootNames)
    let com = FableCompiler(com)

    let rootDecls =
        transformDeclarations com ctx declarations
        |> List.map (attachClassMembers com >> formatStringTemplatesInDeclaration com ctx)

    Fable.File(rootDecls, usedRootNames)
