namespace rec Fable.Transforms.FSharp2Fable

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open FSharp.Compiler.Symbols
open FSharp.Compiler.Text
open Fable
open Fable.Core
open Fable.AST
open Fable.Transforms
open Fable.Transforms.FSharp2Fable

module Extensions =
    let areParamTypesEqual strict genArgs (args1: Fable.Type array) (args2: IList<IList<FSharpParameter>>) =
        // Not entirely sure why, but it seems members with a single unit argument sometimes have this parameter
        // and sometimes none, so just to be sure always remove single unit arguments
        let args2 =
            if args2.Count = 1 && args2[0].Count = 1 && Helpers.isUnit args2[0].[0].Type then
                [||]
            else
                args2 |> Seq.concat |> Seq.toArray

        if args1.Length = args2.Length then
            let args2 = args2 |> Array.map (fun p -> TypeHelpers.makeType genArgs p.Type)

            Array.forall2 (typeEquals strict) args1 args2
        else
            false

// type FSharpEntity with
//     member entity.EnumerateMembersFunctionsAndValues(?includeHierarchy: bool): FSharpMemberOrFunctionOrValue seq =
//         let ownMembers = entity.TryGetMembersFunctionsAndValues()
//         match includeHierarchy with
//         | Some true ->
//             match TypeHelpers.tryGetBaseEntity entity with
//             | Some(baseDef, _) ->
//                 Seq.append ownMembers (baseDef.EnumerateMembersFunctionsAndValues(includeHierarchy=true))
//             | _ -> ownMembers
//         | _ -> ownMembers

//     member entity.TryFindMember(
//         compiledName: string,
//         isInstance: bool,
//         ?argTypes: Fable.Type[],
//         ?genArgs,
//         ?searchHierarchy: bool,
//         ?requireDispatchSlot: bool
//     ) =
//         let doNotRequireDispatchSlot = not(defaultArg requireDispatchSlot false)
//         let genArgs = defaultArg genArgs Map.empty
//         let argTypes =
//             // Remove single unit argument (see note in areParamTypesEqual above)
//             argTypes |> Option.map (function
//                 | [|Fable.Unit|] -> [||]
//                 | argTypes -> argTypes)

//         entity.EnumerateMembersFunctionsAndValues(?includeHierarchy=searchHierarchy)
//         |> Seq.tryFind (fun m2 ->
//             if m2.IsInstanceMember = isInstance
//                 && m2.CompiledName = compiledName
//                 && (doNotRequireDispatchSlot || m2.IsDispatchSlot) then
//                 match argTypes with
//                 | Some argTypes -> areParamTypesEqual genArgs argTypes m2.CurriedParameterGroups
//                 | None -> true
//             else false)

type FsField(fi: FSharpField) =
    let name = FsField.FSharpFieldName fi
    let typ = TypeHelpers.makeType Map.empty fi.FieldType

    interface Fable.Field with
        member _.Name = name
        member _.FieldType = typ
        member _.LiteralValue = fi.LiteralValue
        member _.IsStatic = fi.IsStatic
        member _.IsMutable = fi.IsMutable

        member _.HasDefaultValueAttribute =
            fi.FieldAttributes |> Helpers.hasAttrib Atts.defaultValue

    static member FSharpFieldName(fi: FSharpField) =
        let rec countConflictingCases acc (ent: FSharpEntity) (name: string) =
            match TypeHelpers.tryGetBaseEntity ent with
            | None -> acc
            | Some(baseClass, _) ->
                let conflicts = baseClass.FSharpFields |> Seq.exists (fun fi -> fi.Name = name)

                let acc =
                    if conflicts then
                        acc + 1
                    else
                        acc

                countConflictingCases acc baseClass name

        let name = fi.Name

        match fi.DeclaringEntity with
        | None -> name
        | Some ent when ent.IsFSharpRecord || ent.IsFSharpUnion -> name
        | Some ent ->
            match countConflictingCases 0 ent name with
            | 0 -> name
            | n -> name + "_" + (string<int> n)

[<RequireQualifiedAccess>]
[<Struct>]
type CompiledValue =
    | Integer of intValue: int
    | Float of floatValue: float
    | Boolean of boolValue: bool

type FsUnionCase(uci: FSharpUnionCase) =
    /// FSharpUnionCase.CompiledName doesn't give the value of CompiledNameAttribute
    /// We must check the attributes explicitly
    static member CompiledName(uci: FSharpUnionCase) =
        uci.Attributes
        |> Helpers.tryFindAttrib Atts.compiledName
        |> Option.map (fun (att: FSharpAttribute) -> att.ConstructorArguments[0] |> snd |> string<obj>)

    static member FullName(uci: FSharpUnionCase) =
        // proper full compiled name (instead of uci.FullName)
        uci.XmlDocSig
        |> Naming.replacePrefix "T:Microsoft.FSharp." "FSharp."
        |> Naming.replacePrefix "T:" ""

    static member CompiledValue(uci: FSharpUnionCase) =
        uci.Attributes
        |> Helpers.tryFindAttrib Atts.compiledValue
        |> Option.bind (fun (att: FSharpAttribute) ->
            match snd att.ConstructorArguments[0] with
            | :? int as value -> Some(CompiledValue.Integer value)
            | :? float as value -> Some(CompiledValue.Float value)
            | :? bool as value -> Some(CompiledValue.Boolean value)
            | :? Enum as value when Enum.GetUnderlyingType(value.GetType()) = typeof<int> ->
                Some(CompiledValue.Integer(box value :?> int))
            | _ -> None
        )

    /// The macro of a CaseTestAttribute, an extra test for a TypeScriptTaggedUnion case
    static member CaseTest(uci: FSharpUnionCase) =
        uci.Attributes
        |> Helpers.tryFindAttrib Atts.caseTest
        |> Option.map (fun (att: FSharpAttribute) -> att.ConstructorArguments[0] |> snd |> string<obj>)

    interface Fable.UnionCase with
        member _.Name = uci.Name
        member _.FullName = FsUnionCase.FullName uci
        member _.CompiledName = FsUnionCase.CompiledName uci

        member _.UnionCaseFields = uci.Fields |> Seq.mapToList (fun x -> upcast FsField(x))

type FsAtt(att: FSharpAttribute) =
    interface Fable.Attribute with
        member _.Entity = FsEnt.Ref att.AttributeType
        member _.ConstructorArgs = att.ConstructorArguments |> Seq.mapToList snd

type FsGenParam(p: FSharpGenericParameter) =
    interface Fable.GenericParam with
        member _.Name = TypeHelpers.genParamName p
        member _.IsMeasure = p.IsMeasure
        member _.Constraints = FsGenParam.Constraints p

    static member Constraint(c: FSharpGenericParameterConstraint) =
        if c.IsCoercesToConstraint then
            // It seems sometimes there are circular references so skip the constraints here
            let t = TypeHelpers.makeTypeWithConstraints false Map.empty c.CoercesToTarget
            Fable.Constraint.CoercesTo t |> Some
        elif c.IsMemberConstraint then
            let d = c.MemberConstraintData // TODO: Full member signature hash?
            Fable.Constraint.HasMember(d.MemberName, d.MemberIsStatic) |> Some
        elif c.IsSupportsNullConstraint then
            Some Fable.Constraint.IsNullable
        elif c.IsNotSupportsNullConstraint then
            Some Fable.Constraint.IsNotNullable
        elif c.IsNonNullableValueTypeConstraint then
            Some Fable.Constraint.IsValueType
        elif c.IsReferenceTypeConstraint then
            Some Fable.Constraint.IsReferenceType
        elif c.IsRequiresDefaultConstructorConstraint then
            Some Fable.Constraint.HasDefaultConstructor
        elif c.IsAllowsRefStructConstraint then
            Some Fable.Constraint.HasAllowsRefStruct
        elif c.IsComparisonConstraint then
            Some Fable.Constraint.HasComparison
        elif c.IsEqualityConstraint then
            Some Fable.Constraint.HasEquality
        elif c.IsUnmanagedConstraint then
            Some Fable.Constraint.IsUnmanaged
        elif c.IsDelegateConstraint then
            let d = c.DelegateConstraintData

            let at =
                TypeHelpers.makeTypeWithConstraints false Map.empty d.DelegateTupledArgumentType

            let rt = TypeHelpers.makeTypeWithConstraints false Map.empty d.DelegateReturnType
            Fable.Constraint.IsDelegate(at, rt) |> Some
        elif c.IsEnumConstraint then
            let t = TypeHelpers.makeTypeWithConstraints false Map.empty c.EnumConstraintTarget
            Fable.Constraint.IsEnum t |> Some
        elif c.IsSimpleChoiceConstraint then
            let types =
                c.SimpleChoices
                |> Seq.map (TypeHelpers.makeTypeWithConstraints false Map.empty)
                |> Seq.toList

            Fable.Constraint.SimpleChoice types |> Some
        else
            None // TODO: Document these cases

    static member Constraints(p: FSharpGenericParameter) =
        p.Constraints |> Seq.chooseToList FsGenParam.Constraint

type FsParam(p: FSharpParameter, ?isNamed) =
    let isOptional = p.IsOptionalArg

    let defValue =
        if isOptional then
            p.Attributes
            |> Helpers.tryFindAttrib "System.Runtime.InteropServices.DefaultParameterValueAttribute"
            |> Option.bind (fun att ->
                Seq.tryHead att.ConstructorArguments
                |> Option.map (fun (t, v) ->
                    if isNull v then
                        TypeHelpers.makeType Map.empty t |> makeNullTyped
                    else
                        makeConstFromObj v
                )
            )
        else
            None

    interface Fable.Parameter with
        member _.Name = p.Name
        member _.Type = TypeHelpers.makeType Map.empty p.Type

        member _.Attributes = p.Attributes |> Seq.map (fun x -> FsAtt(x) :> Fable.Attribute)

        member _.IsIn = p.IsInArg
        member _.IsOut = p.IsOutArg
        member _.IsNamed = defaultArg isNamed false
        member _.IsOptional = isOptional
        member _.DefaultValue = defValue

type FsDeclaredType(ent: FSharpEntity, genArgs: IList<FSharpType>) =
    interface Fable.DeclaredType with
        member _.Entity = FsEnt.Ref ent

        member _.GenericArgs = genArgs |> Seq.mapToList (TypeHelpers.makeType Map.empty)

type FsAbstractSignature(s: FSharpAbstractSignature) =
    interface Fable.AbstractSignature with
        member _.Name = s.Name
        member _.DeclaringType = TypeHelpers.makeType Map.empty s.DeclaringType

type FsMemberFunctionOrValue(m: FSharpMemberOrFunctionOrValue) =
    static member CompiledName(m: FSharpMemberOrFunctionOrValue) =
        if FsMemberFunctionOrValue.IsGetter(m) || FsMemberFunctionOrValue.IsSetter(m) then
            Naming.removeGetSetPrefix m.CompiledName
        else
            m.CompiledName

    static member DisplayName(m: FSharpMemberOrFunctionOrValue) =
        if FsMemberFunctionOrValue.IsGetter(m) || FsMemberFunctionOrValue.IsSetter(m) then
            Naming.removeGetSetPrefix m.DisplayNameCore
        else
            m.DisplayNameCore

    // We don't consider indexer properties as getters/setters so they're always compiled as methods
    static member IsGetter(m: FSharpMemberOrFunctionOrValue) =
        m.IsPropertyGetterMethod && Util.countNonCurriedParams m = 0

    static member IsSetter(m: FSharpMemberOrFunctionOrValue) =
        m.IsPropertySetterMethod && Util.countNonCurriedParams m = 1

    interface Fable.MemberFunctionOrValue with
        member _.Attributes = m.Attributes |> Seq.map (fun x -> FsAtt(x) :> Fable.Attribute)

        member _.CurriedParameterGroups =
            let namedParamsIndex =
                m.Attributes
                |> Helpers.tryFindAttrib Atts.paramObject
                |> Option.map (fun (att: FSharpAttribute) ->
                    match Seq.tryItem 0 att.ConstructorArguments with
                    | Some(_, (:? int as index)) -> index
                    | _ -> 0
                )
                |> Option.orElseWith (fun () ->
                    m.DeclaringEntity
                    |> Option.bind (fun ent -> ent.Attributes |> Helpers.tryFindAttrib Atts.pojoDefinedByConsArgs)
                    |> Option.map (fun _ -> 0)
                )

            let mutable i = -1

            m.CurriedParameterGroups
            |> Seq.mapToList (
                Seq.mapToList (fun p ->
                    i <- i + 1

                    let isNamed =
                        match namedParamsIndex with
                        | Some namedParamsIndex -> i >= namedParamsIndex
                        | None -> false

                    FsParam(p, isNamed = isNamed) :> Fable.Parameter
                )
            )

        member _.HasSpread = Helpers.hasParamArray m
        member _.IsInline = Helpers.isInline m
        member _.IsPublic = Helpers.isNotPrivate m
        member _.IsPrivate = m.Accessibility.IsPrivate
        member _.IsInternal = m.Accessibility.IsInternal
        // Using memb.IsValue doesn't work for function values
        // (e.g. `let ADD = adder()` when adder returns a function)
        member _.IsValue = Helpers.isModuleValueForDeclarations m
        member _.IsDispatchSlot = m.IsDispatchSlot
        member _.IsConstructor = m.IsConstructor
        member _.IsInstance = m.IsInstanceMember
        member _.IsExtension = m.IsExtensionMember
        member _.IsMutable = m.IsMutable
        member _.IsProperty = m.IsProperty
        member _.IsGetter = FsMemberFunctionOrValue.IsGetter(m)
        member _.IsSetter = FsMemberFunctionOrValue.IsSetter(m)

        member _.IsOverrideOrExplicitInterfaceImplementation =
            m.IsOverrideOrExplicitInterfaceImplementation

        member _.DisplayName = FsMemberFunctionOrValue.DisplayName m
        member _.CompiledName = m.CompiledName
        member _.FullName = m.FullName

        member _.GenericParameters =
            m.GenericParameters |> Seq.mapToList (fun p -> FsGenParam(p))

        member _.ReturnParameter = FsParam(m.ReturnParameter) :> Fable.Parameter

        member _.ImplementedAbstractSignatures =
            m.ImplementedAbstractSignatures |> Seq.map (fun s -> FsAbstractSignature(s))

        member _.ApparentEnclosingEntity = m.ApparentEnclosingEntity |> Option.map FsEnt.Ref

        member _.DeclaringEntity = m.DeclaringEntity |> Option.map FsEnt.Ref
        member _.XmlDoc = TypeHelpers.tryGetXmlDoc m.XmlDoc

type FsEnt(maybeAbbrevEnt: FSharpEntity) =
    let ent = Helpers.nonAbbreviatedDefinition maybeAbbrevEnt

    let members = lazy (Helpers.getMembersFunctionsAndValues ent)

    static let tryArrayFullName (ent: FSharpEntity) =
        if ent.IsArrayType then
            let rank =
                match ent.ArrayRank with
                | rank when rank > 1 -> "`" + string<int> rank
                | _ -> ""

            Some("System.Array" + rank)
        else
            None

    member _.FSharpEntity = ent

    static member SourcePath(ent: FSharpEntity) =
        let ent = Helpers.nonAbbreviatedDefinition ent

        ent.DeclarationLocation.FileName |> Path.normalizePathAndEnsureFsExtension

    static member FullName(ent: FSharpEntity) : string =
        let ent = Helpers.nonAbbreviatedDefinition ent

        match tryArrayFullName ent with
        | Some fullName -> fullName
        | None when ent.IsNamespace || ent.IsByRef ->
            match ent.Namespace with
            | Some ns -> ns + "." + ent.CompiledName
            | None -> ent.CompiledName
#if !FABLE_COMPILER
        | None when ent.IsProvided -> ent.LogicalName
#endif
        | None ->
            match ent.TryFullName with
            | Some n -> n
            | None -> ent.LogicalName

    static member Ref(ent: FSharpEntity) : Fable.EntityRef =
        let ent = Helpers.nonAbbreviatedDefinition ent

        let path =
            match ent.Assembly.FileName with
            | Some asmPath ->
                let dllName = Path.GetFileName(asmPath)
                let dllName = dllName.Substring(0, dllName.Length - 4) // Remove .dll extension

                match dllName with
                // When compiling with netcoreapp target, netstandard only contains redirects
                // We can find the actual assembly name from the entity qualified name
                | "netstandard" -> ent.QualifiedName.Value.Split(',').[1].Trim() |> Fable.CoreAssemblyName
                | Naming.fablePrecompile ->
                    let sourcePath = FsEnt.SourcePath ent
                    Fable.PrecompiledLib(sourcePath, Path.normalizePath asmPath)
                | dllName when Compiler.CoreAssemblyNames.Contains(dllName) -> Fable.CoreAssemblyName dllName
                | _ -> Path.normalizePath asmPath |> Fable.AssemblyPath
            | None -> FsEnt.SourcePath ent |> Fable.SourcePath

        {
            FullName = FsEnt.FullName ent
            Path = path
        }

    member _.TryFindMember
        (
            compiledName: string,
            isInstance: bool,
            ?argTypes: Fable.Type array,
            ?genArgs,
            // ?searchHierarchy: bool,
            ?requireDispatchSlot: bool,
            // Resolved return type, from an FCS slot signature
            ?returnType: Fable.Type,
            // MemberRefInfo.ReturnType: member generic parameters are named by position ('0, '1...)
            ?overloadReturnType: Fable.Type
        )
        =
        let doNotRequireDispatchSlot = not (defaultArg requireDispatchSlot false)

        let genArgs = defaultArg genArgs Map.empty

        let argTypes =
            // Remove single unit argument (see note in areParamTypesEqual above)
            argTypes
            |> Option.map (
                function
                | [| Fable.Unit |] -> [||]
                | argTypes -> argTypes
            )

        // entity.EnumerateMembersFunctionsAndValues(?includeHierarchy=searchHierarchy)
        let candidates =
            members.Force()
            |> Seq.filter (fun m ->
                m.CompiledName = compiledName
                && m.IsInstanceMember = isInstance
                && (doNotRequireDispatchSlot || m.IsDispatchSlot)
            )

        match argTypes with
        | None -> Seq.tryHead candidates
        | Some argTypes ->
            let withParamTypes strict =
                candidates
                |> Seq.filter (fun m -> Extensions.areParamTypesEqual strict genArgs argTypes m.CurriedParameterGroups)
                |> Seq.toList

            // A loose comparison accepts a generic parameter as equal to any type
            let matches =
                match withParamTypes true with
                | [] -> withParamTypes false
                | matches -> matches

            // With several matches, the return type picks the overload, else the first match is kept
            match matches, overloadReturnType, returnType with
            | [], _, _ -> None
            | [ m ], _, _
            | m :: _, None, None -> Some m
            | m :: _, Some overloadReturnType, _ ->
                // Compare in the same positional form as MemberRefInfo.ReturnType
                matches
                |> List.tryFind (fun m ->
                    match Helpers.tryGetOverloadReturnType m with
                    | Some t -> typeEquals true overloadReturnType t
                    | None -> false
                )
                |> Option.orElse (Some m)
            | m :: _, None, Some returnType ->
                let hasReturnType strict =
                    matches
                    |> List.tryFind (fun m ->
                        TypeHelpers.makeType genArgs m.ReturnParameter.Type
                        |> typeEquals strict returnType
                    )

                hasReturnType true
                |> Option.orElseWith (fun () -> hasReturnType false)
                |> Option.orElse (Some m)

    interface Fable.Entity with
        member _.Ref = FsEnt.Ref ent
        member _.DisplayName = ent.DisplayName
        member _.CompiledName = ent.CompiledName
        member _.FullName = FsEnt.FullName ent

        member _.DeclaringEntity = ent.DeclaringEntity |> Option.map FsEnt.Ref

        member _.BaseType =
            match TypeHelpers.tryGetBaseEntity ent with
            | Some(baseEntity, baseGenArgs) -> Some(upcast FsDeclaredType(baseEntity, baseGenArgs))
            | _ -> None

        member _.Attributes = ent.Attributes |> Seq.map (fun x -> FsAtt(x) :> Fable.Attribute)

        member _.MembersFunctionsAndValues =
            members.Force() |> Seq.map (fun m -> FsMemberFunctionOrValue(m))

        member x.TryFindMember(info: Fable.MemberRefInfo) =
            x.TryFindMember(
                info.CompiledName,
                isInstance = info.IsInstance,
                ?argTypes = (Option.map List.toArray info.NonCurriedArgTypes),
                ?overloadReturnType = info.ReturnType
            )
            |> Option.map (fun m -> FsMemberFunctionOrValue(m))

        member _.AllInterfaces =
            ent.AllInterfaces
            |> Seq.choose (fun ifc ->
                if ifc.HasTypeDefinition then
                    Some(upcast FsDeclaredType(ifc.TypeDefinition, ifc.GenericArguments))
                else
                    None
            )

        member _.DeclaredInterfaces =
            ent.DeclaredInterfaces
            |> Seq.choose (fun ifc ->
                if ifc.HasTypeDefinition then
                    Some(upcast FsDeclaredType(ifc.TypeDefinition, ifc.GenericArguments))
                else
                    None
            )

        member _.GenericParameters =
            ent.GenericParameters |> Seq.mapToList (fun p -> FsGenParam(p))

        member _.FSharpFields =
            ent.FSharpFields |> Seq.mapToList (fun x -> FsField(x) :> Fable.Field)

        member _.UnionCases =
            ent.UnionCases |> Seq.mapToList (fun x -> FsUnionCase(x) :> Fable.UnionCase)

        member _.IsPublic =
            not (ent.Accessibility.IsPrivate || Helpers.typeIsHiddenBySignatureFile ent)

        member _.IsPrivate =
            ent.Accessibility.IsPrivate || Helpers.typeIsHiddenBySignatureFile ent

        member _.IsInternal = ent.Accessibility.IsInternal
        member _.IsAbstractClass = ent.IsAbstractClass
        member _.IsNamespace = ent.IsNamespace
        member _.IsFSharpModule = ent.IsFSharpModule
        member _.IsFSharpUnion = ent.IsFSharpUnion
        member _.IsFSharpRecord = ent.IsFSharpRecord
        member _.IsFSharpAbbreviation = maybeAbbrevEnt.IsFSharpAbbreviation
        member _.IsFSharpExceptionDeclaration = ent.IsFSharpExceptionDeclaration
        member _.IsValueType = ent.IsValueType
        member _.IsInterface = ent.IsInterface
        member _.IsMeasure = ent.IsMeasure
        member _.IsByRef = ent.IsByRef
        member _.IsEnum = ent.IsEnum

type Scope = (FSharpMemberOrFunctionOrValue option * Fable.Ident * Fable.Expr option) list

type Context =
    {
        Scope: Scope
        ScopeInlineValues: (FSharpMemberOrFunctionOrValue * FSharpExpr) list
        UsedNamesInRootScope: Set<string>
        UsedNamesInDeclarationScope: HashSet<string>
        CapturedBindings: HashSet<string>
        GenericArgs: Map<string, Fable.Type>
        EnclosingMember: FSharpMemberOrFunctionOrValue option
        PrecompilingInlineFunction: FSharpMemberOrFunctionOrValue option
        CaughtException: Fable.Ident option
        BoundConstructorThis: Fable.Ident option
        BoundMemberThis: Fable.Ident option
        InlinePath: Log.InlinePath list
        CaptureBaseConsCall: (FSharpEntity * (Fable.Expr -> unit)) option
        Witnesses: Fable.Witness list
        // True while translating a quotation body (<@ @>): member calls are kept as-is,
        // not replaced/emitted/inlined, to preserve .NET metadata for QuotationEmitter.
        CapturingQuotation: bool
    }

    static member Create(?usedRootNames) =
        {
            Scope = []
            ScopeInlineValues = []
            UsedNamesInRootScope = defaultArg usedRootNames Set.empty
            UsedNamesInDeclarationScope = Unchecked.defaultof<_>
            CapturedBindings = Unchecked.defaultof<_>
            GenericArgs = Map.empty
            EnclosingMember = None
            PrecompilingInlineFunction = None
            CaughtException = None
            BoundConstructorThis = None
            BoundMemberThis = None
            InlinePath = []
            CaptureBaseConsCall = None
            Witnesses = []
            CapturingQuotation = false
        }

type IFableCompiler =
    inherit Compiler
    abstract Transform: Context * FSharpExpr -> Fable.Expr

    abstract ResolveInlineExpr: Context * InlineExpr * Fable.Expr list -> (Fable.Ident * Fable.Expr) list * Fable.Expr

    abstract TryReplace:
        Context *
        SourceLocation option *
        Fable.Type *
        info: Fable.ReplaceCallInfo *
        thisArg: Fable.Expr option *
        args: Fable.Expr list ->
            Fable.Expr option

    abstract WarnOnlyOnce: string * ?range: SourceLocation -> unit

module Helpers =

    let rec nonAbbreviatedDefinition (ent: FSharpEntity) : FSharpEntity =
        if ent.IsFSharpAbbreviation then
            let t = ent.AbbreviatedType

            if t.HasTypeDefinition && t.TypeDefinition <> ent then
                nonAbbreviatedDefinition t.TypeDefinition
            else
                ent
        else
            ent

    // FCS returns the property symbols of an entity in an order that changes between runs
    let getMembersFunctionsAndValues (ent: FSharpEntity) : FSharpMemberOrFunctionOrValue[] =
        let members = ent.TryGetMembersFunctionsAndValues() |> Seq.toArray

        let located =
            members
            |> Array.indexed
            |> Array.choose (fun (i, m) ->
                if m.IsProperty then
                    (m :> FSharpSymbol).DeclarationLocation |> Option.map (fun r -> i, r, m)
                else
                    None
            )

        if located.Length > 1 then
            let sorted =
                located
                |> Array.sortBy (fun (_, r, m) -> r.StartLine, r.StartColumn, m.CompiledName, m.IsInstanceMember)

            located
            |> Array.iteri (fun n (i, _, _) ->
                let _, _, m = sorted[n]
                members[i] <- m
            )

        members

    let rec nonAbbreviatedType (t: FSharpType) : FSharpType =
        let isSameType (t1: FSharpType) (t2: FSharpType) =
            t1.HasTypeDefinition
            && t2.HasTypeDefinition
            && (t1.TypeDefinition = t2.TypeDefinition)

        if t.IsAbbreviation && not (isSameType t t.AbbreviatedType) then
            nonAbbreviatedType t.AbbreviatedType
        elif t.HasTypeDefinition then
            let abbr = t.AbbreviatedType
            // .IsAbbreviation doesn't eval to true for generic numbers
            // See https://github.com/Microsoft/visualfsharp/issues/5992
            if t.GenericArguments.Count = abbr.GenericArguments.Count then
                t
            else
                abbr
        else
            t

    let getGenericArguments (t: FSharpType) =
        // Accessing .GenericArguments for a generic parameter will fail
        if t.IsGenericParameter then
            [||] :> IList<_>
        else
            (nonAbbreviatedType t).GenericArguments

    type TrimRootModule =
        | TrimRootModule of Compiler
        | NoTrimRootModule

    let private getEntityMangledName trimRootModule (ent: Fable.EntityRef) =
        let fullName = ent.FullName

        match trimRootModule, ent.Path with
        | TrimRootModule com, (Fable.SourcePath sourcePath | Fable.PrecompiledLib(sourcePath, _)) ->
            let rootMod, _ = com.GetRootModule(sourcePath)

            if fullName.StartsWith(rootMod, StringComparison.Ordinal) then
                fullName.Substring(rootMod.Length).TrimStart('.')
            else
                fullName
        // Ignore entities for which we don't have implementation file data
        | TrimRootModule _, (Fable.AssemblyPath _ | Fable.CoreAssemblyName _)
        | NoTrimRootModule, _ -> fullName

    let cleanNameAsJsIdentifier (name: string) =
        if name = ".ctor" then
            "$ctor"
        else
            name.Replace('.', '_').Replace('`', '$')

    let cleanNameAsRustIdentifier (name: string) =
        let name =
            if name.Length > 0 && Char.IsDigit(name, 0) then
                "_" + name
            else
                name

        if name |> String.exists (fun c -> not (c = '_' || Char.IsLetterOrDigit(c))) then
            name |> String.collect Naming.replaceCharRust
        else
            name

    let memberNameAsRustIdentifier (name: string) part =
        let f = cleanNameAsRustIdentifier

        let join sep s o =
            (f s)
            + (if String.IsNullOrEmpty(o) then
                   ""
               else
                   sep + o)

        match part with
        | Naming.InstanceMemberPart(s, o) -> join "_" s o, Naming.NoMemberPart
        | Naming.StaticMemberPart(s, o) -> join "__" s o, Naming.NoMemberPart
        | Naming.NoMemberPart -> f name, part.Replace(f)

    let getEntityDeclarationName (com: Compiler) (entRef: Fable.EntityRef) =
        let entityName = getEntityMangledName (TrimRootModule com) entRef

        let name, part = (entityName |> cleanNameAsJsIdentifier, Naming.NoMemberPart)

        let sanitizedName =
            match com.Options.Language with
            | Python ->
                // Python classes are declared with PascalCase names (PEP 8), so entity
                // references must use the same casing as the declaration
                let name = Fable.Py.Naming.toPascalCase name
                Fable.Py.Naming.sanitizeIdent Fable.Py.Naming.pyBuiltins.Contains name part
            | Rust -> (entityName |> cleanNameAsRustIdentifier)
            | Dart -> Naming.sanitizeDartIdent (fun _ -> false) name part
            | _ -> Naming.sanitizeJsIdent (fun _ -> false) name part

        sanitizedName

    let getOverloadSuffixFrom (ent: FSharpEntity) (memb: FSharpMemberOrFunctionOrValue) =
        match ent.CompiledName with
        // HACK for compiling FSharpMap/FSharpSet in fable-library
        | "FSharpMap"
        | "FSharpSet" -> ""
        | _ ->
            let entGenParams = ent.GenericParameters |> Seq.mapToList TypeHelpers.genParamName

            let paramTypeGroups =
                memb.CurriedParameterGroups
                |> Seq.mapToList (Seq.mapToList (fun p -> TypeHelpers.makeType Map.empty p.Type))

            // op_Implicit/op_Explicit can be overloaded by return type, so include it in the hash
            match memb.CompiledName with
            | "op_Implicit"
            | "op_Explicit" ->
                let returnType = TypeHelpers.makeType Map.empty memb.ReturnParameter.Type
                OverloadSuffix.getHashWithReturnType entGenParams paramTypeGroups returnType
            | _ when hasAttrib Atts.allowOverloadOnReturnType memb.Attributes ->
                let membGenParams = memb.GenericParameters |> Seq.mapToList TypeHelpers.genParamName
                let returnType = TypeHelpers.makeType Map.empty memb.ReturnParameter.Type
                OverloadSuffix.getReturnTypeOverloadHash entGenParams membGenParams paramTypeGroups returnType
            | _ -> OverloadSuffix.getHash entGenParams paramTypeGroups

    let tryGetOverloadReturnType (memb: FSharpMemberOrFunctionOrValue) =
        if hasAttrib Atts.allowOverloadOnReturnType memb.Attributes then
            let entGenParams =
                match memb.DeclaringEntity with
                | Some ent -> ent.GenericParameters |> Seq.map TypeHelpers.genParamName |> Set
                | None -> Set.empty

            // memb.GenericParameters has the generic parameters of the entity only when memb comes from an expression
            let genArgs =
                memb.GenericParameters
                |> Seq.filter (fun p -> not (entGenParams.Contains(TypeHelpers.genParamName p)))
                |> Seq.mapi (fun i p ->
                    TypeHelpers.genParamName p, Fable.GenericParam("'" + string<int> i, p.IsMeasure, [])
                )
                |> Map

            TypeHelpers.makeType genArgs memb.ReturnParameter.Type |> Some
        else
            None

    let private getMemberMangledName trimRootModule (memb: FSharpMemberOrFunctionOrValue) =
        if memb.IsExtensionMember then
            let paramTypeGroups =
                memb.CurriedParameterGroups
                |> Seq.mapToList (Seq.mapToList (fun p -> TypeHelpers.makeType Map.empty p.Type))

            let overloadSuffix =
                if hasAttrib Atts.allowOverloadOnReturnType memb.Attributes then
                    let membGenParams = memb.GenericParameters |> Seq.mapToList TypeHelpers.genParamName

                    TypeHelpers.makeType Map.empty memb.ReturnParameter.Type
                    |> OverloadSuffix.getExtensionReturnTypeOverloadHash membGenParams paramTypeGroups
                else
                    OverloadSuffix.getExtensionHash paramTypeGroups

            let entName =
                memb.ApparentEnclosingEntity
                |> Option.map FsEnt.Ref
                |> Option.map (getEntityMangledName NoTrimRootModule)
                |> Option.defaultValue ""

            entName, Naming.InstanceMemberPart(memb.CompiledName, overloadSuffix)
        else
            match memb.DeclaringEntity with
            | Some ent ->
                let entRef = FsEnt.Ref ent
                let entName = getEntityMangledName trimRootModule entRef

                if ent.IsFSharpModule then
                    match trimRootModule, entName with
                    | TrimRootModule com, _ when com.Options.Language = Rust -> memb.CompiledName, Naming.NoMemberPart // module prefix for Rust
                    | _, s when System.String.IsNullOrEmpty(s) -> memb.CompiledName, Naming.NoMemberPart
                    | _, moduleName -> moduleName, Naming.StaticMemberPart(memb.CompiledName, "")
                else
                    let overloadSuffix = getOverloadSuffixFrom ent memb

                    if memb.IsInstanceMember then
                        entName, Naming.InstanceMemberPart(memb.CompiledName, overloadSuffix)
                    else
                        // Special case of non-mangled static classes to easily expose methods with optional args, etc, to native code
                        // TODO: If entity is not mangled and Erase attribute is not present, raise warning
                        match Util.tryMangleAttribute ent.Attributes with
                        | Some false -> memb.CompiledName, Naming.NoMemberPart
                        | Some true
                        | None -> entName, Naming.StaticMemberPart(memb.CompiledName, overloadSuffix)
            | None -> memb.CompiledName, Naming.NoMemberPart

    // FCS reports no accessor flags on a static interface implementation found through its entity
    let private implementsStaticAccessor (memb: FSharpMemberOrFunctionOrValue) =
        not memb.IsInstanceMember
        && memb.IsOverrideOrExplicitInterfaceImplementation
        && memb.ImplementedAbstractSignatures
           |> Seq.exists (fun s -> s.Name.StartsWith("get_") || s.Name.StartsWith("set_"))

    /// Returns the sanitized name for the member declaration and whether it has an overload suffix
    let getMemberDeclarationName (com: Compiler) (memb: FSharpMemberOrFunctionOrValue) =
        let name, part = getMemberMangledName (TrimRootModule com) memb

        let name, part =
            match com.Options.Language, memb.DeclaringEntity with
            | Rust, Some ent when memb.IsExtensionMember ->
                // For Rust, add entity prefix to extension methods
                cleanNameAsRustIdentifier name, part.Replace(cleanNameAsRustIdentifier)
            | Rust, Some ent when ent.IsInterface && not memb.IsDispatchSlot ->
                // For Rust, add entity prefix to default static interface members
                cleanNameAsRustIdentifier name, part.Replace(cleanNameAsRustIdentifier)
            | Rust, _ ->
                // for Rust, no entity prefix for other members
                memberNameAsRustIdentifier name part
            | _ -> cleanNameAsJsIdentifier name, part.Replace(cleanNameAsJsIdentifier)

        let sanitizedName =
            match com.Options.Language with
            | Python ->
                let name =
                    // Don't snake_case the prefix for [<CompiledName>] members. This is
                    // largely subsumed by the re-casing of the whole composed name below,
                    // but keeps the intent explicit at this step.
                    match memb.Attributes |> Helpers.tryFindAttrib Atts.compiledName with
                    | Some _ -> name
                    | _ -> Fable.Py.Naming.toPythonNaming name

                // Import/reference sites re-case the full composed name unconditionally
                // (see the imports printer in Fable2Python.Transforms), so re-case it here
                // too to keep declarations and references in agreement. This is what makes
                // a lowercase member with an overload suffix, e.g. `foo__ctor_Z<hash>`, be
                // both declared and imported as `foo__ctor_z<hash>`.
                //
                // Caveat: being unconditional, this also overrides the [<CompiledName>] skip
                // above when the composed name has no uppercase entity/module prefix, i.e. a
                // root-level compiled name starting lowercase is snake_cased. Prefixed names
                // (class / nested-module members) keep their uppercase prefix, so toPythonNaming
                // is a no-op there and the compiled name survives.
                Fable.Py.Naming.sanitizeIdent Fable.Py.Naming.pyBuiltins.Contains name part
                |> Fable.Py.Naming.toPythonNaming
            | Rust -> Naming.buildNameWithoutSanitation name part
            | Dart -> Naming.sanitizeDartIdent (fun _ -> false) name part
            | Beam when
                memb.IsProperty
                || memb.IsPropertyGetterMethod
                || memb.IsPropertySetterMethod
                || implementsStaticAccessor memb
                ->
                // decision: BEAM accessors carry a kind marker because snake_case merges `set_Foo` with `SetFoo` (and `get_Foo` with `GetFoo`).
                // invariant: A CLI event's property symbol and its getter method receive the same marker.
                // invariant: Declarations and local, cross-file, and referenced-library calls derive the accessor marker from the same member metadata.
                Naming.sanitizeJsIdent (fun _ -> false) name part + Naming.beamAccessorSuffix
            | _ -> Naming.sanitizeJsIdent (fun _ -> false) name part

        let hasOverloadSuffix = not (String.IsNullOrEmpty(part.OverloadSuffix))
        sanitizedName, hasOverloadSuffix

    /// Used to identify members uniquely in the inline expressions dictionary
    let getMemberUniqueName (memb: FSharpMemberOrFunctionOrValue) : string =
        getMemberMangledName NoTrimRootModule memb ||> Naming.buildNameWithoutSanitation

    let getMemberDisplayName (memb: FSharpMemberOrFunctionOrValue) =
        FsMemberFunctionOrValue.DisplayName memb

    let isUsedName (ctx: Context) name =
        ctx.UsedNamesInDeclarationScope.Contains name
        || ctx.UsedNamesInRootScope.Contains name

    let getIdentUniqueName (com: Compiler) (ctx: Context) name =
        // Reserve the emitted Python name so tuple-match temporaries cannot shadow
        // existing bindings when camelCase is converted to snake_case.
        let name =
            match com.Options.Language with
            | Python -> Fable.Py.Naming.toPythonNaming name
            | _ -> name

        let sanitizeIdent =
            match com.Options.Language with
            | Python -> Fable.Py.Naming.sanitizeIdent
            | Dart -> Naming.sanitizeDartIdent
            | Rust -> Naming.sanitizeRustIdent
            | _ -> Naming.sanitizeJsIdent

        let name = (name, Naming.NoMemberPart) ||> sanitizeIdent (isUsedName ctx)

        ctx.UsedNamesInDeclarationScope.Add(name) |> ignore
        name

    let isUnit (typ: FSharpType) =
        let typ = nonAbbreviatedType typ

        if typ.HasTypeDefinition then
            typ.TypeDefinition.TryFullName = Some Types.unit
        else
            false

    let isByRefType (typ: FSharpType) =
        typ.HasTypeDefinition && typ.TypeDefinition.IsByRef
    // && ( typ.TypeDefinition.DisplayName = "byref" ||
    //      typ.TypeDefinition.DisplayName = "inref" ||
    //      typ.TypeDefinition.DisplayName = "outref")

    let isInRefType (typ: FSharpType) =
        typ.HasTypeDefinition && typ.TypeDefinition.DisplayName = "inref"

    let isByRefValue (value: FSharpMemberOrFunctionOrValue) =
        // Value type "this" is passed as inref, so it has to be excluded
        // (Note: the non-abbreviated type of inref and outref is byref)
        value.IsValue && not value.IsMemberThisValue && isByRefType value.FullType

    // F# reads struct fields through `inputRecord` and `spreadSrc` and never writes through them
    let isCompilerGeneratedByRefLocal (value: FSharpMemberOrFunctionOrValue) =
        value.IsCompilerGenerated
        && (value.CompiledName = "inputRecord" || value.CompiledName = "spreadSrc")
        && isByRefValue value

    let tryFindAttrib fullName (attributes: FSharpAttribute seq) =
        attributes
        |> Seq.tryPick (fun att ->
            match (nonAbbreviatedDefinition att.AttributeType).TryFullName with
            | Some fullName2 ->
                if fullName = fullName2 then
                    Some att
                else
                    None
            | None -> None
        )

    let hasAttrib attFullName (attributes: FSharpAttribute seq) =
        attributes
        |> Seq.exists (fun att ->
            match (nonAbbreviatedDefinition att.AttributeType).TryFullName with
            | Some attFullName2 -> attFullName = attFullName2
            | None -> false
        )

    // When compiling to TypeScript, we want to captuer classes that use the
    // [<Global>] attribute on the type and[<ParamObject>] on the constructors
    // so we can transform it into an interface

    let tryPickAttrib attFullNames (attributes: FSharpAttribute seq) =
        let attFullNames = Map attFullNames

        attributes
        |> Seq.tryPick (fun att ->
            match (nonAbbreviatedDefinition att.AttributeType).TryFullName with
            | Some fullName -> Map.tryFind fullName attFullNames
            | None -> None
        )

    let tryAttribConsArg (att: FSharpAttribute) index (defValue: 'T) (f: obj -> 'T option) =
        let consArgs = att.ConstructorArguments

        if consArgs.Count <= index then
            defValue
        else
            consArgs[index] |> snd |> f |> Option.defaultValue defValue

    let tryBoolean: obj -> bool option =
        function
        | (:? bool as x) -> Some x
        | _ -> None

    let tryString: obj -> string option =
        function
        | (:? string as x) -> Some x
        | _ -> None

    let tryDefinition (typ: FSharpType) =
        let typ = nonAbbreviatedType typ

        if typ.HasTypeDefinition then
            let tdef = typ.TypeDefinition
            Some(tdef, tdef.TryFullName)
        else
            None

    let getFsTypeFullName (typ: FSharpType) =
        match tryDefinition typ with
        | Some(_, Some fullName) -> fullName
        | _ -> Naming.unknown

    let isInline (memb: FSharpMemberOrFunctionOrValue) =
        match memb.InlineAnnotation with
        | FSharpInlineAnnotation.NeverInline
        | FSharpInlineAnnotation.OptionalInline -> false
        | FSharpInlineAnnotation.AlwaysInline
        | FSharpInlineAnnotation.AggressiveInline -> true

    let hasOwnSignatureFile (ent: FSharpEntity) =
        not ent.IsNamespace
        && (
            match ent.SignatureLocation with
            | None -> false
            | Some m -> m.FileName.EndsWith(".fsi", StringComparison.Ordinal)
        )

    let parentHasSignatureFile (declaringEntity: FSharpEntity option) =
        declaringEntity
        |> Option.map (fun ent -> hasOwnSignatureFile ent)
        |> Option.defaultValue false

    let topLevelBindingHiddenBySignatureFile (v: FSharpMemberOrFunctionOrValue) =
        v.IsModuleValueOrMember
        && not v.HasSignatureFile
        && parentHasSignatureFile v.DeclaringEntity

    let typeIsHiddenBySignatureFile (ent: FSharpEntity) =
        not (hasOwnSignatureFile ent) && parentHasSignatureFile ent.DeclaringEntity

    let isNotPrivate (memb: FSharpMemberOrFunctionOrValue) =
        if memb.IsCompilerGenerated then
            false
        elif topLevelBindingHiddenBySignatureFile memb then
            false
        else
            not memb.Accessibility.IsPrivate

    let isPublic (memb: FSharpMemberOrFunctionOrValue) =
        if memb.IsCompilerGenerated then
            false
        else
            memb.Accessibility.IsPublic

    let makeRange (r: Range) =
        SourceLocation.Create(
            start =
                {
                    line = r.StartLine
                    column = r.StartColumn
                },
            ``end`` =
                {
                    line = r.EndLine
                    column = r.EndColumn
                },
            // FCS file names can contain backslashes, Fable keys source files by normalized path
            file = Path.normalizePath r.FileName
        )

    let makeRangeFrom (fsExpr: FSharpExpr) = Some(makeRange fsExpr.Range)

    let unionCaseTag (com: IFableCompiler) (ent: FSharpEntity) (unionCase: FSharpUnionCase) =
        try
            // If the order of cases changes in the declaration, the tag has to change too.
            // Mark all files using the case tag as watch dependencies.
            com.AddWatchDependency(FsEnt.SourcePath ent)

            ent.UnionCases |> Seq.findIndex (fun uci -> unionCase.Name = uci.Name)
        with _ ->
            failwith $"Cannot find case %s{unionCase.Name} in %s{FsEnt.FullName ent}"

    /// Apply case rules to case name if there's no explicit compiled name or compiled value
    let transformStringEnum (rule: CaseRules) (unionCase: FSharpUnionCase) =
        match FsUnionCase.CompiledName unionCase, FsUnionCase.CompiledValue unionCase with
        | Some name, _ -> name |> makeStrConst
        | _, Some(CompiledValue.Boolean value) -> makeBoolConst value
        | _, Some(CompiledValue.Float value) -> makeFloatConst value
        | _, Some(CompiledValue.Integer value) -> makeIntConst value
        | _ ->
            match unionCase.Attributes |> tryFindAttrib Atts.emitAttr with
            | Some att ->
                let macro = tryAttribConsArg att 0 "" tryString

                let emitInfo: Fable.EmitInfo =
                    {
                        Macro = macro
                        IsStatement = false
                        CallInfo = Fable.CallInfo.Create()
                    }

                Fable.Emit(emitInfo, Fable.Any, None)
            | None -> Naming.applyCaseRule rule unionCase.Name |> makeStrConst

    // let isModuleMember (memb: FSharpMemberOrFunctionOrValue) =
    //     match memb.DeclaringEntity with
    //     | Some ent -> ent.IsFSharpModule
    //     | None -> true // Compiler-generated members

    /// Using memb.IsValue doesn't work for function values
    /// (e.g. `let ADD = adder()` when adder returns a function)
    let isModuleValueForDeclarations (memb: FSharpMemberOrFunctionOrValue) =
        memb.CurriedParameterGroups.Count = 0 && memb.GenericParameters.Count = 0

    // Mutable public values must be called as functions in JS (see #986)
    let isModuleValueCompiledAsFunction (com: Compiler) (memb: FSharpMemberOrFunctionOrValue) =
        match com.Options.Language with
        | Python
        | JavaScript
        | TypeScript -> memb.IsMutable && isNotPrivate memb
        | Rust -> true // always
        | Php
        | Dart
        | Beam -> false

    let isModuleValueForCalls com (declaringEntity: FSharpEntity) (memb: FSharpMemberOrFunctionOrValue) =
        declaringEntity.IsFSharpModule
        && isModuleValueForDeclarations memb
        && not (isModuleValueCompiledAsFunction com memb)

    let rec getAllInterfaceMembers (ent: FSharpEntity) =
        seq {
            yield! getMembersFunctionsAndValues ent

            for parent in ent.DeclaredInterfaces do
                match tryDefinition parent with
                | Some(e, _) -> yield! getAllInterfaceMembers e
                | None -> ()
        }

    /// Test if the name corresponds to this interface or anyone in its hierarchy
    let rec testInterfaceHierarchy interfaceFullName interfaceType =
        match tryDefinition interfaceType with
        | Some(e, Some fullName) ->
            if interfaceFullName = fullName then
                true
            else
                e.DeclaredInterfaces |> Seq.exists (testInterfaceHierarchy interfaceFullName)
        | _ -> false

    let hasParamArray (memb: FSharpMemberOrFunctionOrValue) =

        let hasParamArray (memb: FSharpMemberOrFunctionOrValue) =
            if memb.CurriedParameterGroups.Count <> 1 then
                false
            else
                let args = memb.CurriedParameterGroups[0]
                args.Count > 0 && args[args.Count - 1].IsParamArrayArg

        let hasParamSeq (memb: FSharpMemberOrFunctionOrValue) =
            Seq.tryLast memb.CurriedParameterGroups
            |> Option.bind Seq.tryLast
            |> Option.map (fun lastParam -> hasAttrib Atts.paramList lastParam.Attributes)
            |> Option.defaultValue false

        hasParamArray memb || hasParamSeq memb

    type UnionPattern =
        | OptionUnion of typ: FSharpType * isStruct: bool
        | ListUnion of FSharpType
        | ErasedUnion of tdef: FSharpEntity * genArgs: IList<FSharpType> * rule: CaseRules
        | ErasedUnionCase
        | TypeScriptTaggedUnion of tdef: FSharpEntity * genArgs: IList<FSharpType> * tagName: string * rule: CaseRules
        | StringEnum of tdef: FSharpEntity * rule: CaseRules
        | DiscriminatedUnion of tdef: FSharpEntity * genArgs: IList<FSharpType>

    let getUnionPattern (typ: FSharpType) (unionCase: FSharpUnionCase) : UnionPattern =
        let typ = nonAbbreviatedType typ

        let getCaseRule (att: FSharpAttribute) =
            match Seq.tryHead att.ConstructorArguments with
            | Some(_, (:? int as rule)) -> enum<CaseRules>(rule)
            | _ -> CaseRules.LowerFirst

        unionCase.Attributes
        |> Seq.tryPick (fun att ->
            match att.AttributeType.TryFullName with
            | Some Atts.erase -> Some ErasedUnionCase
            | _ -> None
        )
        |> Option.defaultWith (fun () ->
            match tryDefinition typ with
            | None -> failwith "Union without definition"
            | Some(tdef, fullName) ->
                match defaultArg fullName tdef.CompiledName with
                | Types.valueOption -> OptionUnion(typ.GenericArguments[0], true)
                | Types.option -> OptionUnion(typ.GenericArguments[0], false)
                | Types.list -> ListUnion typ.GenericArguments[0]
                | _ ->
                    tdef.Attributes
                    |> Seq.tryPick (fun att ->
                        match att.AttributeType.TryFullName with
                        | Some Atts.erase -> Some(ErasedUnion(tdef, typ.GenericArguments, getCaseRule att))
                        | Some Atts.stringEnum -> Some(StringEnum(tdef, getCaseRule att))
                        | Some Atts.tsTaggedUnion ->
                            match Seq.tryItem 0 att.ConstructorArguments, Seq.tryItem 1 att.ConstructorArguments with
                            | Some(_, (:? string as name)), None ->
                                Some(TypeScriptTaggedUnion(tdef, typ.GenericArguments, name, CaseRules.LowerFirst))
                            | Some(_, (:? string as name)), Some(_, (:? int as rule)) ->
                                Some(TypeScriptTaggedUnion(tdef, typ.GenericArguments, name, enum<CaseRules>(rule)))
                            | _ -> failwith "Invalid TypeScriptTaggedUnion attribute"
                        | _ -> None
                    )
                    |> Option.defaultValue (DiscriminatedUnion(tdef, typ.GenericArguments))
        )

    let tryGetFieldTag (com: Compiler) (memb: FSharpMemberOrFunctionOrValue) =
        if com.Options.Language = Dart && hasAttrib Atts.dartIsConst memb.Attributes then
            Some "const"
        else
            None

module Patterns =
    open FSharpExprPatterns
    open Helpers

    let inline (|Rev|) x = List.rev x
    let inline (|AsArray|) x = Array.ofSeq x
    let inline (|LazyValue|) (x: Lazy<'T>) = x.Value
    let inline (|Transform|) (com: IFableCompiler) ctx e = com.Transform(ctx, e)
    let inline (|FieldName|) (fi: FSharpField) = fi.Name

    [<return: Struct>]
    let (|CommonNamespace|_|) =
        function
        | (FSharpImplementationFileDeclaration.Entity(ent, subDecls)) :: restDecls when ent.IsNamespace ->
            let commonName = ent.CompiledName

            (Some subDecls, restDecls)
            ||> List.fold (fun acc decl ->
                match acc, decl with
                | (Some subDecls), (FSharpImplementationFileDeclaration.Entity(ent, subDecls2)) ->
                    if ent.CompiledName = commonName then
                        Some(subDecls @ subDecls2)
                    else
                        None
                | _ -> None
            )
            |> Option.map (fun subDecls -> ent, subDecls)
            |> ValueOption.ofOption
        | _ -> ValueNone

    let inline (|NonAbbreviatedType|) (t: FSharpType) = nonAbbreviatedType t

    let (|IgnoreAddressOf|) (expr: FSharpExpr) =
        match expr with
        | AddressOf value -> value
        | _ -> expr

    [<return: Struct>]
    let (|ArrayElementAddress|_|) (expr: FSharpExpr) =
        match expr with
        | ILAsm(asmCode, [ elementType ], [ arrayExpr; indexExpr ]) when
            asmCode.StartsWith("[I_ldelema", StringComparison.Ordinal)
            ->
            ValueSome(elementType, arrayExpr, indexExpr)
        | _ -> ValueNone

    [<return: Struct>]
    let (|TypeDefinition|_|) (NonAbbreviatedType t) =
        if t.HasTypeDefinition then
            ValueSome t.TypeDefinition
        else
            ValueNone

    /// DOES NOT check if the type is abbreviated, mainly intended to identify Fable.Core.Applicable
    [<return: Struct>]
    let (|FSharpExprTypeFullName|_|) (e: FSharpExpr) =
        let t = e.Type

        if t.HasTypeDefinition then
            match t.TypeDefinition.TryFullName with
            | Some n -> ValueSome n
            | None -> ValueNone
        else
            ValueNone

    let (|MemberFullName|) (memb: FSharpMemberOrFunctionOrValue) = memb.FullName

    [<return: Struct>]
    let (|UnionCaseTesterFor|_|) (memb: FSharpMemberOrFunctionOrValue) =
        match memb.DeclaringEntity with
        | Some ent when ent.IsFSharpUnion ->
            // if memb.IsUnionCaseTester then // insufficient, could be an interface member
            if
                memb.IsPropertyGetterMethod
                && not memb.IsDispatchSlot
                && not memb.IsOverrideOrExplicitInterfaceImplementation
                && memb.LogicalName.StartsWith("get_Is", StringComparison.Ordinal)
            then
                let unionCaseName = memb.LogicalName |> Naming.replacePrefix "get_Is" ""

                match ent.UnionCases |> Seq.tryFind (fun uc -> uc.Name = unionCaseName) with
                | Some uc -> ValueSome uc
                | None -> ValueNone
            else
                ValueNone
        | _ -> ValueNone

    [<return: Struct>]
    let (|RefType|_|) =
        function
        | TypeDefinition tdef as t when tdef.TryFullName = Some Types.refCell -> ValueSome t
        | _ -> ValueNone

    /// Detects AST pattern of "raise MatchFailureException()"
    [<return: Struct>]
    let (|RaisingMatchFailureExpr|_|) (expr: FSharpExpr) =
        match expr with
        | Call(None, methodInfo, [], [ _unitType ], [ value ]) ->
            match methodInfo.FullName with
            | "Microsoft.FSharp.Core.Operators.raise" ->
                match value with
                | NewRecord(recordType, [ Const(value, _valueT); _rangeFrom; _rangeTo ]) ->
                    match recordType.TypeDefinition.TryFullName with
                    | Some Types.matchFail -> ValueSome(value.ToString())
                    | _ -> ValueNone
                | _ -> ValueNone
            | _ -> ValueNone
        | _ -> ValueNone

    [<return: Struct>]
    let (|NestedLambda|_|) x =
        let rec nestedLambda args =
            function
            | Lambda(arg, body) -> nestedLambda (arg :: args) body
            | body -> List.rev args, body

        match x with
        | Lambda(arg, body) -> nestedLambda [ arg ] body |> ValueSome
        | _ -> ValueNone

    [<return: Struct>]
    let (|ForOf|_|) =
        function
        | Let((_, value, _), // Coercion to seq
              Let((_, Call(None, meth, _, [], []), _), TryFinally(WhileLoop(_, Let((ident, _, _), body), _), _, _, _)))
        | Let((_, Call(Some value, meth, _, [], []), _), TryFinally(WhileLoop(_, Let((ident, _, _), body), _), _, _, _)) when
            // Using only the compiled name is riskier but with the fullName we miss some cases
            // TODO: Check the return type of meth is or implements IEnumerator
            meth.CompiledName = "GetEnumerator"
            ->
            // when meth.FullName = "System.Collections.Generic.IEnumerable.GetEnumerator" ->
            ValueSome(ident, value, body)
        // optimized "for x in list"
        | Let((_, UnionCaseGet(value, typ, unionCase, field), _), WhileLoop(_, Let((ident, _, _), body), _)) when
            (getFsTypeFullName typ) = Types.list
            && unionCase.Name = "op_ColonColon"
            && field.Name = "Tail"
            ->
            ValueSome(ident, value, body)
        // optimized "for _x in list"
        | Let((ident, UnionCaseGet(value, typ, unionCase, field), _), WhileLoop(_, body, _)) when
            (getFsTypeFullName typ) = Types.list
            && unionCase.Name = "op_ColonColon"
            && field.Name = "Tail"
            ->
            ValueSome(ident, value, body)
        | _ -> ValueNone

    /// Matches an `int` range operator with a compile-time-constant step of +1 or -1,
    /// i.e. `start .. 1 .. stop` or `start .. -1 .. stop`. Any coercion to `seq` is stripped.
    /// Only ±1 int32 steps are matched, so the range lowers to a plain counted `for`
    /// (`Fable.ForLoop`), producing the same output as the `to`/`downto` forms.
    [<return: Struct>]
    let (|ConstStepIntRange|_|) (expr: FSharpExpr) =
        let rec stripCoerce =
            function
            | Coerce(_, inner) -> stripCoerce inner
            | e -> e

        match stripCoerce expr with
        | Call(None, meth, _, _, [ start; Const((:? int as step), _); stop ]) when
            meth.CompiledName = "op_RangeStep" && (step = 1 || step = -1)
            ->
            ValueSome(start, step, stop)
        | _ -> ValueNone

    /// A `for x in start .. ±1 .. stop do` loop, which F# does not lower to a fast
    /// counted loop (unlike `to`/`downto`) and would otherwise allocate a range
    /// sequence + enumerator. Yields the loop variable, bounds, step and body.
    ///
    /// F# desugars `for i in <range> do` to `let inputSequence = <range> in <for-of>`,
    /// so the range is bound one level above the enumerator loop matched by `ForOf`.
    [<return: Struct>]
    let (|ForOfConstStepRange|_|) =
        function
        | Let((seqVar, ConstStepIntRange(start, step, stop), _), ForOf(ident, Value enumeratedVar, body)) when
            seqVar.Equals(enumeratedVar)
            ->
            ValueSome(ident, start, step, stop, body)
        | _ -> ValueNone

    [<return: Struct>]
    let (|MutableArrayValue|_|) (expr: FSharpExpr) =
        let isMutableArray (v: FSharpMemberOrFunctionOrValue) =
            v.IsMutable
            && v.FullType.HasTypeDefinition
            && v.FullType.TypeDefinition.IsArrayType

        match expr with
        | Value v when isMutableArray v -> ValueSome v
        | Call(None, v, _, _, []) when isMutableArray v -> ValueSome v
        | _ -> ValueNone

    [<return: Struct>]
    let (|MutableArrayLengthMinusOne|_|) (expr: FSharpExpr) =
        let isDeclaredIn entityFullName (memb: FSharpMemberOrFunctionOrValue) =
            memb.DeclaringEntity
            |> Option.bind (fun ent -> ent.TryFullName)
            |> Option.exists ((=) entityFullName)

        match expr with
        | Call(None, minus, _, _, [ length; Const((:? int as one), _) ]) when
            minus.CompiledName = "op_Subtraction" && one = 1
            ->
            match length with
            | Call(None, memb, _, _, [ MutableArrayValue arr as arrExpr ]) when
                memb.CompiledName = "Length"
                && isDeclaredIn "Microsoft.FSharp.Collections.ArrayModule" memb
                ->
                ValueSome(arr, arrExpr, false)
            | Call(Some(MutableArrayValue arr as arrExpr), memb, _, _, []) when
                memb.CompiledName = "get_Length" && isDeclaredIn "System.Array" memb
                ->
                ValueSome(arr, arrExpr, true)
            | _ -> ValueNone
        | _ -> ValueNone

    [<return: Struct>]
    let (|ForInMutableArray|_|) =
        function
        | FastIntegerForLoop(Const _ as start,
                             (MutableArrayLengthMinusOne(arr, arrExpr, false) as limit),
                             Lambda(idx,
                                    Let((elemVar,
                                         (Call(None, getArray, _, _, [ MutableArrayValue arr'; Value idx' ]) as elemExpr),
                                         _),
                                        rest)),
                             true,
                             _,
                             _) when
            idx.IsCompilerGenerated
            && getArray.CompiledName = "GetArray"
            && arr.Equals(arr')
            && idx.Equals(idx')
            ->
            ValueSome(start, limit, arrExpr, idx, elemVar, elemExpr, rest)
        | _ -> ValueNone

    /// This matches the boilerplate generated for TryGetValue/TryParse/DivRem (see #154, or #1744)
    /// where the F# compiler automatically passes a byref arg and returns it as a tuple
    [<return: Struct>]
    let (|ByrefArgToTuple|_|) =
        function
        | Let((outArg1, (DefaultValue _ as def), _),
              NewTuple(_, [ Call(callee, memb, ownerGenArgs, membGenArgs, callArgs); Value outArg3 ])) when
            List.isMultiple callArgs && outArg1.IsCompilerGenerated && outArg1 = outArg3
            ->
            match List.splitLast callArgs with
            | callArgs, AddressOf(Value outArg2) when outArg1 = outArg2 ->
                ValueSome(callee, memb, ownerGenArgs, membGenArgs, callArgs @ [ def ])
            | _ -> ValueNone
        | _ -> ValueNone

    /// This matches the boilerplate generated for TryGetValue/TryParse/DivRem (--optimize+)
    [<return: Struct>]
    let (|ByrefArgToTupleOptimizedIf|_|) =
        function
        | Let((outArg1, (DefaultValue _ as def), _),
              IfThenElse(Call(callee, memb, ownerGenArgs, membGenArgs, callArgs), thenExpr, elseExpr)) when
            List.isMultiple callArgs && outArg1.IsCompilerGenerated
            ->
            match List.splitLast callArgs with
            | callArgs, AddressOf(Value outArg2) when outArg1 = outArg2 ->
                ValueSome(outArg1, callee, memb, ownerGenArgs, membGenArgs, callArgs @ [ def ], thenExpr, elseExpr)
            | _ -> ValueNone
        | _ -> ValueNone

    /// This matches another boilerplate generated for TryGetValue/TryParse/DivRem (--optimize+)
    [<return: Struct>]
    let (|ByrefArgToTupleOptimizedTree|_|) =
        function
        | Let((outArg1, (DefaultValue _ as def), _),
              DecisionTree(IfThenElse(Call(callee, memb, ownerGenArgs, membGenArgs, callArgs), thenExpr, elseExpr),
                           targetsExpr)) when List.isMultiple callArgs && outArg1.IsCompilerGenerated ->
            match List.splitLast callArgs with
            | callArgs, AddressOf(Value outArg2) when outArg1 = outArg2 ->
                ValueSome(
                    outArg1,
                    callee,
                    memb,
                    ownerGenArgs,
                    membGenArgs,
                    callArgs @ [ def ],
                    thenExpr,
                    elseExpr,
                    targetsExpr
                )
            | _ -> ValueNone
        | _ -> ValueNone

    /// This matches another boilerplate generated for TryGetValue/TryParse/DivRem (--crossoptimize-)
    [<return: Struct>]
    let (|ByrefArgToTupleOptimizedLet|_|) =
        function
        | Let((outArg1, (DefaultValue _ as def), _),
              Let((arg_0, Call(callee, memb, ownerGenArgs, membGenArgs, callArgs), _), restExpr)) when
            List.isMultiple callArgs && outArg1.IsCompilerGenerated
            ->
            match List.splitLast callArgs with
            | callArgs, AddressOf(Value outArg2) when outArg1 = outArg2 ->
                ValueSome(arg_0, outArg1, callee, memb, ownerGenArgs, membGenArgs, callArgs @ [ def ], restExpr)
            | _ -> ValueNone
        | _ -> ValueNone

    /// This matches the boilerplate generated to wrap .NET events from F#
    [<return: Struct>]
    let (|CreateEvent|_|) =
        function
        | Call(None,
               createEvent,
               _,
               _,
               [ Lambda(_eventDelegate, Call(Some callee, addEvent, [], [], [ Value _eventDelegate' ]))
                 Lambda(_eventDelegate2, Call(Some _callee2, _removeEvent, [], [], [ Value _eventDelegate2' ]))
                 Lambda(_callback,
                        NewDelegate(_,
                                    Lambda(_delegateArg0,
                                           Lambda(_delegateArg1,
                                                  Application(Value _callback',
                                                              [],
                                                              [ Value _delegateArg0'; Value _delegateArg1' ]))))) ]) when
            createEvent.FullName = Types.createEvent
            ->
            let eventName = addEvent.CompiledName.Replace("add_", "")

            match addEvent.DeclaringEntity with
            | Some klass ->
                klass.MembersFunctionsAndValues
                |> Seq.tryFind (fun m -> m.LogicalName = eventName)
                |> function
                    | Some memb -> ValueSome(callee, memb)
                    | _ -> ValueNone
            | _ -> ValueNone
        | _ -> ValueNone

    [<return: Struct>]
    let (|ConstructorCall|_|) =
        function
        | NewObject(baseCall, genArgs, baseArgs) -> ValueSome(baseCall, genArgs, baseArgs)
        | Call(None, baseCall, genArgs1, genArgs2, baseArgs) when baseCall.IsConstructor ->
            ValueSome(baseCall, genArgs1 @ genArgs2, baseArgs)
        | _ -> ValueNone

    [<return: Struct>]
    let (|StringOperatorCall|_|) =
        function
        | Call(None, memb, _, [ _ ], [ arg ]) when memb.FullName = "Microsoft.FSharp.Core.Operators.string" ->
            ValueSome arg
        | _ -> ValueNone

    // F# 11 lowers `$"a{x}b"` to `String.Concat("a", string x, "b")`, see dotnet/fsharp#19971
    [<return: Struct>]
    let (|StringConcatCall|_|) (fsExpr: FSharpExpr) =
        let isString (e: FSharpExpr) = getFsTypeFullName e.Type = Types.string

        match fsExpr with
        | Call(None, memb, _, _, args) when memb.FullName = "System.String.Concat" ->
            let pieces =
                match args with
                | [ NewArray(_, items) ] -> items
                | args -> args

            if not pieces.IsEmpty && List.forall isString pieces then
                ValueSome pieces
            else
                ValueNone
        | _ -> ValueNone

    [<return: Struct>]
    let (|OptimizedOperator|_|) (com: Compiler) fsExpr =
        if com.Options.OptimizeFSharpAst then
            match fsExpr with
            // work-around for optimized string operator (Operators.string)
            | Let((var, Call(None, memb, _, membArgTypes, membArgs), _),
                  DecisionTree(IfThenElse(_, _, IfThenElse(TypeTest(tt, Value vv), _, _)), _)) when
                var.FullName = "matchValue"
                && memb.FullName = "Microsoft.FSharp.Core.Operators.box"
                && vv.FullName = "matchValue"
                && (getFsTypeFullName tt) = "System.IFormattable"
                ->
                ValueSome(memb, None, "toString", membArgTypes, membArgs)
            // work-around for optimized hash operator (Operators.hash)
            | Call(Some expr, memb, _, [], [ Call(None, comp, [], [], []) ]) when
                memb.FullName.EndsWith(".GetHashCode", StringComparison.Ordinal)
                && comp.FullName = "Microsoft.FSharp.Core.LanguagePrimitives.GenericEqualityERComparer"
                ->
                ValueSome(memb, Some comp, "GenericHash", [ expr.Type ], [ expr ])
            // work-around for optimized equality operator (Operators.(=))
            | Call(Some e1, memb, _, [], [ Coerce(t2, e2); Call(None, comp, [], [], []) ]) when
                memb.FullName.EndsWith(".Equals", StringComparison.Ordinal)
                && t2.HasTypeDefinition
                && t2.TypeDefinition.CompiledName = "obj"
                && comp.FullName = "Microsoft.FSharp.Core.LanguagePrimitives.GenericEqualityComparer"
                ->
                ValueSome(memb, Some comp, "GenericEquality", [ e1.Type; e2.Type ], [ e1; e2 ])
            | _ -> ValueNone
        else
            ValueNone

    let inline (|FableType|) _com (ctx: Context) t = TypeHelpers.makeType ctx.GenericArgs t

module TypeHelpers =
    open Helpers
    open Patterns

    let genParamName (genParam: FSharpGenericParameter) =
        // Sometimes the names of user-declared and compiler-generated clash, see #1900 and https://github.com/dotnet/fsharp/issues/13062
        let name = genParam.Name.Replace("?", "$")

        let name =
            if genParam.IsCompilerGenerated then
                "$" + name
            else
                name

        match Compiler.Language with
        // In Dart we cannot have the same generic name as a variable or argument, so we add $ to reduce the probabilities of conflict
        // Other solutions would be to add generic names to the name deduplication context or enforce Dart case conventions:
        // Pascal case for types and camel case for variables
        | Dart -> "$" + name
        | _ -> name

    let resolveGenParam withConstraints ctxTypeArgs (genParam: FSharpGenericParameter) =
        let name = genParamName genParam

        match Map.tryFind name ctxTypeArgs with
        | None ->
            let constraints =
                if withConstraints then
                    FsGenParam.Constraints genParam |> Seq.toList
                else
                    []

            Fable.GenericParam(name, genParam.IsMeasure, constraints)
        | Some typ -> typ

    let resolveTypeLambdaGenArgs (ctx: Context) genArgs lambda =
        match lambda with
        | FSharpExprPatterns.Lambda(arg, body) -> ctx // leave lambda context as is
        | _ ->
            // if not a lambda, resolve the type args not already in context to Fable.Any
            let newGenArgs = genArgs |> List.map (fun arg -> genParamName arg, Fable.Any)

            let newCtxGenArgs =
                (ctx.GenericArgs, newGenArgs)
                ||> List.fold (fun map (k, v) ->
                    if Map.containsKey k map then
                        map
                    else
                        Map.add k v map
                )

            { ctx with GenericArgs = newCtxGenArgs }

    // Filter measure generic arguments here? (for that we need to pass the compiler, which needs a bigger refactoring)
    // Currently for Dart we're doing it in the Fable2Dart step
    let makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs (genArgs: FSharpType seq) =
        genArgs
        |> Seq.mapToList (fun genArg ->
            if genArg.IsGenericParameter then
                resolveGenParam withConstraints ctxTypeArgs genArg.GenericParameter
            else
                makeTypeWithConstraints withConstraints ctxTypeArgs genArg
        )

    let makeTypeGenArgs ctxTypeArgs (genArgs: FSharpType seq) =
        makeTypeGenArgsWithConstraints true ctxTypeArgs genArgs

    let makeTypeFromDelegate withConstraints ctxTypeArgs (genArgs: IList<FSharpType>) (tdef: FSharpEntity) =
        let invokeArgs () =
            let invokeMember =
                tdef.MembersFunctionsAndValues |> Seq.find (fun f -> f.DisplayName = "Invoke")

            invokeMember.CurriedParameterGroups[0] |> Seq.map (fun p -> p.Type), invokeMember.ReturnParameter.Type

        let argTypes, returnType =
            try
                // tdef.FSharpDelegateSignature doesn't work with System.Func & friends
                if tdef.IsFSharp then
                    tdef.FSharpDelegateSignature.DelegateArguments |> Seq.map snd,
                    tdef.FSharpDelegateSignature.DelegateReturnType
                else
                    invokeArgs ()
            with _ ->
                invokeArgs ()

        let genArgs =
            Seq.zip (tdef.GenericParameters |> Seq.map genParamName) genArgs |> Map

        let resolveType (t: FSharpType) =
            if t.IsGenericParameter then
                Map.find (genParamName t.GenericParameter) genArgs
            else
                t

        let returnType =
            returnType |> resolveType |> makeTypeWithConstraints withConstraints ctxTypeArgs

        let argTypes =
            argTypes
            |> Seq.map (resolveType >> makeTypeWithConstraints withConstraints ctxTypeArgs)
            |> Seq.toList
            |> function
                | [ Fable.Unit ] -> []
                | argTypes -> argTypes

        Fable.DelegateType(argTypes, returnType)

    let numberTypes =
        dict
            [
                Types.int8, Int8
                Types.uint8, UInt8
                Types.int16, Int16
                Types.uint16, UInt16
                Types.int32, Int32
                Types.uint32, UInt32
                Types.int64, Int64
                Types.uint64, UInt64
                Types.int128, Int128
                Types.uint128, UInt128
                Types.nativeint, NativeInt
                Types.unativeint, UNativeInt
                Types.float16, Float16
                Types.float32, Float32
                Types.float64, Float64
                Types.decimal, Decimal
                Types.bigint, BigInt
            ]

    let numbersWithMeasure =
        dict
            [
                "Microsoft.FSharp.Core.sbyte`1", Int8
                "Microsoft.FSharp.Core.byte`1", UInt8
                "FSharp.UMX.byte`1", UInt8
                "Microsoft.FSharp.Core.int16`1", Int16
                "Microsoft.FSharp.Core.uint16`1", UInt16
                "Microsoft.FSharp.Core.int`1", Int32
                "Microsoft.FSharp.Core.uint`1", UInt32
                "Microsoft.FSharp.Core.int64`1", Int64
                "Microsoft.FSharp.Core.uint64`1", UInt64
                "FSharp.UMX.uint64`1", UInt64
                "Microsoft.FSharp.Core.nativeint`1", NativeInt
                "Microsoft.FSharp.Core.unativeint`1", UNativeInt
                "Microsoft.FSharp.Core.float32`1", Float32
                "Microsoft.FSharp.Core.float`1", Float64
                "Microsoft.FSharp.Core.decimal`1", Decimal
            ]

    // FCS doesn't expose the abbreviated type of a MeasureAnnotatedAbbreviation,
    // so we need to hard-code FSharp.UMX types
    let runtimeTypesWithMeasure =
        dict
            [
                "FSharp.UMX.bool`1", Choice1Of2 Fable.Boolean
                "FSharp.UMX.string`1", Choice1Of2 Fable.String
                "FSharp.UMX.Guid`1", Choice2Of2 Types.guid
                "FSharp.UMX.TimeSpan`1", Choice2Of2 Types.timespan
                "FSharp.UMX.TimeOnly`1", Choice2Of2 Types.timeOnly
                "FSharp.UMX.DateTime`1", Choice2Of2 Types.datetime
                "FSharp.UMX.DateTimeOffset`1", Choice2Of2 Types.datetimeOffset
                "FSharp.UMX.DateOnly`1", Choice2Of2 Types.dateOnly
            ]

    let private getMeasureFullName (genArgs: IList<FSharpType>) =
        if genArgs.Count > 0 then
            // TODO: Check it's effectively measure?
            // TODO: Raise error if we cannot get the measure fullName?
            match tryDefinition genArgs[0] with
            | Some(_, Some fullName) ->
                // Not sure why, but when precompiling F# changes measure types to MeasureProduct<'M, MeasureOne>
                match fullName with
                | Types.measureProduct2 ->
                    match
                        (nonAbbreviatedType genArgs[0]).GenericArguments
                        |> Seq.map (tryDefinition >> Option.bind snd)
                        |> List.ofSeq
                    with
                    // TODO: generalize it to support aggregate units such as <m/s> or more complex
                    | [ Some measure; Some Types.measureOne ] -> measure
                    | _ -> fullName
                | _ -> fullName
            | _ -> Naming.unknown
        else
            Naming.unknown

    let private makeDeclaredType assemblyName genArgs fullName =
        let entRef: Fable.EntityRef =
            {
                FullName = fullName
                Path = Fable.CoreAssemblyName assemblyName
            }

        Fable.DeclaredType(entRef, genArgs)

    let private makeRuntimeType genArgs fullName =
        makeDeclaredType "System.Runtime" genArgs fullName

    let private makeFSharpCoreType genArgs fullName =
        makeDeclaredType "FSharp.Core" genArgs fullName

    let private makeRuntimeTypeWithMeasure (genArgs: IList<FSharpType>) fullName =
        let genArgs = [ getMeasureFullName genArgs |> Fable.Measure ]
        makeRuntimeType genArgs fullName

    let makeTypeFromDef withConstraints ctxTypeArgs (genArgs: IList<FSharpType>) (tdef: FSharpEntity) =
        if tdef.IsArrayType then
            let genArg =
                makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs |> List.head

            match tdef.ArrayRank with
            | 1 -> Fable.Array(genArg, Fable.MutableArray)
            | rank -> Fable.MultiArray(genArg, rank)
        elif tdef.IsDelegate then
            makeTypeFromDelegate withConstraints ctxTypeArgs genArgs tdef
        elif tdef.IsEnum then
            // F# seems to include a field with this name in the underlying type
            let numberKind =
                tdef.FSharpFields
                |> Seq.tryPick (fun fi ->
                    match fi.Name with
                    | "value__" when fi.FieldType.HasTypeDefinition ->
                        match FsEnt.FullName fi.FieldType.TypeDefinition with
                        | DicContains numberTypes kind -> Some kind
                        | _ -> None
                    | _ -> None
                )
                |> Option.defaultValue Int32

            let info = FsEnt.Ref tdef |> Fable.NumberInfo.IsEnum
            Fable.Number(numberKind, info)
        else
            match FsEnt.FullName tdef with
            // Fable "primitives"
            | Types.object -> Fable.Any
            | Types.unit -> Fable.Unit
            | Types.bool -> Fable.Boolean
            | Types.char -> Fable.Char
            | Types.string -> Fable.String
            | Types.regex -> Fable.Regex
            | Types.type_ -> Fable.MetaType
            | Types.nullable ->
                Fable.Nullable(makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs |> List.head, true)
            | Types.valueOption ->
                Fable.Option(makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs |> List.head, true)
            | Types.option ->
                Fable.Option(makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs |> List.head, false)
            | Types.resizeArray ->
                Fable.Array(
                    makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs |> List.head,
                    Fable.ResizeArray
                )
            | Types.list ->
                makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs
                |> List.head
                |> Fable.List
            | DicContains numberTypes kind -> Fable.Number(kind, Fable.NumberInfo.Empty)
            | DicContains numbersWithMeasure kind ->
                let info = getMeasureFullName genArgs |> Fable.NumberInfo.IsMeasure

                Fable.Number(kind, info)
            | DicContains runtimeTypesWithMeasure choice ->
                match choice with
                | Choice1Of2 t -> t
                | Choice2Of2 fullName -> makeRuntimeTypeWithMeasure genArgs fullName
            | fullName when tdef.IsMeasure -> Fable.Measure fullName
            // A `[<StringEnum>]` value *is* a string at runtime, so the type follows the
            // representation. Not on TypeScript, which keeps the literal-union type, and not on
            // Beam, where the cases compile to atoms instead of binaries (see
            // `transformStringEnumAsAtom`) — calling it a string there would make `string x`
            // erase to a no-op and hand an atom to code expecting a binary.
            | _ when
                hasAttrib Atts.stringEnum tdef.Attributes
                && Compiler.Language <> TypeScript
                && Compiler.Language <> Beam
                ->
                Fable.String
            | _ ->
                let genArgs = makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs genArgs

                Fable.DeclaredType(FsEnt.Ref tdef, genArgs)

    let rec makeTypeWithConstraints withConstraints (ctxTypeArgs: Map<string, Fable.Type>) (NonAbbreviatedType t) =
        let typ =
            // Generic parameter (try to resolve for inline functions)
            if t.IsGenericParameter then
                resolveGenParam withConstraints ctxTypeArgs t.GenericParameter
            // Tuple
            elif t.IsTupleType then
                let genArgs =
                    makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs t.GenericArguments

                Fable.Tuple(genArgs, t.IsStructTupleType)
            // Function
            elif t.IsFunctionType then
                let argType =
                    makeTypeWithConstraints withConstraints ctxTypeArgs t.GenericArguments[0]

                let returnType =
                    makeTypeWithConstraints withConstraints ctxTypeArgs t.GenericArguments[1]

                Fable.LambdaType(argType, returnType)
            elif t.IsAnonRecordType then
                let genArgs =
                    makeTypeGenArgsWithConstraints withConstraints ctxTypeArgs t.GenericArguments

                let fields = t.AnonRecordTypeDetails.SortedFieldNames

                let isStruct =
                    match t.BaseType with
                    | Some typ -> (getFsTypeFullName typ) = Types.valueType
                    | None -> false

                Fable.AnonymousRecordType(fields, genArgs, isStruct)
            elif t.HasTypeDefinition then
                // No support for provided types when compiling FCS+Fable to JS
#if !FABLE_COMPILER
                // TODO: Discard provided generated types too?
                if t.TypeDefinition.IsProvidedAndErased then
                    Fable.Any
                else
#endif
                makeTypeFromDef withConstraints ctxTypeArgs t.GenericArguments t.TypeDefinition
            elif t.IsMeasureType then
                Fable.Measure ""
            else
                Fable.Any // failwithf "Unexpected non-declared F# type: %A" t

        if
            Compiler.CheckNulls && t.HasNullAnnotation // || t.IsNullAmbivalent
        then
            Fable.Nullable(typ, false)
        else
            typ

    let makeType (ctxTypeArgs: Map<string, Fable.Type>) t =
        makeTypeWithConstraints true ctxTypeArgs t

    let tryGetBaseEntity (tdef: FSharpEntity) : (FSharpEntity * IList<FSharpType>) option =
        match tdef.BaseType with
        | Some(TypeDefinition baseEnt as baseType) when baseEnt.TryFullName <> Some Types.object ->
            Some(baseEnt, baseType.GenericArguments)
        | _ -> None

    let rec tryFindBaseEntity (filter: FSharpEntity -> bool) (tdef: FSharpEntity) =
        tryGetBaseEntity tdef
        |> Option.bind (fun (baseEnt, _) ->
            if filter baseEnt then
                Some baseEnt
            else
                tryFindBaseEntity filter baseEnt
        )

    let getArgTypes _com (memb: FSharpMemberOrFunctionOrValue) =
        // FSharpParameters don't contain the `this` arg
        Seq.concat memb.CurriedParameterGroups
        // The F# compiler "untuples" the args in methods
        |> Seq.map (fun x -> makeType Map.empty x.Type)
        |> Seq.toList

    let isAbstract (ent: FSharpEntity) =
        hasAttrib Atts.abstractClass ent.Attributes

    let tryGetXmlDoc =
        function
        | FSharpXmlDoc.FromXmlText(xmlDoc) -> xmlDoc.GetXmlText() |> Some
        | _ -> None

    let tryGetInterfaceTypeFromMethod (memb: FSharpMemberOrFunctionOrValue) =
        if
            memb.IsOverrideOrExplicitInterfaceImplementation
            && memb.ImplementedAbstractSignatures.Count > 0
        then
            nonAbbreviatedType memb.ImplementedAbstractSignatures[0].DeclaringType |> Some
        else
            None

    let tryGetInterfaceDefinitionFromMethod (memb: FSharpMemberOrFunctionOrValue) =
        if
            memb.IsOverrideOrExplicitInterfaceImplementation
            && memb.ImplementedAbstractSignatures.Count > 0
        then
            let t = nonAbbreviatedType memb.ImplementedAbstractSignatures[0].DeclaringType

            if t.HasTypeDefinition then
                Some t.TypeDefinition
            else
                None
        else
            None

    let tryFindMember (ent: Fable.Entity) genArgs compiledName isInstance (argTypes: Fable.Type list) =
        match ent with
        | :? FsEnt as entity -> entity.TryFindMember(compiledName, isInstance, List.toArray argTypes, genArgs) //, searchHierarchy=true)
        | _ -> None

    let resolvesStaticInterfaceCalls (language: Language) = language <> Rust

    let tryFindStaticInterfaceImplName (ent: Fable.Entity) (isSlot: string -> string -> bool) =
        match ent with
        | :? FsEnt as ent ->
            ent.FSharpEntity.MembersFunctionsAndValues
            |> Seq.tryFind (fun m ->
                not m.IsInstanceMember
                && m.IsOverrideOrExplicitInterfaceImplementation
                && m.ImplementedAbstractSignatures
                   |> Seq.exists (fun s ->
                       let t = nonAbbreviatedType s.DeclaringType
                       t.HasTypeDefinition && isSlot t.TypeDefinition.FullName s.Name
                   )
            )
            |> Option.map _.CompiledName
        | _ -> None

    let tryFindAbstractMember
        (com: IFableCompiler)
        (ent: FSharpEntity)
        (compiledName: string)
        (isInstance: bool)
        (argTypes: Fable.Type array option)
        (returnType: Fable.Type option)
        =
        let entRef = FsEnt.Ref ent

        com.TryGetEntity(entRef)
        |> Option.bind (fun ent ->
            match ent with
            | :? FsEnt as entity ->
                entity.TryFindMember(
                    compiledName,
                    isInstance,
                    ?argTypes = argTypes,
                    requireDispatchSlot = true,
                    ?returnType = returnType
                )
            | _ -> None
        )

    let tryFindImplementedStaticSlot (com: IFableCompiler) (memb: FSharpMemberOrFunctionOrValue) =
        memb.ImplementedAbstractSignatures
        |> Seq.tryHead
        |> Option.bind (fun sign ->
            tryDefinition sign.DeclaringType
            |> Option.bind (fun (slotEntity, _) ->
                let paramTypes =
                    if sign.AbstractArguments.Count = 1 then
                        sign.AbstractArguments[0]
                        |> Seq.map (fun p -> makeType Map.empty p.Type)
                        |> Seq.toArray
                        |> Some
                    else
                        None

                tryFindAbstractMember com slotEntity sign.Name false paramTypes None
                |> Option.map (fun slot -> slotEntity, slot)
            )
        )

    let tryFindWitness (ctx: Context) argTypes isInstance traitName =
        ctx.Witnesses
        |> List.tryFind (fun w ->
            w.TraitName = traitName
            && w.IsInstance = isInstance
            && listEquals (typeEquals false) argTypes w.ArgTypes
        )

    // Enhanced version that handles multiple witnesses for the same trait
    // by using source type information to pick the correct one
    let tryFindWitnessWithSourceTypes (ctx: Context) sourceTypes argTypes isInstance traitName =
        let matchingWitnesses =
            ctx.Witnesses
            |> List.filter (fun w ->
                w.TraitName = traitName
                && w.IsInstance = isInstance
                && listEquals (typeEquals false) argTypes w.ArgTypes
            )

        match matchingWitnesses with
        | [] -> None
        | [ single ] -> Some single
        | multiple ->
            // Multiple witnesses match by trait name and arg types.
            // Use the source type to derive the original generic parameter name, then find
            // the witness tagged with that name.
            //
            // Two cases:
            // 1. sourceTypes contains a raw GenericParam (e.g. when compiling an inline function
            //    whose body is not yet specialized): extract the param name directly.
            // 2. sourceTypes contains a resolved DeclaredType (e.g. 'b was resolved to TestTypeB
            //    via ctx.GenericArgs before being passed here): reverse-lookup in ctx.GenericArgs
            //    to recover the original param name ("b").
            let genParamName =
                match sourceTypes with
                | [ Fable.GenericParam(name, _, _) ] -> Some name
                | [ resolvedType ] ->
                    // Reverse-lookup: find the generic param name whose resolved type matches
                    ctx.GenericArgs
                    |> Map.tryFindKey (fun _paramName paramType -> typeEquals false paramType resolvedType)
                | _ -> None

            multiple
            |> List.tryFind (fun w ->
                match genParamName, w.GenericParamName with
                | Some gpName, Some wGpName -> gpName = wGpName
                | _ -> false
            )
            |> Option.orElse (List.tryHead multiple)

module Identifiers =
    open Helpers
    open TypeHelpers

    let isMutableOrByRefValue (fsRef: FSharpMemberOrFunctionOrValue) =
        (fsRef.IsMutable || isByRefValue fsRef)
        && not (
            fsRef.IsCompilerGenerated
            && (fsRef.CompiledName = "copyOfStruct" || fsRef.CompiledName = "inputRecord")
        )

    let makeIdentFrom (com: IFableCompiler) (ctx: Context) (fsRef: FSharpMemberOrFunctionOrValue) : Fable.Ident =
        let part = Naming.NoMemberPart

        let name =
            // The F# compiler sometimes adds a numeric suffix. Remove it because it's not deterministic.
            // See https://github.com/fable-compiler/Fable/issues/2869#issuecomment-1169574962
            if fsRef.IsCompilerGenerated then
                // Regex.Replace(fsRef.CompiledName, @"\d+$", "", RegexOptions.Compiled)
                fsRef.CompiledName.TrimEnd([| '0'; '1'; '2'; '3'; '4'; '5'; '6'; '7'; '8'; '9' |])
            else
                fsRef.CompiledName

        let sanitizedName =
            match com.Options.Language with
            | Python ->
                let name = Fable.Py.Naming.toPythonNaming name

                Fable.Py.Naming.sanitizeIdent
                    (fun name -> isUsedName ctx name || Fable.Py.Naming.pyBuiltins.Contains name)
                    name
                    part
            | Rust -> Naming.sanitizeRustIdent (isUsedName ctx) (name |> cleanNameAsRustIdentifier) part
            | Dart -> Naming.sanitizeDartIdent (isUsedName ctx) name part
            | _ -> Naming.sanitizeJsIdent (isUsedName ctx) name part

        let isMutable =
            match com.Options.Language with
            | Rust -> isMutableOrByRefValue fsRef // non-compiler-generated mutable or byref value
            | _ -> fsRef.IsMutable

        ctx.UsedNamesInDeclarationScope.Add(sanitizedName) |> ignore
        let r = makeRange fsRef.DeclarationLocation

        let r =
            SourceLocation.Create(start = r.start, ``end`` = r.``end``, ?file = r.File, displayName = fsRef.DisplayName)

        {
            Name = sanitizedName
            Type = makeType ctx.GenericArgs fsRef.FullType
            IsThisArgument = fsRef.IsMemberThisValue
            IsCompilerGenerated = fsRef.IsCompilerGenerated
            IsMutable = isMutable
            Range = Some r
            IsInlineIfLambda =
                fsRef.Attributes
                |> Seq.exists (fun attr -> attr.AttributeType.FullName = Atts.inlineIfLambda)
        }

    let putIdentInScope com ctx (fsRef: FSharpMemberOrFunctionOrValue) value : Context * Fable.Ident =
        let ident = makeIdentFrom com ctx fsRef
        { ctx with Scope = (Some fsRef, ident, value) :: ctx.Scope }, ident

    let (|PutIdentInScope|) com ctx fsRef = putIdentInScope com ctx fsRef None

    let identWithRange r (ident: Fable.Ident) =
        let originalName = ident.Range |> Option.bind (fun r -> r.identifierName)

        { ident with Range = r |> Option.map (fun r -> { r with identifierName = originalName }) }

    let tryGetValueFromScope (ctx: Context) (fsRef: FSharpMemberOrFunctionOrValue) =
        ctx.Scope
        |> List.tryPick (fun (fsRef', _ident, value) ->
            fsRef' |> Option.filter fsRef.Equals |> Option.bind (fun _ -> value)
        )

    let tryGetIdentFromScopeIf (ctx: Context) r typ predicate =
        ctx.Scope
        |> List.tryPick (fun (fsRef, ident, _) ->
            fsRef
            |> Option.filter predicate
            |> Option.map (fun _ ->
                let ident = identWithRange r ident

                let ident =
                    match typ with
                    | Some t -> { ident with Type = t }
                    | None -> ident

                Fable.IdentExpr ident
            )
        )

    /// Get corresponding identifier to F# value in current scope
    let tryGetIdentFromScope (ctx: Context) r typ (fsRef: FSharpMemberOrFunctionOrValue) =
        tryGetIdentFromScopeIf ctx r typ fsRef.Equals

    let renameBoundIdentsAndGetNames (ctx: Context) (expr: Fable.Expr) =
        let declared = HashSet<string>()

        let bind (isQuoted: bool) (env: Map<string, string>) (ident: Fable.Ident) =
            if isQuoted then
                ident, Map.remove ident.Name env
            else
                let name = Naming.preventConflicts (isUsedName ctx) ident.Name
                ctx.UsedNamesInDeclarationScope.Add(name) |> ignore
                declared.Add(name) |> ignore
                { ident with Name = name }, Map.add ident.Name name env

        let rec rename (isQuoted: bool) (env: Map<string, string>) (expr: Fable.Expr) =
            expr
            |> visitFromOutsideIn (
                function
                | Fable.IdentExpr ident ->
                    match Map.tryFind ident.Name env with
                    | Some name -> Fable.IdentExpr { ident with Name = name } |> Some
                    | None -> None
                // A `let rec` with one binding is a Fable.Let, its value can reference the ident
                | Fable.Let(ident, value, body) ->
                    let ident, env = bind isQuoted env ident
                    Fable.Let(ident, rename isQuoted env value, rename isQuoted env body) |> Some
                | Fable.LetRec(bindings, body) ->
                    let idents, env = List.mapFold (bind isQuoted) env (List.map fst bindings)

                    let bindings =
                        List.map2 (fun ident (_, value) -> ident, rename isQuoted env value) idents bindings

                    Fable.LetRec(bindings, rename isQuoted env body) |> Some
                | Fable.Lambda(arg, body, name) ->
                    let arg, env = bind isQuoted env arg
                    Fable.Lambda(arg, rename isQuoted env body, name) |> Some
                | Fable.Delegate(args, body, name, tags) ->
                    let args, env = List.mapFold (bind isQuoted) env args
                    Fable.Delegate(args, rename isQuoted env body, name, tags) |> Some
                | Fable.ForLoop(ident, start, limit, body, isUp, r) ->
                    let start = rename isQuoted env start
                    let limit = rename isQuoted env limit
                    let ident, env = bind isQuoted env ident
                    Fable.ForLoop(ident, start, limit, rename isQuoted env body, isUp, r) |> Some
                | Fable.TryCatch(body, Some(ident, handler), finalizer, r) ->
                    let body = rename isQuoted env body
                    let finalizer = Option.map (rename isQuoted env) finalizer
                    let ident, env = bind isQuoted env ident

                    Fable.TryCatch(body, Some(ident, rename isQuoted env handler), finalizer, r)
                    |> Some
                | Fable.DecisionTree(expr, targets) ->
                    let expr = rename isQuoted env expr

                    let targets =
                        targets
                        |> List.map (fun (idents, target) ->
                            let idents, env = List.mapFold (bind isQuoted) env idents
                            idents, rename isQuoted env target
                        )

                    Fable.DecisionTree(expr, targets) |> Some
                | Fable.ObjectExpr(members, typ, baseCall) ->
                    let baseCall = Option.map (rename isQuoted env) baseCall

                    let members =
                        members
                        |> List.map (fun m ->
                            let args, env = List.mapFold (bind isQuoted) env m.Args

                            { m with
                                Args = args
                                Body = rename isQuoted env m.Body
                            }
                        )

                    Fable.ObjectExpr(members, typ, baseCall) |> Some
                | Fable.Quote(expr, isTyped, r) -> Fable.Quote(rename true env expr, isTyped, r) |> Some
                | Fable.Unresolved(kind, typ, r) ->
                    let kind =
                        match kind with
                        | Fable.UnresolvedTraitCall(sourceTypes, traitName, isInstance, argTypes, argExprs) ->
                            let argExprs = List.map (rename isQuoted env) argExprs
                            Fable.UnresolvedTraitCall(sourceTypes, traitName, isInstance, argTypes, argExprs)
                        | Fable.UnresolvedReplaceCall(thisArg, args, info, attachedCall) ->
                            Fable.UnresolvedReplaceCall(
                                Option.map (rename isQuoted env) thisArg,
                                List.map (rename isQuoted env) args,
                                info,
                                Option.map (rename isQuoted env) attachedCall
                            )
                        | Fable.UnresolvedInlineCall(memberUniqueName, witnesses, callee, info) ->
                            let info =
                                { info with
                                    ThisArg = Option.map (rename isQuoted env) info.ThisArg
                                    Args = List.map (rename isQuoted env) info.Args
                                }

                            Fable.UnresolvedInlineCall(
                                memberUniqueName,
                                witnesses,
                                Option.map (rename isQuoted env) callee,
                                info
                            )

                    Fable.Unresolved(kind, typ, r) |> Some
                | Fable.TryCatch(_, None, _, _)
                | Fable.Call _
                | Fable.CurriedApply _
                | Fable.DecisionTreeSuccess _
                | Fable.Emit _
                | Fable.Extended _
                | Fable.Get _
                | Fable.Import _
                | Fable.Operation _
                | Fable.Sequential _
                | Fable.Set _
                | Fable.Test _
                | Fable.TypeCast _
                | Fable.Value _
                | Fable.WhileLoop _
                | Fable.IfThenElse _ -> None
            )

        let expr = rename false Map.empty expr
        expr, Set.ofSeq declared

    let renameBoundIdents (ctx: Context) (expr: Fable.Expr) =
        renameBoundIdentsAndGetNames ctx expr |> fst

module Util =
    open Helpers
    open Patterns
    open TypeHelpers
    open Identifiers

    let rec private isSameValueRead (expected: Fable.Expr) (actual: Fable.Expr) =
        match expected, actual with
        | Fable.IdentExpr i1, Fable.IdentExpr i2 -> i1.Name = i2.Name
        | Fable.Import(i1, _, _), Fable.Import(i2, _, _) -> i1.Selector = i2.Selector && i1.Path = i2.Path
        | Fable.Call(callee1, info1, _, _), Fable.Call(callee2, info2, _, _) ->
            List.isEmpty info1.Args
            && List.isEmpty info2.Args
            && Option.isNone info1.ThisArg
            && Option.isNone info2.ThisArg
            && isSameValueRead callee1 callee2
        | _ -> false

    let replaceValueRead (value: Fable.Expr) (replacement: Fable.Expr) (expr: Fable.Expr) =
        expr
        |> visitFromOutsideIn (fun e ->
            if isSameValueRead value e then
                Some replacement
            else
                None
        )

    let isUnitArg (ident: Fable.Ident) =
        ident.IsCompilerGenerated && ident.Type = Fable.Unit
    // && (ident.DisplayName.StartsWith("unitVar") || ident.DisplayName.Contains("@"))

    let discardUnitArg (args: Fable.Ident list) =
        match args with
        | [] -> []
        | [ arg ] when isUnitArg arg -> []
        | [ thisArg; arg ] when thisArg.IsThisArgument && isUnitArg arg -> [ thisArg ]
        | args -> args

    let dropUnitCallArg
        (com: Compiler)
        (args: Fable.Expr list)
        (argTypes: Fable.Type list)
        (memberRef: Fable.MemberRef option)
        =
        let parameters =
            match memberRef with
            | Some(Fable.MemberRef(declaringEntity, memberInfo)) ->
                memberRef
                |> Option.bind com.TryGetMember
                |> Option.map (fun memb -> memb.CurriedParameterGroups |> List.concat)
                |> Option.defaultValue []
            | _ -> []

        match args, argTypes, parameters with
        | [ MaybeCasted(Fable.Value(Fable.UnitConstant, _)) ], [ Fable.GenericParam _ ], _ -> args // keep generic unit args
        | [ MaybeCasted(Fable.Value(Fable.UnitConstant, _)) ], [ Fable.Unit ], [ p ] when p.Name.IsSome -> args // keep named unit args
        | [ MaybeCasted(Fable.Value(Fable.UnitConstant, _)) ], [ argType ], _ when argType <> Fable.Unit -> args
        | [ MaybeCasted(Fable.Value(Fable.UnitConstant, _)) ], _, _ -> []
        | [ Fable.IdentExpr ident ], _, _ when isUnitArg ident -> []
        | _ -> args

    let unboxBoxedArgs (args: Fable.Expr list) =
        let rec unboxBoxedArg =
            function
            | Fable.TypeCast(expr, Fable.Any) -> unboxBoxedArg expr
            | arg -> arg

        args |> List.map unboxBoxedArg

    let makeFunctionArgs com ctx (args: FSharpMemberOrFunctionOrValue list) =
        let ctx, args =
            ((ctx, []), args)
            ||> List.fold (fun (ctx, accArgs) var ->
                let newContext, arg = putIdentInScope com ctx var None
                newContext, arg :: accArgs
            )

        ctx, List.rev args

    let bindMemberArgs com ctx (args: FSharpMemberOrFunctionOrValue list list) =
        // The F# compiler "untuples" the args in methods
        let args = List.concat args

        let ctx, thisArg, args =
            match args with
            | firstArg :: restArgs when firstArg.IsMemberThisValue ->
                let ctx, thisArg = putIdentInScope com ctx firstArg None
                let thisArg = { thisArg with IsThisArgument = true }
                let ctx = { ctx with BoundMemberThis = Some thisArg }
                ctx, [ thisArg ], restArgs
            | firstArg :: restArgs when firstArg.IsConstructorThisValue ->
                let ctx, thisArg = putIdentInScope com ctx firstArg None
                let thisArg = { thisArg with IsThisArgument = true }
                let ctx = { ctx with BoundConstructorThis = Some thisArg }
                ctx, [ thisArg ], restArgs
            | _ -> ctx, [], args

        let ctx, args =
            ((ctx, []), args)
            ||> List.fold (fun (ctx, accArgs) arg ->
                let ctx, arg = putIdentInScope com ctx arg None
                ctx, arg :: accArgs
            )

        ctx, thisArg @ (List.rev args)

    let makeTryCatch com ctx r (Transform com ctx body) catchClause finalBody =
        let catchClause =
            match catchClause with
            | Some(PutIdentInScope com ctx (catchContext, catchVar), catchBody) ->
                // Add caughtException to context so it can be retrieved by `reraise`
                let catchContext = { catchContext with CaughtException = Some catchVar }

                Some(catchVar, com.Transform(catchContext, catchBody))
            | None -> None

        let finalizer =
            match finalBody with
            | Some(Transform com ctx finalBody) -> Some finalBody
            | None -> None

        Fable.TryCatch(body, catchClause, finalizer, r)

    /// Temporary fix for try/with with filtered (typed or `when`) handlers in seq expressions.
    /// FCS compiles the handler of RuntimeHelpers.EnumerateTryWith with FailFilter as the
    /// match-failure action (CheckSequenceExpressions.fs), so the handler's unmatched fallback
    /// branch is emitted as a mistyped `0` (int) where seq<'T> is expected. The branch is
    /// unreachable at runtime (Seq.enumerateTryWith only calls the handler after the filter
    /// matched), but the wrong type breaks statically-typed targets (TypeScript/Dart).
    /// Rewrite the mistyped leaf into a rethrow of the caught exception, which is bottom-typed
    /// on all targets and semantically correct if it were ever reached.
    /// TODO: Remove when FCS compiles the handler with Rethrow like normal try/with does
    /// (see CheckExpressions.fs vs CheckSequenceExpressions.fs).
    /// FCS issue: https://github.com/dotnet/fsharp/issues/20040
    /// Fable PR: https://github.com/fable-compiler/Fable/pull/4719
    let fixEnumerateTryWithHandler (memb: FSharpMemberOrFunctionOrValue) (args: Fable.Expr list) =
        if memb.FullName = "Microsoft.FSharp.Core.CompilerServices.RuntimeHelpers.EnumerateTryWith" then
            match args with
            | [ source; filterLambda; Fable.Lambda(exIdent, handlerBody, name) ] ->
                let expectedType = handlerBody.Type

                let rec fixLeaf (expr: Fable.Expr) =
                    match expr with
                    | Fable.Value(Fable.NumberConstant _, r) when expr.Type <> expectedType ->
                        makeThrow r expectedType (Fable.IdentExpr exIdent)
                    | Fable.IfThenElse(guardExpr, thenExpr, elseExpr, r) ->
                        Fable.IfThenElse(guardExpr, fixLeaf thenExpr, fixLeaf elseExpr, r)
                    | Fable.DecisionTree(tree, targets) ->
                        let targets = targets |> List.map (fun (idents, e) -> idents, fixLeaf e)

                        Fable.DecisionTree(tree, targets)
                    | Fable.Let(ident, value, body) -> Fable.Let(ident, value, fixLeaf body)
                    | _ -> expr

                [ source; filterLambda; Fable.Lambda(exIdent, fixLeaf handlerBody, name) ]
            | _ -> args
        else
            args

    let addGenArgsToContext (ctx: Context) (memb: FSharpMemberOrFunctionOrValue) (genArgs: Fable.Type list) =
        if not (List.isEmpty genArgs) then
            let genParams =
                match memb.DeclaringEntity with
                // It seems that for F# types memb.GenericParameters contains all generics
                // but for BCL types we need to check the DeclaringEntity generics too
                | Some ent when genArgs.Length > memb.GenericParameters.Count ->
                    Seq.append ent.GenericParameters memb.GenericParameters |> Seq.toList
                | _ -> Seq.toList memb.GenericParameters
                |> List.map genParamName

            if List.sameLength genParams genArgs then
                let ctxGenArgs =
                    (ctx.GenericArgs, List.zip genParams genArgs)
                    ||> List.fold (fun map (k, v) -> Map.add k v map)

                { ctx with GenericArgs = ctxGenArgs }
            else
                ctx
        else
            ctx

    /// Takes only the first CurriedParameterGroup into account.
    /// If there's only a single unit parameter, returns 0.
    let countNonCurriedParams (meth: FSharpMemberOrFunctionOrValue) =
        let args = meth.CurriedParameterGroups

        if args.Count = 0 then
            0
        elif args[0].Count = 1 then
            if isUnit args[0].[0].Type then
                0
            else
                1
        else
            args[0].Count

    /// Same as `countNonCurriedParams` but applied to abstract signatures
    let countNonCurriedParamsForSignature (sign: FSharpAbstractSignature) =
        let args = sign.AbstractArguments

        if args.Count = 0 then
            0
        elif args[0].Count = 1 then
            if isUnit args[0].[0].Type then
                0
            else
                1
        else
            args[0].Count

    // When importing a relative path from a different path where the member,
    // entity... is declared, we need to resolve the path
    let fixImportedRelativePath (com: Compiler) (path: string) sourcePath =
        let file = Path.normalizePathAndEnsureFsExtension sourcePath

        if file = com.CurrentFile then
            path
        else
            Path.Combine(Path.GetDirectoryName(file), path)
            |> Path.getRelativePath com.CurrentFile

    let (|GlobalAtt|ImportAtt|NoGlobalNorImport|) (com: Compiler, atts: Fable.Attribute seq) =
        let (|AttFullName|) (att: Fable.Attribute) = att.Entity.FullName, att

        atts
        |> Seq.tryPick (
            function
            // Disable import of the type decorated by Pojo Attribute unless we are targeting TypeScript
            // See https://github.com/fable-compiler/Fable/issues/4075
            | AttFullName(Atts.pojoDefinedByConsArgs, att) when com.Options.Language <> TypeScript ->
                match att.ConstructorArgs with
                | [ :? string as customName ] -> GlobalAtt(Some customName) |> Some
                | _ -> GlobalAtt(None) |> Some
            | AttFullName(Atts.global_, att) ->
                match att.ConstructorArgs with
                | [ :? string as customName ] -> GlobalAtt(Some customName) |> Some
                | _ -> GlobalAtt(None) |> Some

            | AttFullName(Naming.StartsWith Atts.import _ as fullName, att) ->
                match fullName, att.ConstructorArgs with
                | Atts.importAll, [ (:? string as path) ] -> ImportAtt("*", path.Trim()) |> Some
                | Atts.importDefault, [ (:? string as path) ] -> ImportAtt("default", path.Trim()) |> Some
                | Atts.importMember, [ (:? string as path) ] -> ImportAtt(Naming.placeholder, path.Trim()) |> Some
                | _, [ (:? string as selector); (:? string as path) ] -> ImportAtt(selector.Trim(), path.Trim()) |> Some
                | _ -> None

            | _ -> None
        )
        |> Option.defaultValue NoGlobalNorImport

    /// Function used to check if calls must be replaced by global idents or direct imports
    let tryGlobalOrImportedMember (com: Compiler) typ (memb: FSharpMemberOrFunctionOrValue) =
        let attributes = memb.Attributes |> Seq.map (fun x -> FsAtt(x) :> Fable.Attribute)

        match com, attributes with
        | GlobalAtt(Some customName) -> makeTypedIdent typ customName |> Fable.IdentExpr |> Some
        | GlobalAtt None -> getMemberDisplayName memb |> makeTypedIdent typ |> Fable.IdentExpr |> Some
        | ImportAtt(selector, path) ->
            let selector =
                if selector = Naming.placeholder then
                    getMemberDisplayName memb
                else
                    selector

            let path =
                match Path.isRelativePath path, memb.DeclaringEntity with
                | true, Some e ->
                    FsEnt.Ref(e).SourcePath
                    |> Option.map (fixImportedRelativePath com path)
                    |> Option.defaultValue path
                | _ -> path

            makeImportUserGenerated None typ selector path |> Some
        | _ -> None

    let tryGlobalOrImportedAttributes (com: Compiler) (entRef: Fable.EntityRef) (attributes: Fable.Attribute seq) =
        let globalRef customName =
            defaultArg customName entRef.DisplayName
            |> makeTypedIdent Fable.Any
            |> Fable.IdentExpr
            |> Some

        match com, attributes with
        | _ when entRef.FullName.StartsWith("Fable.Core.JS.", StringComparison.Ordinal) -> globalRef None
        | GlobalAtt customName -> globalRef customName
        | ImportAtt(selector, path) ->
            let selector =
                if selector = Naming.placeholder then
                    entRef.DisplayName
                else
                    selector

            let path =
                if Path.isRelativePath path then
                    entRef.SourcePath
                    |> Option.map (fixImportedRelativePath com path)
                    |> Option.defaultValue path
                else
                    path

            makeImportUserGenerated None Fable.Any selector path |> Some
        | _ -> None

    let tryGlobalOrImportedEntity (com: Compiler) (ent: Fable.Entity) =
        tryGlobalOrImportedAttributes com ent.Ref ent.Attributes

    let tryGlobalOrImportedFSharpEntity (com: Compiler) (ent: FSharpEntity) =
        let entRef = FsEnt.Ref ent

        ent.Attributes
        |> Seq.map (fun a -> FsAtt(a) :> Fable.Attribute)
        |> tryGlobalOrImportedAttributes com entRef

    let isErasedOrStringEnumEntity (ent: Fable.Entity) =
        ent.Attributes
        |> Seq.exists (fun att ->
            match att.Entity.FullName with
            | Atts.erase
            | Atts.stringEnum
            | Atts.tsTaggedUnion -> true
            | _ -> false
        )

    let isErasedOrStringEnumFSharpEntity (ent: FSharpEntity) =
        ent.Attributes
        |> Seq.exists (fun att ->
            match (nonAbbreviatedDefinition att.AttributeType).TryFullName with
            | Some(Atts.erase | Atts.stringEnum | Atts.tsTaggedUnion) -> true
            | _ -> false
        )

    let isGlobalOrImportedEntity (ent: Fable.Entity) =
        ent.Attributes
        |> Seq.exists (fun att ->
            match att.Entity.FullName with
            | Atts.global_
            | Naming.StartsWith Atts.import _ -> true
            | _ -> false
        )

    let isGlobalOrImportedFSharpEntity (ent: FSharpEntity) =
        ent.Attributes
        |> Seq.exists (fun att ->
            match (nonAbbreviatedDefinition att.AttributeType).TryFullName with
            | Some(Atts.global_ | Naming.StartsWith Atts.import _) -> true
            | _ -> false
        )

    /// Checks if an attribute is a Python class attribute, either directly via [<Py.ClassAttributes>]
    /// or indirectly via a custom attribute marked with [<Py.ClassAttributesTemplate>].
    let private isPyClassAttribute (att: FSharpAttribute) =
        match att.AttributeType.TryFullName with
        | Some Atts.pyClassAttributes -> true
        | _ ->
            // Check if the attribute type itself has ClassAttributesTemplate
            att.AttributeType.Attributes
            |> Seq.exists (fun a ->
                match a.AttributeType.TryFullName with
                | Some Atts.pyClassAttributesTemplate -> true
                | _ -> false
            )

    let isAttachMembersEntity (com: Compiler) (ent: FSharpEntity) =
        not (ent.IsFSharpModule || ent.IsInterface)
        && (
        // com.Options.Language = Php ||
        com.Options.Language = Rust
        || // attach all members for Rust
        ent.Attributes
        |> Seq.exists (fun att ->
            match att.AttributeType.TryFullName with
            | Some Atts.attachMembers -> true
            | _ -> isPyClassAttribute att
        ))

    let isPojoDefinedByConsArgsEntity (entity: Fable.Entity) =
        entity |> hasAttribute Atts.pojoDefinedByConsArgs

    let isPojoDefinedByConsArgsFSharpEntity (ent: FSharpEntity) =
        ent.Attributes |> hasAttrib Atts.pojoDefinedByConsArgs

    let isEmittedOrImportedMember (memb: FSharpMemberOrFunctionOrValue) =
        memb.Attributes
        |> Seq.exists (fun att ->
            match att.AttributeType.TryFullName with
            | Some(Naming.StartsWith Atts.emit _ | Atts.global_ | Naming.StartsWith Atts.import _) -> true
            | _ -> false
        )

    let private isFromDllNotPrecompiled (ent: Fable.EntityRef) =
        match ent.Path with
        | Fable.AssemblyPath _
        | Fable.CoreAssemblyName _ -> true
        | Fable.SourcePath _
        | Fable.PrecompiledLib _ -> false

    let private isReplacementCandidatePrivate isFromDll (entFullName: string) =
        if
            entFullName.StartsWith("System.", StringComparison.Ordinal)
            || entFullName.StartsWith("Microsoft.FSharp.", StringComparison.Ordinal)
        then
            isFromDll ()
        // When compiling Fable itself, Fable.Core entities will be part of the code base, but still need to be replaced
        else
            entFullName.StartsWith("Fable.Core.", StringComparison.Ordinal)
            && (not (entFullName.StartsWith("Fable.Core.JS.", StringComparison.Ordinal))
                || entFullName.EndsWith("Attribute", StringComparison.Ordinal))

    let isReplacementCandidate (ent: Fable.EntityRef) =
        let isFromDll () = isFromDllNotPrecompiled ent
        isReplacementCandidatePrivate isFromDll ent.FullName

    let isReplacementCandidateFrom (ent: FSharpEntity) =
        let isFromDll () = Option.isSome ent.Assembly.FileName
        isReplacementCandidatePrivate isFromDll (FsEnt.FullName ent)

    let getEntityGenParams (ent: Fable.Entity) : (string * Fable.Type) list =
        ent.GenericParameters
        |> List.filter (fun p -> not (p.IsMeasure))
        |> List.map (fun p -> p.Name, Fable.Type.GenericParam(p.Name, p.IsMeasure, Seq.toList p.Constraints))

    let getEntityGenArgs (ent: Fable.Entity) : Fable.Type list = getEntityGenParams ent |> List.map snd

    let getEntityType (ent: Fable.Entity) : Fable.Type =
        let genArgs = getEntityGenArgs ent
        Fable.Type.DeclaredType(ent.Ref, genArgs)

    let getMemberGenParams (memb: Fable.MemberFunctionOrValue) : (string * Fable.Type) list =
        memb.GenericParameters
        |> List.filter (fun p -> not (p.IsMeasure))
        |> List.map (fun p -> p.Name, Fable.Type.GenericParam(p.Name, p.IsMeasure, Seq.toList p.Constraints))

    let getMemberGenArgs (memb: Fable.MemberFunctionOrValue) : Fable.Type list = getMemberGenParams memb |> List.map snd

    let getGenParams (types: Fable.Type list) : (string * Fable.Type) list =
        let rec findGenParams typ =
            match typ with
            | Fable.GenericParam(name, false, _) as t -> [ (name, t) ]
            | t -> t.Generics |> List.collect findGenParams

        types |> List.collect findGenParams |> List.distinctBy fst

    let getGenParamNames (types: Fable.Type list) : string list = getGenParams types |> List.map fst
    let getGenParamTypes (types: Fable.Type list) : Fable.Type list = getGenParams types |> List.map snd

    let supportsCompilerGeneratedBaseCall (com: Compiler) =
        match com.Options.Language with
        | JavaScript
        | TypeScript
        | Python -> true
        | _ -> false

    /// A class without a primary constructor gets a compiler-generated one that takes its fields
    let hasCompilerGeneratedConstructor (ent: FSharpEntity) =
        ent.IsClass
        && not ent.IsFSharpExceptionDeclaration
        && not ent.IsValueType
        && not (isGlobalOrImportedFSharpEntity ent)
        && (FsEnt.Ref ent).SourcePath.IsSome
        && not (ent.MembersFunctionsAndValues |> Seq.exists _.IsImplicitConstructor)

    /// Base classes with compiler-generated constructors, root first, or None when a base has a primary constructor
    let rec tryGetCompilerGeneratedBases (ent: FSharpEntity) : FSharpEntity list option =
        match tryGetBaseEntity ent with
        | None -> Some []
        | Some(baseEnt, _) when hasCompilerGeneratedConstructor baseEnt ->
            tryGetCompilerGeneratedBases baseEnt
            |> Option.map (fun bases -> bases @ [ baseEnt ])
        | Some _ -> None

    /// Inherited val fields root first, with the base generic arguments resolved through the chain
    let getInheritedValFields (ent: FSharpEntity) (genArgs: Map<string, Fable.Type>) =
        let rec collect (ent: FSharpEntity) genArgs acc =
            match tryGetBaseEntity ent with
            | Some(baseEnt, baseGenArgs) when hasCompilerGeneratedConstructor baseEnt ->
                let baseGenArgs =
                    Seq.zip baseEnt.GenericParameters baseGenArgs
                    |> Seq.map (fun (param, typ) -> genParamName param, makeType genArgs typ)
                    |> Map.ofSeq

                let fields =
                    baseEnt.FSharpFields
                    |> Seq.filter (fun field -> not field.IsStatic)
                    |> Seq.map (fun field -> field, makeType baseGenArgs field.FieldType)
                    |> List.ofSeq

                collect baseEnt baseGenArgs (fields @ acc)
            | _ -> acc

        collect ent genArgs []

    /// We can add a suffix to the entity name for special methods, like reflection declaration
    let entityIdentWithSuffix (com: Compiler) (ent: Fable.EntityRef) suffix =
        let error msg =
            $"%s{msg}: %s{ent.FullName}" |> addErrorAndReturnNull com [] None

        match com.Options.Language, ent.SourcePath with
        | _, None -> error "Cannot reference entity from .dll reference, Fable packages must include F# sources"
        | _, Some file ->
            let entityName = (getEntityDeclarationName com ent) + suffix
            // If precompiling inline function always reference with Import and not as IdentExpr
            if not com.IsPrecompilingInlineFunction && file = com.CurrentFile then
                makeIdentExpr entityName
            else
                com.AddSignatureDependency(file)
                makeInternalClassImport com ent entityName file

    let entityIdent (com: Compiler) (ent: Fable.EntityRef) = entityIdentWithSuffix com ent ""

    /// Compiler-generated constructors of derived classes receive the inherited fields and pass them to the base
    let tryMakeCompilerGeneratedBaseCall (com: Compiler) (ent: FSharpEntity) =
        if supportsCompilerGeneratedBaseCall com && hasCompilerGeneratedConstructor ent then
            match tryGetCompilerGeneratedBases ent with
            | Some(_ :: _ as bases) ->
                let baseEnt = List.last bases

                let args =
                    getInheritedValFields ent Map.empty
                    |> List.map (fun (field, typ) -> makeTypedIdentExpr typ field.Name)

                let baseExpr =
                    match tryGlobalOrImportedFSharpEntity com baseEnt with
                    | Some baseExpr -> baseExpr
                    | None -> FsEnt.Ref baseEnt |> entityIdent com

                Some(Fable.Call(baseExpr, Fable.CallInfo.Create(args = args), Fable.Unit, None))
            | _ -> None
        else
            None

    /// In Python a union is emitted as a public type alias (`type Demo = Demo_A | Demo_B`)
    /// plus a private base class (`_Demo`) that holds the runtime members: attached static
    /// members and the `cases()` method used by reflection. The type alias is typing-only,
    /// so a reference to the union as a runtime value must be redirected to the base class.
    /// Handles the two shapes `entityIdent` produces: a bare identifier for a same-file
    /// union and an internal class import for a union defined in another file. References
    /// to external entities (`[<Import>]`, kind `UserImport`) are left untouched.
    /// See Python/PYTHON-UNION.md.
    let redirectUnionToPythonBaseClass (expr: Fable.Expr) =
        match expr with
        | Fable.IdentExpr ident -> Fable.IdentExpr { ident with Name = "_" + ident.Name }
        | Fable.Import({ Kind = Fable.ClassImport _ } as info, typ, range) ->
            Fable.Import({ info with Selector = "_" + info.Selector }, typ, range)
        | expr -> expr

    /// First checks if the entity is global or imported
    let tryEntityIdentMaybeGlobalOrImported (com: Compiler) (ent: Fable.Entity) =
        match tryGlobalOrImportedEntity com ent with
        | Some _importedEntity as entOpt -> entOpt
        | None ->
            if isFromDllNotPrecompiled ent.Ref then
                None
            else
                Some(entityIdent com ent.Ref)

    let private isInlinedInDeclaringFileOnly (ctx: Context) =
        match ctx.PrecompilingInlineFunction with
        | Some inlineMemb -> not (isNotPrivate inlineMemb)
        | None -> false

    let memberIdent (com: Compiler) (ctx: Context) r typ (memb: FSharpMemberOrFunctionOrValue) membRef =
        let r = r |> Option.map (fun r -> { r with identifierName = Some memb.DisplayName })

        let memberName, hasOverloadSuffix = getMemberDeclarationName com memb

        let memberName =
            match com.Options.Language, memb.DeclaringEntity with
            | Rust, Some ent when not memb.IsInstanceMember || memb.IsExtensionMember ->
                // for Rust, use the namespace for default static interface calls,
                // for other non-instance calls, prefix with the full entity name
                if ent.IsInterface && not memb.IsDispatchSlot && ent.FullName.Contains(".") then
                    let ns, _ = Fable.Naming.splitLastBy "." ent.FullName
                    ns + "." + memberName
                else
                    ent.FullName + "." + memberName
            | _ -> memberName

        let file =
            match memb.DeclaringEntity with
            // Cases when .DeclaringEntity returns None are rare (see #237)
            // We assume the member belongs to the current file
            | None -> Some com.CurrentFile
            | Some ent -> FsEnt.Ref(ent).SourcePath

        match file with
        // A quotation keeps the reference as metadata, so it needs no import
        | None when not ctx.CapturingQuotation ->
            let name =
                match memb.DeclaringEntity with
                | Some ent -> FsEnt.FullName ent + "." + memb.DisplayName
                | None -> memb.DisplayName

            $"Cannot reference member from .dll reference, Fable packages must include F# sources: %s{name}"
            |> addErrorAndReturnNull com [] r
        | file ->
            let file = Option.defaultValue com.CurrentFile file
            // If precompiling inline function always reference with Import and not as IdentExpr
            if not com.IsPrecompilingInlineFunction && file = com.CurrentFile then
                { makeTypedIdent typ memberName with
                    Range = r
                    IsMutable = memb.IsMutable
                }
                |> Fable.IdentExpr
            else
                // If the overload suffix changes, we need to recompile the files that call this member
                if hasOverloadSuffix then
                    com.AddWatchDependency(file)

                com.AddSignatureDependency(file)

                // Private values are not exported so they can't be imported by call sites in other files.
                // We need to handle it manually because Fable handle resolve inline function itself
                if
                    com.IsPrecompilingInlineFunction
                    && not (isNotPrivate memb)
                    && not (isInlinedInDeclaringFileOnly ctx)
                then
                    $"The value '%s{memb.DisplayName}' was marked inline but its implementation makes use of an internal or private function which is not sufficiently accessible"
                    |> addError com [] r

                makeInternalMemberImport com typ membRef memberName file r

    let getFunctionMemberRef (memb: FSharpMemberOrFunctionOrValue) =
        match memb.DeclaringEntity with
        // We cannot retrieve compiler generated members from the entity
        | Some ent when not memb.IsCompilerGenerated ->
            let nonCurriedArgTypes =
                if memb.CurriedParameterGroups.Count = 1 then
                    memb.CurriedParameterGroups[0]
                    |> Seq.mapToList (fun p -> makeType Map.empty p.Type)
                    |> Some
                else
                    None

            let fableMemberFunctionOrValue =
                FsMemberFunctionOrValue(memb) :> Fable.MemberFunctionOrValue

            let attributeFullNames =
                fableMemberFunctionOrValue.Attributes
                |> Seq.map (fun attr -> attr.Entity.FullName)
                |> List.ofSeq

            Fable.MemberRef(
                FsEnt.Ref(ent),
                {
                    CompiledName = memb.CompiledName
                    IsInstance = memb.IsInstanceMember
                    NonCurriedArgTypes = nonCurriedArgTypes
                    ReturnType = tryGetOverloadReturnType memb
                    AttributeFullNames = attributeFullNames
                }
            )
        | ent ->
            let entRef = ent |> Option.map FsEnt.Ref

            let argTypes =
                memb.CurriedParameterGroups
                |> Seq.concat
                |> Seq.mapToList (fun p -> makeType Map.empty p.Type)

            let returnType = makeType Map.empty memb.ReturnParameter.Type

            Fable.GeneratedMember.Function(
                memb.CompiledName,
                argTypes,
                returnType,
                isInstance = memb.IsInstanceMember,
                hasSpread = hasParamArray memb,
                ?entRef = entRef
            )

    let getValueMemberRef (memb: FSharpMemberOrFunctionOrValue) =
        match memb.DeclaringEntity with
        // We cannot retrieve compiler generated members from the entity
        | Some ent when not memb.IsCompilerGenerated ->
            let fableMemberFunctionOrValue =
                FsMemberFunctionOrValue(memb) :> Fable.MemberFunctionOrValue

            let attributeFullNames =
                fableMemberFunctionOrValue.Attributes
                |> Seq.map (fun attr -> attr.Entity.FullName)
                |> List.ofSeq

            Fable.MemberRef(
                FsEnt.Ref(ent),
                {
                    CompiledName = memb.CompiledName
                    IsInstance = memb.IsInstanceMember
                    NonCurriedArgTypes = None
                    ReturnType = None
                    AttributeFullNames = attributeFullNames
                }
            )
        | ent ->
            let entRef = ent |> Option.map FsEnt.Ref
            let typ = makeType Map.empty memb.ReturnParameter.Type

            Fable.GeneratedMember.Value(
                memb.CompiledName,
                typ,
                isInstance = memb.IsInstanceMember,
                isMutable = memb.IsMutable,
                ?entRef = entRef
            )

    let rec tryFindInTypeHierarchy (ent: FSharpEntity) filter =
        if filter ent then
            Some ent
        else
            match tryGetBaseEntity ent with
            | Some(ent, _) -> tryFindInTypeHierarchy ent filter
            | _ -> None

    /// Checks who's the actual implementor of the interface, this entity or any of its parents
    let rec tryFindImplementingEntity (ent: FSharpEntity) interfaceFullName =
        tryFindInTypeHierarchy
            ent
            (fun ent -> ent.DeclaredInterfaces |> Seq.exists (testInterfaceHierarchy interfaceFullName))

    let rec inherits (ent: FSharpEntity) baseFullName =
        tryFindInTypeHierarchy ent (fun ent -> ent.TryFullName = Some baseFullName)
        |> Option.isSome

    let tryMangleAttribute (attributes: FSharpAttribute seq) =
        attributes
        |> tryFindAttrib Atts.mangle
        |> Option.map (fun att ->
            match Seq.tryHead att.ConstructorArguments with
            | Some(_, (:? bool as value)) -> value
            | _ -> true
        )

    let isMangledAbstractEntity (com: Compiler) (ent: FSharpEntity) =
        match ent.TryFullName with
        // By default mangle interfaces in System namespace as they are not meant to interact with JS
        // except those that are used in fable-library Typescript files
        | Some fullName when fullName.StartsWith("System.", StringComparison.Ordinal) ->
            match fullName with
            | Types.object
            | Types.idisposable
            | Types.iobservableGeneric
            | Types.iobserverGeneric
            | Types.ienumerableGeneric
            // These are used for injections
            | Types.icomparer
            | Types.icomparerGeneric
            | Types.iequalityComparer
            | Types.iequalityComparerGeneric
            | Types.icomparable
            | Types.icomparableGeneric -> false
            | _ -> true
        // Don't mangle abstract classes in Fable.Core.JS and Fable.Core.Py namespaces
        | Some fullName when fullName.StartsWithAny("Fable.Core.JS.", "Fable.Core.Py.") -> false
        // Don't mangle interfaces by default (for better interop) unless they have Mangle attribute
        | _ when ent.IsInterface -> tryMangleAttribute ent.Attributes |> Option.defaultValue false
        // Mangle members from abstract classes unless they are global/imported or with explicitly attached members
        | _ ->
            not (
                isGlobalOrImportedFSharpEntity ent
                || isAttachMembersEntity com ent
                || isPojoDefinedByConsArgsFSharpEntity ent
            )

    let isMangledAbstractFableEntity (com: Compiler) (ent: Fable.Entity) =
        match ent with
        | :? FsEnt as ent -> isMangledAbstractEntity com ent.FSharpEntity
        | _ -> false

    let getMangledAbstractMemberName (ent: FSharpEntity) memberName overloadHash =
        // TODO: Error if entity doesn't have fullName?
        let entityName = defaultArg ent.TryFullName ""
        entityName + "." + memberName + overloadHash

    let getAbstractMemberInfo com (ent: FSharpEntity) (memb: FSharpMemberOrFunctionOrValue) =
        let ent = tryGetInterfaceDefinitionFromMethod memb |> Option.defaultValue ent
        let isMangled = isMangledAbstractEntity com ent
        let isGetter = FsMemberFunctionOrValue.IsGetter(memb)
        let isSetter = not isGetter && FsMemberFunctionOrValue.IsSetter(memb)

        let name =
            if isMangled then
                let overloadHash =
                    if isGetter || isSetter then
                        ""
                    else
                        getOverloadSuffixFrom ent memb

                getMangledAbstractMemberName ent memb.CompiledName overloadHash
            else if
                // use DisplayName for getters/setters (except for Rust)
                (isGetter || isSetter) && not (com.Options.Language = Rust)
            then
                getMemberDisplayName memb
            else
                memb.CompiledName

        {|
            name = name
            isMangled = isMangled
            isGetter = isGetter
            isSetter = isSetter
        |}

    // try finding a member's generic parameter that is constrained by an interface
    let tryFindGenParam (ent: FSharpEntity) (membOpt: FSharpMemberOrFunctionOrValue option) =
        membOpt
        |> Option.bind (fun m ->
            m.GenericParameters
            |> Seq.tryFind (fun p ->
                p.Constraints
                |> Seq.exists (fun c ->
                    if c.IsCoercesToConstraint then
                        let t = c.CoercesToTarget

                        if t.HasTypeDefinition then
                            t.TypeDefinition = ent
                        else
                            false
                    else
                        false
                )
            )
        )

    let private tryFindStaticCallGenParams
        (ent: FSharpEntity)
        (ownerGenArgs: Fable.Type list)
        (membOpt: FSharpMemberOrFunctionOrValue option)
        =
        let isOwner (t: FSharpType) =
            t.HasTypeDefinition
            && t.TypeDefinition = ent
            && t.GenericArguments
               |> Seq.mapToList (makeType Map.empty)
               |> listEquals (typeEquals true) ownerGenArgs

        let isConstrainedToOwner (c: FSharpGenericParameterConstraint) =
            c.IsCoercesToConstraint
            && (isOwner c.CoercesToTarget
                || c.CoercesToTarget.AllInterfaces |> Seq.exists isOwner)

        match membOpt with
        | Some m ->
            m.GenericParameters
            |> Seq.filter (fun p -> p.Constraints |> Seq.exists isConstrainedToOwner)
            |> Seq.toList
        | None -> []

    let callAttachedMember
        (com: Compiler)
        (ctx: Context)
        r
        typ
        (callInfo: Fable.CallInfo)
        (entity: FSharpEntity)
        (memb: FSharpMemberOrFunctionOrValue)
        =
        match callInfo.ThisArg with
        | None ->
            // for some reason the callee for generic static interface calls is empty
            // so we have to use the generic param from the enclosing member for that
            let genParamOpt = ctx.EnclosingMember |> tryFindGenParam entity

            match genParamOpt with
            | Some genParam when com.Options.Language = Rust ->
                // let memberName, _ = getMemberDeclarationName com memb
                let memberName = memb.CompiledName // TODO: handle overloads
                let memberName = genParam.FullName + "." + memberName
                let callee = makeIdentExpr memberName
                makeCall r typ callInfo callee
            | _ when resolvesStaticInterfaceCalls com.Options.Language && memb.IsDispatchSlot ->
                let ownerGenArgs = List.truncate entity.GenericParameters.Count callInfo.GenericArgs

                match ctx.PrecompilingInlineFunction |> tryFindStaticCallGenParams entity ownerGenArgs with
                | [ genParam ] ->
                    let sourceType = resolveGenParam false Map.empty genParam
                    let argTypes = callInfo.Args |> List.map _.Type

                    let traitName = entity.FullName + "." + memb.CompiledName

                    let e =
                        Fable.UnresolvedTraitCall([ sourceType ], traitName, false, argTypes, callInfo.Args)

                    Fable.Unresolved(e, typ, r)
                | [] ->
                    $"Static abstract member %s{memb.FullName} can only be called through a type parameter of an inline function"
                    |> addErrorAndReturnNull com ctx.InlinePath r
                | _ ->
                    $"Cannot tell which type parameter static abstract member %s{memb.FullName} is called through"
                    |> addErrorAndReturnNull com ctx.InlinePath r
            | _ ->
                $"Unexpected static interface/override call: %s{memb.FullName}"
                |> addErrorAndReturnNull com ctx.InlinePath r

        | Some callee ->
            let callInfo = { callInfo with ThisArg = None }
            let info = getAbstractMemberInfo com entity memb

            if not info.isMangled && info.isGetter && not (com.Options.Language = Rust) then
                // Set the field as maybe calculated so it's not displaced by beta reduction
                let kind =
                    Fable.FieldInfo.Create(
                        info.name,
                        fieldType = (memb.ReturnParameter.Type |> makeType Map.empty),
                        maybeCalculated = true,
                        ?tag = tryGetFieldTag com memb
                    )

                Fable.Get(callee, kind, typ, r)
            elif not info.isMangled && info.isSetter && not (com.Options.Language = Rust) then
                let membType = memb.CurriedParameterGroups[0].[0].Type |> makeType Map.empty
                let arg = callInfo.Args |> List.tryHead |> Option.defaultWith makeNull
                Fable.Set(callee, Fable.FieldSet(info.name), membType, arg, r)
            else
                let entityGenParamsCount = entity.GenericParameters.Count

                let callInfo =
                    if callInfo.GenericArgs.Length < entityGenParamsCount then
                        callInfo
                    else
                        { callInfo with GenericArgs = List.skip entityGenParamsCount callInfo.GenericArgs }

                getField callee info.name |> makeCall r typ callInfo

    let failReplace (com: IFableCompiler) ctx r (info: Fable.ReplaceCallInfo) (thisArg: Fable.Expr option) =
        let msg =
            if info.DeclaringEntityFullName.StartsWith("Fable.Core.", StringComparison.Ordinal) then
                $"%s{info.DeclaringEntityFullName}.%s{info.CompiledName} is not supported, try updating fable tool"
            else
                com.WarnOnlyOnce(
                    "Fable only supports a subset of standard .NET API, please check https://fable.io/docs/dotnet/compatibility.html. For external libraries, check whether they are Fable-compatible in the package docs."
                )

                let staticSuffix =
                    if Option.isSome thisArg then
                        ""
                    else
                        " (static)"

                $"%s{info.DeclaringEntityFullName}.%s{info.CompiledName}%s{staticSuffix} is not supported by Fable"

        msg |> addErrorAndReturnNull com ctx.InlinePath r

    [<return: Struct>]
    let (|Replaced|_|)
        (com: IFableCompiler)
        (ctx: Context)
        r
        typ
        (callInfo: Fable.CallInfo)
        (memb: FSharpMemberOrFunctionOrValue, entity: FSharpEntity option)
        =
        match entity with
        | Some ent when isReplacementCandidateFrom ent ->
            let info: Fable.ReplaceCallInfo =
                {
                    SignatureArgTypes = callInfo.SignatureArgTypes
                    DeclaringEntityFullName = ent.FullName
                    HasSpread = hasParamArray memb
                    IsModuleValue = isModuleValueForCalls com ent memb
                    IsInterface = ent.IsInterface
                    CompiledName = memb.CompiledName
                    OverloadSuffix =
                        if ent.IsFSharpModule then
                            ""
                        else
                            getOverloadSuffixFrom ent memb
                    GenericArgs = callInfo.GenericArgs
                }

            match ctx.PrecompilingInlineFunction with
            | Some _ ->
                // Deal with reraise so we don't need to save caught exception every time
                match ctx.CaughtException, info.DeclaringEntityFullName, info.CompiledName with
                | Some ex, "Microsoft.FSharp.Core.Operators", "Reraise" when com.Options.Language <> Dart ->
                    makeThrow r typ (Fable.IdentExpr ex) |> ValueSome
                | _ ->
                    // If it's an interface compile the call to the attached member just in case
                    let attachedCall =
                        if info.IsInterface then
                            callAttachedMember com ctx r typ callInfo ent memb |> Some
                        else
                            None

                    let e =
                        Fable.UnresolvedReplaceCall(callInfo.ThisArg, callInfo.Args, info, attachedCall)

                    Fable.Unresolved(e, typ, r) |> ValueSome
            | None ->
                match com.TryReplace(ctx, r, typ, info, callInfo.ThisArg, callInfo.Args) with
                | Some e -> ValueSome e
                | None when info.IsInterface -> callAttachedMember com ctx r typ callInfo ent memb |> ValueSome
                | None -> failReplace com ctx r info callInfo.ThisArg |> ValueSome
        | _ -> ValueNone

    let addWatchDependencyFromMember (com: Compiler) (memb: FSharpMemberOrFunctionOrValue) =
        memb.DeclaringEntity
        |> Option.bind (fun ent -> FsEnt.Ref(ent).SourcePath)
        |> Option.iter com.AddWatchDependency

    [<return: Struct>]
    let (|Emitted|_|)
        (com: Compiler)
        (ctx: Context)
        r
        typ
        (callInfo: Fable.CallInfo option)
        (memb: FSharpMemberOrFunctionOrValue)
        =
        memb.Attributes
        |> Seq.tryPick (fun att ->
            match att.AttributeType.TryFullName with
            | Some(Naming.StartsWith Atts.emit _ as attFullName) ->
                addWatchDependencyFromMember com memb

                let callInfo =
                    match callInfo with
                    | Some i -> i
                    | None -> Fable.CallInfo.Create()
                // Allow combination of Import and Emit attributes
                let callInfo =
                    match tryGlobalOrImportedMember com Fable.Any memb with
                    | Some importExpr -> { callInfo with Fable.ThisArg = Some importExpr }
                    | _ -> callInfo

                let isStatement = tryAttribConsArg att 1 false tryBoolean
                let macro = tryAttribConsArg att 0 "" tryString

                let macro =
                    match attFullName with
                    | Atts.emitMethod -> "$0." + macro + "($1...)"
                    | Atts.emitConstructor -> "new $0($1...)"
                    | Atts.emitIndexer -> "$0[$1]{{=$2}}"
                    | Atts.emitProperty -> "$0." + macro + "{{=$1}}"
                    | _ -> macro

                let emitInfo: Fable.EmitInfo =
                    {
                        Macro = macro
                        IsStatement = isStatement
                        CallInfo = callInfo
                    }

                Fable.Emit(emitInfo, typ, r) |> Some
            | _ -> None
        )
        |> ValueOption.ofOption

    [<return: Struct>]
    let (|Imported|_|)
        (com: Compiler)
        (ctx: Context)
        r
        typ
        callInfo
        (memb: FSharpMemberOrFunctionOrValue, entity: FSharpEntity option)
        =
        let importValueType =
            if Option.isSome callInfo then
                Fable.Any
            else
                typ

        match tryGlobalOrImportedMember com importValueType memb, callInfo, entity with
        // Import called as function
        | Some importExpr, Some callInfo, Some e ->
            let isValueOrGetter =
                isModuleValueForCalls com e memb
                || (memb.IsPropertyGetterMethod && (countNonCurriedParams memb) = 0)

            if isValueOrGetter then
                Some importExpr
            else
                makeCall r typ callInfo importExpr |> Some

        // Import called as value
        | Some importExpr, None, _ -> Some importExpr

        // The value/method is not imported, check if the declaring entity is
        | None, Some callInfo, Some e ->
            let moduleOrClassExpr =
                match tryGlobalOrImportedFSharpEntity com e with
                | Some expr -> Some expr
                // AttachMembers/Pojo classes behave
                // the same as global/imported classes — except for inline members,
                // whose declaration is erased from the emitted class. Returning a
                // class expression here would route the call to `callAttachedMember`
                // and emit a property access on a member that does not exist.
                // Skipping it lets the call fall through to the `Inlined` pattern.
                | None when
                    com.Options.Language <> Rust
                    && not (isInline memb)
                    && (isAttachMembersEntity com e || isPojoDefinedByConsArgsFSharpEntity e)
                    ->
                    let classExpr = FsEnt.Ref e |> entityIdent com

                    // In Python the union type alias carries no members, so attached static
                    // members must be accessed on the private base class.
                    if com.Options.Language = Python && e.IsFSharpUnion then
                        redirectUnionToPythonBaseClass classExpr |> Some
                    else
                        Some classExpr
                | None -> None

            match moduleOrClassExpr, callInfo.ThisArg with
            | Some _, Some _thisArg -> callAttachedMember com ctx r typ callInfo e memb |> Some

            | Some classExpr, None when memb.IsConstructor ->
                let callInfo = { callInfo with Tags = "new" :: callInfo.Tags }
                makeCall r typ callInfo classExpr |> Some

            | Some moduleOrClassExpr, None ->
                if isModuleValueForCalls com e memb then
                    // Set the field as maybe calculated so it's not displaced by beta reduction
                    let kind =
                        Fable.FieldInfo.Create(
                            getMemberDisplayName memb,
                            maybeCalculated = true,
                            ?tag = tryGetFieldTag com memb
                        )

                    Fable.Get(moduleOrClassExpr, kind, typ, r) |> Some
                else
                    let callInfo = { callInfo with ThisArg = Some moduleOrClassExpr }
                    callAttachedMember com ctx r typ callInfo e memb |> Some

            | None, _ -> None
        | _ -> None
        |> Option.tap (fun _ -> addWatchDependencyFromMember com memb)
        |> ValueOption.ofOption

    let inlineExpr (com: IFableCompiler) (ctx: Context) r t callee (info: Fable.CallInfo) membUniqueName =
        let args: Fable.Expr list =
            match callee with
            | Some c -> c :: info.Args
            | None -> info.Args

        let inExpr = com.GetInlineExpr(membUniqueName)
        com.AddWatchDependency(inExpr.FileName)

        let fromFile, fromRange =
            match ctx.InlinePath with
            | {
                  ToFile = file
                  ToRange = r
              } :: _ -> file, r
            | [] -> com.CurrentFile, r

        let genArgs = List.zipSafe inExpr.GenericArgs info.GenericArgs |> Map

        let ctx =
            { ctx with
                GenericArgs = genArgs
                InlinePath =
                    {
                        ToFile = inExpr.FileName
                        ToRange = inExpr.Body.Range
                        FromFile = fromFile
                        FromRange = fromRange
                    }
                    :: ctx.InlinePath
            }

        let bindings, expr = com.ResolveInlineExpr(ctx, inExpr, args)

        match expr with
        // If this is a user import expression, apply the arguments, see #2280
        | Fable.Import(importInfo, ti, r) as importExpr when not importInfo.IsCompilerGenerated ->
            let isGetterOrValue () =
                info.MemberRef
                |> Option.bind com.TryGetMember
                |> Option.map (fun m -> m.IsGetter || m.IsValue)
                |> Option.defaultValue false

            // Check if import has absorbed the arguments, see #2284
            let args =
                let path = importInfo.Path

                match importInfo.Selector, info.Args with
                | sel, (StringConst selArg) :: (StringConst pathArg) :: args when sel = selArg && path = pathArg -> args
                | ("default" | "*"), (StringConst pathArg) :: args when path = pathArg -> args
                | _, args -> args

            // Don't apply args either if this is a class getter, see #2329
            if List.isEmpty args || isGetterOrValue () then
                // Set UserImport(inline=true) to prevent Fable removing args of surrounding function
                Fable.Import({ importInfo with Kind = Fable.UserImport true }, ti, r)
            else
                makeCall r t info importExpr

        | body ->
            // Check the resolved expression has the expected type, see #2644
            let body =
                if t <> body.Type then
                    Fable.TypeCast(body, t)
                else
                    body

            List.fold (fun body (ident, value) -> Fable.Let(ident, value, body)) body bindings

    [<return: Struct>]
    let (|Inlined|_|) (com: IFableCompiler) (ctx: Context) r t callee info (memb: FSharpMemberOrFunctionOrValue) =
        if isInline memb then
            let membUniqueName = getMemberUniqueName memb

            match ctx.PrecompilingInlineFunction with
            | Some memb2 when memb.Equals(memb2) ->
                $"Recursive functions cannot be inlined: (%s{memb.FullName})"
                |> addErrorAndReturnNull com [] r
                |> ValueSome
            | Some _ ->
                let e = Fable.UnresolvedInlineCall(membUniqueName, ctx.Witnesses, callee, info)

                Fable.Unresolved(e, t, r) |> ValueSome
            | None -> inlineExpr com ctx r t callee info membUniqueName |> ValueSome
        else
            ValueNone

    /// Member bound to native code (binding) rather than implemented in F#.
    let private callsExternalBinding (memb: FSharpMemberOrFunctionOrValue) =
        isEmittedOrImportedMember memb
        || match memb.DeclaringEntity with
           | Some ent ->
               isGlobalOrImportedFSharpEntity ent
               || isErasedOrStringEnumFSharpEntity ent
               // Fable's own bindings carry no attribute, match by namespace.
               || (
                   match ent.TryFullName with
                   | Some name -> name.StartsWithAny("Fable.Core.JS.", "Fable.Core.Py.")
                   | None -> false
               )
           | None -> false

    /// Removes optional arguments set to None in tail position
    let transformOptionalArguments
        (com: IFableCompiler)
        (_ctx: Context)
        (_r: SourceLocation option)
        (memb: FSharpMemberOrFunctionOrValue)
        (args: Fable.Expr list)
        =
        if
            memb.CurriedParameterGroups.Count <> 1
            || memb.CurriedParameterGroups[0].Count <> (List.length args)
            || com.Options.Language = Rust // keep all optional args for Rust
        then
            args
        else
            // Native bindings expect the raw value, not F#'s `Some` wrapper for `?` args.
            let unwrapProvidedOptional = callsExternalBinding memb

            (memb.CurriedParameterGroups[0], args, (true, []))
            |||> Seq.foldBack2 (fun par arg (keepChecking, acc) ->
                if par.IsOptionalArg then
                    match arg with
                    | Fable.Value(Fable.NewOption(None, _, _), _) when keepChecking -> true, acc
                    | Fable.Value(Fable.NewOption(Some value, _, _), _) when unwrapProvidedOptional ->
                        false, value :: acc
                    | _ -> false, arg :: acc
                else
                    false, arg :: acc
            )
            |> snd

    let getInterfaceMembers (com: Compiler) (ent: Fable.Entity) =
        ent.AllInterfaces
        |> Seq.collect (fun ifc ->
            let ifcEnt = com.GetEntity(ifc.Entity)
            ifcEnt.MembersFunctionsAndValues |> Seq.map (fun memb -> ifc, memb)
        )

    let hasInterface fullName (ent: Fable.Entity) =
        ent.AllInterfaces |> Seq.exists (fun ifc -> ifc.Entity.FullName = fullName)

    let hasAttribute fullName (ent: Fable.Entity) =
        ent.Attributes |> Seq.exists (fun att -> att.Entity.FullName = fullName)

    let hasStructuralEquality (ent: Fable.Entity) =
        (ent |> hasAttribute Atts.structuralEquality)
        || not (ent |> hasAttribute Atts.noEquality)
           && not (ent |> hasAttribute Atts.referenceEquality)
           && (ent.IsFSharpRecord
               || ent.IsFSharpUnion
               || ent.IsValueType
               || (ent |> hasInterface Types.iStructuralEquatable))

    let hasStructuralComparison (ent: Fable.Entity) =
        (ent |> hasAttribute Atts.structuralComparison)
        || not (ent |> hasAttribute Atts.noComparison)
           && (ent.IsFSharpRecord
               || ent.IsFSharpUnion
               || ent.IsValueType
               || (ent |> hasInterface Types.iStructuralComparable))

    let makeCallWithArgInfo
        com
        (ctx: Context)
        r
        typ
        callee
        (memb: FSharpMemberOrFunctionOrValue)
        membRef
        (callInfo: Fable.CallInfo)
        =
        match memb, memb.DeclaringEntity with
        // Inside a quotation, keep the original member call as-is (skip replace/emit/import/inline)
        // so QuotationEmitter gets the real .NET metadata. Tag plain property getters so
        // QuotationEmitter can represent them as PropertyGet instead of a method Call.
        | _ when ctx.CapturingQuotation ->
            let membTyp = makeType ctx.GenericArgs memb.FullType

            let callInfo =
                if memb.IsPropertyGetterMethod && countNonCurriedParams memb = 0 then
                    { callInfo with Tags = "property" :: callInfo.Tags }
                else
                    callInfo

            memberIdent com ctx r membTyp memb membRef |> makeCall r typ callInfo

        | Emitted com ctx r typ (Some callInfo) emitted, _ -> emitted
        | Imported com ctx r typ (Some callInfo) imported -> imported
        | Replaced com ctx r typ callInfo replaced -> replaced
        | Inlined com ctx r typ callee callInfo expr, _ -> expr

        | Try (tryGetIdentFromScope ctx r None) funcExpr, Some entity ->
            if isModuleValueForCalls com entity memb then
                funcExpr
            else
                makeCall r typ callInfo funcExpr

        | _, Some _ when
            com.Options.Language = Beam
            && memb.IsOverrideOrExplicitInterfaceImplementation
            && not memb.IsInstanceMember
            && Option.isNone callInfo.ThisArg
            ->
            let membTyp = makeType ctx.GenericArgs memb.FullType
            memberIdent com ctx r membTyp memb membRef |> makeCall r typ callInfo

        | _, Some entity when
            resolvesStaticInterfaceCalls com.Options.Language
            && memb.IsOverrideOrExplicitInterfaceImplementation
            && not memb.IsInstanceMember
            && Option.isNone callInfo.ThisArg
            ->
            match tryFindImplementedStaticSlot com memb with
            | Some(slotEntity, slot) ->
                let classExpr = FsEnt.Ref entity |> entityIdent com
                callAttachedMember com ctx r typ { callInfo with ThisArg = Some classExpr } slotEntity slot
            | None ->
                $"Cannot find the static abstract member implemented by %s{memb.FullName}"
                |> addErrorAndReturnNull com ctx.InlinePath r

        | _, Some entity when entity.IsDelegate ->
            match callInfo.ThisArg, memb.DisplayName with
            | Some callee, "Invoke" ->
                let callInfo = { callInfo with ThisArg = None }
                makeCall r typ callInfo callee
            | _ ->
                "Only Invoke is supported in delegates"
                |> addErrorAndReturnNull com ctx.InlinePath r

        // Check if this is an interface or abstract/overriden method
        | _, Some entity when
            entity.IsInterface && memb.IsInstanceMember
            || memb.IsOverrideOrExplicitInterfaceImplementation
            || memb.IsDispatchSlot
            ->

            // When calling `super` in an override, it may happen the method is not originally declared
            // by the immediate parent, so we need to go through the hierarchy until we find the original declaration
            // (this is important to get the correct mangled name)
            let entity, memb =
                match memb.IsOverrideOrExplicitInterfaceImplementation, callInfo.ThisArg with
                | true, Some(Fable.Value(Fable.BaseValue _, _)) ->
                    // Only compare param types for overloads (single curried parameter group)
                    let paramTypes =
                        if memb.CurriedParameterGroups.Count = 1 then
                            memb.CurriedParameterGroups[0]
                            |> Seq.map (fun p -> makeType Map.empty p.Type)
                            |> Seq.toArray
                            |> Some
                        else
                            None

                    let returnTypeOverloadSlot =
                        memb.ImplementedAbstractSignatures
                        |> Seq.tryHead
                        |> Option.bind (fun sign ->
                            tryDefinition sign.DeclaringType
                            |> Option.bind (fun (slotEntity, _) ->
                                let slotParamTypes =
                                    if sign.AbstractArguments.Count = 1 then
                                        sign.AbstractArguments[0]
                                        |> Seq.map (fun p -> makeType Map.empty p.Type)
                                        |> Seq.toArray
                                        |> Some
                                    else
                                        None

                                let slotReturnType = makeType Map.empty sign.AbstractReturnType

                                tryFindAbstractMember
                                    com
                                    slotEntity
                                    sign.Name
                                    memb.IsInstanceMember
                                    slotParamTypes
                                    (Some slotReturnType)
                                |> Option.filter (fun slot ->
                                    hasAttrib Atts.allowOverloadOnReturnType slot.Attributes
                                    && typeEquals true slotReturnType (makeType Map.empty slot.ReturnParameter.Type)
                                )
                                |> Option.map (fun slot -> slotEntity, slot)
                            )
                        )

                    match returnTypeOverloadSlot with
                    | Some slot -> slot
                    | None ->
                        let baseEntity =
                            entity
                            |> tryFindBaseEntity (fun ent ->
                                tryFindAbstractMember com ent memb.CompiledName memb.IsInstanceMember paramTypes None
                                |> Option.isSome
                            )
                            |> Option.defaultValue entity

                        // Also find the member from the base entity so the overload hash is computed
                        // with matching generic parameter names. When 'memb' is an override from a
                        // subclass with different generic param names than the base entity, the hash
                        // would be wrong if we use the override member with the base entity. (#3895)
                        let baseMember =
                            tryFindAbstractMember com baseEntity memb.CompiledName memb.IsInstanceMember paramTypes None
                            |> Option.defaultValue memb

                        baseEntity, baseMember
                | _ -> entity, memb

            callAttachedMember com ctx r typ callInfo entity memb

        | _, Some entity when isModuleValueForCalls com entity memb ->
            let typ = makeType ctx.GenericArgs memb.FullType
            memberIdent com ctx r typ memb membRef

        // (optional, Dart only) Call the implicit constructor instead of the mangled one
        | _, Some entity when com.Options.Language = Dart && memb.IsImplicitConstructor ->
            let classExpr = FsEnt.Ref entity |> entityIdent com
            let callInfo = { callInfo with Tags = "new" :: callInfo.Tags }
            makeCall r typ callInfo classExpr
        | _ ->
            // If member looks like a value but behaves like a function (has generic args) the type from F# AST is wrong (#2045).
            let typ = makeType ctx.GenericArgs memb.FullType
            let retTyp = makeType ctx.GenericArgs memb.ReturnParameter.Type
            let callInfo = { callInfo with Tags = "value" :: callInfo.Tags }
            let callExpr = memberIdent com ctx r typ memb membRef |> makeCall r retTyp callInfo

            let fableMember = FsMemberFunctionOrValue(memb)
            // TODO: Move plugin application to FableTransforms
            com.ApplyMemberCallPlugin(fableMember, callExpr)

    let makeCallFrom
        (com: IFableCompiler)
        (ctx: Context)
        r
        typ
        (genArgs: Fable.Type list)
        callee
        args
        (memb: FSharpMemberOrFunctionOrValue)
        =
        let ctx = addGenArgsToContext ctx memb genArgs
        let memberRef = getFunctionMemberRef memb

        Fable.CallInfo.Create(
            ?thisArg = callee,
            args = transformOptionalArguments com ctx r memb args,
            genArgs = genArgs,
            sigArgTypes = getArgTypes com memb,
            // isCons = memb.IsConstructor,
            memberRef = memberRef
        )
        |> makeCallWithArgInfo com ctx r typ callee memb memberRef

    let isScopeInlineValue (ctx: Context) (var: FSharpMemberOrFunctionOrValue) =
        isCompilerGeneratedByRefLocal var
        && ctx.ScopeInlineValues |> List.exists (fun (v, _) -> obj.Equals(v, var))

    let rec tryGetPlaceMutability (expr: FSharpExpr) =
        match expr with
        | FSharpExprPatterns.ThisValue _ -> Some false
        | FSharpExprPatterns.Value v
        | FSharpExprPatterns.Call(None, v, _, _, []) when v.IsValue -> Some v.IsMutable
        | FSharpExprPatterns.FSharpFieldGet(None, _, field) -> Some field.IsMutable
        | FSharpExprPatterns.FSharpFieldGet(Some(IgnoreAddressOf callee), _, field) ->
            tryGetPlaceMutability callee
            |> Option.map (fun isMutable -> isMutable || field.IsMutable)
        | _ -> None

    let isMutablePlace (expr: FSharpExpr) = tryGetPlaceMutability expr = Some true

    let makeValueFrom (com: IFableCompiler) (ctx: Context) r (v: FSharpMemberOrFunctionOrValue) =
        let typ =
            if com.Options.Language <> Rust && isCompilerGeneratedByRefLocal v then
                makeType ctx.GenericArgs v.FullType.GenericArguments[0]
            else
                makeType ctx.GenericArgs v.FullType

        match v, v.DeclaringEntity with
        | _ when typ = Fable.Unit && v.IsCompilerGenerated ->
            // if com.Options.Verbosity = Verbosity.Verbose && not v.IsCompilerGenerated then // See #1516
            //     $"Value %s{v.DisplayName} is replaced with unit constant"
            //     |> addWarning com ctx.InlinePath r
            Fable.Value(Fable.UnitConstant, r)
        | Emitted com ctx r typ None emitted, _ -> emitted
        | Imported com ctx r typ None imported -> imported
        | Try (tryGetIdentFromScope ctx r (Some typ)) expr, _ -> expr
        | _ -> getValueMemberRef v |> memberIdent com ctx r typ v

    /// Runtime checks that tell apart union cases the tag or type test alone cannot
    [<RequireQualifiedAccess>]
    type DerivedCaseTest =
        | HasField of name: string
        | LacksField of name: string
        | FieldOfType of name: string * typ: Fable.Type
        | NotOfType of typ: Fable.Type
        | NotCaseTest of macro: string

    let private tryTaggedUnionTagKey (rule: CaseRules) (unionCase: FSharpUnionCase) =
        match transformStringEnum rule unionCase with
        | Fable.Value(Fable.StringConstant s, _) -> Some("s:" + s)
        | Fable.Value(Fable.BoolConstant b, _) -> Some("b:" + string b)
        | Fable.Value(Fable.NumberConstant(v, _), _) -> Some("n:" + string v)
        | _ -> None

    let taggedUnionTagDisplay (rule: CaseRules) (unionCase: FSharpUnionCase) =
        match FsUnionCase.CompiledValue unionCase with
        | Some(CompiledValue.Integer i) -> string i
        | Some(CompiledValue.Float f) -> string f
        | Some(CompiledValue.Boolean b) -> (string b).ToLowerInvariant()
        | None ->
            match transformStringEnum rule unionCase with
            | Fable.Value(Fable.StringConstant s, _) -> $"\"%s{s}\""
            | _ -> "the same tag"

    type private TaggedUnionField =
        {
            Name: string
            Type: Fable.Type
            Display: string
        }

    let private isIEnumerable (entRef: Fable.EntityRef) =
        entRef.FullName = Types.ienumerableGeneric
        || entRef.FullName = Types.ienumerable

    /// Keep in sync with Fable2Babel.Reflection.transformTypeTest: equal keys are the same runtime test, None is untestable
    let rec private tryRuntimeTypeTestKey (com: Compiler) (typ: Fable.Type) : string option =
        match typ with
        | Fable.String
        | Fable.Char -> Some "string"
        | Fable.Boolean -> Some "boolean"
        | Fable.Number(Decimal, _) -> Some "decimal"
        | Fable.Number((Int64 | UInt64 | Int128 | UInt128 | BigInt | NativeInt | UNativeInt), _) -> Some "bigint"
        | Fable.Number _ -> Some "number"
        | Fable.Regex -> Some "regexp"
        | Fable.LambdaType _
        | Fable.DelegateType _ -> Some "function"
        | Fable.Array _
        | Fable.Tuple _ -> Some "array"
        | Fable.MultiArray(_, 2) -> Some "array2d"
        | Fable.List _ -> Some "list"
        | Fable.Nullable(genArg, _) -> tryRuntimeTypeTestKey com genArg
        | Fable.DeclaredType(entRef, _) ->
            match com.TryGetEntity entRef with
            | None -> None
            | Some _ when isIEnumerable entRef -> Some "iterable"
            | Some _ when isReplacementCandidate entRef -> None
            | Some ent when hasAttribute Atts.stringEnum ent -> Some "string"
            | Some ent when hasAttribute Atts.erase ent && ent.IsFSharpUnion ->
                match ent.UnionCases with
                | [ uci ] when List.isSingle uci.UnionCaseFields ->
                    tryRuntimeTypeTestKey com uci.UnionCaseFields[0].FieldType
                | cases when cases |> List.forall (fun c -> List.isEmpty c.UnionCaseFields) -> Some "string"
                | _ -> None
            | Some ent when
                ent.IsMeasure
                || isErasedOrStringEnumEntity ent
                || isPojoDefinedByConsArgsEntity ent
                ->
                None
            | Some ent when ent.IsInterface && not (isGlobalOrImportedEntity ent) -> None
            | Some ent -> Some("instanceof:" + ent.FullName)
        | _ -> None

    let rec private isSubtypeOf (com: Compiler) (baseFullName: string) (entRef: Fable.EntityRef) =
        entRef.FullName = baseFullName
        || match com.TryGetEntity entRef with
           | None -> false
           | Some ent ->
               ent.AllInterfaces |> Seq.exists (fun ifc -> ifc.Entity.FullName = baseFullName)
               || (
                   match ent.BaseType with
                   | Some baseType -> isSubtypeOf com baseFullName baseType.Entity
                   | None -> false
               )

    /// Whether every value of `sub` also passes the runtime test of `super`
    let private passesTestOf (com: Compiler) (super: Fable.Type) (sub: Fable.Type) =
        match super, sub with
        | Fable.DeclaredType(superRef, _), Fable.DeclaredType(subRef, _) -> isSubtypeOf com superRef.FullName subRef
        | Fable.DeclaredType(superRef, _), (Fable.Array _ | Fable.MultiArray _ | Fable.Tuple _ | Fable.List _) ->
            isIEnumerable superRef
        | _ -> false

    /// A required field that only one side has
    let private tryDistinguishByPresence (mine: TaggedUnionField list) (other: TaggedUnionField list) =
        let isRequired (f: TaggedUnionField) =
            match f.Type with
            | Fable.Option _ -> false
            | _ -> true

        let hasName name (fields: TaggedUnionField list) =
            fields |> List.exists (fun f -> f.Name = name)

        let byPresence =
            mine
            |> List.tryFind (fun f -> isRequired f && not (hasName f.Name other))
            |> Option.map (fun f -> DerivedCaseTest.HasField f.Name)

        let byAbsence () =
            other
            |> List.tryFind (fun f -> isRequired f && not (hasName f.Name mine))
            |> Option.map (fun f -> DerivedCaseTest.LacksField f.Name)

        byPresence |> Option.orElseWith byAbsence

    let private tryDistinguishTaggedUnionCase
        (com: Compiler)
        (mine: TaggedUnionField list)
        (other: TaggedUnionField list)
        =
        let byType () =
            mine
            |> List.tryPick (fun f ->
                match List.tryFind (fun (o: TaggedUnionField) -> o.Name = f.Name) other with
                | None -> None
                | Some o ->
                    match tryRuntimeTypeTestKey com f.Type, tryRuntimeTypeTestKey com o.Type with
                    | Some myKey, Some otherKey when
                        myKey <> otherKey
                        && not (passesTestOf com f.Type o.Type)
                        && not (passesTestOf com o.Type f.Type)
                        ->
                        Some(DerivedCaseTest.FieldOfType(f.Name, f.Type))
                    | _ -> None
            )

        tryDistinguishByPresence mine other |> Option.orElseWith byType

    /// Why a type is known to have no runtime test, None when it has one or when this is unknown
    let private tryUntestableKind (com: Compiler) (typ: Fable.Type) =
        match typ with
        | Fable.Any -> Some "which can hold any value"
        | Fable.GenericParam _ -> Some "a generic parameter unknown at runtime"
        | Fable.DeclaredType(entRef, _) when (tryRuntimeTypeTestKey com typ).IsNone ->
            match com.TryGetEntity entRef with
            | Some ent when isPojoDefinedByConsArgsEntity ent -> Some "a Pojo that is a plain object at runtime"
            | Some ent when ent.IsInterface -> Some "an interface that does not exist at runtime"
            | Some ent when isErasedOrStringEnumEntity ent -> Some "an erased type"
            | _ -> None
        | _ -> None

    let isUntestableType (com: Compiler) (typ: Fable.Type) = (tryUntestableKind com typ).IsSome

    let private describeUntestableType (com: Compiler) (f: TaggedUnionField) =
        let kind =
            tryUntestableKind com f.Type
            |> Option.defaultValue "a type that cannot be tested at runtime"

        $"field '%s{f.Name}' has type '%s{f.Display}', %s{kind}"

    /// Why no field of `mine` tells it apart from `other` at runtime
    let private explainIndistinguishable (com: Compiler) (mine: TaggedUnionField list) (other: TaggedUnionField list) =
        let shared =
            mine
            |> List.choose (fun f -> other |> List.tryFind (fun o -> o.Name = f.Name) |> Option.map (fun o -> f, o))

        match shared |> List.tryFind (fun (f, o) -> f.Type <> o.Type) with
        | None when List.length shared = List.length mine && List.length shared = List.length other ->
            "have the same fields"
        | None -> "differ only by optional fields"
        | Some(f, o) ->
            let reason =
                match tryRuntimeTypeTestKey com f.Type, tryRuntimeTypeTestKey com o.Type with
                | None, _ -> describeUntestableType com f
                | _, None -> describeUntestableType com o
                | Some myKey, Some otherKey when myKey = otherKey ->
                    $"field '%s{f.Name}' has types '%s{f.Display}' and '%s{o.Display}', which look the same at runtime"
                | _ ->
                    let sub, super =
                        if passesTestOf com f.Type o.Type then
                            o, f
                        else
                            f, o

                    $"field '%s{f.Name}' has types '%s{f.Display}' and '%s{o.Display}', and '%s{sub.Display}' is a subtype of '%s{super.Display}'"

            "cannot be told apart at runtime: " + reason

    /// Required members of an interface and the interfaces it inherits, with the names they have at runtime
    let private tryInterfaceMembers (com: Compiler) (typ: Fable.Type) : TaggedUnionField list option =
        let hasRuntimeName (m: Fable.MemberFunctionOrValue) =
            m.Attributes
            |> Seq.forall (fun att ->
                match att.Entity.FullName with
                | Naming.StartsWith Atts.emit _
                | Naming.StartsWith Atts.import _
                | Atts.global_ -> false
                | _ -> true
            )

        let isPlainInterface (ent: Fable.Entity) =
            ent.IsInterface
            && not (hasAttribute Atts.mangle ent)
            && not (ent.FullName.StartsWith("System.", StringComparison.Ordinal))

        let membersOf (ent: Fable.Entity) =
            ent.MembersFunctionsAndValues
            |> Seq.filter (fun m ->
                m.IsInstance
                && not m.IsConstructor
                && not m.IsGetter
                && not m.IsSetter
                && hasRuntimeName m
            )
            |> Seq.map (fun m ->
                {
                    Name =
                        if m.IsProperty then
                            m.DisplayName
                        else
                            m.CompiledName
                    Type =
                        if m.IsProperty then
                            m.ReturnParameter.Type
                        else
                            Fable.Any
                    Display = m.DisplayName
                }
            )

        match typ with
        | Fable.DeclaredType(entRef, _) ->
            match com.TryGetEntity entRef with
            | Some ent when isPlainInterface ent ->
                ent.AllInterfaces
                |> Seq.choose (fun i -> com.TryGetEntity i.Entity)
                |> Seq.filter isPlainInterface
                |> Seq.collect membersOf
                |> Seq.append (membersOf ent)
                |> Seq.distinctBy (fun f -> f.Name)
                |> List.ofSeq
                |> Some
            | _ -> None
        | _ -> None

    /// The interface type a TypeScriptTaggedUnion case compiles to: a single unnamed field of an interface type
    let tryInlinedTaggedUnionCase (com: Compiler) (unionCase: FSharpUnionCase) =
        tryInlinedTaggedUnionCaseType com (FsUnionCase unionCase)

    /// Whether the interface of an inlined TypeScriptTaggedUnion case declares the tag member, None when the case is not inlined or the members are unknown
    let inlinedTaggedUnionCaseHasTag (com: Compiler) (tagName: string) (unionCase: FSharpUnionCase) =
        tryInlinedTaggedUnionCase com unionCase
        |> Option.bind (tryInterfaceMembers com)
        |> Option.map (List.exists (fun m -> m.Name = tagName))

    /// One check per other case with the same tag value, or the case the fields cannot exclude
    let deriveDerivedCaseTests
        (com: Compiler)
        (tdef: FSharpEntity)
        (rule: CaseRules)
        (unionCase: FSharpUnionCase)
        : Result<DerivedCaseTest list, FSharpUnionCase * string>
        =
        let fieldsOf (uc: FSharpUnionCase) =
            match tryInlinedTaggedUnionCase com uc with
            | Some typ -> tryInterfaceMembers com typ |> Option.defaultValue []
            | None ->
                uc.Fields
                |> Seq.map (fun fi ->
                    {
                        Name = FsField.FSharpFieldName fi
                        Type = makeType Map.empty fi.FieldType
                        Display = fi.FieldType.Format(FSharpDisplayContext.Empty.WithShortTypeNames(true))
                    }
                )
                |> List.ofSeq

        match tryTaggedUnionTagKey rule unionCase with
        | None -> Ok []
        | Some myTag ->
            let myFields = fieldsOf unionCase

            tdef.UnionCases
            |> Seq.filter (fun uc -> uc.Name <> unionCase.Name && tryTaggedUnionTagKey rule uc = Some myTag)
            |> Seq.fold
                (fun acc other ->
                    match acc with
                    | Error _ -> acc
                    | Ok tests ->
                        let otherFields = fieldsOf other

                        let byCaseTest () =
                            FsUnionCase.CaseTest other |> Option.map DerivedCaseTest.NotCaseTest

                        match
                            tryDistinguishTaggedUnionCase com myFields otherFields
                            |> Option.orElseWith byCaseTest
                        with
                        | Some test -> Ok(tests @ [ test ])
                        | None -> Error(other, explainIndistinguishable com myFields otherFields)
                )
                (Ok [])
            |> Result.map List.distinct

    /// Checks added to the type test of an erased union case, or why the type test is not enough
    [<RequireQualifiedAccess>]
    type ErasedUnionCaseTests =
        | Tests of DerivedCaseTest list
        | Untestable of reason: string
        | Ambiguous of other: FSharpUnionCase * reason: string

    /// Checks that exclude the other cases from this one: negated type tests, interface members, or negated CaseTests
    let deriveErasedUnionCaseTests
        (com: Compiler)
        (tdef: FSharpEntity)
        (unionCase: FSharpUnionCase)
        (payloadType: FSharpUnionCase -> Fable.Type option)
        : ErasedUnionCaseTests
        =
        let display (uc: FSharpUnionCase) =
            uc.Fields[0].FieldType.Format(FSharpDisplayContext.Empty.WithShortTypeNames(true))

        let describeUntestable (uc: FSharpUnionCase) (typ: Fable.Type) kind =
            match typ with
            | Fable.Any -> $"type '%s{display uc}' can hold any value"
            | _ -> $"type '%s{display uc}' is %s{kind}"

        let byCaseTest (other: FSharpUnionCase) =
            FsUnionCase.CaseTest other |> Option.map DerivedCaseTest.NotCaseTest

        match payloadType unionCase with
        | None -> ErasedUnionCaseTests.Tests []
        | Some myType ->
            let myKind = tryUntestableKind com myType

            let myMembers =
                if myKind.IsSome then
                    tryInterfaceMembers com myType
                else
                    None

            match myKind, myMembers with
            | Some kind, None -> ErasedUnionCaseTests.Untestable(describeUntestable unionCase myType kind)
            | _ ->
                let myKey = tryRuntimeTypeTestKey com myType

                let excludeByType (other: FSharpUnionCase) (otherType: Fable.Type) =
                    let isSubtype = passesTestOf com myType otherType

                    let sameKey = myKey.IsSome && myKey = tryRuntimeTypeTestKey com otherType

                    if not isSubtype && not sameKey then
                        Ok []
                    else
                        match byCaseTest other with
                        | Some test -> Ok [ test ]
                        | None when isSubtype -> Error $"'%s{display other}' is a subtype of '%s{display unionCase}'"
                        | None when display unionCase = display other -> Error $"both have type '%s{display unionCase}'"
                        | None ->
                            Error $"types '%s{display unionCase}' and '%s{display other}' look the same at runtime"

                let excludeByMembers (mine: TaggedUnionField list) (other: FSharpUnionCase) (otherType: Fable.Type) =
                    match tryUntestableKind com otherType with
                    | None -> Ok [ DerivedCaseTest.NotOfType otherType ]
                    | Some otherKind ->
                        let theirs = tryInterfaceMembers com otherType

                        match
                            theirs
                            |> Option.bind (tryDistinguishByPresence mine)
                            |> Option.orElseWith (fun () -> byCaseTest other)
                        with
                        | Some test -> Ok [ test ]
                        | None when theirs.IsSome ->
                            Error
                                $"interfaces '%s{display unionCase}' and '%s{display other}' have no required member that tells them apart"
                        | None -> Error(describeUntestable other otherType otherKind)

                let exclude =
                    match myMembers with
                    | Some mine -> excludeByMembers mine
                    | None -> excludeByType

                tdef.UnionCases
                |> Seq.filter (fun uc -> uc.Name <> unionCase.Name)
                |> Seq.fold
                    (fun acc other ->
                        match acc, payloadType other with
                        | ErasedUnionCaseTests.Tests tests, Some otherType ->
                            match exclude other otherType with
                            | Ok more -> ErasedUnionCaseTests.Tests(tests @ more)
                            | Error reason -> ErasedUnionCaseTests.Ambiguous(other, reason)
                        | _ -> acc
                    )
                    (ErasedUnionCaseTests.Tests [])
                |> function
                    | ErasedUnionCaseTests.Tests tests ->
                        tests
                        |> List.distinct
                        |> List.sortBy (
                            function
                            | DerivedCaseTest.NotOfType _ -> 0
                            | _ -> 1
                        )
                        |> ErasedUnionCaseTests.Tests
                    | result -> result
