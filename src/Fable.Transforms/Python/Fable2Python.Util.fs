module rec Fable.Transforms.Python.Util

open System
open Fable
open Fable.AST
open Fable.Py
open Fable.Transforms
open Fable.Transforms.Python.AST
open Fable.Transforms.Python.Types

// TODO: All things that depend on the library should be moved to Replacements
// to become independent of the specific implementation
module Lib =
    let libCall (com: IPythonCompiler) ctx r moduleName memberName args =
        Expression.call (com.TransformImport(ctx, memberName, getLibPath com moduleName), args, ?loc = r)

    let libConsCall (com: IPythonCompiler) ctx r moduleName memberName args =
        Expression.call (com.TransformImport(ctx, memberName, getLibPath com moduleName), args, ?loc = r)

    let libValue (com: IPythonCompiler) ctx moduleName memberName =
        com.TransformImport(ctx, memberName, getLibPath com moduleName)

    let tryPyConstructor (com: IPythonCompiler) ctx ent =
        match Py.Replacements.tryConstructor com ent with
        | Some e -> com.TransformAsExpr(ctx, e) |> Some
        | None -> None

    let pyConstructor (com: IPythonCompiler) ctx ent =
        let entRef = Py.Replacements.constructor com ent
        com.TransformAsExpr(ctx, entRef)

module Util =
    open Lib

    /// Returns true if this is a core library union type (Result, Choice) in user code
    /// that should import case constructors from fable_library.
    /// Only matches Microsoft.FSharp.Core.* (user code), not FSharp.Core.* (library source)
    /// to avoid circular imports when compiling the library itself.
    let isLibraryUnionType (fullName: string) =
        match fullName with
        | Types.result -> true
        | fn when fn.StartsWith("Microsoft.FSharp.Core.FSharpChoice`", StringComparison.Ordinal) -> true
        | _ -> false

    /// Returns true if this union type should use simple case names (Choice1Of2, Ok, Error)
    /// rather than prefixed names (MyUnion_Case1). Used for naming case classes.
    /// This matches both user code (Microsoft.FSharp.Core.*) and library source (FSharp.Core.*).
    let usesSimpleCaseNames (fullName: string) =
        match fullName with
        | Types.result -> true
        | fn when fn.StartsWith("Microsoft.FSharp.Core.FSharpChoice`", StringComparison.Ordinal) -> true
        | fn when fn.StartsWith("FSharp.Core.FSharpChoice`", StringComparison.Ordinal) -> true
        | "FSharp.Core.FSharpResult`2" -> true
        | _ -> false

    let getUnionCaseName (uci: Fable.UnionCase) =
        match uci.CompiledName with
        | Some cname -> cname
        | None -> uci.Name

    let getUnionCaseClassName
        (com: IPythonCompiler)
        (ent: Fable.Entity)
        (uci: Fable.UnionCase)
        (entityName: string option)
        =
        let caseName = getUnionCaseName uci

        if usesSimpleCaseNames ent.FullName then
            caseName
        else
            let unionName =
                match entityName with
                | Some name -> name
                | None -> FSharp2Fable.Helpers.getEntityDeclarationName com ent.Ref

            $"%s{unionName}_%s{caseName}"

    let getUnionCaseRef
        (com: IPythonCompiler)
        ctx
        (entRef: Fable.EntityRef)
        (ent: Fable.Entity)
        (uci: Fable.UnionCase)
        =
        if isLibraryUnionType entRef.FullName then
            let moduleName =
                if entRef.FullName = Types.result then
                    "result"
                else
                    "choice"

            libValue com ctx moduleName (getUnionCaseName uci)
        else
            let caseClassName = getUnionCaseClassName com ent uci None

            match entRef.SourcePath with
            | Some path when path <> com.CurrentFile ->
                let importPath = Path.getRelativeFileOrDirPath false com.CurrentFile false path
                com.GetImportExpr(ctx, importPath, caseClassName)
            | _ -> com.GetIdentifierAsExpr(ctx, caseClassName)

    /// Ensures a statement list is non-empty by adding Pass if needed.
    /// Python requires at least one statement in function/class/match bodies.
    let ensureNonEmptyBody stmts =
        match stmts with
        | [] -> [ Statement.Pass ]
        | _ -> stmts

    /// Extract the element type from an array type for vararg annotations.
    /// For Array<T>, returns T. For other types, returns Any as fallback.
    let getVarArgElementType (paramType: Fable.Type) : Fable.Type =
        match paramType with
        | Fable.Array(elemType, _) -> elemType
        | _ -> Fable.Any // Fallback if not array type

    /// Splits a list of items into regular items and an optional vararg item.
    /// When hasSpread is true and items is non-empty, the last item becomes the vararg.
    let splitVarArg<'T> (hasSpread: bool) (items: 'T list) : 'T list * 'T option =
        if hasSpread && not items.IsEmpty then
            let regular = items |> List.take (items.Length - 1)
            let vararg = items |> List.last
            regular, Some vararg
        else
            items, None

    /// Adjusts Arguments to move the last arg to vararg when hasSpread is true.
    /// Removes the annotation from vararg since Python infers it from *args.
    let adjustArgsForSpread (hasSpread: bool) (args: Arguments) : Arguments =
        let len = args.Args.Length

        if not hasSpread || len = 0 then
            args
        else
            { args with
                VarArg = Some { args.Args[len - 1] with Annotation = None }
                Args = args.Args[.. len - 2]
            }

    let hasAttribute fullName (atts: Fable.Attribute seq) =
        atts |> Seq.exists (fun att -> att.Entity.FullName = fullName)

    let hasAnyEmitAttribute (atts: Fable.Attribute seq) =
        hasAttribute Atts.emitAttr atts
        || hasAttribute Atts.emitMethod atts
        || hasAttribute Atts.emitConstructor atts
        || hasAttribute Atts.emitIndexer atts
        || hasAttribute Atts.emitProperty atts

    /// Check if a type contains any generic parameters (recursively).
    /// Used to determine if Option<T> should use Option[T] annotation vs T | None.
    /// Note: This is duplicated from Annotation.fs due to compilation order (Util.fs compiles first).
    let private containsGenericParams (t: Fable.Type) =
        FSharp2Fable.Util.getGenParamNames [ t ] |> List.isEmpty |> not

    /// Check if an Option type has a concrete inner type (erases to T | None).
    /// Returns true when inner type is concrete, meaning Option[T] -> T | None.
    let hasConcreteOptionInner (typ: Fable.Type) =
        match typ with
        | Fable.Option(innerType, _) -> not (mustWrapOption innerType)
        | _ -> false

    /// Check if inner type of Option is a callable with generic params (needs wrapping)
    let private isCallableWithGenerics (t: Fable.Type) =
        match t with
        | Fable.LambdaType _
        | Fable.DelegateType _ -> containsGenericParams t
        | _ -> false

    /// Check if a call expression needs Option erase from Option[T] to T | None.
    /// When target type is Option<ConcreteType> (erased to T | None), we need to erase
    /// because library functions use Option[T] (wrapped form) in their signatures,
    /// but actual runtime values are not wrapped for concrete types.
    /// Also handles function types (LambdaType) where the return type contains a concrete Option,
    /// using the erase() overload for Callable[..., Option[T]] -> Callable[..., T | None].
    let rec private needsOptionEraseForCall (targetType: Fable.Type) =
        match targetType with
        // Don't erase if inner type is callable with generic params - both annotation and runtime use wrapped form
        | Fable.Option(tgtInner, _) when not (mustWrapOption tgtInner) && not (isCallableWithGenerics tgtInner) -> true
        // Handle function types where return type is a concrete Option
        // erase() has an overload: Callable[..., Option[T]] -> Callable[..., T | None]
        | Fable.LambdaType(_, returnType) -> needsOptionEraseForCall returnType
        | Fable.DelegateType(_, returnType) -> needsOptionEraseForCall returnType
        | _ -> false

    /// Check if binding needs Option erase from Option[T] to T | None.
    let needsOptionEraseForBinding (value: Fable.Expr) (targetType: Fable.Type) =
        match value with
        | Fable.Call _
        | Fable.CurriedApply _ -> needsOptionEraseForCall targetType
        | _ -> false

    /// Check if return expression needs Option erase from Option[T] to T | None.
    /// Used when returning from a function where the expected return type is T | None
    /// but the actual expression returns Option[T] (wrapped form).
    let needsOptionEraseForReturn (value: Fable.Expr) (expectedReturnType: Fable.Type) =
        match value with
        | Fable.Call _
        | Fable.CurriedApply _ -> needsOptionEraseForCall expectedReturnType
        | _ -> false

    /// Recursively check if a type contains Option (wrapped or erased).
    let rec private containsOption (typ: Fable.Type) =
        match typ with
        | Fable.Option _ -> true
        | Fable.Tuple(types, _) -> types |> List.exists containsOption
        | Fable.Array(elemType, _)
        | Fable.MultiArray(elemType, _) -> containsOption elemType
        | Fable.List elemType -> containsOption elemType
        | _ -> false

    /// Check if a type is an invariant container (Array or List) with Options inside.
    /// This detects cases where function return types use Option[T] for generics
    /// but variable annotations would use T | None for concrete types, causing
    /// invariance mismatch errors in Pyright.
    let private isInvariantContainerWithOptions (typ: Fable.Type) =
        match typ with
        | Fable.Array(elemType, _)
        | Fable.MultiArray(elemType, _) -> containsOption elemType
        | Fable.List elemType -> containsOption elemType
        | _ -> false

    /// Check if we should skip type annotation to avoid Option[T] vs T | None mismatch.
    /// When a Call returns an invariant container (Array/List) with Options inside,
    /// the function signature uses Option[T] for generics, but the variable annotation
    /// would use erased T | None. Since Array/List are invariant, this causes type errors.
    /// Skip the annotation and let Python infer from function return type.
    let valueExtractsFromInvariantContainer (value: Fable.Expr) (varType: Fable.Type) =
        match value with
        | Fable.Call _ ->
            // When a call returns an invariant container with Options, skip annotation
            isInvariantContainerWithOptions varType
        | Fable.Get(_, Fable.ListHead, _, _) -> containsOption varType
        | Fable.Get(_, Fable.ListTail, _, _) -> containsOption varType
        | Fable.Get(expr, Fable.ExprGet _, _, _) -> isInvariantContainerWithOptions expr.Type && containsOption varType
        | _ -> false

    /// Check if a binding is assigning from a wrapped option after None check.
    /// Pattern: `if x is not None: x2 = x` where x has wrapped Option type.
    /// After narrowing, x is SomeWrapper[T] | T, but annotation expects T.
    /// Skip annotation to avoid type mismatch.
    let isWrappedOptionNarrowingAssignment (value: Fable.Expr) =
        match value with
        | Fable.IdentExpr ident ->
            // Check if the source has a wrapped option type
            match ident.Type with
            | Fable.Option(innerType, _) -> mustWrapOption innerType
            | _ -> false
        | _ -> false

    /// Get narrowed contexts for then/else branches based on a guard expression
    /// Returns (thenCtx, elseCtx) with appropriate type narrowing applied
    let getNarrowedContexts (ctx: Context) (guardExpr: Fable.Expr) : Context * Context =
        match guardExpr with
        | Fable.Test(Fable.IdentExpr ident, Fable.TypeTest typ, _) ->
            // TypeTest: then branch has the narrowed type
            { ctx with NarrowedTypes = Map.add ident.Name typ ctx.NarrowedTypes }, ctx
        | Fable.Test(Fable.IdentExpr ident, Fable.OptionTest nonEmpty, _) ->
            // OptionTest: only narrow for erased options (T | None), not wrapped options (Option[T])
            // Wrapped options require value() call to unwrap, so the type doesn't change
            match ident.Type with
            | Fable.Option(innerType, _) when not (mustWrapOption innerType) ->
                // Erased option: type narrows from T | None to T
                if nonEmpty then
                    // v is not None: then branch has the unwrapped type
                    { ctx with NarrowedTypes = Map.add ident.Name innerType ctx.NarrowedTypes }, ctx
                else
                    // v is None: else branch has the unwrapped type
                    ctx, { ctx with NarrowedTypes = Map.add ident.Name innerType ctx.NarrowedTypes }
            | _ ->
                // Wrapped option or non-option: no type narrowing
                ctx, ctx
        | _ -> ctx, ctx

    /// Recursively check if a type contains Option with generic parameter that requires wrapping.
    /// This checks return types of lambdas for Option[GenericParam].
    let rec private hasWrappedOptionInReturnType (typ: Fable.Type) =
        match typ with
        | Fable.LambdaType(_, returnType) ->
            // Check if return type is Option[GenericParam] or recurse into nested lambdas
            match returnType with
            | Fable.Option(inner, _) -> mustWrapOption inner
            | Fable.LambdaType _ -> hasWrappedOptionInReturnType returnType
            | _ -> false
        | _ -> false

    /// Check if a type would have its Option return type erased (T | None instead of Option[T]).
    /// Returns true when the return type is Option[ConcreteType] which gets erased.
    let rec private hasErasedOptionReturnType (typ: Fable.Type) =
        match typ with
        | Fable.LambdaType(_, returnType) ->
            match returnType with
            | Fable.Option(inner, _) -> not (mustWrapOption inner) // Erased when NOT wrapped
            | Fable.LambdaType _ -> hasErasedOptionReturnType returnType
            | _ -> false
        | _ -> false

    /// Check if a callback argument needs widen() to convert erased Option callback
    /// to wrapped Option form for type checker compatibility.
    /// Returns true when:
    /// - Expected type is Callable with Option[GenericParam] in return position
    /// - Actual arg is a lambda/function that would have erased Option return type
    let needsOptionWidenForArg (expectedType: Fable.Type option) (argExpr: Fable.Expr) =
        match expectedType with
        | Some sigType when hasWrappedOptionInReturnType sigType ->
            // Check if argument is a callable with ERASED Option return type
            // If arg already has wrapped Option return, don't apply widen()
            match argExpr with
            | Fable.Lambda _
            | Fable.Delegate _ ->
                // Check if the lambda's return type would be erased
                hasErasedOptionReturnType argExpr.Type
            | Fable.IdentExpr ident ->
                // Check if the identifier's type has erased Option return
                hasErasedOptionReturnType ident.Type
            | Fable.Get(_, Fable.FieldGet fieldInfo, _, _) ->
                // Field access to a function
                match fieldInfo.FieldType with
                | Some typ -> hasErasedOptionReturnType typ
                | None -> false
            | _ -> false
        | _ -> false

    let needsUnitCallableEraseForArg (expectedType: Fable.Type option) (argExpr: Fable.Expr) =
        let rec mismatches expected actual =
            match FableTransforms.uncurryType expected, FableTransforms.uncurryType actual with
            | Fable.DelegateType([ Fable.GenericParam _ ], _), Fable.DelegateType([ Fable.Unit ], _) -> true
            | Fable.DelegateType(expectedArgs, _), Fable.DelegateType(actualArgs, _)
            | Fable.Tuple(expectedArgs, _), Fable.Tuple(actualArgs, _) ->
                List.sameLength expectedArgs actualArgs
                && List.exists2 mismatches expectedArgs actualArgs
            | _ -> false

        // Generic-to-unit callback inputs need the typing adapter both directly and inside callbacks.
        expectedType
        |> Option.exists (fun expected ->
            match FableTransforms.uncurryType expected, FableTransforms.uncurryType argExpr.Type with
            | Fable.DelegateType _, Fable.DelegateType _ -> mismatches expected argExpr.Type
            | _ -> false
        )

    // Identifiers at call sites carry the instantiated type, not the declared generic one
    let withDeclaredFunctionTypes (ctx: Context) (bindings: (Fable.Ident * Fable.Expr) list) =
        let declared =
            (ctx.DeclaredFunctionTypes, bindings)
            ||> List.fold (fun declared (ident, value) ->
                match value with
                | Fable.Lambda _
                | Fable.Delegate _ -> Map.add ident.Name ident.Type declared
                | _ -> Map.remove ident.Name declared
            )

        { ctx with DeclaredFunctionTypes = declared }

    // uncurryApplications emits an empty SignatureArgTypes for local function calls
    let calleeSignatureArgTypes (ctx: Context) (callee: Fable.Expr) (callInfo: Fable.CallInfo) =
        let calleeType =
            match callee with
            | Fable.IdentExpr ident ->
                Map.tryFind ident.Name ctx.DeclaredFunctionTypes
                |> Option.defaultValue callee.Type
            | _ -> callee.Type

        match callInfo.SignatureArgTypes, FableTransforms.uncurryType calleeType with
        | [], Fable.DelegateType(argTypes, _) when List.sameLength argTypes callInfo.Args -> argTypes
        | _ -> []

    /// Wraps None values in cast(type, None) for type safety.
    /// Skips if type annotation is also None (unit type).
    let wrapNoneInCast (com: IPythonCompiler) ctx (value: Expression) (typeAnnotation: Expression) : Expression =
        match value, typeAnnotation with
        | Expression.Name { Id = Identifier "None" }, Expression.Name { Id = Identifier "None" } -> value // No cast needed for None: None = None
        | Expression.Name { Id = Identifier "None" }, _ ->
            let cast = com.GetImportExpr(ctx, "typing", "cast")
            Expression.call (cast, [ typeAnnotation; value ])
        | _ -> value

    let parseClassStyle (styleStr: int) =
        match styleStr with
        | 0 -> ClassStyle.Properties
        | 1 -> ClassStyle.Attributes
        | _ -> ClassStyle.Properties // Default to Properties for unknown values

    /// Tries to find a ClassAttributesTemplateAttribute on the attribute's type
    /// and extract the style and init parameters
    let private tryGetTemplateClassAttributes (com: Fable.Compiler) (att: Fable.Attribute) =
        com.TryGetEntity(att.Entity)
        |> Option.bind (fun attEntity ->
            attEntity.Attributes
            |> Seq.tryFind (fun a -> a.Entity.FullName = Atts.pyClassAttributesTemplate)
            |> Option.bind (fun templateAtt ->
                match templateAtt.ConstructorArgs with
                | [ :? int as styleParam ] ->
                    Some
                        {
                            Style = parseClassStyle styleParam
                            Init = false // Default for single-arg constructor
                        }
                | [ :? int as styleParam; :? bool as initParam ] ->
                    Some
                        {
                            Style = parseClassStyle styleParam
                            Init = initParam
                        }
                | _ -> None
            )
        )

    let hasPythonClassAttribute (com: Fable.Compiler) (atts: Fable.Attribute seq) =
        hasAttribute Atts.pyClassAttributes atts
        || atts
           |> Seq.exists (fun att -> tryGetTemplateClassAttributes com att |> Option.isSome)

    let getPythonClassParameters (com: Fable.Compiler) (atts: Fable.Attribute seq) =
        let defaultParams = ClassAttributes.Default

        // First check for direct ClassAttributes attribute
        let directResult =
            atts
            |> Seq.tryFind (fun att -> att.Entity.FullName = Atts.pyClassAttributes)
            |> Option.map (fun att ->
                match att.ConstructorArgs with
                | [] -> defaultParams
                | [ :? int as styleParam ] -> { defaultParams with Style = parseClassStyle styleParam }
                | [ :? int as styleParam; :? bool as initParam ] ->
                    {
                        Style = parseClassStyle styleParam
                        Init = initParam
                    }
                | _ -> defaultParams
            )

        // If no direct attribute, check for template attributes
        match directResult with
        | Some result -> result
        | None ->
            atts
            |> Seq.tryPick (fun att -> tryGetTemplateClassAttributes com att)
            |> Option.defaultValue defaultParams

    /// Tries to find a DecorateTemplateAttribute on the attribute's type
    /// and format the template with the attribute's constructor args
    let private tryGetTemplateDecoratorInfo (com: Fable.Compiler) (att: Fable.Attribute) =
        com.TryGetEntity(att.Entity)
        |> Option.bind (fun attEntity ->
            attEntity.Attributes
            |> Seq.tryFind (fun a -> a.Entity.FullName = Atts.pyDecorateTemplate)
            |> Option.bind (fun templateAtt ->
                match templateAtt.ConstructorArgs with
                | [ :? string as template ] ->
                    Some
                        {
                            Decorator = String.Format(template, att.ConstructorArgs |> List.toArray)
                            Parameters = ""
                            ImportFrom = ""
                        }
                | [ :? string as template; :? string as importFrom ] ->
                    Some
                        {
                            Decorator = String.Format(template, att.ConstructorArgs |> List.toArray)
                            Parameters = ""
                            ImportFrom = importFrom
                        }
                | _ -> None
            )
        )

    /// Extracts decorator information from entity attributes
    /// Constructor args order: (decorator, importFrom, parameters)
    let getDecoratorInfo (com: Fable.Compiler) (atts: Fable.Attribute seq) =
        atts
        |> Seq.choose (fun att ->
            if att.Entity.FullName = Atts.pyDecorate then
                match att.ConstructorArgs with
                | [ :? string as decorator ] ->
                    Some
                        {
                            Decorator = decorator
                            Parameters = ""
                            ImportFrom = ""
                        }
                | [ :? string as decorator; :? string as importFrom ] ->
                    Some
                        {
                            Decorator = decorator
                            Parameters = ""
                            ImportFrom = importFrom
                        }
                | [ :? string as decorator; :? string as importFrom; :? string as parameters ] ->
                    Some
                        {
                            Decorator = decorator
                            Parameters = parameters
                            ImportFrom = importFrom
                        }
                | _ -> None // Invalid decorator
            else
                // Try to find a DecorateTemplateAttribute on this attribute's type
                tryGetTemplateDecoratorInfo com att
        )
        |> Seq.toList

    /// Generates Python decorator expressions from DecoratorInfo
    /// The decorator string is emitted verbatim. If ImportFrom is specified,
    /// an import statement is generated automatically.
    let generateDecorators (com: IPythonCompiler) (ctx: Context) (decoratorInfos: DecoratorInfo list) =
        decoratorInfos
        |> List.map (fun info ->
            // Handle import if ImportFrom is specified
            if not (String.IsNullOrEmpty info.ImportFrom) then
                // This triggers the import: from {importFrom} import {decorator}
                com.GetImportExpr(ctx, info.ImportFrom, info.Decorator) |> ignore

            if String.IsNullOrEmpty info.Parameters then
                // Simple decorator without parameters: @decorator
                Expression.emit (info.Decorator, [])
            else
                // Decorator with parameters: @decorator(param1=value1, param2=value2)
                Expression.emit ($"%s{info.Decorator}(%s{info.Parameters})", [])
        )

    let getIdentifier (_com: IPythonCompiler) (_ctx: Context) (name: string) =
        let name = Helpers.clean name
        Identifier name

    let (|TransformExpr|) (com: IPythonCompiler) ctx e : Expression * Statement list = com.TransformAsExpr(ctx, e)

    [<return: Struct>]
    let (|Function|_|) =
        function
        | Fable.Lambda(arg, body, _) -> ValueSome([ arg ], body)
        | Fable.Delegate(args, body, _, []) -> ValueSome(args, body)
        | _ -> ValueNone

    let getUniqueNameInRootScope (ctx: Context) name =
        let name =
            (name, Naming.NoMemberPart)
            ||> Naming.sanitizeIdent (fun name ->
                name <> "str" // Do not rewrite `str`
                && (ctx.UsedNames.RootScope.Contains(name)
                    || ctx.UsedNames.DeclarationScopes.Contains(name))
            )

        ctx.UsedNames.RootScope.Add(name) |> ignore
        Helpers.clean name

    let getUniqueNameInDeclarationScope (ctx: Context) name =
        let name =
            (name, Naming.NoMemberPart)
            ||> Naming.sanitizeIdent (fun name ->
                ctx.UsedNames.RootScope.Contains(name)
                || ctx.UsedNames.CurrentDeclarationScope.Contains(name)
            )

        ctx.UsedNames.CurrentDeclarationScope.Add(name) |> ignore

        name

    /// Determines if we should use the special field naming convention (toFieldSnakeCase)
    /// for the given entity. Returns true for user-defined F# records, false for built-in types.
    let shouldUseRecordFieldNaming (ent: Fable.Entity) =
        ent.IsFSharpRecord
        && not (ent.FullName.StartsWith("Microsoft.FSharp.Core", StringComparison.Ordinal))

    /// Determines if we should use the special field naming convention (toFieldSnakeCase)
    /// for the given entity reference. Returns true for user-defined F# records, false for built-in types.
    let shouldUseRecordFieldNamingForRef (entityRef: Fable.EntityRef) (ent: Fable.Entity) =
        ent.IsFSharpRecord
        && not (entityRef.FullName.StartsWith("Microsoft.FSharp.Core", StringComparison.Ordinal))

    // Helper function to determine the kind of field access for proper naming
    let getFieldNamingKind (com: IPythonCompiler) (typ: Fable.Type) (fieldName: string) : FieldNamingKind =
        match typ with
        | Fable.DeclaredType(entityRef, _) when fieldName.EndsWith("@", System.StringComparison.Ordinal) ->
            match com.TryGetEntity entityRef with
            | Some ent ->
                ent.MembersFunctionsAndValues
                |> Seq.tryFind (fun memb -> (memb.IsGetter || memb.IsSetter) && $"%s{memb.DisplayName}@" = fieldName)
                |> function
                    | Some memb when memb.IsInstance -> InstancePropertyBacking
                    | Some _ -> StaticProperty
                    | None -> RegularField
            | None -> InstancePropertyBacking // Conservative fallback for unknown entities
        | _ -> RegularField

    /// Checks if a field name is an actual record field (not a property/method)
    let isRecordField (ent: Fable.Entity) (fieldName: string) =
        ent.FSharpFields |> List.exists (fun f -> f.Name = fieldName)

    // Helper function to apply the appropriate naming convention based on field type and naming kind
    let applyFieldNaming
        (com: IPythonCompiler)
        (narrowedType: Fable.Type)
        (fieldName: string)
        (handleAnonymousRecords: bool)
        =
        match getFieldNamingKind com narrowedType fieldName with
        | InstancePropertyBacking -> fieldName |> Naming.toPropertyBackingFieldNaming
        | StaticProperty -> fieldName |> Naming.toPropertyNaming
        | RegularField ->
            match narrowedType with
            | Fable.AnonymousRecordType _ when handleAnonymousRecords -> fieldName // Use the field name as is for anonymous records
            | Fable.DeclaredType(entityRef, _) ->
                match com.TryGetEntity entityRef with
                | Some ent when shouldUseRecordFieldNamingForRef entityRef ent && isRecordField ent fieldName ->
                    fieldName |> Naming.toFieldSnakeCase |> Helpers.clean
                | _ -> fieldName |> Naming.toPythonNaming // Fallback to Python naming for other types
            | _ -> fieldName |> Naming.toPropertyNaming

    type NamedTailCallOpportunity(com: IPythonCompiler, ctx, name, args: Fable.Ident list) =
        // Capture the current argument values to prevent delayed references from getting corrupted,
        // for that we use block-scoped ES2015 variable declarations. See #681, #1859
        // TODO: Local unique ident names
        let argIds =
            args
            |> FSharp2Fable.Util.discardUnitArg
            |> List.map (fun arg ->
                let name = getUniqueNameInDeclarationScope ctx (arg.Name + "_mut")
                // Ignore type annotation here as it generates unnecessary typevars
                Arg.arg name
            )

        interface ITailCallOpportunity with
            member _.Label = name
            member _.Args = argIds

            member _.IsRecursiveRef(e) =
                match e with
                | Fable.IdentExpr id -> name = id.Name
                | _ -> false

    let getDecisionTarget (ctx: Context) targetIndex =
        match List.tryItem targetIndex ctx.DecisionTargets with
        | None -> failwith $"Cannot find DecisionTree target %i{targetIndex}"
        | Some(idents, target) -> idents, target

    let rec isPyStatement ctx preferStatement (expr: Fable.Expr) =
        match expr with
        | Fable.Unresolved _
        | Fable.Value _
        | Fable.Import _
        | Fable.IdentExpr _
        | Fable.Lambda _
        | Fable.Delegate _
        | Fable.ObjectExpr _
        | Fable.Call _
        | Fable.CurriedApply _
        | Fable.Operation _
        | Fable.Get _
        | Fable.Test _
        | Fable.Quote _
        | Fable.TypeCast _ -> false

        | Fable.TryCatch _
        | Fable.Sequential _
        | Fable.Let _
        | Fable.LetRec _
        | Fable.Set _
        | Fable.ForLoop _
        | Fable.WhileLoop _ -> true
        | Fable.Extended(kind, _) ->
            match kind with
            | Fable.Throw _
            | Fable.Debugger -> true
            | Fable.Curry _ -> false

        // TODO: If IsJsSatement is false, still try to infer it? See #2414
        // /^\s*(break|continue|debugger|while|for|switch|if|try|let|const|var)\b/
        | Fable.Emit(i, _, _) -> i.IsStatement

        | Fable.DecisionTreeSuccess(targetIndex, _, _) ->
            getDecisionTarget ctx targetIndex |> snd |> isPyStatement ctx preferStatement

        // Make it also statement if we have more than, say, 3 targets?
        // That would increase the chances to convert it into a switch
        | Fable.DecisionTree(_, targets) -> preferStatement || List.exists (snd >> isPyStatement ctx false) targets

        | Fable.IfThenElse(_, thenExpr, elseExpr, _) ->
            preferStatement
            || isPyStatement ctx false thenExpr
            || isPyStatement ctx false elseExpr

    let addErrorAndReturnNull (com: Compiler) (range: SourceLocation option) (error: string) =
        addError com [] range error
        Expression.none

    let ident (com: IPythonCompiler) (ctx: Context) (id: Fable.Ident) = com.GetIdentifier(ctx, id.Name)

    let identAsExpr (com: IPythonCompiler) (ctx: Context) (id: Fable.Ident) =
        com.GetIdentifierAsExpr(ctx, Naming.toPythonNaming id.Name)

    let getNarrowedType (ctx: Context) (id: Fable.Ident) =
        match Map.tryFind id.Name ctx.NarrowedTypes with
        | Some narrowedType -> narrowedType
        | None -> id.Type

    let thisExpr = Expression.name "self"

    let hasClassMethod name (classMembers: Statement list) =
        classMembers
        |> List.exists (
            function
            | FunctionDef { Name = Identifier key } -> key = name
            | _ -> false
        )

    let withReferenceEquality (com: IPythonCompiler) ctx (ent: Fable.Entity) (classMembers: Statement list) =
        let isReferenceEqualityType =
            (ent.IsFSharpRecord || ent.IsFSharpUnion)
            && not ent.IsValueType
            && not (FSharp2Fable.Util.hasStructuralEquality ent)

        if not isReferenceEqualityType then
            classMembers
        else
            let makeMethod name args returnExpr (returnType: string) =
                Statement.functionDef (
                    Identifier name,
                    Arguments.arguments (args = Arg.arg "self" :: args),
                    body = [ Statement.return' returnExpr ],
                    returns = Expression.name returnType
                )

            [
                yield! classMembers
                if not (hasClassMethod "Equals" classMembers) then
                    let other =
                        Arg.arg ("other", annotation = com.TransformImport(ctx, "Any", "typing"))

                    makeMethod
                        "Equals"
                        [ other ]
                        (Expression.compare (thisExpr, [ Is ], [ Expression.name "other" ]))
                        "bool"
                if not (hasClassMethod "GetHashCode" classMembers) then
                    makeMethod "GetHashCode" [] (libCall com ctx None "util" "physical_hash" [ thisExpr ]) "int"
            ]

    let ofInt (_com: IPythonCompiler) (_ctx: Context) (i: int) = Expression.intConstant (int i)

    let ofString (s: string) = Expression.stringConstant s

    let memberFromName
        (_com: IPythonCompiler)
        (_ctx: Context)
        (memberName: string)
        (_argCount: int option)
        : Expression
        =
        // Name transformations for specific interfaces (Py.Map, etc.) should be handled
        // in Replacements.fs, not here. This function just sanitizes the name.
        let n = Naming.toPythonNaming memberName

        (n, Naming.NoMemberPart)
        ||> Naming.sanitizeIdent (fun _ -> false)
        |> Expression.name

    let get (com: IPythonCompiler) ctx _r left memberName subscript =
        // printfn "get: %A" (memberName, subscript)
        match subscript with
        | true ->
            let expr = Expression.stringConstant memberName
            Expression.subscript (value = left, slice = expr, ctx = Load)
        | _ ->
            let expr = com.GetIdentifier(ctx, memberName)
            Expression.attribute (value = left, attr = expr, ctx = Load)

    let getExpr _com _ctx _r (object: Expression) (expr: Expression) =
        match expr with
        | Expression.Constant(value = StringLiteral name) ->
            let name = name |> Identifier
            Expression.attribute (value = object, attr = name, ctx = Load), []
        | e -> Expression.subscript (value = object, slice = e, ctx = Load), []

    let rec getParts com ctx (parts: string list) (expr: Expression) =
        match parts with
        | [] -> expr
        | m :: ms -> get com ctx None expr m false |> getParts com ctx ms

    let arrayExpr (com: IPythonCompiler) ctx (expr: Expression) kind typ : Expression =
        // printfn "arrayExpr: %A" typ

        let array_type =
            // printfn "Array type: %A" (kind, typ)

            match kind, typ with
            | Fable.ResizeArray, _ -> None
            | _, Fable.Type.Number(UInt8, _) -> Some "byte"
            | _, Fable.Type.Number(Int8, _) -> Some "sbyte"
            | _, Fable.Type.Number(Int16, _) -> Some "int16"
            | _, Fable.Type.Number(UInt16, _) -> Some "uint16"
            // Int32 is a plain Python `int`
            | _, Fable.Type.Number(Int32, _) -> Some "int"
            | _, Fable.Type.Number(UInt32, _) -> Some "uint32"
            | _, Fable.Type.Number(Int64, _) -> Some "int64"
            | _, Fable.Type.Number(UInt64, _) -> Some "uint64"
            | _, Fable.Type.Number(Float32, _) -> Some "float32"
            // Float64 is a plain Python `float`
            | _, Fable.Type.Number(Float64, _) -> Some "float"
            | _ -> Some "Any"

        // printfn "Array type: %A" array_type

        match array_type with
        | Some l ->
            let array = libValue com ctx "array_" "Array"

            let type_obj =
                match l with
                | "Any" -> com.GetImportExpr(ctx, "typing", "Any")
                | "int"
                | "float" -> Expression.name l
                | _ -> libValue com ctx "core" l

            let types_array = Expression.subscript (value = array, slice = type_obj, ctx = Load)
            Expression.call (types_array, [ expr ])
        | None -> expr // <-- Fix: just return expr for ResizeArray

    // Python binds `*args` to a tuple.
    let convertVarArgToArray
        (com: IPythonCompiler)
        ctx
        (fableArgs: Fable.Ident list)
        (usedIn: Fable.Expr list)
        (args: Arguments)
        : Statement list
        =
        match args.VarArg, List.tryLast fableArgs with
        | Some varArg, Some({ Type = Fable.Array(elemType, kind) } as fableArg) when
            kind <> Fable.ResizeArray && List.exists (isIdentUsed fableArg.Name) usedIn
            ->
            let name = Expression.name varArg.Arg
            [ Statement.assign ([ name ], arrayExpr com ctx name kind elemType) ]
        | _ -> []

    /// Creates an array from a list of Fable expressions.
    /// Use this when you have multiple expressions that should become array elements.
    /// Example: [1; 2; 3] -> Array[int32]([int32(1), int32(2), int32(3)])
    let makeArray (com: IPythonCompiler) ctx exprs kind typ : Expression * Statement list =
        // printfn "makeArray: %A" typ

        let exprs, stmts =
            exprs |> List.map (fun e -> com.TransformAsExpr(ctx, e)) |> Helpers.unzipArgs

        arrayExpr com ctx (Expression.list exprs) kind typ, stmts

    let makeArrayAllocated (com: IPythonCompiler) ctx typ _kind (size: Fable.Expr) =
        // printfn "makeArrayAllocated: %A" (typ, size)

        let size, stmts = com.TransformAsExpr(ctx, size)
        let array = Expression.list [ Expression.intConstant 0 ]
        Expression.binOp (array, Mult, size), stmts

    /// Creates an array from a single Fable expression.
    /// Use this when you have one expression that should be converted to an array.
    /// For literals like [1; 2; 3], it delegates to makeArray.
    /// For other expressions, it transforms the expression and wraps it in an array.
    /// Example: someList -> Array[int32](someList)
    let makeArrayFrom (com: IPythonCompiler) ctx typ kind (fableExpr: Fable.Expr) : Expression * Statement list =
        // printfn "makeArrayFrom: %A" (fableExpr, typ, kind)

        match fableExpr with
        | Replacements.Util.ArrayOrListLiteral(exprs, _) -> makeArray com ctx exprs kind typ
        | _ ->
            let expr, stmts = com.TransformAsExpr(ctx, fableExpr)
            arrayExpr com ctx expr kind typ, stmts

    /// Creates a Python list from Fable expressions.
    /// Note: This creates a plain Python list, not a Fable array.
    /// Use makeArray when you need a Fable array that can be passed to functions like ofArray.
    /// Example: [1; 2; 3] -> [int32(1), int32(2), int32(3)]
    let makeList (com: IPythonCompiler) ctx exprs =
        let expr, stmts =
            exprs |> List.map (fun e -> com.TransformAsExpr(ctx, e)) |> Helpers.unzipArgs

        expr |> Expression.list, stmts

    let makeTuple (com: IPythonCompiler) ctx exprs =
        let expr, stmts =
            exprs |> List.map (fun e -> com.TransformAsExpr(ctx, e)) |> Helpers.unzipArgs

        expr |> Expression.tuple, stmts

    let makeStringArray strings =
        strings |> List.map (fun x -> Expression.stringConstant x) |> Expression.list

    let makePyObject (pairs: (string * Expression) seq) =
        pairs
        |> Seq.map (fun (name, value) ->
            let prop = Expression.stringConstant name
            prop, value
        )
        |> Seq.toList
        |> List.unzip
        |> Expression.dict

    let assign range left right =
        Expression.namedExpr (left, right, ?loc = range)

    let multiVarDeclaration (ctx: Context) (variables: (Identifier * Expression option) list) =
        // printfn "multiVarDeclaration: %A" (variables)
        let ids, values =
            variables
            |> List.distinctBy (fun (Identifier(name = name), _value) -> name)
            |> List.map (
                function
                | i, Some value -> Expression.name (i, Store), value, i
                | i, _ -> Expression.name (i, Store), Expression.none, i
            )
            |> List.unzip3
            |> fun (ids, values, ids') ->
                ctx.BoundVars.Bind(ids')
                (Expression.tuple ids, Expression.tuple values)

        [ Statement.assign ([ ids ], values) ]

    let varDeclaration (ctx: Context) (var: Expression) (typ: Expression option) value =
        // printfn "varDeclaration: %A" (var, value, typ)
        match var with
        | Name { Id = id } -> do ctx.BoundVars.Bind([ id ])
        | _ -> ()

        [
            match typ with
            | Some typ -> Statement.assign (var, annotation = typ, value = value)
            | _ -> Statement.assign ([ var ], value)
        ]

    let restElement (var: Identifier) =
        let var = Expression.name var
        Expression.starred var

    let callSuper (args: Expression list) =
        let super = Expression.name "super().__init__"
        Expression.call (super, args)

    let callSuperAsStatement (args: Expression list) = Statement.expr (callSuper args)

    let getDefaultValueForType (com: IPythonCompiler) (ctx: Context) (t: Fable.Type) : Expression =
        match t with
        | Fable.Boolean -> Expression.boolConstant false
        | Fable.Number(kind, _) ->
            match kind with
            | Int8 -> makeInteger com ctx None t "int8" (0uy :> obj) |> fst
            | UInt8 -> makeInteger com ctx None t "uint8" (0uy :> obj) |> fst
            | Int16 -> makeInteger com ctx None t "int16" (0s :> obj) |> fst
            | UInt16 -> makeInteger com ctx None t "uint16" (0us :> obj) |> fst
            | Int32 -> Expression.intConstant 0
            | UInt32 -> makeInteger com ctx None t "uint32" (0u :> obj) |> fst
            | Int64 -> makeInteger com ctx None t "int64" (0L :> obj) |> fst
            | UInt64 -> makeInteger com ctx None t "uint64" (0UL :> obj) |> fst
            | Int128
            | UInt128
            | BigInt
            | NativeInt
            | UNativeInt -> Expression.intConstant 0
            | Float16 -> makeFloat com ctx None t "float32" 0.0 |> fst
            | Float32 -> makeFloat com ctx None t "float32" 0.0 |> fst
            | Float64 -> Expression.floatConstant 0.0
            | Decimal -> Expression.floatConstant 0.0
        | Fable.Char -> Expression.stringConstant "\u0000"
        | Fable.String -> Expression.stringConstant ""
        | Fable.DeclaredType(entRef, _) ->
            match com.TryGetEntity(entRef) with
            | Some ent when ent.IsValueType ->
                match tryPyConstructor com ctx ent with
                | Some(ctorExpr, _stmts) -> Expression.call (ctorExpr, [])
                | None -> Expression.none
            | _ -> Expression.none
        | Fable.GenericParam _ -> libValue com ctx "util" "UNIT"
        | _ -> Expression.none

    /// Extract initialization value from constructor body by looking for backing field assignments
    let tryExtractInitializationValueFromConstructor
        (com: IPythonCompiler)
        (ctx: Context)
        (constructorBody: Fable.Expr)
        (propertyName: string)
        : (Expression * Statement list) option
        =
        let backingFieldName = propertyName + "@"

        let rec findAssignment expr =
            match expr with
            | Fable.Sequential exprs -> exprs |> List.tryPick findAssignment
            | Fable.Set(_, Fable.FieldSet fieldName, _, value, _) when fieldName = backingFieldName ->
                let expr, stmts = com.TransformAsExpr(ctx, value)
                Some(expr, stmts)
            | Fable.Set(Fable.Get(_, Fable.FieldGet { Name = fieldName }, _, _), Fable.FieldSet fieldName2, _, value, _) when
                fieldName = backingFieldName
                ->
                let expr, stmts = com.TransformAsExpr(ctx, value)
                Some(expr, stmts)
            | Fable.Set(Fable.Get(_, Fable.FieldGet { Name = fieldName }, _, _), Fable.ValueSet, _, value, _) when
                fieldName = backingFieldName
                ->
                let expr, stmts = com.TransformAsExpr(ctx, value)
                Some(expr, stmts)
            | _ -> None

        findAssignment constructorBody

    let makeClassConstructor
        (args: Arguments)
        (isOptional: bool)
        (fieldTypes: Fable.Type list option)
        (com: IPythonCompiler)
        (ctx: Context)
        body
        =
        // printfn "makeClassConstructor: %A" (args.Args, body)
        let name = Identifier "__init__"
        let self = Arg.arg "self"

        let args_ =
            match args.Args, fieldTypes with
            | [ _unit ], Some types when isOptional ->
                let defaults = types |> List.map (getDefaultValueForType com ctx)

                { args with
                    Args = self :: args.Args
                    Defaults = defaults
                }
            | _, Some types when isOptional ->
                let defaults = types |> List.map (getDefaultValueForType com ctx)

                { args with
                    Args = self :: args.Args
                    Defaults = defaults
                }
            | [ _unit ], None when isOptional ->
                { args with
                    Args = self :: args.Args
                    Defaults = [ libValue com ctx "util" "UNIT" ]
                }
            | _ -> { args with Args = self :: args.Args }

        match args.Args, body with
        | [], []
        | [], [ Statement.Pass ] -> [] // Remove empty `__init__` with no arguments
        | _ -> [ Statement.functionDef (name, args_, body = body, returns = Expression.none) ]

    let callFunction r funcExpr (args: Expression list) (kw: Keyword list) =
        Expression.call (funcExpr, args, kw = kw, ?loc = r)

    let callFunctionWithThisContext com ctx r funcExpr (args: Expression list) =
        let args = thisExpr :: args
        Expression.call (get com ctx None funcExpr "call" false, args, ?loc = r)

    let emitExpression range (txt: string) args =
        let value =
            match txt with
            | "$0.join('')" -> "''.join($0)"
            | "throw $0" -> "raise $0"
            | Naming.StartsWith "void " value
            | Naming.StartsWith "new " value -> value
            | _ -> txt

        Expression.emit (value, args, ?loc = range)

    let undefined _range : Expression = Expression.none


    // Active patterns for type matching
    [<return: Struct>]
    let (|IEnumerableOfKeyValuePair|_|) (targetType: Fable.Type, sourceExpr: Fable.Expr) =
        match targetType, sourceExpr.Type with
        | Fable.DeclaredType(ent, [ Fable.DeclaredType(kvpEnt, [ _; _ ]) ]), Fable.DeclaredType(sourceEnt, _) when
            ent.FullName = Types.ienumerableGeneric
            && kvpEnt.FullName = Types.keyValuePair
            && (sourceEnt.FullName = Types.dictionary || sourceEnt.FullName = Types.idictionary)
            ->
            ValueSome(kvpEnt)
        | _ -> ValueNone

    let makeFieldGet (expr: Expression) (field: string) =
        Expression.attribute (expr, Identifier field, ctx = Load), []

    let makeInteger (com: IPythonCompiler) (ctx: Context) r _t intName (x: obj) =
        let cons = libValue com ctx "core" intName
        let value = Expression.intConstant (x, ?loc = r)

        // Added support for a few selected literals for performance reasons.
        // There are no System.Int32 arms: Int32 is represented as a plain Python
        // `int`, so its literals never reach here.
        match intName, x with
        | _, (:? int8 as i) when i = 0y -> makeFieldGet cons "ZERO"
        | _, (:? int8 as i) when i = 1y -> makeFieldGet cons "ONE"
        | _, (:? int8 as i) when i = -1y -> makeFieldGet cons "NEG_ONE"
        | _, (:? int8 as i) when i = 2y -> makeFieldGet cons "TWO"
        | _, (:? int8 as i) when i = 3y -> makeFieldGet cons "THREE"
        | _, (:? int8 as i) when i = 4y -> makeFieldGet cons "FOUR"
        | _, (:? int8 as i) when i = 5y -> makeFieldGet cons "FIVE"
        | _, (:? int8 as i) when i = 6y -> makeFieldGet cons "SIX"
        | _, (:? int8 as i) when i = 7y -> makeFieldGet cons "SEVEN"
        | _, (:? int8 as i) when i = 8y -> makeFieldGet cons "EIGHT"
        | _, (:? int8 as i) when i = 9y -> makeFieldGet cons "NINE"
        | _, (:? int8 as i) when i = 10y -> makeFieldGet cons "TEN"
        | _, (:? int8 as i) when i = 16y -> makeFieldGet cons "SIXTEEN"
        | _, (:? int8 as i) when i = 32y -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? int8 as i) when i = 64y -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? uint8 as i) when i = 0uy -> makeFieldGet cons "ZERO"
        | _, (:? uint8 as i) when i = 1uy -> makeFieldGet cons "ONE"
        | _, (:? uint8 as i) when i = 2uy -> makeFieldGet cons "TWO"
        | _, (:? uint8 as i) when i = 3uy -> makeFieldGet cons "THREE"
        | _, (:? uint8 as i) when i = 4uy -> makeFieldGet cons "FOUR"
        | _, (:? uint8 as i) when i = 5uy -> makeFieldGet cons "FIVE"
        | _, (:? uint8 as i) when i = 6uy -> makeFieldGet cons "SIX"
        | _, (:? uint8 as i) when i = 7uy -> makeFieldGet cons "SEVEN"
        | _, (:? uint8 as i) when i = 8uy -> makeFieldGet cons "EIGHT"
        | _, (:? uint8 as i) when i = 9uy -> makeFieldGet cons "NINE"
        | _, (:? uint8 as i) when i = 10uy -> makeFieldGet cons "TEN"
        | _, (:? uint8 as i) when i = 16uy -> makeFieldGet cons "SIXTEEN"
        | _, (:? uint8 as i) when i = 32uy -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? uint8 as i) when i = 64uy -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? int16 as i) when i = 0s -> makeFieldGet cons "ZERO"
        | _, (:? int16 as i) when i = 1s -> makeFieldGet cons "ONE"
        | _, (:? int16 as i) when i = -1s -> makeFieldGet cons "NEG_ONE"
        | _, (:? int16 as i) when i = 2s -> makeFieldGet cons "TWO"
        | _, (:? int16 as i) when i = 3s -> makeFieldGet cons "THREE"
        | _, (:? int16 as i) when i = 4s -> makeFieldGet cons "FOUR"
        | _, (:? int16 as i) when i = 5s -> makeFieldGet cons "FIVE"
        | _, (:? int16 as i) when i = 6s -> makeFieldGet cons "SIX"
        | _, (:? int16 as i) when i = 7s -> makeFieldGet cons "SEVEN"
        | _, (:? int16 as i) when i = 8s -> makeFieldGet cons "EIGHT"
        | _, (:? int16 as i) when i = 9s -> makeFieldGet cons "NINE"
        | _, (:? int16 as i) when i = 10s -> makeFieldGet cons "TEN"
        | _, (:? int16 as i) when i = 16s -> makeFieldGet cons "SIXTEEN"
        | _, (:? int16 as i) when i = 32s -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? int16 as i) when i = 64s -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? uint16 as i) when i = 0us -> makeFieldGet cons "ZERO"
        | _, (:? uint16 as i) when i = 1us -> makeFieldGet cons "ONE"
        | _, (:? uint16 as i) when i = 2us -> makeFieldGet cons "TWO"
        | _, (:? uint16 as i) when i = 3us -> makeFieldGet cons "THREE"
        | _, (:? uint16 as i) when i = 4us -> makeFieldGet cons "FOUR"
        | _, (:? uint16 as i) when i = 5us -> makeFieldGet cons "FIVE"
        | _, (:? uint16 as i) when i = 6us -> makeFieldGet cons "SIX"
        | _, (:? uint16 as i) when i = 7us -> makeFieldGet cons "SEVEN"
        | _, (:? uint16 as i) when i = 8us -> makeFieldGet cons "EIGHT"
        | _, (:? uint16 as i) when i = 9us -> makeFieldGet cons "NINE"
        | _, (:? uint16 as i) when i = 10us -> makeFieldGet cons "TEN"
        | _, (:? uint16 as i) when i = 16us -> makeFieldGet cons "SIXTEEN"
        | _, (:? uint16 as i) when i = 32us -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? uint16 as i) when i = 64us -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? uint32 as i) when i = 0u -> makeFieldGet cons "ZERO"
        | _, (:? uint32 as i) when i = 1u -> makeFieldGet cons "ONE"
        | _, (:? uint32 as i) when i = 2u -> makeFieldGet cons "TWO"
        | _, (:? uint32 as i) when i = 3u -> makeFieldGet cons "THREE"
        | _, (:? uint32 as i) when i = 4u -> makeFieldGet cons "FOUR"
        | _, (:? uint32 as i) when i = 5u -> makeFieldGet cons "FIVE"
        | _, (:? uint32 as i) when i = 6u -> makeFieldGet cons "SIX"
        | _, (:? uint32 as i) when i = 7u -> makeFieldGet cons "SEVEN"
        | _, (:? uint32 as i) when i = 8u -> makeFieldGet cons "EIGHT"
        | _, (:? uint32 as i) when i = 9u -> makeFieldGet cons "NINE"
        | _, (:? uint32 as i) when i = 10u -> makeFieldGet cons "TEN"
        | _, (:? uint32 as i) when i = 16u -> makeFieldGet cons "SIXTEEN"
        | _, (:? uint32 as i) when i = 32u -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? uint32 as i) when i = 64u -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? int64 as i) when i = 0L -> makeFieldGet cons "ZERO"
        | _, (:? int64 as i) when i = 1L -> makeFieldGet cons "ONE"
        | _, (:? int64 as i) when i = -1L -> makeFieldGet cons "NEG_ONE"
        | _, (:? int64 as i) when i = 2L -> makeFieldGet cons "TWO"
        | _, (:? int64 as i) when i = 3L -> makeFieldGet cons "THREE"
        | _, (:? int64 as i) when i = 4L -> makeFieldGet cons "FOUR"
        | _, (:? int64 as i) when i = 5L -> makeFieldGet cons "FIVE"
        | _, (:? int64 as i) when i = 6L -> makeFieldGet cons "SIX"
        | _, (:? int64 as i) when i = 7L -> makeFieldGet cons "SEVEN"
        | _, (:? int64 as i) when i = 8L -> makeFieldGet cons "EIGHT"
        | _, (:? int64 as i) when i = 9L -> makeFieldGet cons "NINE"
        | _, (:? int64 as i) when i = 10L -> makeFieldGet cons "TEN"
        | _, (:? int64 as i) when i = 16L -> makeFieldGet cons "SIXTEEN"
        | _, (:? int64 as i) when i = 32L -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? int64 as i) when i = 64L -> makeFieldGet cons "SIXTY_FOUR"
        | _, (:? uint64 as i) when i = 0UL -> makeFieldGet cons "ZERO"
        | _, (:? uint64 as i) when i = 1UL -> makeFieldGet cons "ONE"
        | _, (:? uint64 as i) when i = 2UL -> makeFieldGet cons "TWO"
        | _, (:? uint64 as i) when i = 3UL -> makeFieldGet cons "THREE"
        | _, (:? uint64 as i) when i = 4UL -> makeFieldGet cons "FOUR"
        | _, (:? uint64 as i) when i = 5UL -> makeFieldGet cons "FIVE"
        | _, (:? uint64 as i) when i = 6UL -> makeFieldGet cons "SIX"
        | _, (:? uint64 as i) when i = 7UL -> makeFieldGet cons "SEVEN"
        | _, (:? uint64 as i) when i = 8UL -> makeFieldGet cons "EIGHT"
        | _, (:? uint64 as i) when i = 9UL -> makeFieldGet cons "NINE"
        | _, (:? uint64 as i) when i = 10UL -> makeFieldGet cons "TEN"
        | _, (:? uint64 as i) when i = 16UL -> makeFieldGet cons "SIXTEEN"
        | _, (:? uint64 as i) when i = 32UL -> makeFieldGet cons "THIRTY_TWO"
        | _, (:? uint64 as i) when i = 64UL -> makeFieldGet cons "SIXTY_FOUR"
        | _ -> Expression.call (cons, [ value ], ?loc = r), []

    let makeFloat (com: IPythonCompiler) (ctx: Context) r _t floatName (x: float) =
        let cons = libValue com ctx "core" floatName

        match x with
        | x when Double.IsPositiveInfinity x -> makeFieldGet cons "infinity"
        | x when Double.IsNegativeInfinity x -> makeFieldGet cons "negative_infinity"
        | x when Double.IsNaN x -> makeFieldGet cons "nan"
        | _ ->
            let value = Expression.floatConstant (x, ?loc = r)
            Expression.call (cons, [ value ], ?loc = r), []

    // ---------------------------------------------------------------------------
    // Int32 normalization
    //
    // Int32 is a plain Python `int`, which is arbitrary precision, so operations
    // that can leave the 32-bit range are normalized back into it by the compiler.
    //
    // Normalization commutes with `+ - * << & | ^`, so normalizing once at the root
    // of an arithmetic tree is equivalent to normalizing after every operation --
    // `int32(a * b + c)` and `int32(int32(a * b) + c)` always agree. Only `+ - * <<`
    // and unary `-` can leave the range in the first place; `& | ^ ~ >> / %`,
    // comparisons and literals map in-range operands to in-range results and need
    // no normalization at all.
    // ---------------------------------------------------------------------------

    /// Operations emitted with an `int32(...)` wrap around them, and therefore the
    /// ones whose wrap a parent in the same set may strip and re-apply at its own root.
    let isInt32WrapOp (e: Fable.Expr) =
        match e with
        | Fable.Operation(Fable.Binary((BinaryPlus | BinaryMinus | BinaryMultiply | BinaryShiftLeft), _, _),
                          _,
                          Fable.Number(Int32, _),
                          _) -> true
        | Fable.Operation(Fable.Unary(UnaryMinus, _), _, Fable.Number(Int32, _), _) -> true
        | _ -> false

    /// Removes the normalization this module put around an operand, in either of the
    /// two forms it takes: the `int32(...)` call, or the inline range guard from
    /// `tryInt32RangeGuard`, whose `Body` is the same operation with no wrap at all.
    ///
    /// Only ever applied when `isInt32WrapOp` held for the operand's *Fable* node, so
    /// it cannot strip a meaningful conversion: `int32(someFloat)` truncates, and
    /// truncation does not commute with arithmetic. If the operand was hoisted to a
    /// temporary this is a no-op and the result is one redundant -- but idempotent --
    /// wrap, never a wrong value.
    ///
    /// A stripped guard also abandons the temporary it was going to bind. The name
    /// stays reserved in the declaration scope, which shows up in generated code as a
    /// `tmp_1` with no `tmp` beside it -- a gap, never a collision.
    let stripInt32Wrap (com: IPythonCompiler) ctx (e: Expression) =
        // `libValue` registers the import as a side effect, which is why it is only
        // reached once the shape is known to be a one-argument call. Whatever is
        // stripped here was emitted by `wrapInt32` in the first place, so the import
        // was already registered before this ran and nothing new is introduced.
        let (|Int32Call|_|) (e: Expression) =
            match e with
            | Expression.Call call when call.Args.Length = 1 && call.Func = libValue com ctx "core" "int32" ->
                Some call.Args.Head
            | _ -> None

        match e with
        | Int32Call arg -> arg
        | Expression.IfExp guard ->
            match guard.OrElse with
            | Int32Call _ ->
                // A result guard binds the operation to a temporary inside its test, so
                // the unwrapped operation is that binding's value. Its `Body` is only the
                // temporary's name, and returning it would drop the binding.
                match guard.Test with
                | Expression.Compare { Comparators = comparators } ->
                    comparators
                    |> List.tryPick (
                        function
                        | Expression.NamedExpr ne -> Some ne.Value
                        | _ -> None
                    )
                    |> Option.defaultValue guard.Body
                | _ -> guard.Body
            | _ -> e
        | _ -> e

    /// `int32(expr)`.
    let wrapInt32 (com: IPythonCompiler) ctx r (e: Expression) = libCall com ctx r "core" "int32" [ e ]

    /// Shifting an Int32 operand by a constant can only leave the range at one end, and
    /// by at most that constant, so a single comparison decides whether it did -- a
    /// compare and a branch, where `int32(...)` is a Python function call.
    ///
    /// Returns whether the operand is the left one, and the test to guard the operation
    /// with. The test re-evaluates the operand, so only shapes that are cheap and free
    /// of side effects qualify: a local, or one attribute access on a local. Both are a
    /// name lookup in the generated Python -- `i`, `this.count`, `node.tail` -- where
    /// anything deeper could be arbitrarily expensive.
    let tryInt32RangeGuard (op: BinaryOperator) (left: Fable.Expr) (right: Fable.Expr) =
        let (|Int32Literal|_|) (e: Fable.Expr) =
            match e with
            | Fable.Value(Fable.NumberConstant(Fable.NumberValue.Int32 k, _), _) -> Some(int64 k)
            | _ -> None

        let (|Int32Operand|_|) (e: Fable.Expr) =
            let isInt32 (t: Fable.Type) =
                match t with
                | Fable.Number(Int32, _) -> true
                | _ -> false

            match e with
            | Fable.IdentExpr ident when isInt32 ident.Type -> Some()
            // `x.field`, which the printer emits as a plain attribute access. Fable
            // models an actual property as a call, so this cannot invoke a getter.
            | Fable.Get(Fable.IdentExpr _, Fable.FieldGet _, t, _) when isInt32 t -> Some()
            | _ -> None

        // How far the operand moves, and from which side. `k - x` is excluded: it can
        // leave the range at either end, so one comparison would not settle it.
        let delta =
            match op, left, right with
            | BinaryPlus, Int32Operand, Int32Literal k -> Some(k, true)
            | BinaryPlus, Int32Literal k, Int32Operand -> Some(k, false)
            | BinaryMinus, Int32Operand, Int32Literal k -> Some(-k, true)
            | _ -> None

        // The operand always holds a normalized value, so `x + d` is in range exactly
        // while `x` is within `d` of the boundary it is moving towards. Both thresholds
        // are themselves in range: `d` never exceeds 2^31 in magnitude.
        match delta with
        | Some(d, operandIsLeft) when d > 0L -> Some(operandIsLeft, LtE, int (2147483647L - d))
        | Some(d, operandIsLeft) when d < 0L -> Some(operandIsLeft, GtE, int (-2147483648L - d))
        | _ -> None

    /// Conservative upper bound on the signed bit width an Int32 expression tree can
    /// reach before it is normalized at its root.
    ///
    /// Because `stripInt32Wrap` lets a tree grow and normalizes once at the top, the
    /// operand of a wrap is not itself in range. Any node this module does not wrap is
    /// already normalized, hence 32 bits.
    ///
    /// The bound a caller may rely on is `|value| <= 2^(width - 1)`, one more than a
    /// signed `width`-bit integer actually holds. Multiplication is the reason: two
    /// 32-bit operands reach `2^62` at `(-2^31) * (-2^31)`, which needs 64 bits and not
    /// the 63 an exact-looking `a + b - 1` would give. `a + b` keeps the invariant true
    /// at every node, and costs nothing that matters -- `x * y` is still 64, so only
    /// trees that were already at the edge, like `x * y + x * y`, newly opt out.
    let rec int32ExprBitWidth (e: Fable.Expr) =
        match e with
        | Fable.Operation(Fable.Binary((BinaryPlus | BinaryMinus), left, right), _, Fable.Number(Int32, _), _) ->
            (max (int32ExprBitWidth left) (int32ExprBitWidth right)) + 1
        | Fable.Operation(Fable.Binary(BinaryMultiply, left, right), _, Fable.Number(Int32, _), _) ->
            int32ExprBitWidth left + int32ExprBitWidth right
        | Fable.Operation(Fable.Binary(BinaryShiftLeft, left, right), _, Fable.Number(Int32, _), _) ->
            // `transformOperation` masks the shift count to 0..31
            let shift =
                match right with
                | Fable.Value(Fable.NumberConstant(Fable.NumberValue.Int32 k, _), _) -> k &&& 31
                | _ -> 31

            int32ExprBitWidth left + shift
        | Fable.Operation(Fable.Unary(UnaryMinus, operand), _, Fable.Number(Int32, _), _) ->
            int32ExprBitWidth operand + 1
        | _ -> 32

    /// A `core` member imported from this compilation, by name.
    let (|CoreImport|_|) (com: Compiler) name (e: Fable.Expr) =
        match e with
        | Fable.Import(info, _, _) ->
            match info.Kind with
            | Fable.LibraryImport _ when info.Selector = name && info.Path = getLibPath com "core" -> Some()
            | _ -> None
        | _ -> None

    /// The operand of an `int32(...)` conversion emitted by `Replacements.toInt`.
    let (|Int32Conversion|_|) (com: Compiler) (e: Fable.Expr) =
        match e with
        | Fable.Call(CoreImport com "int32", callInfo, _, _) when callInfo.ThisArg.IsNone ->
            match callInfo.Args with
            | [ operand ] -> Some operand
            | _ -> None
        | _ -> None

    /// Integer types narrow enough that a value always reaches the `core` constructors
    /// intact -- see `isRedundantInt32Wrap` for why that is the property that matters.
    let private isFixedWidthInteger (t: Fable.Type) =
        match t with
        | Fable.Number((Int8 | UInt8 | Int16 | UInt16 | Int32 | UInt32 | Int64 | UInt64), _) -> true
        | _ -> false

    /// How a dead inner normalization comes off, once `tryRedundantInt32Wrap` has
    /// established that it is dead.
    type RedundantInt32Wrap =
        /// The operand is an arithmetic tree the Python transform normalizes at its
        /// root, so the wrap only exists once the operand has been transformed and
        /// comes off there, through `stripInt32Wrap`.
        | StripTransformedWrap
        /// The operand is itself an `int32(...)` conversion, which is already a node in
        /// the Fable AST -- so it is dropped before being transformed at all, and its
        /// `core.int32` import is never registered only to end up unreferenced.
        | UseInnerOperand of Fable.Expr

    /// Peels every `int32(...)` a narrowing conversion makes dead off its own operand.
    ///
    /// `Replacements.toInt` routes a 64-bit source through two of these -- `byte (int32
    /// x)` arrives as `byte(int32(int32(x)))` -- and each layer licenses the next: an
    /// `int32` conversion is itself of fixed width, so dropping the outermost leaves an
    /// operand the same argument applies to. Recursion stops at the first operand that
    /// is not, a float above all.
    ///
    /// None when there was nothing to peel.
    let rec private tryPeelInt32Conversions (com: Compiler) (e: Fable.Expr) =
        match e with
        | Int32Conversion com operand when isFixedWidthInteger operand.Type ->
            tryPeelInt32Conversions com operand |> Option.defaultValue operand |> Some
        | _ -> None

    /// Some, for a `core` conversion that truncates to 32 bits or fewer applied to an
    /// operand whose own `int32(...)` it therefore makes redundant: the outer conversion
    /// re-truncates the very bits the inner one kept.
    ///
    /// The 64-bit bound matters. These constructors are backed by Rust and extract
    /// through `i64`, then `u64`, falling back to a *saturating* float conversion beyond
    /// that -- so `uint32(1 <<< 80)` is 4294967295 where `uint32(int32(1 <<< 80))` is 0.
    /// The inner call may only be dropped while its own operand provably still fits one
    /// of those two, which holds in two ways:
    ///
    /// - an arithmetic tree normalized at its root, if it did not grow too far first.
    ///   `int32ExprBitWidth` bounds such a tree by `2^(width - 1)`, so at the limit of
    ///   64 the value runs to `-2^63 .. 2^63`. The negative end is exactly `i64::MIN`;
    ///   the positive end is one past `i64::MAX` and is caught by the `u64` arm, which
    ///   truncates congruently. Both arms are load-bearing.
    /// - another conversion, if what it converts is itself of fixed width. A float
    ///   operand does *not* qualify: `uint32(int32(-3.9))` is 4294967293, where
    ///   `uint32(-3.9)` saturates to 0.
    let tryRedundantInt32Wrap (com: Compiler) (info: Fable.ImportInfo) (args: Fable.Expr list) =
        let isNarrowingConversion =
            match info.Kind with
            | Fable.LibraryImport _ ->
                info.Path = getLibPath com "core"
                && (
                    match info.Selector with
                    | "sbyte"
                    | "int16"
                    | "int32"
                    | "byte"
                    | "uint16"
                    | "uint32" -> true
                    | _ -> false
                )
            | _ -> false

        match args with
        | [ arg ] when isNarrowingConversion ->
            match tryPeelInt32Conversions com arg with
            | Some peeled -> Some(UseInnerOperand peeled)
            | None when isInt32WrapOp arg && int32ExprBitWidth arg <= 64 -> Some StripTransformedWrap
            | None -> None
        | _ -> None

    /// A direct call to a `core` conversion whose argument carries a normalization the
    /// call itself makes dead. See `tryRedundantInt32Wrap`.
    let (|RedundantInt32Wrap|_|) (com: Compiler) (callInfo: Fable.CallInfo) (callee: Fable.Expr) =
        match callee with
        | Fable.Import(info, _, _) when callInfo.ThisArg.IsNone -> tryRedundantInt32Wrap com info callInfo.Args
        | _ -> None


    let enumerator2iterator com ctx =
        let enumerator =
            Expression.call (get com ctx None (Expression.identifier "self") "GetEnumerator" false, [])

        [ Statement.return' (libCall com ctx None "util" "to_iterator" [ enumerator ]) ]


    /// Extracts NonLocal and Global statements from a body, returning them separately.
    /// The nonlocal/global declarations are consolidated into a single statement,
    /// and global is used at the top inception level, nonlocal otherwise.
    let getNonLocals ctx (body: Statement list) =
        let body, nonLocals =
            body
            |> List.partition (
                function
                | Statement.NonLocal _
                | Statement.Global _ -> false
                | _ -> true
            )

        let nonLocal =
            nonLocals
            |> List.collect (
                function
                | Statement.NonLocal nl -> nl.Names
                | Statement.Global gl -> gl.Names
                | _ -> []
            )
            |> List.distinct
            |> (fun names ->
                match ctx.BoundVars.Inceptions with
                | 1 -> Statement.global' names
                | _ -> Statement.nonLocal names
            )

        [ nonLocal ], body

    /// Lifts NonLocal/Global statements out of each match case body and ensures bodies are non-empty.
    /// Delegates to getNonLocals for the actual partitioning logic.
    let getNonLocalsFromMatchCases ctx (cases: MatchCase list) : Statement list * MatchCase list =
        cases
        |> List.map (fun case ->
            let nonLocals, cleanBody = getNonLocals ctx case.Body
            nonLocals, { case with Body = ensureNonEmptyBody cleanBody }
        )
        |> List.unzip
        |> fun (nls, cases) -> List.concat nls, cases

/// Common utilities for Python transformations
module Helpers =
    /// Returns true if the first field type can be None in Python
    let isOptional (fields: Fable.Ident array) =
        if fields.Length < 1 then
            false
        else
            match fields[0].Type with
            | Fable.GenericParam _ -> true
            | Fable.Option _ -> true
            | Fable.Unit -> true
            | Fable.Any -> true
            | _ -> false

    let removeNamespace (fullName: string) =
        fullName.Split('.')
        |> Array.last
        |> (fun name -> name.Replace("`", "_"))
        |> Helpers.clean

    let getUniqueIdentifier (com: IPythonCompiler) (ctx: Context) (name: string) : Identifier =
        let deliminator =
            if Char.IsLower name[0] then
                "_"
            else
                ""

        let usedNames = ctx.UsedNames

        let isUsed (name: string) =
            usedNames.RootScope.Contains(name)
            || usedNames.DeclarationScopes.Contains(name)
            || (not (isNull usedNames.CurrentDeclarationScope)
                && usedNames.CurrentDeclarationScope.Contains(name))

        let rec nextFreeName () =
            let candidate = $"%s{name}%s{deliminator}%i{com.IncrementCounter()}"

            if isUsed candidate then
                nextFreeName ()
            else
                candidate

        Identifier(nextFreeName ())

    /// Replaces all '$' and `.`with '_'
    let clean (name: string) =
        (name, Fable.Naming.NoMemberPart) ||> Naming.sanitizeIdent (fun _ -> false)

    /// Unzips a list of (Expression * Statement list) pairs into separate lists
    let unzipArgs (args: (Expression * Statement list) list) : Expression list * Statement list =
        let stmts = args |> List.map snd |> List.collect id
        let args = args |> List.map fst
        args, stmts

    /// A few statements in the generated Python AST do not produce any effect,
    /// and should not be printed.
    let isProductiveStatement (stmt: Statement) =
        let rec hasNoSideEffects (e: Expression) =
            match e with
            | Constant _ -> true
            | Dict { Keys = keys } -> keys.IsEmpty // Empty object
            | Name _ -> true // E.g `void 0` is translated to Name(None)
            | _ -> false

        match stmt with
        // Remove `self = self`
        | Statement.Assign {
                               Targets = [ Name { Id = Identifier x } ]
                               Value = Name { Id = Identifier y }
                           } when x = y -> None
        | Statement.AnnAssign {
                                  Target = Name { Id = Identifier x }
                                  Value = Some(Name { Id = Identifier y })
                              } when x = y -> None
        | Expr expr ->
            if hasNoSideEffects expr.Value then
                None
            else
                Some stmt
        | _ -> Some stmt

    let toString (e: Fable.Expr) =
        let callInfo = Fable.CallInfo.Create(args = [ e ])
        makeIdentExpr "str" |> makeCall None Fable.String callInfo

    /// Transform return statements to wrap their values with await.
    /// Recursively traverses nested control flow (if/else, match, try, for, while, with)
    /// to ensure ALL return statements in async functions get awaited.
    let rec wrapReturnWithAwait (body: Statement list) : Statement list =
        body
        |> List.map (fun stmt ->
            match stmt with
            | Statement.Return { Value = Some(Await _) } -> stmt // Already awaited
            | Statement.Return { Value = Some value } -> Statement.return' (Await value)
            | Statement.If ifStmt ->
                Statement.if' (
                    ifStmt.Test,
                    wrapReturnWithAwait ifStmt.Body,
                    wrapReturnWithAwait ifStmt.Else,
                    ?loc = ifStmt.Loc
                )
            | Statement.Match matchStmt ->
                let cases =
                    matchStmt.Cases
                    |> List.map (fun case ->
                        MatchCase.matchCase (case.Pattern, wrapReturnWithAwait case.Body, ?guard = case.Guard)
                    )

                Statement.match' (matchStmt.Subject, cases, ?loc = matchStmt.Loc)
            | Statement.Try tryStmt ->
                let handlers =
                    tryStmt.Handlers
                    |> List.map (fun h -> { h with Body = wrapReturnWithAwait h.Body })

                Statement.try' (
                    wrapReturnWithAwait tryStmt.Body,
                    handlers = handlers,
                    orElse = wrapReturnWithAwait tryStmt.OrElse,
                    finalBody = wrapReturnWithAwait tryStmt.FinalBody,
                    ?loc = tryStmt.Loc
                )
            | Statement.For forStmt ->
                Statement.for' (
                    forStmt.Target,
                    forStmt.Iterator,
                    body = wrapReturnWithAwait forStmt.Body,
                    orelse = wrapReturnWithAwait forStmt.Else,
                    ?typeComment = forStmt.TypeComment
                )
            | Statement.AsyncFor asyncForStmt ->
                AsyncFor(
                    AsyncFor.asyncFor (
                        asyncForStmt.Target,
                        asyncForStmt.Iterator,
                        wrapReturnWithAwait asyncForStmt.Body,
                        orelse = wrapReturnWithAwait asyncForStmt.Else,
                        ?typeComment = asyncForStmt.TypeComment
                    )
                )
            | Statement.While whileStmt ->
                Statement.while' (
                    whileStmt.Test,
                    wrapReturnWithAwait whileStmt.Body,
                    orelse = wrapReturnWithAwait whileStmt.Else,
                    ?loc = whileStmt.Loc
                )
            | Statement.With withStmt ->
                Statement.with' (
                    withStmt.Items,
                    body = wrapReturnWithAwait withStmt.Body,
                    ?typeComment = withStmt.TypeComment
                )
            | other -> other
        )

    /// Unwrap Task[T] to T for async function return types
    let unwrapTaskType (returnType: Expression) : Expression =
        match returnType with
        | Subscript { Slice = innerType } -> innerType
        | _ -> returnType


/// Expression builders with automatic statement threading
[<RequireQualifiedAccess>]
module Expression =
    /// Creates a computation expression for cleaner statement threading.
    type WithStmtBuilder() =
        member _.Bind((expr, stmts1): Expression * Statement list, f: Expression -> Expression * Statement list) =
            let expr2, stmts2 = f expr
            expr2, stmts1 @ stmts2

        member _.Return(expr: Expression) = expr, []

        member _.ReturnFrom(result: Expression * Statement list) = result

        member _.Zero() = Expression.none, []

    let withStmts = WithStmtBuilder()

    /// Combines multiple statement lists efficiently
    let combine (stmtLists: Statement list list) : Statement list = List.collect id stmtLists

    /// Maps a function over a list and combines the resulting statements
    let mapWith (f: 'a -> 'b * Statement list) (items: 'a list) : 'b list * Statement list =
        items
        |> List.map f
        |> List.unzip
        |> fun (results, stmtLists) -> results, combine stmtLists

/// Utilities for extracting exception handler patterns from F# AST.
/// F# compiles try-with expressions differently depending on the number of patterns:
/// - 1-2 patterns: nested IfThenElse with TypeTest
/// - 3+ patterns: DecisionTree with targets
module ExceptionHandling =

    /// Check if an expression is a reraise of the caught exception.
    /// Note: F# may rename the catch variable internally, so we check for any Throw(IdentExpr).
    let isReraise =
        function
        | Fable.Extended(Fable.Throw(Some(Fable.IdentExpr _), _), _) -> true
        | _ -> false

    /// Extract exception handlers from a catch body that uses type tests.
    /// Returns: (handlers as (type * body) list, fallbackExpr option)
    ///
    /// Handles three patterns:
    /// - Simple: `| :? ExceptionType -> body`
    /// - Binding: `| :? ExceptionType as ex -> body`
    /// - DecisionTree: F# compiles 3+ exception patterns as a decision tree
    let rec extractExceptionHandlers (expr: Fable.Expr) : (Fable.Type * Fable.Expr) list * Fable.Expr option =
        match expr with
        // Binding pattern: | :? ExceptionType as ex -> body (check first as it's more specific)
        // F# compiles this as: IfThenElse(Test(param, TypeTest), Let(ex, TypeCast(param, typ), body), else)
        | Fable.IfThenElse(Fable.Test(Fable.IdentExpr _, Fable.TypeTest typ, _),
                           (Fable.Let(_, Fable.TypeCast(Fable.IdentExpr _, _), _) as thenExpr),
                           elseExpr,
                           _) ->
            let restHandlers, fallback = extractExceptionHandlers elseExpr
            (typ, thenExpr) :: restHandlers, fallback

        // Simple pattern: | :? ExceptionType -> body
        | Fable.IfThenElse(Fable.Test(Fable.IdentExpr _, Fable.TypeTest typ, _), thenExpr, elseExpr, _) ->
            let restHandlers, fallback = extractExceptionHandlers elseExpr
            (typ, thenExpr) :: restHandlers, fallback

        // DecisionTree pattern: F# compiles 3+ exception patterns as a decision tree
        | Fable.DecisionTree(decisionExpr, targets) ->
            // Extract type -> targetIndex mappings from the decision expression
            let rec extractFromDecision expr =
                match expr with
                | Fable.IfThenElse(Fable.Test(Fable.IdentExpr _, Fable.TypeTest typ, _),
                                   Fable.DecisionTreeSuccess(targetIdx, boundValues, _),
                                   elseExpr,
                                   _) -> (typ, targetIdx, boundValues) :: extractFromDecision elseExpr
                | Fable.DecisionTreeSuccess(targetIdx, boundValues, _) ->
                    // Wildcard/default case
                    [ (Fable.Any, targetIdx, boundValues) ]
                | _ -> []

            let typeToTarget = extractFromDecision decisionExpr

            // Map each type test to its handler body from targets
            // If there are bound values (from `as ex` pattern), wrap the body in Let bindings
            let handlers =
                typeToTarget
                |> List.choose (fun (typ, targetIdx, boundValues) ->
                    if targetIdx < List.length targets then
                        let (idents, body) = targets.[targetIdx]
                        // Wrap body with Let bindings for each bound value
                        let wrappedBody =
                            List.zip idents boundValues
                            |> List.fold (fun acc (ident, value) -> Fable.Let(ident, value, acc)) body

                        Some(typ, wrappedBody)
                    else
                        None
                )

            // Separate the wildcard (Any) from specific type handlers
            let specificHandlers = handlers |> List.filter (fun (typ, _) -> typ <> Fable.Any)

            let wildcardHandler =
                handlers |> List.tryFind (fun (typ, _) -> typ = Fable.Any) |> Option.map snd

            specificHandlers, wildcardHandler

        | _ -> [], Some expr

/// Utilities for Python match statement generation (PEP 634).
/// These helpers transform F# decision trees into Python 3.10+ match/case statements.
module MatchStatements =
    open Fable.Transforms

    /// Converts a Fable constant expression to a Python Pattern for match statements.
    /// Returns None if the value cannot be converted to a pattern.
    let fableValueToPattern (value: Fable.Expr) : Pattern option =
        match value with
        | Fable.Value(Fable.CharConstant c, _) -> Some(MatchValue(Expression.stringConstant (string<char> c)))
        | Fable.Value(Fable.StringConstant s, _) -> Some(MatchValue(Expression.stringConstant s))
        | Fable.Value(Fable.NumberConstant(v, _), _) ->
            match v with
            | Fable.NumberValue.Int8 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.UInt8 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.Int16 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.UInt16 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.Int32 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.UInt32 x -> Some(MatchValue(Expression.intConstant x))
            | Fable.NumberValue.Float32 x -> Some(MatchValue(Expression.floatConstant (float x)))
            | Fable.NumberValue.Float64 x -> Some(MatchValue(Expression.floatConstant x))
            | _ -> None
        | Fable.Value(Fable.BoolConstant b, _) -> Some(MatchSingleton(BoolLiteral b))
        | Fable.Value(Fable.Null _, _) -> Some(MatchSingleton NoneLiteral)
        | _ -> None

    /// Active pattern to detect guard let bindings in F# pattern matching (debug mode).
    /// Handles F# guards like `| n when n > 10 -> ...` which compile to:
    ///   Let(n, IdentExpr(x), guardBody)
    /// where guardBody uses n (e.g., n > 10)
    /// Returns Some(subject, param, guardBody) if the pattern matches.
    [<return: Struct>]
    let (|GuardLetBinding|_|) =
        function
        | Fable.Let(param, Fable.IdentExpr subject, guardBody) -> ValueSome(subject, param, guardBody)
        | _ -> ValueNone

    /// Extracts the subject identifier from a binary comparison operation.
    /// In release mode, guards like `n when n > 10` are inlined as direct comparisons.
    /// Returns Some(subjectIdent) if we can identify the subject being compared.
    let private tryExtractSubjectFromComparison (expr: Fable.Expr) : Fable.Ident option =
        match expr with
        | Fable.Operation(Fable.Binary(_, Fable.IdentExpr ident, _), _, _, _) -> Some ident
        | Fable.Operation(Fable.Binary(_, _, Fable.IdentExpr ident), _, _, _) -> Some ident
        | Fable.Operation(Fable.Logical(_, Fable.IdentExpr ident, _), _, _, _) -> Some ident
        | Fable.Operation(Fable.Logical(_, _, Fable.IdentExpr ident), _, _, _) -> Some ident
        | _ -> None

    /// Simplified guard case representation for the new pattern.
    /// (guardCondition, targetIndex, boundValues)
    type InlinedGuardCase = Fable.Expr * int * Fable.Expr list

    /// Extracts inlined guard cases from a decision tree (release mode).
    /// In release mode, F# inlines the guard condition directly into the IfThenElse.
    let private extractInlinedGuardCases
        (subjectName: string option)
        acc
        expr
        : (InlinedGuardCase list * (int * Fable.Expr list)) option
        =
        let rec loop subjectName acc expr =
            match expr with
            // Release mode pattern: condition is directly an Operation (comparison)
            | Fable.IfThenElse(cond, Fable.DecisionTreeSuccess(targetIndex, boundValues, _), elseExpr, _) ->
                match tryExtractSubjectFromComparison cond with
                | Some subjectIdent ->
                    // Verify the subject is the same across all cases
                    match subjectName with
                    | Some name when name <> subjectIdent.Name -> None
                    | _ ->
                        let guardCase: InlinedGuardCase = (cond, targetIndex, boundValues)
                        loop (Some subjectIdent.Name) (guardCase :: acc) elseExpr
                | None -> None
            | Fable.DecisionTreeSuccess(defaultIndex, defaultBoundValues, _) ->
                // We've reached the default case
                match subjectName with
                | Some _ -> Some(List.rev acc, (defaultIndex, defaultBoundValues))
                | None -> None
            | _ ->
                // Pattern doesn't match
                None

        loop subjectName acc expr

    /// Extracts guard cases from a decision tree expression (debug mode).
    /// Returns None if the pattern doesn't match a guard chain.
    let private extractGuardCases (subjectName: string option) acc expr =
        let rec loop subjectName acc expr =
            match expr with
            | Fable.IfThenElse(GuardLetBinding(subj, param, guardBody),
                               Fable.DecisionTreeSuccess(targetIndex, boundValues, _),
                               elseExpr,
                               _) ->
                // Verify the subject is the same across all cases
                match subjectName with
                | Some name when name <> subj.Name -> None // Different subjects, can't use match
                | _ ->
                    let guardCase = (subj, param, guardBody, targetIndex, boundValues)
                    loop (Some subj.Name) (guardCase :: acc) elseExpr
            | Fable.DecisionTreeSuccess(defaultIndex, defaultBoundValues, _) ->
                // We've reached the default case
                match subjectName with
                | Some _ -> Some(List.rev acc, (defaultIndex, defaultBoundValues))
                | None -> None
            | _ ->
                // Pattern doesn't match - not a pure guard chain
                None

        loop subjectName acc expr

    /// Result type for guard pattern extraction - supports both debug and release mode patterns.
    type GuardPatternResult =
        /// Debug mode: Let bindings are present, we have subject, param, guardBody per case
        | DebugModeGuards of
            subjectIdent: Fable.Ident *
            cases: (Fable.Ident * Fable.Ident * Fable.Expr * int * Fable.Expr list) list *
            defaultCase: (int * Fable.Expr list)
        /// Release mode: Guards are inlined, we have the guard condition directly
        | ReleaseModeGuards of
            subjectIdent: Fable.Ident *
            cases: InlinedGuardCase list *
            defaultCase: (int * Fable.Expr list)

    /// Detects a chain of guard expressions in a decision tree.
    /// Handles both debug mode (with Let bindings) and release mode (inlined guards).
    /// Returns Some(GuardPatternResult) if the pattern matches.
    let tryExtractGuardPattern treeExpr =
        match treeExpr with
        // Debug mode pattern: condition is a Let binding
        | Fable.IfThenElse(GuardLetBinding(subject, param, guardBody),
                           Fable.DecisionTreeSuccess(targetIndex, boundValues, _),
                           elseExpr,
                           _) ->
            let firstCase = (subject, param, guardBody, targetIndex, boundValues)

            match extractGuardCases (Some subject.Name) [ firstCase ] elseExpr with
            | Some(cases, defaultCase) when List.length cases >= 1 ->
                let subjectIdent = cases |> List.head |> (fun (s, _, _, _, _) -> s)
                Some(DebugModeGuards(subjectIdent, cases, defaultCase))
            | _ -> None

        // Release mode pattern: condition is directly an Operation (comparison)
        | Fable.IfThenElse(cond, Fable.DecisionTreeSuccess(targetIndex, boundValues, _), elseExpr, _) ->
            match tryExtractSubjectFromComparison cond with
            | Some subjectIdent ->
                let firstCase: InlinedGuardCase = (cond, targetIndex, boundValues)

                match extractInlinedGuardCases (Some subjectIdent.Name) [ firstCase ] elseExpr with
                | Some(cases, defaultCase) when List.length cases >= 1 ->
                    Some(ReleaseModeGuards(subjectIdent, cases, defaultCase))
                | _ -> None
            | None -> None

        | _ -> None

    /// Result type for tuple Option pattern extraction.
    /// Represents patterns like: match (x, y) with | Some a, Some b -> ... | _ -> None
    type TupleOptionPatternResult =
        {
            /// The variables being tested (e.g., [x; y])
            TestedVars: Fable.Ident list
            /// The target index for the success case (when all are Some)
            SuccessTargetIndex: int
            /// Bound values for the success case
            SuccessBoundValues: Fable.Expr list
            /// The target index for the None case (when any is None)
            NoneTargetIndex: int
        }

    /// Extracts nested Option test patterns from a decision tree.
    /// Detects patterns like: if x is Some then (if y is Some then success else none) else none
    /// Returns Some result if the pattern matches, None otherwise.
    let rec private extractNestedOptionTests
        (noneTargetIdx: int option)
        (testedVars: Fable.Ident list)
        (expr: Fable.Expr)
        : TupleOptionPatternResult option
        =
        match expr with
        // Test for Some (isSome=true) with nested tests or success
        | Fable.IfThenElse(Fable.Test(Fable.IdentExpr ident, Fable.OptionTest true, _), thenExpr, elseExpr, _) ->
            // The else branch should go to a simple None target
            match elseExpr with
            | Fable.DecisionTreeSuccess(elseIdx, [], _) ->
                // Check consistency with previously seen None target
                match noneTargetIdx with
                | Some idx when idx <> elseIdx -> None // Inconsistent None targets
                | _ ->
                    // Recurse into the then branch
                    extractNestedOptionTests (Some elseIdx) (ident :: testedVars) thenExpr
            | _ -> None // Else branch is not a simple target

        // Success case - all Option tests passed
        | Fable.DecisionTreeSuccess(successIdx, boundValues, _) ->
            match noneTargetIdx with
            | Some noneIdx when successIdx <> noneIdx ->
                Some
                    {
                        TestedVars = List.rev testedVars
                        SuccessTargetIndex = successIdx
                        SuccessBoundValues = boundValues
                        NoneTargetIndex = noneIdx
                    }
            | _ -> None // No None target found or success equals None target

        | _ -> None

    /// Tries to extract a tuple Option pattern from a decision tree.
    /// Returns Some result if the tree matches the pattern, None otherwise.
    /// Requires at least 2 tested variables to be a "tuple" pattern.
    /// Single Option tests should use regular if/else to avoid nonlocal issues.
    let tryExtractTupleOptionPattern (treeExpr: Fable.Expr) : TupleOptionPatternResult option =
        match extractNestedOptionTests None [] treeExpr with
        | Some result when List.length result.TestedVars >= 2 -> Some result
        | _ -> None

    /// A single case in a tuple boolean+guard pattern
    type TupleBoolGuardCase =
        {
            /// The guard expression (e.g., i > 10), or None for literal/wildcard
            GuardExpr: Fable.Expr option
            /// Index of the element used in the guard (if any)
            GuardIndex: int option
            /// Target index for this case
            TargetIndex: int
            /// Bound values for this case
            BoundValues: Fable.Expr list
        }

    /// Result type for tuple boolean+guard pattern extraction.
    /// Represents patterns like: match tuple with | true, _, i when i > -1 -> ... | _ -> ...
    type TupleBoolGuardPatternResult =
        {
            /// The tuple expression being matched
            TupleExpr: Fable.Expr
            /// The tuple type (to determine arity)
            TupleType: Fable.Type
            /// Index of the boolean element being tested (typically 0)
            BoolIndex: int
            /// The expected boolean value (true or false)
            BoolValue: bool
            /// List of guard cases (in order)
            Cases: TupleBoolGuardCase list
            /// Target index for default case
            DefaultTargetIndex: int
            /// Bound values for default case
            DefaultBoundValues: Fable.Expr list
        }

    /// Extracts tuple index from a Get expression
    [<return: Struct>]
    let private (|TupleIndexGet|_|) =
        function
        | Fable.Get(expr, Fable.TupleIndex idx, _, _) -> ValueSome(expr, idx)
        | _ -> ValueNone

    /// Checks if two expressions refer to the same identifier
    let private sameIdent expr1 expr2 =
        match expr1, expr2 with
        | Fable.IdentExpr id1, Fable.IdentExpr id2 -> id1.Name = id2.Name
        | _ -> false

    /// Extracts the tuple index from a comparison's left or right side
    let private tryExtractGuardTupleIndex tupleExpr =
        function
        | Fable.Operation(Fable.Binary(_, TupleIndexGet(expr, idx), _), _, _, _) when sameIdent expr tupleExpr ->
            Some idx
        | Fable.Operation(Fable.Binary(_, _, TupleIndexGet(expr, idx)), _, _, _) when sameIdent expr tupleExpr ->
            Some idx
        | _ -> None

    /// Tries to make a guard case from a guard expression
    let private tryMakeGuardCase tupleExpr guardExpr targetIdx boundValues =
        match tryExtractGuardTupleIndex tupleExpr guardExpr with
        | Some guardIdx ->
            Some
                {
                    GuardExpr = Some guardExpr
                    GuardIndex = Some guardIdx
                    TargetIndex = targetIdx
                    BoundValues = boundValues
                }
        | None ->
            // Try equality check pattern like tuple[2] == 0
            match guardExpr with
            | Fable.Operation(Fable.Binary(BinaryEqual, TupleIndexGet(expr, idx), _), _, _, _) when
                sameIdent expr tupleExpr
                ->
                Some
                    {
                        GuardExpr = Some guardExpr
                        GuardIndex = Some idx
                        TargetIndex = targetIdx
                        BoundValues = boundValues
                    }
            | _ -> None

    /// Recursively extracts guard cases from nested IfThenElse
    let rec private extractGuardCasesRec tupleExpr cases expr =
        match expr with
        | Fable.IfThenElse(guardExpr, Fable.DecisionTreeSuccess(targetIdx, boundValues, _), elseExpr, _) ->
            match tryMakeGuardCase tupleExpr guardExpr targetIdx boundValues with
            | Some guardCase ->
                match elseExpr with
                | Fable.DecisionTreeSuccess(elseTargetIdx, elseBoundValues, _) ->
                    Some(List.rev (guardCase :: cases), elseTargetIdx, elseBoundValues)
                | _ -> extractGuardCasesRec tupleExpr (guardCase :: cases) elseExpr
            | None -> None
        | Fable.DecisionTreeSuccess(targetIdx, boundValues, _) -> Some(List.rev cases, targetIdx, boundValues)
        | _ -> None

    /// Tries to extract a tuple boolean+guard pattern from a decision tree.
    /// Detects: if tuple[0] then (chain of guards) else default
    let tryExtractTupleBoolGuardPattern (treeExpr: Fable.Expr) : TupleBoolGuardPatternResult option =
        match treeExpr with
        | Fable.IfThenElse(TupleIndexGet(tupleExpr, boolIdx),
                           innerExpr,
                           Fable.DecisionTreeSuccess(outerDefaultIdx, outerDefaultBound, _),
                           _) ->
            match extractGuardCasesRec tupleExpr [] innerExpr with
            | Some(cases, defaultIdx, defaultBound) when not (List.isEmpty cases) && defaultIdx = outerDefaultIdx ->
                Some
                    {
                        TupleExpr = tupleExpr
                        TupleType = tupleExpr.Type
                        BoolIndex = boolIdx
                        BoolValue = true
                        Cases = cases
                        DefaultTargetIndex = defaultIdx
                        DefaultBoundValues = defaultBound
                    }
            | _ -> None
        | _ -> None

    /// Unwraps redundant Let bindings in the target expression.
    /// The pattern already captures the value, so Let(v, x, body) where x is the subject
    /// can be replaced with body (substituting v with patternIdent).
    let rec unwrapRedundantLets (subjectName: string) (patternIdent: Fable.Ident) expr =
        match expr with
        | Fable.Let(ident, Fable.IdentExpr valueIdent, body) when valueIdent.Name = subjectName ->
            // This Let binds a new variable to the subject - it's redundant
            // Replace references to ident with patternIdent in the body
            let body' =
                FableTransforms.replaceValues (Map.ofList [ ident.Name, Fable.IdentExpr patternIdent ]) body

            unwrapRedundantLets subjectName patternIdent body'
        | _ -> expr

    /// Represents a single case extracted from a decision tree for match statement generation.
    /// Contains the accumulated condition, target index, and bound values.
    type DecisionTreeCase =
        {
            /// The condition expression for this case (accumulated from IfThenElse chain)
            Condition: Fable.Expr
            /// Target index for this case
            TargetIndex: int
            /// Bound values for this case
            BoundValues: Fable.Expr list
        }

    /// Result type for decision tree extraction for match statement conversion.
    type DecisionTreeMatchResult =
        {
            /// All cases extracted from the decision tree
            Cases: DecisionTreeCase list
            /// Target index for the default case
            DefaultTargetIndex: int
            /// Bound values for the default case
            DefaultBoundValues: Fable.Expr list
        }

    /// Extracts all cases from a decision tree for match statement generation.
    /// Flattens nested IfThenElse into a list of (accumulated conditions, targetIndex, boundValues).
    /// Each path from root to DecisionTreeSuccess becomes a case with ANDed conditions.
    let tryExtractDecisionTreeCases (treeExpr: Fable.Expr) : DecisionTreeMatchResult option =
        // Helper to AND two conditions together
        let andConditions (c1: Fable.Expr) (c2: Fable.Expr) : Fable.Expr =
            Fable.Operation(Fable.Logical(LogicalAnd, c1, c2), [], Fable.Boolean, None)

        // Recursively extract all paths, accumulating conditions.
        // Uses an accumulator (acc) to avoid O(n²) list concatenation.
        // Cases are accumulated in reverse order and reversed at the end.
        let rec extractPaths
            (acc: DecisionTreeCase list)
            (currentCondition: Fable.Expr option)
            (expr: Fable.Expr)
            : (DecisionTreeCase list * (int * Fable.Expr list) option) option
            =
            match expr with
            | Fable.IfThenElse(condition, thenExpr, elseExpr, _) ->
                // Condition for then branch: currentCondition AND condition
                let thenCondition =
                    match currentCondition with
                    | Some cc -> andConditions cc condition
                    | None -> condition

                // For the else branch, we don't accumulate "NOT condition" because
                // Python match semantics guarantee sequential evaluation with fall-through.
                // If the then-branch guard fails, Python automatically tries the next case,
                // so the negation is implicit. This produces cleaner guards like:
                //   case _ if A: ...      (instead of case _ if A: ...)
                //   case _ if B: ...      (instead of case _ if (not A) and B: ...)
                //   case _: ...           (default)
                let elseCondition = currentCondition

                // Extract from then branch, passing accumulator
                match extractPaths acc (Some thenCondition) thenExpr with
                | Some(accAfterThen, thenDefault) ->
                    // Extract from else branch, continuing with accumulated cases
                    match extractPaths accAfterThen elseCondition elseExpr with
                    | Some(accAfterElse, elseDefault) ->
                        // Default should come from one of the branches (prefer else as it's typically the fallback)
                        let defaultCase = elseDefault |> Option.orElse thenDefault
                        Some(accAfterElse, defaultCase)
                    | None -> None
                | None -> None

            | Fable.DecisionTreeSuccess(targetIndex, boundValues, _) ->
                match currentCondition with
                | Some cond ->
                    // This is a case with accumulated conditions - prepend to accumulator
                    let case =
                        {
                            Condition = cond
                            TargetIndex = targetIndex
                            BoundValues = boundValues
                        }

                    Some(case :: acc, None)
                | None ->
                    // This is the default case (no conditions accumulated)
                    Some(acc, Some(targetIndex, boundValues))

            | _ ->
                // Pattern doesn't match expected structure
                None

        match extractPaths [] None treeExpr with
        | Some(casesReversed, defaultOpt) ->
            // Reverse the accumulated cases to restore original order
            let cases = List.rev casesReversed

            match defaultOpt with
            | Some(defaultIndex, defaultBoundValues) when not (List.isEmpty cases) ->
                Some
                    {
                        Cases = cases
                        DefaultTargetIndex = defaultIndex
                        DefaultBoundValues = defaultBoundValues
                    }
            | None ->
                // No explicit default case found - the last case in the tree isn't
                // necessarily a catch-all, so fall back to safer code generation
                None
            | Some(_defaultIndex, _defaultBoundValues) when List.isEmpty cases ->
                // Only default case with no discriminating cases - a match statement
                // would be trivially `case _:` with no discrimination, so fall back
                // to simpler code generation
                None
            | _ ->
                // Pattern doesn't match expected structure - fall back to other code generation
                None
        | None ->
            // Pattern doesn't match expected structure - fall back to other code generation
            None
