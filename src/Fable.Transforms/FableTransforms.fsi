module Fable.Transforms.FableTransforms

open Fable
open Fable.AST.Fable

val isIdentCaptured: identName: string -> expr: Expr -> bool
val isUnitArg: ident: Ident -> bool
val discardUnitArg: genArgs: Type list -> args: Ident list -> Ident list
val discardThisArg: args: Ident list -> Ident list
val getCapturedNames: expr: Expr -> string list
val isTailRecursive: com: Compiler -> name: string -> args: Ident list -> body: Expr -> bool * bool
val countReferencesUntil: limit: int -> identName: string -> body: Expr -> int
val duplicatesMutableValue: identName: string -> value: Expr -> body: Expr -> bool
val replaceValues: replacements: Map<string, Expr> -> expr: Expr -> Expr
val (|Arity|): typ: Type -> int
val uncurryType: typ: Type -> Type
val uncurryTypeToArity: arity: int -> typ: Type -> Type

val getTransformations: _com: Compiler -> (#Compiler -> Expr -> Expr) list

val transformDeclaration:
    transformations: (Compiler -> Expr -> Expr) list -> com: Compiler -> file: File -> decl: Declaration -> Declaration

val transformFile: com: Compiler -> file: File -> File
