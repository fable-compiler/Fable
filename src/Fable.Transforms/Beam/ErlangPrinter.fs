module Fable.Transforms.ErlangPrinter

open Fable.AST.Beam
open Fable.Transforms

/// Strip expressions with no side effects from non-final positions in expression lists.
/// This removes stray unit values (F# unit → Erlang `ok`), standalone variables,
/// literals, and known pure BIF calls (e.g. `self()`, `node()`) that would otherwise
/// produce "has no effect" warnings from the Erlang compiler.
let private stripNoEffect (exprs: ErlExpr list) =
    match exprs with
    | []
    | [ _ ] -> exprs
    | _ ->
        let isNoEffect =
            function
            | Literal _ -> true
            | Emit("ok", []) -> true
            | Variable _ -> true
            | Call(None, ("self" | "node"), []) -> true
            | Call(Some "erlang", ("self" | "node"), []) -> true
            | _ -> false

        let nonFinal = exprs.[.. exprs.Length - 2] |> List.filter (not << isNoEffect)
        nonFinal @ [ exprs.[exprs.Length - 1] ]

module Output =
    let escapeErlangString (s: string) =
        s.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("\n", "\\n").Replace("\r", "\\r").Replace("\t", "\\t")

    let rec printLiteral (sb: System.Text.StringBuilder) (lit: ErlLiteral) =
        match lit with
        | Integer i -> sb.Append(i.ToString()) |> ignore
        | Float f ->
            // Use full double precision (17 significant digits) to avoid lossy rounding
            let s = sprintf "%.17g" f
            // Ensure the float literal always has a decimal point for Erlang
            if s.Contains(".") then
                sb.Append(s) |> ignore
            else
                match s.IndexOf('e') with
                | -1 -> sb.Append(s + ".0") |> ignore
                | i -> sb.Append(s.Insert(i, ".0")) |> ignore
        | BigInt s -> sb.Append(s) |> ignore
        | StringLit s -> sb.Append($"<<\"%s{escapeErlangString s}\"/utf8>>") |> ignore
        | AtomLit(Atom a) -> sb.Append(Fable.Beam.Naming.quoteErlangAtom a) |> ignore
        | BoolLit true -> sb.Append("true") |> ignore
        | BoolLit false -> sb.Append("false") |> ignore
        | NilLit -> sb.Append("[]") |> ignore

    let rec printPattern (sb: System.Text.StringBuilder) (pat: ErlPattern) =
        match pat with
        | PVar name -> sb.Append(name) |> ignore
        | PLiteral lit -> printLiteral sb lit
        | PTuple pats ->
            sb.Append("{") |> ignore

            pats
            |> List.iteri (fun i p ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printPattern sb p
            )

            sb.Append("}") |> ignore
        | PList(head, tail) ->
            sb.Append("[") |> ignore
            printPattern sb head
            sb.Append(" | ") |> ignore
            printPattern sb tail
            sb.Append("]") |> ignore
        | PWildcard -> sb.Append("_") |> ignore

    /// Surround with parens anything that can potentially conflict with operator precedence.
    /// Negative literals need parens too to avoid Erlang's '--' list subtraction operator.
    let rec complexExprWithParens (sb: System.Text.StringBuilder) (indent: int) (expr: ErlExpr) =
        match expr with
        | Literal(Integer n) when n < 0L ->
            sb.Append("(") |> ignore
            printExpr sb indent expr
            sb.Append(")") |> ignore
        | Literal(Float f) when f < 0.0 ->
            sb.Append("(") |> ignore
            printExpr sb indent expr
            sb.Append(")") |> ignore
        | Literal(BigInt s) when s.StartsWith("-", System.StringComparison.Ordinal) ->
            sb.Append("(") |> ignore
            printExpr sb indent expr
            sb.Append(")") |> ignore
        | Literal _
        | Variable _
        | Call _
        | List _
        | Tuple _
        | Map _ -> printExpr sb indent expr
        | _ ->
            sb.Append("(") |> ignore
            printExpr sb indent expr
            sb.Append(")") |> ignore

    and printExpr (sb: System.Text.StringBuilder) (indent: int) (expr: ErlExpr) =
        let writeIndent () =
            for _ in 1..indent do
                sb.Append("    ") |> ignore

        match expr with
        | Literal lit -> printLiteral sb lit

        | Variable name -> sb.Append(name) |> ignore

        | Tuple exprs ->
            sb.Append("{") |> ignore

            exprs
            |> List.iteri (fun i e ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb indent e
            )

            sb.Append("}") |> ignore

        | List exprs ->
            sb.Append("[") |> ignore

            exprs
            |> List.iteri (fun i e ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb indent e
            )

            sb.Append("]") |> ignore

        | ListCons(head, tail) ->
            sb.Append("[") |> ignore
            printExpr sb indent head
            sb.Append(" | ") |> ignore
            printExpr sb indent tail
            sb.Append("]") |> ignore

        | Map entries ->
            sb.Append("#{") |> ignore

            entries
            |> List.iteri (fun i (k, v) ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb indent k
                sb.Append(" => ") |> ignore
                printExpr sb indent v
            )

            sb.Append("}") |> ignore

        | Call(module_, func, args) ->
            match module_ with
            | Some m -> sb.Append($"%s{m}:%s{func}(") |> ignore
            | None ->
                // Qualify known BIFs with erlang: to prevent shadowing by local functions
                // (e.g., seq.erl defines length/1 which would shadow erlang:length/1)
                let qualifiedFunc =
                    match func with
                    | "length"
                    | "hd"
                    | "tl"
                    | "element"
                    | "setelement"
                    | "put"
                    | "get"
                    | "erase"
                    | "make_ref"
                    | "is_atom"
                    | "is_binary"
                    | "is_boolean"
                    | "is_float"
                    | "is_integer"
                    | "is_list"
                    | "is_map"
                    | "is_number"
                    | "is_pid"
                    | "is_port"
                    | "is_reference"
                    | "is_tuple"
                    | "abs"
                    | "byte_size"
                    | "map_size"
                    | "tuple_size"
                    | "round"
                    | "trunc"
                    | "ceil"
                    | "floor"
                    | "integer_to_binary"
                    | "float_to_binary"
                    | "list_to_binary"
                    | "binary_to_integer"
                    | "binary_to_float"
                    | "binary_to_list"
                    | "iolist_to_binary"
                    | "atom_to_binary"
                    | "binary_to_atom"
                    | "list_to_tuple"
                    | "tuple_to_list"
                    | "throw"
                    | "exit"
                    | "self"
                    | "node" -> $"erlang:%s{func}"
                    | _ -> func

                sb.Append($"%s{qualifiedFunc}(") |> ignore

            args
            |> List.iteri (fun i a ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb indent a
            )

            sb.Append(")") |> ignore

        | Apply(func, args) ->
            match func with
            | Variable _ -> printExpr sb indent func
            | _ ->
                sb.Append("(") |> ignore
                printExpr sb indent func
                sb.Append(")") |> ignore

            sb.Append("(") |> ignore

            args
            |> List.iteri (fun i a ->
                if i > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb indent a
            )

            sb.Append(")") |> ignore

        | Fun clauses ->
            sb.Append("fun") |> ignore

            clauses
            |> List.iteri (fun i clause ->
                if i > 0 then
                    sb.Append(";") |> ignore

                sb.Append("(") |> ignore

                clause.Patterns
                |> List.iteri (fun j p ->
                    if j > 0 then
                        sb.Append(", ") |> ignore

                    printPattern sb p
                )

                sb.Append(") ->") |> ignore
                sb.AppendLine() |> ignore

                let body = stripNoEffect clause.Body

                body
                |> List.iteri (fun j bodyExpr ->
                    writeIndent ()
                    sb.Append("    ") |> ignore
                    printExpr sb (indent + 1) bodyExpr

                    if j < body.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )
            )

            sb.Append("end") |> ignore

        | NamedFun(name, clauses) ->
            sb.Append("fun ") |> ignore

            clauses
            |> List.iteri (fun i clause ->
                if i > 0 then
                    sb.Append(";") |> ignore

                sb.Append($"%s{name}(") |> ignore

                clause.Patterns
                |> List.iteri (fun j p ->
                    if j > 0 then
                        sb.Append(", ") |> ignore

                    printPattern sb p
                )

                sb.Append(") ->") |> ignore
                sb.AppendLine() |> ignore

                let body = stripNoEffect clause.Body

                body
                |> List.iteri (fun j bodyExpr ->
                    writeIndent ()
                    sb.Append("    ") |> ignore
                    printExpr sb (indent + 1) bodyExpr

                    if j < body.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )
            )

            sb.Append("end") |> ignore

        | Case(expr, clauses) ->
            sb.Append("case ") |> ignore
            printExpr sb indent expr
            sb.AppendLine(" of") |> ignore

            clauses
            |> List.iteri (fun i clause ->
                writeIndent ()
                sb.Append("    ") |> ignore
                printPattern sb clause.Pattern

                match clause.Guard with
                | [] -> ()
                | guards ->
                    sb.Append(" when ") |> ignore

                    guards
                    |> List.iteri (fun gi g ->
                        if gi > 0 then
                            sb.Append(", ") |> ignore

                        printExpr sb indent g
                    )

                sb.Append(" ->") |> ignore
                sb.AppendLine() |> ignore

                let caseBody = stripNoEffect clause.Body

                caseBody
                |> List.iteri (fun j bodyExpr ->
                    writeIndent ()
                    sb.Append("        ") |> ignore
                    printExpr sb (indent + 2) bodyExpr

                    if j < caseBody.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )

                if i < clauses.Length - 1 then
                    writeIndent ()
                    sb.AppendLine("    ;") |> ignore
            )

            writeIndent ()
            sb.Append("end") |> ignore

        | Match(pattern, expr) ->
            printPattern sb pattern
            sb.Append(" = ") |> ignore
            printExpr sb indent expr

        | Block exprs ->
            // Wrap multi-expression blocks in begin...end to avoid
            // comma-separated expressions being misinterpreted as
            // separate function call arguments
            let filtered = stripNoEffect exprs
            let needsBeginEnd = filtered.Length > 1

            if needsBeginEnd then
                sb.Append("begin ") |> ignore

            filtered
            |> List.iteri (fun i e ->
                printExpr sb indent e

                if i < filtered.Length - 1 then
                    sb.Append(",") |> ignore
                    sb.AppendLine() |> ignore
                    writeIndent ()
            )

            if needsBeginEnd then
                sb.Append(" end") |> ignore

        | BinOp(op, left, right) ->
            complexExprWithParens sb indent left
            sb.Append($" %s{op} ") |> ignore
            complexExprWithParens sb indent right

        | UnaryOp(op, expr) ->
            sb.Append(op) |> ignore

            if System.Char.IsLetter(op.[op.Length - 1]) then
                sb.Append(" ") |> ignore

            complexExprWithParens sb indent expr

        | TryCatch(body, catchClassVar, catchReasonVar, catchStackVar, catchBody, after) ->
            sb.AppendLine("try") |> ignore

            let tryBody = stripNoEffect body

            tryBody
            |> List.iteri (fun i bodyExpr ->
                writeIndent ()
                sb.Append("    ") |> ignore
                printExpr sb (indent + 1) bodyExpr

                if i < tryBody.Length - 1 then
                    sb.Append(",") |> ignore

                sb.AppendLine() |> ignore
            )

            writeIndent ()
            sb.AppendLine($"catch") |> ignore
            writeIndent ()

            sb.AppendLine($"    %s{catchClassVar}:%s{catchReasonVar}:%s{catchStackVar} ->")
            |> ignore

            let catchBody' = stripNoEffect catchBody

            catchBody'
            |> List.iteri (fun i bodyExpr ->
                writeIndent ()
                sb.Append("        ") |> ignore
                printExpr sb (indent + 2) bodyExpr

                if i < catchBody'.Length - 1 then
                    sb.Append(",") |> ignore

                sb.AppendLine() |> ignore
            )

            match after with
            | [] -> ()
            | afterExprs ->
                writeIndent ()
                sb.AppendLine("after") |> ignore

                afterExprs
                |> List.iteri (fun i afterExpr ->
                    writeIndent ()
                    sb.Append("    ") |> ignore
                    printExpr sb (indent + 1) afterExpr

                    if i < afterExprs.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )

            writeIndent ()
            sb.Append("end") |> ignore

        | Emit(template, args) ->
            // Substitute $0, $1, etc. with printed argument expressions.
            // Done in a single left-to-right pass so that (a) `$1` does not
            // corrupt `$10` (the full integer index is parsed) and (b) a `$N`
            // sequence appearing inside an already-substituted argument (e.g. a
            // string literal containing "$1") is not re-substituted.
            let printedArgs =
                args
                |> List.map (fun arg ->
                    let argSb = System.Text.StringBuilder()
                    printExpr argSb indent arg
                    argSb.ToString()
                )
                |> List.toArray

            let result =
                System.Text.RegularExpressions.Regex.Replace(
                    template,
                    @"\$\d+",
                    fun m ->
                        let idx = int (m.Value.Substring(1))

                        match Array.tryItem idx printedArgs with
                        | Some printed -> printed
                        // Out-of-range placeholder: leave the literal text untouched.
                        | None -> m.Value
                )

            // Erlang has flat variable scoping — variables bound inside case/begin
            // blocks leak into the surrounding function clause. When the same Emit
            // template is expanded more than once in the same clause, the second
            // expansion reuses variable names causing "unsafe variable" errors.
            // Wrap binding-capable Emits in (fun() -> ... end)() to isolate scope.
            let needsWrapping =
                not (result.StartsWith("(fun()", System.StringComparison.Ordinal))
                && result.Contains("case ")

            if needsWrapping then
                sb.Append("(fun() -> ") |> ignore
                sb.Append(result) |> ignore
                sb.Append(" end)()") |> ignore
            else
                sb.Append(result) |> ignore

        | Receive(clauses, after) ->
            sb.AppendLine("receive") |> ignore

            clauses
            |> List.iteri (fun i clause ->
                writeIndent ()
                sb.Append("    ") |> ignore
                printPattern sb clause.Pattern

                match clause.Guard with
                | [] -> ()
                | guards ->
                    sb.Append(" when ") |> ignore

                    guards
                    |> List.iteri (fun gi g ->
                        if gi > 0 then
                            sb.Append(", ") |> ignore

                        printExpr sb indent g
                    )

                sb.Append(" ->") |> ignore
                sb.AppendLine() |> ignore

                let caseBody = stripNoEffect clause.Body

                caseBody
                |> List.iteri (fun j bodyExpr ->
                    writeIndent ()
                    sb.Append("        ") |> ignore
                    printExpr sb (indent + 2) bodyExpr

                    if j < caseBody.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )

                if i < clauses.Length - 1 then
                    writeIndent ()
                    sb.AppendLine("    ;") |> ignore
            )

            match after with
            | Some(timeoutExpr, bodyExprs) ->
                writeIndent ()
                sb.Append("after ") |> ignore
                printExpr sb indent timeoutExpr
                sb.Append(" ->") |> ignore
                sb.AppendLine() |> ignore

                let afterBody = stripNoEffect bodyExprs

                afterBody
                |> List.iteri (fun j bodyExpr ->
                    writeIndent ()
                    sb.Append("    ") |> ignore
                    printExpr sb (indent + 1) bodyExpr

                    if j < afterBody.Length - 1 then
                        sb.Append(",") |> ignore

                    sb.AppendLine() |> ignore
                )
            | None -> ()

            writeIndent ()
            sb.Append("end") |> ignore

    let printFunClause (sb: System.Text.StringBuilder) (name: Atom) (clause: ErlFunClause) =
        let (Atom atomName) = name
        sb.Append($"%s{atomName}(") |> ignore

        clause.Patterns
        |> List.iteri (fun i p ->
            if i > 0 then
                sb.Append(", ") |> ignore

            printPattern sb p
        )

        sb.Append(")") |> ignore

        match clause.Guard with
        | [] -> ()
        | guards ->
            sb.Append(" when ") |> ignore

            guards
            |> List.iteri (fun gi g ->
                if gi > 0 then
                    sb.Append(", ") |> ignore

                printExpr sb 1 g
            )

        sb.Append(" ->") |> ignore
        sb.AppendLine() |> ignore

        let topBody = stripNoEffect clause.Body

        topBody
        |> List.iteri (fun i bodyExpr ->
            sb.Append("    ") |> ignore
            printExpr sb 1 bodyExpr

            if i < topBody.Length - 1 then
                sb.Append(",") |> ignore

            sb.AppendLine() |> ignore
        )

    let printAttribute (sb: System.Text.StringBuilder) (attr: ErlAttribute) =
        match attr with
        | ModuleAttr(Atom name) -> sb.AppendLine($"-module(%s{name}).") |> ignore

        | ExportAttr exports ->
            let exportStrs =
                exports
                |> List.map (fun (Atom name, arity) -> $"%s{name}/%d{arity}")
                |> String.concat ", "

            sb.AppendLine($"-export([%s{exportStrs}]).") |> ignore

        | CustomAttr(Atom name, value) -> sb.AppendLine($"-%s{name}(%s{value}).") |> ignore

    let printForm (sb: System.Text.StringBuilder) (form: ErlForm) =
        match form with
        | Attribute attr -> printAttribute sb attr

        | Function def ->
            sb.AppendLine() |> ignore

            def.Clauses
            |> List.iteri (fun i clause ->
                if i > 0 then
                    sb.AppendLine(";") |> ignore

                printFunClause sb def.Name clause
            )

            sb.AppendLine(".") |> ignore

        | Comment text -> sb.AppendLine($"%%%% %s{text}") |> ignore

    let printModule (sb: System.Text.StringBuilder) (erlModule: ErlModule) =
        erlModule.Forms |> List.iter (printForm sb)

let isEmpty (erlModule: ErlModule) : bool =
    erlModule.Forms
    |> List.forall (fun form ->
        match form with
        | Attribute _ -> true
        | Comment _ -> true
        | Function _ -> false
    )

let run (writer: Printer.Writer) (erlModule: ErlModule) : Async<unit> =
    async {
        let sb = System.Text.StringBuilder()
        Output.printModule sb erlModule
        do! writer.Write(sb.ToString())
    }
