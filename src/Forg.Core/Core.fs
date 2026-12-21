/// The core IR: an untyped, lazy lambda calculus with resolved names. Produced from the checked
/// syntax tree; consumed by the backends (and later by the partial evaluator).
module Forg.Core

open System.Numerics
open System.Collections.Generic
open Forg.Ast
open Forg.Env

type VarId = int

type PrimOp =
    | Add
    | Sub
    | Mul
    | Div
    | Mod
    | Eq
    | Neq
    | Lt
    | Le
    | Gt
    | Ge
    | Append
    /// `&`
    | Merge
    /// infix `!`
    | Then
    /// postfix `!`
    | Barrier

type CPat =
    | CPAny
    | CPBind of VarId
    | CPCon of tag: int * name: string * args: CPat list
    | CPBool of bool
    | CPInt of BigInteger
    | CPString of string

type CExpr =
    | CLocal of VarId
    | CGlobal of string
    | CBuiltin of string
    | CInt of BigInteger
    | CFloat of float
    | CString of string
    | CBool of bool
    /// Apply a function to a (lazy) argument.
    | CApp of CExpr * CExpr
    | CLam of VarId * CExpr
    /// Recursive, lazy bindings.
    | CLet of (VarId * CExpr) list * CExpr
    | CCon of tag: int * name: string * fieldNames: string list option * args: CExpr list
    | CPrim of PrimOp * CExpr list
    | CIf of CExpr * CExpr * CExpr
    | CMatch of CExpr * (CPat * CExpr) list
    | CField of CExpr * int
    | CUpdate of CExpr * (int * CExpr) list
    /// String interpolation: literal strings and values to show.
    | CConcat of Choice<string, CExpr> list

type Program =
    { Name: string
      /// Top-level definitions, in source order.
      Globals: (string * CExpr) list
      /// Where each top-level definition is, for messages.
      Spans: Map<string, Forg.Diagnostics.Span>
      /// Compile-time tests: name, span of the name, body.
      Tests: (string * Forg.Diagnostics.Span * CExpr) list }

// ---------------------------------------------------------------------------
// Lowering

type private Lowerer(c: Checked) =
    let mutable next = 0
    let globalNames = c.Globals.Keys |> HashSet

    let fresh () =
        next <- next + 1
        next

    let rec lowerExpr (scope: Map<string, VarId>) (e: Expr) : CExpr =
        let go = lowerExpr scope

        match e with
        | EVar n ->
            match scope.TryFind n.Text with
            | Some v -> CLocal v
            | None when globalNames.Contains n.Text -> CGlobal n.Text
            | None -> CBuiltin n.Text
        | ECon n -> constructor n.Text
        | EInt(i, _) -> CInt i
        | EFloat(f, _) -> CFloat f
        | EString([], _) -> CString ""
        | EString([ Lit s ], _) -> CString s
        | EString(parts, _) ->
            CConcat(
                parts
                |> List.map (function
                    | Lit s -> Choice1Of2 s
                    | Interp x -> Choice2Of2(go x))
            )
        | EApp(f, a, _) -> CApp(go f, go a)
        | ELam(ps, body, _) -> lambda scope (ps |> List.map (fun p -> p.Name.Text)) body []
        | EIf(cond, t, f, _) -> CIf(go cond, go t, go f)
        | EMatch(s, arms, _) ->
            CMatch(
                go s,
                arms
                |> List.map (fun arm ->
                    let pat, scope' = lowerPattern scope arm.Pattern
                    pat, lowerExpr scope' arm.Body)
            )
        | ELet(d, body, _) ->
            let scope', binds = group scope [ DValue d ]
            CLet(binds, lowerExpr scope' body)
        | EBinOp(op, l, r, _) ->
            let prim p = CPrim(p, [ go l; go r ])

            match op.Text with
            | "+" -> prim Add
            | "-" -> prim Sub
            | "*" -> prim Mul
            | "/" -> prim Div
            | "%" -> prim Mod
            | "==" -> prim Eq
            | "!=" -> prim Neq
            | "<" -> prim Lt
            | "<=" -> prim Le
            | ">" -> prim Gt
            | ">=" -> prim Ge
            | "++" -> prim Append
            | "&" -> prim Merge
            | "!" -> prim Then
            | "&&" -> CIf(go l, go r, CBool false)
            | "||" -> CIf(go l, CBool true, go r)
            | "|>" -> CApp(go r, go l)
            | ">>" ->
                let x = fresh ()
                CLam(x, CApp(go r, CApp(go l, CLocal x)))
            | other -> failwithf "unknown operator %s" other
        | EBarrier(x, _) -> CPrim(Barrier, [ go x ])
        | ENeg(x, _) -> CApp(CBuiltin "negate", go x)
        | EField(r, _, _) -> CField(go r, c.FieldIndex[e])
        | ERecord(fields, _) ->
            let info = c.RecordOf[e]
            let byName = fields |> List.map (fun (n, v) -> n.Text, v) |> Map.ofList
            CCon(0, info.Name, Some info.FieldNames, info.FieldNames |> List.map (fun f -> go byName[f]))
        | EUpdate(r, fields, _) ->
            let info = c.RecordOf[e]
            CUpdate(go r, fields |> List.map (fun (n, v) -> info.Index n.Text, go v))
        | EList(items, _) -> List.foldBack (fun x acc -> CCon(1, "Cons", None, [ go x; acc ])) items (CCon(0, "Nil", None, []))
        | EAnnot(x, _, _) -> go x

    /// A constructor used as a value: a curried function building the data.
    and constructor (name: string) : CExpr =
        match name with
        | "True" -> CBool true
        | "False" -> CBool false
        | _ ->
            let info = c.Ctors[name]
            let vars = List.init info.Arity (fun _ -> fresh ())
            let body = CCon(info.Tag, name, None, vars |> List.map CLocal)
            List.foldBack (fun v acc -> CLam(v, acc)) vars body

    and lowerPattern (scope: Map<string, VarId>) (p: Pattern) : CPat * Map<string, VarId> =
        match p with
        | PWild _ -> CPAny, scope
        | PVar n ->
            let v = fresh ()
            CPBind v, Map.add n.Text v scope
        | PInt(i, _) -> CPInt i, scope
        | PString(s, _) -> CPString s, scope
        | PCon(n, [], _) when n.Text = "True" -> CPBool true, scope
        | PCon(n, [], _) when n.Text = "False" -> CPBool false, scope
        | PCon(n, args, _) ->
            let info = c.Ctors[n.Text]

            let args', scope' =
                args
                |> List.fold
                    (fun (acc, sc) a ->
                        let p', sc' = lowerPattern sc a
                        p' :: acc, sc')
                    ([], scope)

            CPCon(info.Tag, n.Text, List.rev args'), scope'
        | PList(items, rest, _) ->
            let items', scope' =
                items
                |> List.fold
                    (fun (acc, sc) a ->
                        let p', sc' = lowerPattern sc a
                        p' :: acc, sc')
                    ([], scope)

            let tail, scope'' =
                match rest with
                | Some r -> lowerPattern scope' r
                | None -> CPCon(0, "Nil", []), scope'

            List.fold (fun acc item -> CPCon(1, "Cons", [ item; acc ])) tail items', scope''

    and lambda (scope: Map<string, VarId>) (ps: string list) (body: Expr) (whereDecls: Decl list) : CExpr =
        let vars = ps |> List.map (fun p -> p, fresh ())
        let scope' = vars |> List.fold (fun acc (n, v) -> Map.add n v acc) scope

        let inner =
            match whereDecls with
            | [] -> lowerExpr scope' body
            | ds ->
                let scope'', binds = group scope' ds
                if binds.IsEmpty then lowerExpr scope'' body else CLet(binds, lowerExpr scope'' body)

        List.foldBack (fun (_, v) acc -> CLam(v, acc)) vars inner

    /// A recursive group of definitions (`where` or `let`).
    and group (scope: Map<string, VarId>) (decls: Decl list) : Map<string, VarId> * (VarId * CExpr) list =
        let values =
            decls
            |> List.choose (function
                | DValue v -> Some v
                | _ -> None)

        let ids = values |> List.map (fun v -> v.Name.Text, fresh ())
        let scope' = ids |> List.fold (fun acc (n, v) -> Map.add n v acc) scope

        let binds =
            List.map2 (fun (d: ValueDecl) (_, id) -> id, valueDecl scope' d) values ids

        scope', binds

    and valueDecl (scope: Map<string, VarId>) (d: ValueDecl) : CExpr =
        lambda scope (d.Params |> List.map (fun p -> p.Name.Text)) d.Body d.Where

    member _.Lower() : Program =
        let globals =
            c.Module.Decls
            |> List.choose (function
                | DValue v -> Some(v.Name.Text, valueDecl Map.empty v)
                | _ -> None)

        let spans =
            c.Module.Decls
            |> List.choose (function
                | DValue v -> Some(v.Name.Text, v.Name.Span)
                | _ -> None)
            |> Map.ofList

        let tests =
            c.Module.Decls
            |> List.choose (function
                | DTest(name, nameSpan, body, _) -> Some(name, nameSpan, lowerExpr Map.empty body)
                | _ -> None)

        { Name = c.Module.Name.Text
          Globals = globals
          Spans = spans
          Tests = tests }

let lower (c: Checked) : Program = Lowerer(c).Lower()

// ---------------------------------------------------------------------------
// Free variables (used by closure conversion in the backends)

let rec patBinds (p: CPat) : VarId list =
    match p with
    | CPBind v -> [ v ]
    | CPCon(_, _, args) -> List.collect patBinds args
    | _ -> []

let freeVars (e: CExpr) : VarId list =
    let result = List<VarId>()
    let seen = HashSet<VarId>()

    let rec go (bound: Set<VarId>) e =
        match e with
        | CLocal v ->
            if not (bound.Contains v) && seen.Add v then result.Add v
        | CGlobal _
        | CBuiltin _
        | CInt _
        | CFloat _
        | CString _
        | CBool _ -> ()
        | CApp(a, b) ->
            go bound a
            go bound b
        | CLam(v, b) -> go (bound.Add v) b
        | CLet(binds, body) ->
            let bound' = binds |> List.fold (fun acc (v, _) -> Set.add v acc) bound

            for _, x in binds do
                go bound' x

            go bound' body
        | CCon(_, _, _, args)
        | CPrim(_, args) -> List.iter (go bound) args
        | CIf(a, b, c) ->
            go bound a
            go bound b
            go bound c
        | CMatch(s, arms) ->
            go bound s

            for p, body in arms do
                go (patBinds p |> List.fold (fun acc v -> Set.add v acc) bound) body
        | CField(x, _) -> go bound x
        | CUpdate(x, fs) ->
            go bound x
            fs |> List.iter (snd >> go bound)
        | CConcat parts ->
            parts
            |> List.iter (function
                | Choice2Of2 x -> go bound x
                | Choice1Of2 _ -> ())

    go Set.empty e
    List.ofSeq result
