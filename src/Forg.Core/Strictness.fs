/// A simple strictness analysis. A parameter is strict if evaluating the function's body (to weak head
/// normal form) always evaluates that parameter. Arguments for strict parameters of a saturated call can
/// then be evaluated before the call instead of being passed as thunks. This keeps accumulators in loops
/// like `sumTo (n - 1) (acc + n)` from building long chains of thunks, without changing what programs mean:
/// the function would have evaluated the argument anyway.
module Forg.Strictness

open System.Collections.Generic
open Forg.Core

type private FnKey =
    | Global of string
    | Local of VarId

/// The parameters and body of a function written as nested lambdas.
let rec private lambdas (e: CExpr) : VarId list * CExpr =
    match e with
    | CLam(v, body) ->
        let ps, b = lambdas body
        v :: ps, b
    | _ -> [], e

let rec private spine (e: CExpr) (args: CExpr list) =
    match e with
    | CApp(f, a) -> spine f (a :: args)
    | f -> f, args

/// Add a program's functions, including local ones (`where`, `let`), to `fns`.
let rec private collect (fns: Dictionary<FnKey, VarId list * CExpr>) (key: FnKey option) (e: CExpr) =
    let go = collect fns None

    match key, lambdas e with
    | Some k, (ps, body) when not ps.IsEmpty ->
        fns[k] <- (ps, body)
        go body
    | _ ->
        match e with
        | CLet(binds, body) ->
            for v, x in binds do
                collect fns (Some(Local v)) x

            go body
        | CApp(a, b) ->
            go a
            go b
        | CLam(_, b) -> go b
        | CCon(_, _, _, args)
        | CPrim(_, args) -> List.iter go args
        | CIf(a, b, c) ->
            go a
            go b
            go c
        | CMatch(s, arms) ->
            go s
            arms |> List.iter (snd >> go)
        | CField(r, _)
        | CForce r -> go r
        | CUpdate(r, fs) ->
            go r
            fs |> List.iter (snd >> go)
        | CConcat parts ->
            parts
            |> List.iter (function
                | Choice2Of2 x -> go x
                | Choice1Of2 _ -> ())
        | _ -> ()

let private keyOf (e: CExpr) =
    match e with
    | CGlobal n -> Some(Global n)
    | CLocal v -> Some(Local v)
    | _ -> None

/// The variables that are certainly evaluated when `e` is evaluated.
let rec private evaluated (strict: Dictionary<FnKey, Set<int>>) (arity: FnKey -> int option) (e: CExpr) : Set<VarId> =
    let go = evaluated strict arity

    match e with
    | CLocal v -> Set.singleton v
    | CForce x -> go x
    | CApp _ ->
        let head, args = spine e []

        let fromArgs =
            match keyOf head with
            | Some k when arity k = Some args.Length && strict.ContainsKey k ->
                args |> List.indexed |> List.filter (fun (i, _) -> strict[k].Contains i) |> List.map (snd >> go) |> Set.unionMany
            | _ -> Set.empty

        Set.union (go head) fromArgs
    | CPrim(op, args) ->
        match op, args with
        | (Add | Sub | Mul | Div | Mod | Eq | Neq | Lt | Le | Gt | Ge), _ -> args |> List.map go |> Set.unionMany
        | _, first :: _ -> go first
        | _ -> Set.empty
    | CIf(c, t, f) -> Set.union (go c) (Set.intersect (go t) (go f))
    | CMatch(s, arms) ->
        let inArms =
            arms
            |> List.map (fun (p, body) -> Set.difference (go body) (Set.ofList (patBinds p)))
            |> function
                | [] -> Set.empty
                | first :: rest -> List.fold Set.intersect first rest

        Set.union (go s) inArms
    | CLet(binds, body) -> Set.difference (go body) (binds |> List.map fst |> Set.ofList)
    | CField(r, _)
    | CUpdate(r, _) -> go r
    | CConcat parts ->
        parts
        |> List.choose (function
            | Choice2Of2 x -> Some(go x)
            | Choice1Of2 _ -> None)
        |> Set.unionMany
    | _ -> Set.empty

let private isValue (e: CExpr) =
    match e with
    | CInt _
    | CFloat _
    | CString _
    | CBool _
    | CLam _
    | CGlobal _
    | CBuiltin _ -> true
    | CCon(_, _, _, []) -> true
    | _ -> false

/// Evaluate the arguments of strict parameters in saturated calls before the call.
let annotate (p: Program) : Program =
    let fns = Dictionary<FnKey, VarId list * CExpr>()

    for name, e in p.Globals do
        collect fns (Some(Global name)) e

    let arity k =
        match fns.TryGetValue k with
        | true, (ps, _) -> Some ps.Length
        | _ -> None

    // The greatest fixpoint: start by assuming every parameter is strict, and remove those that are not.
    let strict = Dictionary<FnKey, Set<int>>()

    for KeyValue(k, (ps, _)) in fns do
        strict[k] <- Set.ofList [ 0 .. ps.Length - 1 ]

    let mutable changed = true

    while changed do
        changed <- false

        for KeyValue(k, (ps, body)) in fns do
            let ev = evaluated strict arity body
            let now = ps |> List.indexed |> List.filter (fun (_, v) -> ev.Contains v) |> List.map fst |> Set.ofList

            if now <> strict[k] then
                strict[k] <- now
                changed <- true

    let rec rewrite (e: CExpr) : CExpr =
        match e with
        | CApp _ ->
            let head, args = spine e []
            let args' = List.map rewrite args

            let args'' =
                match keyOf head with
                | Some k when arity k = Some args.Length ->
                    args' |> List.mapi (fun i a -> if strict[k].Contains i && not (isValue a) then CForce a else a)
                | _ -> args'

            List.fold (fun acc a -> CApp(acc, a)) (rewrite head) args''
        | CLam(v, b) -> CLam(v, rewrite b)
        | CLet(binds, body) -> CLet(binds |> List.map (fun (v, x) -> v, rewrite x), rewrite body)
        | CCon(t, n, names, args) -> CCon(t, n, names, List.map rewrite args)
        | CPrim(op, args) -> CPrim(op, List.map rewrite args)
        | CIf(a, b, c) -> CIf(rewrite a, rewrite b, rewrite c)
        | CMatch(s, arms) -> CMatch(rewrite s, arms |> List.map (fun (pat, b) -> pat, rewrite b))
        | CField(r, i) -> CField(rewrite r, i)
        | CUpdate(r, fs) -> CUpdate(rewrite r, fs |> List.map (fun (i, v) -> i, rewrite v))
        | CConcat parts ->
            CConcat(
                parts
                |> List.map (function
                    | Choice2Of2 x -> Choice2Of2(rewrite x)
                    | part -> part)
            )
        | CForce x -> CForce(rewrite x)
        | _ -> e

    { p with Globals = p.Globals |> List.map (fun (n, e) -> n, rewrite e) }
