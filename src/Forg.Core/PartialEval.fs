/// Compile-time evaluation: computes what can be computed while compiling, and runs `test`s.
///
/// The evaluator interprets the core IR using the runtime's own values (Forg.Runtime), so compile-time
/// and run-time results are the same by construction. Effects are safe: the only way to get a World at
/// compile time is `simulate`, whose world records effects instead of running them.
///
/// Every evaluation has a budget of steps. When it runs out, the expression is left for run time.
module Forg.PartialEval

open System
open System.Numerics
open System.Collections.Generic
open System.Threading
open Forg.Diagnostics
open Forg.Core
open Forg.Runtime

/// Why an evaluation was stopped.
type GaveUpReason =
    | TooManySteps of int64
    | TooDeep of int

exception private OutOfBudget of GaveUpReason

/// Steps for a top-level value, a sub-expression inside a function, and a test.
let globalBudget = 2_000_000L
let subexpressionBudget = 100_000L
let testBudget = 50_000_000L

/// How big a computed value may be before we keep the expression instead (to keep programs small).
let private maxNodes = 2_000
let private maxDepth = 100_000

type private Ctx() =
    member val Globals = Dictionary<string, obj>() with get
    member val Steps = 0L with get, set
    member val Limit = 0L with get, set
    member val Depth = 0 with get, set

    member c.Tick() =
        c.Steps <- c.Steps + 1L
        if c.Steps > c.Limit then raise (OutOfBudget(TooManySteps c.Limit))

type private Outcome<'a> =
    | Done of 'a
    | GaveUp of GaveUpReason
    | Crashed of string

let private thunk (f: unit -> obj) : obj = Thunk(Func<obj[], obj>(fun _ -> f ()), null)

let rec private eval (ctx: Ctx) (env: Map<VarId, obj>) (e: CExpr) : obj =
    ctx.Tick()
    ctx.Depth <- ctx.Depth + 1

    try
        if ctx.Depth > maxDepth then raise (OutOfBudget(TooDeep maxDepth))

        match e with
        | CLocal v -> env[v]
        | CGlobal n -> ctx.Globals[n]
        | CBuiltin n -> Builtins.Get n
        | CInt i -> box i
        | CFloat f -> box f
        | CString s -> box s
        | CBool b -> box b
        | CApp(f, a) -> Fn.Call(eval ctx env f, delay ctx env a)
        | CLam(v, body) -> Fn.Of(Func<obj, obj>(fun arg -> eval ctx (Map.add v arg env) body)) :> obj
        | CLet(binds, body) ->
            let envRef = ref env
            let thunks = binds |> List.map (fun (v, x) -> v, thunk (fun () -> eval ctx envRef.Value x))
            envRef.Value <- thunks |> List.fold (fun m (v, t) -> Map.add v t m) env
            eval ctx envRef.Value body
        | CCon(tag, name, fieldNames, args) ->
            let names =
                match fieldNames with
                | Some ns -> List.toArray ns
                | None -> null

            Data(tag, name, args |> List.map (delay ctx env) |> List.toArray, names) :> obj
        | CPrim(op, args) ->
            let a = args |> List.map (delay ctx env) |> List.toArray

            match op with
            | Add -> Prims.Add(a[0], a[1])
            | Sub -> Prims.Sub(a[0], a[1])
            | Mul -> Prims.Mul(a[0], a[1])
            | Div -> Prims.Div(a[0], a[1])
            | Mod -> Prims.Mod(a[0], a[1])
            | Eq -> Prims.Eq(a[0], a[1])
            | Neq -> Prims.Neq(a[0], a[1])
            | Lt -> Prims.Lt(a[0], a[1])
            | Le -> Prims.Le(a[0], a[1])
            | Gt -> Prims.Gt(a[0], a[1])
            | Ge -> Prims.Ge(a[0], a[1])
            | Append -> Prims.Append(a[0], a[1])
            | Merge -> Effects.Merge(a[0], a[1])
            | Then -> Effects.Then(a[0], a[1])
            | Barrier -> Effects.Barrier(a[0])
        | CIf(c, t, f) -> if Prims.IsTrue(eval ctx env c) then eval ctx env t else eval ctx env f
        | CMatch(s, arms) ->
            let value = Thunk.Force(eval ctx env s)

            let rec tryArms arms =
                match arms with
                | [] -> raise (ForgRuntimeException "Internal error: no branch of a match applied.")
                | (pat, body) :: rest ->
                    match matchPattern value pat env with
                    | Some env' -> eval ctx env' body
                    | None -> tryArms rest

            tryArms arms
        | CField(r, i) -> Prims.Field(eval ctx env r, i)
        | CUpdate(r, fields) ->
            fields |> List.fold (fun acc (i, v) -> Prims.Update(acc, i, delay ctx env v)) (eval ctx env r)
        | CConcat parts ->
            parts
            |> List.map (function
                | Choice1Of2 s -> box s
                | Choice2Of2 x -> Prims.ShowInterpolated(eval ctx env x))
            |> List.toArray
            |> Prims.Concat
        | CForce x -> Thunk.Force(eval ctx env x)
    finally
        ctx.Depth <- ctx.Depth - 1

and private delay (ctx: Ctx) (env: Map<VarId, obj>) (e: CExpr) : obj =
    match e with
    | CLocal _
    | CGlobal _
    | CBuiltin _
    | CInt _
    | CFloat _
    | CString _
    | CBool _
    | CLam _ -> eval ctx env e
    | _ -> thunk (fun () -> eval ctx env e)

/// Match a (forced) value against a pattern, returning the extended environment.
and private matchPattern (value: obj) (pat: CPat) (env: Map<VarId, obj>) : Map<VarId, obj> option =
    match pat with
    | CPAny -> Some env
    | CPBind v -> Some(Map.add v value env)
    | CPBool b -> if unbox<bool> value = b then Some env else None
    | CPInt i -> if Prims.Equal(value, box i) then Some env else None
    | CPString s -> if Prims.Equal(value, box s) then Some env else None
    | CPCon(tag, _, args) ->
        let d = value :?> Data

        if d.Tag <> tag then
            None
        else
            args
            |> List.indexed
            |> List.fold
                (fun acc (i, sub) ->
                    match acc with
                    | None -> None
                    | Some env ->
                        match sub with
                        | CPAny -> Some env
                        | CPBind v -> Some(Map.add v d.Fields[i] env)
                        | _ -> matchPattern (Thunk.Force d.Fields[i]) sub env)
                (Some env)

/// Turn a computed value back into an expression, if it is plain data of reasonable size.
let rec private reify (nodes: int ref) (value: obj) : CExpr option =
    nodes.Value <- nodes.Value - 1

    if nodes.Value < 0 then
        None
    else
        match Thunk.Force value with
        | :? BigInteger as i -> Some(CInt i)
        | :? float as f -> Some(CFloat f)
        | :? string as s -> Some(CString s)
        | :? bool as b -> Some(CBool b)
        | :? Data as d ->
            let fields = d.Fields |> Array.map (reify nodes)

            if fields |> Array.forall Option.isSome then
                let names = if isNull d.FieldNames then None else Some(List.ofArray d.FieldNames)
                Some(CCon(d.Tag, d.Name, names, fields |> Array.map Option.get |> List.ofArray))
            else
                None
        | _ -> None

let private attempt (ctx: Ctx) (limit: int64) (f: unit -> 'a) : Outcome<'a> =
    ctx.Steps <- 0L
    ctx.Limit <- limit
    ctx.Depth <- 0
    Budget.Tick <- Action(fun () -> ctx.Tick())

    try
        try
            Done(f ())
        with
        | OutOfBudget reason -> GaveUp reason
        | :? ForgRuntimeException as e -> Crashed e.Message
        | :? InvalidCastException
        | :? NullReferenceException
        | :? KeyNotFoundException as e -> Crashed("Internal error: " + e.Message)
    finally
        Budget.Tick <- null

let private isTrivial (e: CExpr) =
    match e with
    | CLocal _
    | CGlobal _
    | CBuiltin _
    | CInt _
    | CFloat _
    | CString _
    | CBool _
    | CLam _ -> true
    | CCon(_, _, _, []) -> true
    | _ -> false

/// Replace closed sub-expressions (no free variables) with their values where possible.
let rec private foldClosed (ctx: Ctx) (e: CExpr) : CExpr =
    let tryFold () =
        if isTrivial e || not (freeVars e).IsEmpty then
            None
        else
            match attempt ctx subexpressionBudget (fun () -> reify (ref maxNodes) (eval ctx Map.empty e)) with
            | Done(Some c) -> Some c
            | _ -> None

    match tryFold () with
    | Some c -> c
    | None ->
        let go = foldClosed ctx

        match e with
        | CApp(f, a) -> CApp(go f, go a)
        | CLam(v, b) -> CLam(v, go b)
        | CLet(binds, body) -> CLet(binds |> List.map (fun (v, x) -> v, go x), go body)
        | CCon(t, n, names, args) -> CCon(t, n, names, List.map go args)
        | CPrim(op, args) -> CPrim(op, List.map go args)
        | CIf(c, t, f) -> CIf(go c, go t, go f)
        | CMatch(s, arms) -> CMatch(go s, arms |> List.map (fun (p, b) -> p, go b))
        | CField(r, i) -> CField(go r, i)
        | CForce x -> CForce(go x)
        | CUpdate(r, fs) -> CUpdate(go r, fs |> List.map (fun (i, v) -> i, go v))
        | CConcat parts ->
            CConcat(
                parts
                |> List.map (function
                    | Choice2Of2 x -> Choice2Of2(go x)
                    | p -> p)
            )
        | other -> other

let private code (s: string) = "`" + s + "`"

let private number (n: int64) = n.ToString("N0", Globalization.CultureInfo.InvariantCulture)

let private gaveUpText reason =
    match reason with
    | TooManySteps n -> sprintf "after %s steps" (number n)
    | TooDeep d -> sprintf "because the recursion went more than %s calls deep" (number (int64 d))

let private testFailure (ctx: Ctx) (name: string) (span: Span) (body: CExpr) : Diagnostic =
    let show (e: CExpr) =
        match attempt ctx subexpressionBudget (fun () -> Prims.Show(eval ctx Map.empty e)) with
        | Done s -> s
        | _ -> "(I could not compute this value)"

    let details =
        match body with
        | CPrim(Eq, [ l; r ]) ->
            [ Text "I expected these two values to be equal, but they are not. The left side is:"
              Block(show l)
              Text "And the right side is:"
              Block(show r) ]
        | CPrim(Neq, [ l; r ]) ->
            [ Text "I expected these two values to be different, but both are:"; Block(show l) ]
        | _ -> [ Text "The test evaluated to `False`." ]

    error "TEST FAILED" span (sprintf "The test \"%s\" failed:" name) details None

/// Evaluate what can be evaluated at compile time and run the tests.
/// Returns the improved program, warnings, and errors from failing tests.
let optimize (p: Program) : Program * Diagnostic list * Diagnostic list =
    let mutable result = p
    let warnings = List<Diagnostic>()
    let errors = List<Diagnostic>()

    let mutable failure: exn = null

    let rec work () =
        try
            run ()
        with e ->
            failure <- e

    and run () =
        let ctx = Ctx()

        for name, e in p.Globals do
            ctx.Globals[name] <- thunk (fun () -> eval ctx Map.empty e)

        let globals =
            p.Globals
            |> List.map (fun (name, e) ->
                match e with
                | CLam _ -> name, foldClosed ctx e
                | _ ->
                    match attempt ctx globalBudget (fun () -> Thunk.Force ctx.Globals[name]) with
                    | Done _ ->
                        match attempt ctx globalBudget (fun () -> reify (ref maxNodes) ctx.Globals[name]) with
                        | Done(Some c) -> name, c
                        | _ -> name, foldClosed ctx e
                    | GaveUp reason ->
                        warnings.Add
                            { (error "GAVE UP AT COMPILE TIME" p.Spans[name]
                                   (sprintf "I tried to compute %s while compiling, but gave up %s:" (code name) (gaveUpText reason))
                                   [ Text "It will be computed when the program runs instead." ]
                                   (Some "If it should finish quickly, check for a recursion that never reaches its base case.")) with
                                Severity = Warning }

                        name, e
                    | Crashed msg ->
                        warnings.Add
                            { (error "CRASH AT COMPILE TIME" p.Spans[name]
                                   (sprintf "Computing %s fails:" (code name))
                                   [ Text msg; Text "The program will fail the same way if it uses this value when it runs." ]
                                   None) with
                                Severity = Warning }

                        name, e)

        for name, span, body in p.Tests do
            match attempt ctx testBudget (fun () -> Prims.IsTrue(eval ctx Map.empty body)) with
            | Done true -> ()
            | Done false -> errors.Add(testFailure ctx name span body)
            | GaveUp reason ->
                errors.Add(
                    error "TEST DID NOT FINISH" span (sprintf "The test \"%s\" did not finish:" name)
                        [ Text(sprintf "I gave up %s." (gaveUpText reason)) ]
                        (Some "Check for a recursion that never reaches its base case, or an infinite list that is used in full.")
                )
            | Crashed msg ->
                errors.Add(error "TEST CRASHED" span (sprintf "The test \"%s\" crashed:" name) [ Text msg ] None)

        result <- { p with Globals = globals }

    // Deep recursion needs a big stack.
    let thread = Thread(work, 512 * 1024 * 1024)
    thread.Start()
    thread.Join()
    if not (isNull failure) then raise (Exception("Internal error in the compile-time evaluator", failure))
    result, List.ofSeq warnings, List.ofSeq errors
