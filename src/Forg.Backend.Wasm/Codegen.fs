module Forg.Backend.Wasm.Codegen

open System
open System.Collections.Generic
open System.IO
open System.Numerics
open Forg.Core
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder
open Forg.Backend.Wasm.Runtime

exception NotOnWasm of string * string option

type private Location =
    | Arg
    | EnvSlot of int
    | Local of int

type private Fn =
    { Vars: Dictionary<VarId, Location>
      Locals: List<ValType>
      Params: int }

    member f.NewLocal(t: ValType) =
        f.Locals.Add t
        f.Params + f.Locals.Count - 1

type private JsImport =
    { Spec: string
      Arity: int
      Form: char
      JsParams: int
      Json: string }

let private jsPrefix = "interop:js:"

let private parseJsImport (name: string) =
    let spec = name.Substring jsPrefix.Length
    let first = spec.IndexOf ':'
    let arity = int (spec.Substring(0, first))
    let form = spec[first + 1]
    let json = spec.Substring(first + 3)

    let jsParams =
        match form with
        | 'p' -> arity
        | 'v' -> arity - 1
        | _ -> arity - 2

    { Spec = name
      Arity = arity
      Form = form
      JsParams = jsParams
      Json = json }

let private children (e: CExpr) : CExpr list =
    match e with
    | CApp(a, b) -> [ a; b ]
    | CLam(_, body) -> [ body ]
    | CLet(binds, body) -> body :: List.map snd binds
    | CCon(_, _, _, args)
    | CPrim(_, args) -> args
    | CIf(a, b, c) -> [ a; b; c ]
    | CMatch(s, arms) -> s :: List.map snd arms
    | CField(r, _) -> [ r ]
    | CForce x -> [ x ]
    | CUpdate(r, fields) -> r :: List.map snd fields
    | CConcat parts ->
        parts
        |> List.choose (function
            | Choice2Of2 x -> Some x
            | Choice1Of2 _ -> None)
    | _ -> []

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

let private constructed (e: CExpr) =
    match e with
    | CCon(tag, n, _, args) -> Some(tag, n, args)
    | _ ->
        match spine e [] with
        | (CLam _ as f), args ->
            match lambdas f with
            | ps, CCon(tag, n, _, fields) when ps.Length = args.Length && fields = List.map CLocal ps -> Some(tag, n, args)
            | _ -> None
        | _ -> None

let private rebuildsScrutinee (pat: CPat) (body: CExpr) =
    match pat, constructed body with
    | CPCon(tag, n, subs), Some(tag', n', args) when tag = tag' && n = n' && subs.Length = args.Length ->
        List.forall2
            (fun sub arg ->
                match sub, arg with
                | CPBind v, CLocal v' -> v = v'
                | CPBool b, CBool b' -> b = b'
                | _ -> false)
            subs
            args
    | _ -> false

let private forcesArgument (op: PrimOp) (i: int) =
    match op with
    | PrimOp.Add | PrimOp.Sub | PrimOp.Mul | PrimOp.Div | PrimOp.Mod | PrimOp.Eq | PrimOp.Neq | PrimOp.Lt | PrimOp.Le | PrimOp.Gt | PrimOp.Ge -> true
    | PrimOp.Append -> i = 0
    | _ -> false

let private isForced (e: CExpr) =
    match e with
    | CForce _ -> true
    | _ -> false

type private GlobalInit =
    | ThunkInit of int
    | ClosureInit of int

let rec private collect (pick: CExpr -> string option) (e: CExpr) : string list =
    (pick e |> Option.toList) @ (children e |> List.collect (collect pick))

let private reachableGlobals (p: Program) =
    let roots = "main" :: (p.Wit.Exports |> List.map (fun e -> e.ForgName))
    let bodies = dict p.Globals
    let seen = HashSet<string>()

    let rec visit (n: string) =
        if bodies.ContainsKey n && seen.Add n then
            bodies[n]
            |> collect (function
                | CGlobal g -> Some g
                | _ -> None)
            |> List.iter visit

    roots |> List.iter visit
    p.Globals |> List.filter (fun (n, _) -> seen.Contains n)

let private jsImportsOf (globals: (string * CExpr) list) =
    globals
    |> List.collect (
        snd
        >> collect (function
            | CBuiltin n when n.StartsWith jsPrefix -> Some n
            | _ -> None)
    )
    |> List.distinct
    |> List.map parseJsImport

type private Compiler(name: string, jsImports: JsImport list, jsMode: bool, wit: Forg.Wit.Usage option, browser: bool) =
    let b = Builder()
    let host = wit |> Option.map (fun _ -> ComponentBuild.importHost b)

    let witImportFns =
        match wit with
        | None -> dict []
        | Some u ->
            u.Imports
            |> List.distinctBy (fun i -> i.Interface.FullName, i.Func.Name)
            |> List.map (fun i ->
                let ps, rs = Canon.loweredType i.Func
                (i.Interface.FullName, i.Func.Name), b.Import(i.Interface.FullName, i.Func.Name, ps, rs))
            |> dict

    let jsImportFns =
        jsImports
        |> List.mapi (fun i js ->
            let results = if js.Form = 'v' then [] else [ anyref ]
            js.Spec, b.Import("js", string i, List.replicate js.JsParams anyref, results))
        |> dict

    let shims = host |> Option.map (fun _ -> ComponentBuild.declareShims b)
    let domImports = if browser then Some(Dom.DomImports b) else None

    let rt =
        match shims with
        | Some fs -> Runtime(b, jsMode, fs)
        | None -> Runtime(b, jsMode, trackEval = browser)

    let dom = domImports |> Option.map (fun imports -> Dom.DomRuntime(b, rt, imports))

    let arityOf n =
        match builtinArity.TryFind n with
        | Some a -> Some a
        | None when browser -> Dom.arity.TryFind n
        | None -> None

    let implOf n =
        match dom with
        | Some d when Dom.arity.ContainsKey n -> d.Impl n
        | _ -> rt.Impl n
    let globals = Dictionary<string, int>()
    let directs = Dictionary<string, int * int>()
    let constants = Dictionary<string, int>()
    let constantInits = List<Instr list>()

    let constant (key: string) (t: ValType) (empty: Instr) (make: unit -> Instr list) =
        match constants.TryGetValue key with
        | true, g -> [ GlobalGet g ]
        | _ ->
            let init = make ()
            let g = b.Global(t, [ empty ])
            constants[key] <- g
            constantInits.Add(init @ [ GlobalSet g ])
            [ GlobalGet g ]

    let builtins = Dictionary<string, int>()
    let jsBuiltins = Dictionary<string, int * int>()
    let pending = Queue<unit -> unit>()
    let mutable exportResult = -1

    let defineJsImpl (js: JsImport) =
        let impl = b.DeclareWithType("js:" + string jsImportFns[js.Spec], (if js.Arity = 0 then T.ThunkCode else T.Impl))
        let arg i = [ LocalGet 0; I32Const i; ArrayGet T.Env ]
        let args = List.init js.JsParams arg |> List.concat
        let save = [ GlobalGet rt.CurrentStack; LocalSet 1 ]
        let restore = [ LocalGet 1; GlobalSet rt.CurrentStack ]
        let callJs = save @ args @ [ Call jsImportFns[js.Spec] ] @ restore

        let action () =
            let f = b.DeclareWithType("jsAction:" + string jsImportFns[js.Spec], T.Impl)
            b.Define(f, [ I32 ], callJs @ (if js.Form = 'v' then [ RefNull Any ] else []))
            [ I32Const K.JsCall; b.RefFunc f; I32Const 0; LocalGet 0; StructNew T.Partial; ArrayNewFixed(T.Env, 1) ]

        let body =
            match js.Form with
            | 'p' -> callJs
            | 'v' -> arg js.JsParams @ action () @ [ Call rt.DoEffect ]
            | _ -> arg (js.JsParams + 1) @ action () @ arg js.JsParams @ [ Call rt.WithResult ]

        b.Define(impl, [ I32 ], body)
        impl

    let defineWitImpl (imp: Forg.Wit.Imported) =
        let f = imp.Func
        let h = host.Value
        let n = f.Params.Length
        let arity = if imp.Pure then n elif f.Result.IsSome then n + 2 else n + 1
        let impl = b.DeclareWithType("wit:" + f.Name, (if arity = 0 then T.ThunkCode else T.Impl))
        let g = Canon.Gen(b, rt, h.Realloc, 1, imp.ForgName)
        let arg i = [ LocalGet 0; I32Const i; ArrayGet T.Env ]
        let mark = g.Local I32
        let args = List.init n (fun _ -> g.Local anyref)
        let loadArgs = args |> List.mapi (fun i a -> arg i @ [ LocalSet a ]) |> List.concat
        let flatCount = f.Params |> List.sumBy (snd >> Canon.flat >> List.length)

        let passArgs =
            if flatCount <= Canon.MaxFlatParams then
                List.zip f.Params args
                |> List.collect (fun ((_, t), a) ->
                    let code, ls = g.LowerFlat(t, a)
                    code @ (ls |> List.map LocalGet))
            else
                let record = Canon.paramsRecord f.Params
                let ptr = g.Local I32

                [ I32Const 0; I32Const 0; I32Const(Canon.alignment record); I32Const(Canon.size record); Call h.Realloc; LocalSet ptr ]
                @ (List.zip3 f.Params args (Canon.fieldOffsets (List.map snd f.Params))
                   |> List.collect (fun ((_, t), a, (o, _)) -> g.Store(t, a, ptr, o)))
                @ [ LocalGet ptr ]

        let result = g.Local anyref

        let callAndLift =
            match f.Result with
            | None -> [ Call witImportFns[(imp.Interface.FullName, f.Name)] ]
            | Some r when (Canon.flat r).Length > Canon.MaxFlatResults ->
                let ret = g.Local I32

                [ I32Const 0; I32Const 0; I32Const(Canon.alignment r); I32Const(Canon.size r); Call h.Realloc; LocalSet ret ]
                |> fun alloc -> (alloc, [ LocalGet ret; Call witImportFns[(imp.Interface.FullName, f.Name)] ] @ g.Load(r, ret, 0) @ [ LocalSet result ])
                |> fun (alloc, rest) -> alloc @ rest
            | Some r ->
                let x = g.Local((Canon.flat r).Head)
                [ Call witImportFns[(imp.Interface.FullName, f.Name)]; LocalSet x ] @ g.LiftFlat(r, Queue [ x ]) @ [ LocalSet result ]

        let callWit =
            loadArgs
            @ [ Call h.Mark; LocalSet mark ]
            @ passArgs
            @ callAndLift
            @ [ LocalGet mark; Call h.Release ]

        let action () =
            let fn = b.DeclareWithType("witAction:" + f.Name, T.Impl)
            let produce = if f.Result.IsSome then [ LocalGet result ] else [ RefNull Any ]
            pending.Enqueue(fun () -> b.Define(fn, g.Locals, callWit @ produce))
            [ I32Const K.Call; b.RefFunc fn; I32Const 0; LocalGet 0; StructNew T.Partial; ArrayNewFixed(T.Env, 1) ]

        match imp.Pure, f.Result with
        | true, _ -> pending.Enqueue(fun () -> b.Define(impl, g.Locals, callWit @ [ LocalGet result ]))
        | false, None -> b.Define(impl, [], arg (arity - 1) @ action () @ [ Call rt.DoEffect ])
        | false, Some _ -> b.Define(impl, [], arg (n + 1) @ action () @ arg n @ [ Call rt.WithResult ])

        impl, arity

    let builtinGlobal (n: string) =
        match builtins.TryGetValue n with
        | true, g -> g
        | _ when n.StartsWith "wit:" ->
            match wit with
            | None -> raise (NotOnWasm("WIT imports (`import wit`) need a component: build with `--component`.", Some "import"))
            | Some u ->
                let imp = u.Imports[int (n.Substring 4)]
                let g = b.Global(anyref, [ RefNull Any ])
                builtins[n] <- g
                jsBuiltins[n] <- defineWitImpl imp
                g
        | _ when n.StartsWith jsPrefix ->
            if not jsMode then
                raise (NotOnWasm("JavaScript imports (`import js`) need a JavaScript host: build with `--host node`.", Some "import"))

            let js = jsImports |> List.find (fun j -> j.Spec = n)
            let g = b.Global(anyref, [ RefNull Any ])
            builtins[n] <- g
            jsBuiltins[n] <- (defineJsImpl js, js.Arity)
            g
        | _ ->
            if n.StartsWith "interop:" then
                raise (NotOnWasm("Imported .NET members (`import dotnet`) are not available on wasm.", Some "import"))

            if (arityOf n).IsNone then
                raise (NotOnWasm(sprintf "`%s` is not available on wasm yet." n, Some n))

            let g = b.Global(anyref, [ RefNull Any ])
            builtins[n] <- g
            g

    let loadVar (f: Fn) (v: VarId) =
        match f.Vars[v] with
        | Arg -> [ LocalGet 1 ]
        | EnvSlot i -> [ LocalGet 0; I32Const i; ArrayGet T.Env ]
        | Local l -> [ LocalGet l ]

    let envOf (f: Fn) (vars: VarId list) =
        match vars with
        | [] -> [ RefNull(Idx T.Env) ]
        | _ -> (vars |> List.collect (loadVar f)) @ [ ArrayNewFixed(T.Env, vars.Length) ]

    let envVars (vars: VarId list) =
        let d = Dictionary<VarId, Location>()
        vars |> List.iteri (fun i v -> d[v] <- EnvSlot i)
        d

    member this.Expr(f: Fn, e: CExpr) : Instr list =
        match e with
        | CLocal v -> loadVar f v
        | CGlobal n -> [ GlobalGet globals[n] ]
        | CBuiltin n -> [ GlobalGet(builtinGlobal n) ]
        | CInt i when i >= BigInteger(Int64.MinValue) && i <= BigInteger(Int64.MaxValue) ->
            constant (sprintf "I %O" i) anyref (RefNull Any) (fun () -> [ I64Const(int64 i); StructNew T.Int ])
        | CInt i ->
            let magnitude = BigInteger.Abs i
            let bytes = magnitude.ToByteArray(isUnsigned = true, isBigEndian = false)
            let padded = Array.append bytes (Array.zeroCreate ((4 - bytes.Length % 4) % 4))
            let limbs = [ for k in 0 .. padded.Length / 4 - 1 -> System.BitConverter.ToInt32(padded, k * 4) ]

            [ I32Const(if i.Sign < 0 then 1 else 0) ]
            @ (limbs |> List.map I32Const)
            @ [ ArrayNewFixed(T.Limbs, limbs.Length); StructNew T.Big ]
        | CFloat x -> [ F64Const x; StructNew T.Float ]
        | CString s -> b.Str s
        | CBool v -> [ I32Const(if v then 1 else 0); RefI31 ]
        | CApp(fn, a) ->
            match this.Application(f, e, false) with
            | Some code -> code
            | None -> this.Expr(f, fn) @ this.Lazy(f, a) @ [ Call rt.Apply ]
        | CLam(v, body) ->
            let free = freeVars e
            let index = this.Lambda(free, v, body)
            [ b.RefFunc index ] @ envOf f free @ [ StructNew T.Closure ]
        | CLet(binds, body) ->
            let eager, deferred = binds |> List.partition (snd >> isForced)

            let locals =
                deferred
                |> List.map (fun (v, x) ->
                    let free = freeVars x
                    let index = this.ThunkFn(free, x)
                    let l = f.NewLocal(refNull T.Thunk)
                    f.Vars[v] <- Local l
                    l, index, free)

            let create =
                locals
                |> List.collect (fun (l, index, _) ->
                    [ I32Const 0; b.RefFunc index; RefNull(Idx T.Env); RefNull Any; StructNew T.Thunk; LocalSet l ])

            let fill =
                locals
                |> List.collect (fun (l, _, free) -> if free.IsEmpty then [] else [ LocalGet l ] @ envOf f free @ [ StructSet(T.Thunk, 2) ])

            let strict =
                eager
                |> List.collect (fun (v, x) ->
                    let code = this.Expr(f, x)
                    let l = f.NewLocal anyref
                    f.Vars[v] <- Local l
                    code @ [ LocalSet l ])

            create @ fill @ strict @ this.Expr(f, body)
        | CCon(tag, n, fieldNames, args) ->
            let names =
                match fieldNames with
                | None -> [ RefNull(Idx T.Env) ]
                | Some ns -> b.Names ns

            match args with
            | [] ->
                constant (sprintf "C %d %s %b" tag n fieldNames.IsSome) anyref (RefNull Any) (fun () ->
                    [ I32Const tag ] @ b.Name n @ [ GlobalGet rt.EmptyEnv ] @ names @ [ StructNew T.Data ])
            | _ ->
                let fields = (args |> List.collect (fun a -> this.Lazy(f, a))) @ [ ArrayNewFixed(T.Env, args.Length) ]
                [ I32Const tag ] @ b.Name n @ fields @ names @ [ StructNew T.Data ]
        | CPrim(op, args) ->
            (args |> List.mapi (fun i a -> if forcesArgument op i then this.Strict(f, a) else this.Lazy(f, a)) |> List.concat)
            @ [ Call(rt.Prim(sprintf "%A" op)) ]
        | CIf(c, t, e) ->
            this.Condition(f, c) @ [ If(Result anyref, this.Expr(f, t), this.Expr(f, e)) ]
        | CMatch(s, arms) ->
            let value = f.NewLocal anyref

            let armCode =
                arms
                |> List.map (fun (pat, body) ->
                    let test = this.Test(f, value, pat)
                    let code = if rebuildsScrutinee pat body then [ LocalGet value ] else this.Expr(f, body)
                    Block(NoResult, test @ code @ [ Br 1 ]))

            this.Expr(f, s)
            @ [ Call rt.Force
                LocalSet value
                Block(
                    Result anyref,
                    armCode @ b.Str "Internal error: no branch of a match applied." @ [ Call rt.Panic; Unreachable ]
                ) ]
        | CField(r, i) -> this.Expr(f, r) @ [ I32Const i; Call rt.Field ]
        | CForce x -> this.Expr(f, x) @ [ Call rt.Force ]
        | CUpdate(r, fields) ->
            this.Expr(f, r)
            @ (fields |> List.collect (fun (i, v) -> [ I32Const i ] @ this.Lazy(f, v) @ [ Call rt.Update ]))
        | CConcat parts ->
            (parts
             |> List.collect (function
                 | Choice1Of2 s -> b.Str s
                 | Choice2Of2 x -> this.Expr(f, x) @ [ Call rt.ShowInterp ]))
            @ [ ArrayNewFixed(T.Env, parts.Length); Call rt.ConcatParts ]

    member this.Strict(f: Fn, e: CExpr) : Instr list =
        match e with
        | CInt _
        | CFloat _
        | CString _
        | CBool _ -> this.Expr(f, e)
        | _ -> this.Expr(f, e) @ [ Call rt.Force ]

    member this.Condition(f: Fn, e: CExpr) : Instr list =
        let comparison op =
            match op with
            | PrimOp.Eq -> Some [ Call rt.Equal ]
            | PrimOp.Neq -> Some [ Call rt.Equal; I32Eqz ]
            | PrimOp.Lt -> Some [ Call rt.Compare; I32Const 0; I32LtS ]
            | PrimOp.Le -> Some [ Call rt.Compare; I32Const 0; I32LeS ]
            | PrimOp.Gt -> Some [ Call rt.Compare; I32Const 0; I32GtS ]
            | PrimOp.Ge -> Some [ Call rt.Compare; I32Const 0; I32GeS ]
            | _ -> None

        match e with
        | CBool v -> [ I32Const(if v then 1 else 0) ]
        | CPrim(op, [ x; y ]) when (comparison op).IsSome -> this.Strict(f, x) @ this.Strict(f, y) @ (comparison op).Value
        | CIf(c, t, e) -> this.Condition(f, c) @ [ If(Result I32, this.Condition(f, t), this.Condition(f, e)) ]
        | _ -> this.Expr(f, e) @ [ Call rt.IsTrue ]

    member this.TailApply(f: Fn, a: CExpr) : Instr list =
        let closure = f.NewLocal(refNull T.Closure)

        [ Call rt.Force; RefCast(Idx T.Closure); LocalTee closure; StructGet(T.Closure, 1) ]
        @ this.Lazy(f, a)
        @ [ LocalGet closure; StructGet(T.Closure, 0); ReturnCallRef T.Code ]

    member this.Application(f: Fn, e: CExpr, tail: bool) : Instr list option =
        match spine e [] with
        | (CLam _ as fn), args ->
            let ps, body = lambdas fn
            let n = min ps.Length args.Length
            let bound, unbound = List.splitAt n ps
            let given, extra = List.splitAt n args

            let binds =
                List.zip bound given
                |> List.collect (fun (p, a) ->
                    let code = this.Lazy(f, a)
                    let l = f.NewLocal anyref
                    f.Vars[p] <- Local l
                    code @ [ LocalSet l ])

            let rest = List.foldBack (fun p b -> CLam(p, b)) unbound body
            let applied = List.fold (fun acc a -> CApp(acc, a)) rest extra
            Some(binds @ (if tail then this.Tail(f, applied) else this.Expr(f, applied)))
        | CGlobal n, args when directs.ContainsKey n && args.Length >= snd directs[n] ->
            let index, arity = directs[n]
            Some(this.CallWith(f, tail, arity, index, id, args))
        | CBuiltin n, args when not (n.StartsWith "interop:") && builtinArity.ContainsKey n && builtinArity[n] > 0 && args.Length >= builtinArity[n] ->
            builtinGlobal n |> ignore
            let arity = builtinArity[n]
            Some(this.CallWith(f, tail, arity, rt.Impl n, (fun code -> code @ [ ArrayNewFixed(T.Env, arity) ]), args))
        | _ -> None

    member this.CallWith(f: Fn, tail: bool, arity: int, target: int, pack: Instr list -> Instr list, args: CExpr list) : Instr list =
        let now, rest = List.splitAt arity args
        let given = pack (now |> List.collect (fun a -> this.Lazy(f, a)))
        let apply a = this.Lazy(f, a) @ [ Call rt.Apply ]

        match tail, rest with
        | true, [] -> given @ [ ReturnCall target ]
        | true, _ ->
            let middle = rest |> List.take (rest.Length - 1) |> List.collect apply
            given @ [ Call target ] @ middle @ this.TailApply(f, List.last rest)
        | false, _ -> given @ [ Call target ] @ (rest |> List.collect apply)

    member this.Tail(f: Fn, e: CExpr) : Instr list =
        match e with
        | CApp(fn, a) ->
            match this.Application(f, e, true) with
            | Some code -> code
            | None -> this.Expr(f, fn) @ this.TailApply(f, a)
        | CIf(c, t, e) -> this.Condition(f, c) @ [ If(Result anyref, this.Tail(f, t), this.Tail(f, e)) ]
        | CLet(binds, body) ->
            match this.Expr(f, CLet(binds, CBool false)) |> List.rev with
            | _ :: _ :: bindsRev -> (List.rev bindsRev) @ this.Tail(f, body)
            | _ -> this.Expr(f, e)
        | CMatch(s, arms) ->
            let value = f.NewLocal anyref

            let armCode =
                arms
                |> List.map (fun (pat, body) ->
                    let test = this.Test(f, value, pat)
                    let code = if rebuildsScrutinee pat body then [ LocalGet value ] else this.Tail(f, body)
                    Block(NoResult, test @ code @ [ Br 1 ]))

            this.Expr(f, s)
            @ [ Call rt.Force
                LocalSet value
                Block(Result anyref, armCode @ b.Str "Internal error: no branch of a match applied." @ [ Call rt.Panic; Unreachable ]) ]
        | _ -> this.Expr(f, e)

    member this.Lazy(f: Fn, e: CExpr) : Instr list =
        match e with
        | CLocal _
        | CGlobal _
        | CBuiltin _
        | CInt _
        | CFloat _
        | CString _
        | CBool _
        | CLam _ -> this.Expr(f, e)
        | CCon _ -> this.Expr(f, e)
        | CForce _ -> this.Expr(f, e)
        | CField((CLocal _ | CGlobal _) as r, i) ->
            let record = this.Expr(f, r)
            let later = this.Delayed(f, e)
            let t = f.NewLocal anyref

            record
            @ [ LocalSet t
                LocalGet t
                RefTest(Idx T.Thunk)
                If(
                    NoResult,
                    [ LocalGet t; RefCast(Idx T.Thunk); StructGet(T.Thunk, 0); I32Const 2; I32Eq
                      If(NoResult, [ LocalGet t; RefCast(Idx T.Thunk); StructGet(T.Thunk, 3); LocalSet t ], []) ],
                    []
                )
                LocalGet t
                RefTest(Idx T.Data)
                If(Result anyref, [ LocalGet t; RefCast(Idx T.Data); StructGet(T.Data, 2); I32Const i; ArrayGet T.Env ], later) ]
        | _ -> this.Delayed(f, e)

    member this.Delayed(f: Fn, e: CExpr) : Instr list =
        let free = freeVars e
        let index = this.ThunkFn(free, e)
        [ b.RefFunc index ] @ envOf f free @ [ Call rt.MkThunk ]

    member this.Test(f: Fn, value: int, pat: CPat) : Instr list =
        match pat with
        | CPAny -> []
        | CPBind v ->
            let l = f.NewLocal anyref
            f.Vars[v] <- Local l
            [ LocalGet value; LocalSet l ]
        | CPBool v -> [ LocalGet value; RefCast I31; I31GetU ] @ (if v then [ I32Eqz ] else []) @ [ BrIf 0 ]
        | CPInt i -> [ LocalGet value ] @ this.Expr(f, CInt i) @ [ Call rt.Equal; I32Eqz; BrIf 0 ]
        | CPString s -> [ LocalGet value ] @ b.Str s @ [ Call rt.Equal; I32Eqz; BrIf 0 ]
        | CPCon(tag, _, args) ->
            let fields = [ LocalGet value; RefCast(Idx T.Data); StructGet(T.Data, 2) ]

            [ LocalGet value; RefCast(Idx T.Data); StructGet(T.Data, 0); I32Const tag; I32Ne; BrIf 0 ]
            @ (args
               |> List.indexed
               |> List.collect (fun (i, sub) ->
                   match sub with
                   | CPAny -> []
                   | CPBind v ->
                       let l = f.NewLocal anyref
                       f.Vars[v] <- Local l
                       fields @ [ I32Const i; ArrayGet T.Env; LocalSet l ]
                   | _ ->
                       let l = f.NewLocal anyref
                       fields @ [ I32Const i; ArrayGet T.Env; Call rt.Force; LocalSet l ] @ this.Test(f, l, sub)))

    member this.Lambda(free: VarId list, param: VarId, body: CExpr) : int =
        let index = b.DeclareWithType("lambda", T.Code)

        pending.Enqueue(fun () ->
            let vars = envVars free
            vars[param] <- Arg
            let f = { Vars = vars; Locals = List(); Params = 2 }
            let code = this.Tail(f, body)
            b.Define(index, List.ofSeq f.Locals, code))

        index

    member this.Direct(index: int, ps: VarId list, body: CExpr) =
        pending.Enqueue(fun () ->
            let vars = Dictionary<VarId, Location>()
            ps |> List.iteri (fun i v -> vars[v] <- Local i)
            let f = { Vars = vars; Locals = List(); Params = ps.Length }
            let code = this.Tail(f, body)
            b.Define(index, List.ofSeq f.Locals, code))

    member this.Curried(owner: string, direct: int, arity: int) : int =
        let steps = List.init arity (fun _ -> b.DeclareWithType(owner + "$curried", T.Code))
        let envSlot j = [ LocalGet 0; I32Const j; ArrayGet T.Env ]

        steps
        |> List.iteri (fun k index ->
            let i = k + 1

            let body =
                if i = arity then
                    (List.init (arity - 1) envSlot |> List.concat) @ [ LocalGet 1; ReturnCall direct ]
                else
                    [ b.RefFunc steps[k + 1] ] @ (List.init (i - 1) envSlot |> List.concat) @ [ LocalGet 1; ArrayNewFixed(T.Env, i); StructNew T.Closure ]

            b.Define(index, [], body))

        steps.Head

    member this.ThunkFn(free: VarId list, body: CExpr) : int =
        let index = b.DeclareWithType("thunk", T.ThunkCode)

        pending.Enqueue(fun () ->
            let f = { Vars = envVars free; Locals = List(); Params = 1 }
            let code = this.Expr(f, body)
            b.Define(index, List.ofSeq f.Locals, code))

        index

    member this.Compile(p: Program) : byte[] =
        let p = { p with Globals = reachableGlobals p }

        for n, _ in p.Globals do
            globals[n] <- b.Global(anyref, [ RefNull Any ])

        for n, e in p.Globals do
            match lambdas e with
            | [], _ -> ()
            | ps, _ -> directs[n] <- (b.Declare(n + "$direct", List.map (fun _ -> anyref) ps, [ anyref ]), ps.Length)

        let bodies =
            p.Globals
            |> List.map (fun (n, e) ->
                match directs.TryGetValue n with
                | true, (index, arity) ->
                    let ps, body = lambdas e
                    this.Direct(index, ps, body)
                    n, ClosureInit(this.Curried(n, index, arity))
                | _ -> n, ThunkInit(this.ThunkFn([], e)))
        let start = b.Declare("_start", [], [])
        let init = if wit.IsSome then b.Declare("init", [], []) else -1
        let hasMain = globals.ContainsKey "main"

        let exportFns =
            match wit with
            | Some u -> u.Exports |> List.map (fun e -> e, this.ExportFn(e, init))
            | None -> []

        let run = if wit.IsSome && hasMain then Some(b.Declare("run", [], [ I32 ])) else None

        while pending.Count > 0 do
            pending.Dequeue () ()

        rt.Define()
        dom |> Option.iter (fun d -> d.Define())

        let builtinInit =
            builtins
            |> Seq.collect (fun (KeyValue(n, g)) ->
                let impl, arity =
                    match jsBuiltins.TryGetValue n with
                    | true, ia -> ia
                    | _ -> implOf n, (arityOf n).Value

                if arity = 0 then
                    [ I32Const 0; b.RefFunc impl; RefNull(Idx T.Env); RefNull Any; StructNew T.Thunk; GlobalSet g ]
                else
                    [ b.RefFunc rt.BuiltinStep
                      b.RefFunc impl
                      I32Const arity
                      I32Const 0
                      ArrayNewDefault T.Env
                      StructNew T.Partial
                      ArrayNewFixed(T.Env, 1)
                      StructNew T.Closure
                      GlobalSet g ])
            |> List.ofSeq

        let globalInit =
            bodies
            |> List.collect (fun (n, init) ->
                match init with
                | ThunkInit index -> [ I32Const 0; b.RefFunc index; RefNull(Idx T.Env); RefNull Any; StructNew T.Thunk; GlobalSet globals[n] ]
                | ClosureInit index -> [ b.RefFunc index; RefNull(Idx T.Env); StructNew T.Closure; GlobalSet globals[n] ])

        let initAll = rt.Init @ builtinInit @ List.concat constantInits @ globalInit

        let runMain =
            if hasMain then [ GlobalGet globals["main"]; Call rt.FreshWorld; Call rt.Apply; Call rt.RunWorld ] else []

        let domExports = dom |> Option.map (fun d -> d.Exports) |> Option.defaultValue []

        match wit with
        | None ->
            b.Define(start, [], initAll @ runMain)
            encode (b.Build(("_start", start) :: rt.Exports @ domExports, MemoryPages))
        | Some _ ->
            let initialized = b.Global(I32, [ I32Const 0 ])
            b.Define(init, [], [ GlobalGet initialized; If(NoResult, [ Return ], []); I32Const 1; GlobalSet initialized ] @ initAll)
            b.Define(start, [], [ Call init ] @ runMain)
            run |> Option.iter (fun r -> b.Define(r, [], [ Call start; I32Const 0 ]))

            ComponentBuild.defineShims b host.Value shims.Value

            let exports =
                (exportFns |> List.map (fun (e, f) -> "export:" + e.ForgName, f))
                @ (run |> Option.map (fun r -> "run", r) |> Option.toList)

            encode (b.Build(exports, MemoryPages, true))

    member _.ExportResult =
        if exportResult < 0 then exportResult <- b.Global(anyref, [ RefNull Any ])
        exportResult

    member this.Continuation(result: int) : Instr list =
        let identity = b.DeclareWithType("export:done", T.Code)
        b.Define(identity, [], [ LocalGet 1 ])
        let store = b.DeclareWithType("export:result", T.Code)
        b.Define(store, [], [ LocalGet 1; GlobalSet result; b.RefFunc identity; RefNull(Idx T.Env); StructNew T.Closure ])
        [ b.RefFunc store; RefNull(Idx T.Env); StructNew T.Closure ]

    member this.ExportFn(e: Forg.Wit.Exported, init: int) : int =
        let f = e.Func
        let h = host.Value
        let ps, rs = Canon.liftedType f
        let index = b.Declare("export:" + e.ForgName, ps, rs)
        let g = Canon.Gen(b, rt, h.Realloc, ps.Length, e.ForgName)
        let args = f.Params |> List.map (fun _ -> g.Local anyref)
        let flatCount = f.Params |> List.sumBy (snd >> Canon.flat >> List.length)

        let liftArgs =
            if flatCount <= Canon.MaxFlatParams then
                let q = Queue(List.init ps.Length id)
                List.zip f.Params args |> List.collect (fun ((_, t), a) -> g.LiftFlat(t, q) @ [ LocalSet a ])
            else
                List.zip3 f.Params args (Canon.fieldOffsets (List.map snd f.Params))
                |> List.collect (fun ((_, t), a, (o, _)) -> g.Load(t, 0, o) @ [ LocalSet a ])

        let call = [ GlobalGet globals[e.ForgName] ] @ (args |> List.collect (fun a -> [ LocalGet a; Call rt.Apply ]))
        let result = g.Local anyref

        let runEffect = [ Call rt.FreshWorld; Call rt.Apply; Call rt.RunWorld ]

        let call =
            match e.Effect, f.Result with
            | true, Some _ ->
                let result = this.ExportResult
                call @ this.Continuation result @ [ Call rt.Apply ] @ runEffect @ [ GlobalGet result ]
            | _ -> call

        let finish =
            match e.Effect, f.Result with
            | true, None -> call @ runEffect
            | false, None -> call @ [ Drop ]
            | _, Some r when (Canon.flat r).Length > Canon.MaxFlatResults ->
                let ptr = g.Local I32

                call
                @ [ Call rt.Force; LocalSet result
                    I32Const 0; I32Const 0; I32Const(Canon.alignment r); I32Const(Canon.size r); Call h.Realloc; LocalSet ptr ]
                @ g.Store(r, result, ptr, 0)
                @ [ LocalGet ptr ]
            | _, Some r ->
                let code, ls = g.LowerFlat(r, result)
                call @ [ Call rt.Force; LocalSet result ] @ code @ (ls |> List.map LocalGet)

        let body =
            [ Call init ] @ liftArgs @ [ I32Const ComponentBuild.HeapBase; Call h.Release ] @ finish

        pending.Enqueue(fun () -> b.Define(index, g.Locals, body))
        index

let private asyncHost =
    """const input = { chunks: [], eof: false, started: false };
const wakers = new Set();
const wakeAll = () => { const ws = [...wakers]; wakers.clear(); for (const w of ws) w(); };
const inputReady = () => input.chunks.length > 0 || input.eof;
const startInput = () => {
  if (input.started) return;
  input.started = true;
  process.stdin.on('data', c => { input.chunks.push(c); wakeAll(); });
  process.stdin.on('end', () => { input.eof = true; wakeAll(); });
  process.stdin.on('error', () => { input.eof = true; wakeAll(); });
};

const asyncHost = (p1, memory) => {
  const fdRead = p1.fd_read;
  const readStdin = (iovs, iovsLen, nread) => {
    startInput();
    const view = new DataView(memory().buffer);
    let n = 0;
    for (let i = 0; i < iovsLen && input.chunks.length > 0; i++) {
      const ptr = view.getUint32(iovs + 8 * i, true), len = view.getUint32(iovs + 8 * i + 4, true);
      let off = 0;
      while (off < len && input.chunks.length > 0) {
        const c = input.chunks[0], k = Math.min(len - off, c.length);
        new Uint8Array(memory().buffer, ptr + off, k).set(c.subarray(0, k));
        off += k;
        n += k;
        if (k === c.length) input.chunks.shift(); else input.chunks[0] = c.subarray(k);
      }
    }
    if (n === 0 && !input.eof) return 6;
    view.setUint32(nread, n, true);
    return 0;
  };
  const poll = async (subs, events, count, neventsPtr) => {
    let view = new DataView(memory().buffer);
    const start = process.hrtime.bigint();
    const parsed = [];
    for (let i = 0; i < count; i++) {
      const at = subs + 48 * i;
      const userdata = view.getBigUint64(at, true), tag = view.getUint8(at + 8);
      if (tag === 0) {
        const timeout = view.getBigUint64(at + 24, true), abs = (view.getUint16(at + 40, true) & 1) !== 0;
        parsed.push({ userdata, tag, deadline: abs ? timeout : start + timeout });
      } else {
        const fd = view.getUint32(at + 16, true);
        if (fd === 0) startInput();
        parsed.push({ userdata, tag, fd });
      }
    }
    const ready = s => s.tag === 0 ? process.hrtime.bigint() >= s.deadline : s.fd !== 0 || inputReady();
    if (!parsed.some(ready)) {
      await new Promise(resolve => {
        let timer;
        const done = () => { clearTimeout(timer); wakers.delete(done); resolve(); };
        const clocks = parsed.filter(s => s.tag === 0).map(s => s.deadline);
        if (clocks.length > 0) {
          const ms = Number(clocks.reduce((a, b) => a < b ? a : b) - process.hrtime.bigint()) / 1e6;
          timer = setTimeout(done, Math.max(0, Math.ceil(ms)));
        }
        wakers.add(done);
      });
    }
    view = new DataView(memory().buffer);
    let n = 0;
    for (const s of parsed) {
      if (!ready(s)) continue;
      const at = events + 32 * n++;
      for (let j = 0; j < 32; j += 4) view.setUint32(at + j, 0, true);
      view.setBigUint64(at, s.userdata, true);
      view.setUint8(at + 10, s.tag);
      if (s.tag !== 0) view.setBigUint64(at + 16, BigInt(input.chunks.reduce((a, c) => a + c.length, 0)), true);
    }
    view.setUint32(neventsPtr, n, true);
    return 0;
  };
  return {
    ...p1,
    fd_read: (fd, iovs, iovsLen, nread) => fd === 0 ? readStdin(iovs, iovsLen, nread) : fdRead(fd, iovs, iovsLen, nread),
    poll_oneoff: new WebAssembly.Suspending(poll)
  };
};
"""

let private nodeRunnerTemplate =
    """import { readFile } from 'node:fs/promises';
import { WASI } from 'node:wasi';
import process from 'node:process';

const wasi = new WASI({ version: 'preview1', args: process.argv.slice(1), env: process.env, preopens: { '.': '.' }, returnOnExit: false });
let memory;
__ASYNC_HOST__
const module = await WebAssembly.compile(await readFile(new URL('./__WASM__', import.meta.url)));
const instance = await WebAssembly.instantiate(module, { wasi_snapshot_preview1: asyncHost(wasi.getImportObject().wasi_snapshot_preview1, () => memory) });
memory = instance.exports.memory;
wasi.finalizeBindings(instance);
await WebAssembly.promising(instance.exports._start)();
process.exit(0);
"""

let private nodeRunner (wasmFile: string) =
    nodeRunnerTemplate.Replace("__ASYNC_HOST__", asyncHost).Replace("__WASM__", wasmFile)

let private jsRunnerTemplate =
    """import { readFile } from 'node:fs/promises';
import { WASI } from 'node:wasi';
import process from 'node:process';

const specs = [__SPECS__];
const scratch = __SCRATCH__;
const modules = {};
for (const s of specs) {
  if (!(s.module in modules)) modules[s.module] = s.module === 'globalThis' ? globalThis : await import(s.module);
}

const wasi = new WASI({ version: 'preview1', args: process.argv.slice(1), env: process.env, preopens: { '.': '.' }, returnOnExit: false });
const decoder = new TextDecoder();
const encoder = new TextEncoder();
let ex;

class ForgPanic extends Error {}
const message = e => (e instanceof Error ? e.message : String(e));
const report = e => process.stderr.write(`forg: ${message(e)}\n`);

const fromScratch = n => decoder.decode(new Uint8Array(ex.memory.buffer, scratch, n));
const fromForgString = v => fromScratch(ex.forg_str_out(v));
const toForgString = text => {
  const bytes = encoder.encode(text);
  ex.forg_scratch(bytes.length);
  new Uint8Array(ex.memory.buffer, scratch, bytes.length).set(bytes);
  return ex.forg_str_in(bytes.length);
};

const runBranch = (branch, finish) => {
  const p = branch().then(finish);
  p.catch(report);
  return p;
};

const toJs = (d, v) => {
  if (d === 's') return fromForgString(v);
  if (d === 'i') return Number(ex.forg_int(v));
  if (d === 'f') return ex.forg_float(v);
  if (d === 'b') return ex.forg_bool(v) !== 0;
  if (d === 'o') return ex.forg_force(v);
  switch (d[0]) {
    case 'l': {
      const xs = [];
      for (let c = v; ex.forg_tag(c) === 1; c = ex.forg_field(c, 1)) xs.push(toJs(d[1], ex.forg_field(c, 0)));
      return xs;
    }
    case 'm': return ex.forg_tag(v) === 0 ? toJs(d[1], ex.forg_field(v, 0)) : undefined;
    case 'c': return (...args) => {
      const f = d[1].reduce((g, p, i) => ex.forg_apply(g, toForg(p, args[i])), v);
      return runBranch(() => runEffect(f), () => undefined);
    };
    case 'e': return (...args) => {
      const f = d[1].reduce((g, p, i) => ex.forg_apply(g, toForg(p, args[i])), v);
      return runBranch(() => runEff(f), r => {
        if (r === null) throw new Error('The callback finished without calling its continuation.');
        return toJs(d[2], r);
      });
    };
  }
  throw new Error(`forg cannot convert ${JSON.stringify(d)} to JavaScript`);
};

const toForg = (d, x) => {
  if (d === 's') return toForgString(typeof x === 'string' ? x : String(x));
  if (d === 'i') return ex.forg_mk_int(BigInt(Math.trunc(Number(x))));
  if (d === 'f') return ex.forg_mk_float(Number(x));
  if (d === 'b') return ex.forg_mk_bool(x ? 1 : 0);
  if (d === 'o') return x;
  switch (d[0]) {
    case 'l': return Array.from(x).reduceRight((acc, e) => ex.forg_cons(toForg(d[1], e), acc), ex.forg_nil());
    case 'm': return x === undefined || x === null ? ex.forg_nothing() : ex.forg_just(toForg(d[1], x));
  }
  throw new Error(`forg cannot convert ${JSON.stringify(d)} from JavaScript`);
};

const holder = (s, forSet) => {
  const ns = modules[s.module];
  if (!forSet && s.name in ns) return ns;
  return ns.default ?? ns;
};

const invoke = (s, raw) => {
  const args = raw.map((v, i) => toJs(s.params[i], v));
  if (s.access === 'new') return new (holder({ ...s, name: s.owner }, false)[s.owner])(...args);
  const target = s.onModule ? holder(s, s.access === 'set') : args.shift();
  if (s.access === 'get') return target[s.name];
  if (s.access === 'set') { target[s.name] = args[0]; return undefined; }
  return target[s.name](...args);
};

const isPromise = r => r !== null && (typeof r === 'object' || typeof r === 'function') && typeof r.then === 'function';
const fail = e => ex.forg_err(toForgString(message(e)));

const wrap = s => {
  if (s.form === 'p') {
    if (!s.wrap) return (...raw) => toForg(s.result, invoke(s, raw));
    return (...raw) => {
      try { return ex.forg_ok(toForg(s.result, invoke(s, raw))); } catch (e) { return fail(e); }
    };
  }
  if (s.form === 'v') {
    return new WebAssembly.Suspending((...raw) => {
      const r = invoke(s, raw);
      if (isPromise(r)) return r.then(() => undefined);
    });
  }
  return new WebAssembly.Suspending((...raw) => {
    let r;
    try { r = invoke(s, raw); } catch (e) { return fail(e); }
    if (isPromise(r)) return r.then(v => ex.forg_ok(toForg(s.result, v)), fail);
    return ex.forg_ok(toForg(s.result, r));
  });
};

__ASYNC_HOST__
const awaited = new Map();
const imports = {
  wasi_snapshot_preview1: asyncHost(wasi.wasiImport, () => ex.memory),
  forg: {
    panic: n => { throw new ForgPanic(fromScratch(n)); },
    yield: new WebAssembly.Suspending(() => new Promise(resolve => setImmediate(resolve))),
    spawn: node => queueMicrotask(() => runNode(node).catch(e => ex.forg_fail(node, toForgString(message(e)))).finally(wakeAll)),
    wake: () => wakeAll(),
    await_node: new WebAssembly.Suspending(node => new Promise(resolve => awaited.set(node, resolve))),
    notify: node => { const resolve = awaited.get(node); awaited.delete(node); resolve?.(); }
  },
  js: Object.fromEntries(specs.map((s, i) => [String(i), wrap(s)]))
};

const module = await WebAssembly.compile(await readFile(new URL('./__WASM__', import.meta.url)));
const instance = await WebAssembly.instantiate(module, imports);
ex = instance.exports;
wasi.initialize({ exports: { memory: ex.memory } });
const runEffect = WebAssembly.promising(ex.forg_run);
const runEff = WebAssembly.promising(ex.forg_run_eff);
const runNode = WebAssembly.promising(ex.forg_run_node);

try {
  await WebAssembly.promising(ex._start)();
} catch (e) {
  report(e);
  process.exit(1);
}
"""

let private jsRunner (wasmFile: string) (jsImports: JsImport list) =
    let specs =
        jsImports
        |> List.map (fun js -> js.Json.Insert(1, sprintf "\"form\":\"%c\"," js.Form))
        |> String.concat ",\n  "

    jsRunnerTemplate
        .Replace("__SPECS__", (if jsImports.IsEmpty then "" else "\n  " + specs + "\n"))
        .Replace("__SCRATCH__", string (MemoryPages * 65536))
        .Replace("__WASM__", wasmFile)
        .Replace("__ASYNC_HOST__", asyncHost)

let compileFor (host: string option) (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let jsMode = host = Some "node"
    let jsImports = jsImportsOf (reachableGlobals p)
    let bytes = Compiler(p.Name, jsImports, jsMode, None, false).Compile p
    let wasm = Path.Combine(outDir, p.Name + ".wasm")
    File.WriteAllBytes(wasm, bytes)
    let runner = if jsMode then jsRunner (p.Name + ".wasm") jsImports else nodeRunner (p.Name + ".wasm")
    File.WriteAllText(Path.Combine(outDir, p.Name + ".mjs"), runner)
    wasm

let compile (p: Program) (outDir: string) : string = compileFor None p outDir

let compileComponent (p: Program) (outDir: string) (providers: string list) : Result<string, string> =
    Directory.CreateDirectory(outDir) |> ignore
    let core = Compiler(p.Name, [], false, Some p.Wit, false).Compile p
    let hasRun = p.Globals |> List.exists (fun (n, _) -> n = "main")

    let exports =
        p.Wit.Exports |> List.map (fun e -> ({ Func = e.Func; CoreName = "export:" + e.ForgName }: ComponentBuild.CoreExport))

    let assembled = ComponentBuild.assemble core p.Wit.Imports p.Wit.ExportInterface exports hasRun
    let wasm = Path.Combine(outDir, p.Name + ".wasm")

    if not p.Wit.Exports.IsEmpty then
        File.WriteAllText(Path.Combine(outDir, p.Name + ".wit"), Forg.Wit.printExports p.Wit.ExportInterface (p.Wit.Exports |> List.map (fun e -> e.Func)))

    let imported = p.Wit.Imports |> List.map (fun i -> i.Interface.FullName) |> List.distinct

    if providers.IsEmpty then
        File.WriteAllBytes(wasm, assembled)
        Ok wasm
    else
        match ComponentBuild.compose (providers |> List.map File.ReadAllBytes) assembled imported with
        | Ok bytes ->
            File.WriteAllBytes(wasm, bytes)
            Ok wasm
        | Error missing -> Error(sprintf "None of the components given with `--with` exports the WIT interface \"%s\" that this program imports." missing)

let private browserGlue (wasmFile: string) =
    $"""
const decoder = new TextDecoder();
const encoder = new TextEncoder();
let exports;
const PENDING = {{ pending: true }};
class Exit extends Error {{ constructor(code) {{ super(`exit ${{code}}`); this.code = code; }} }}

const bytes = (p, n) => new Uint8Array(exports.memory.buffer, p, n);
const str = (p, n) => decoder.decode(bytes(p, n));

const lines = {{ 1: '', 2: '' }};
function fdWrite(fd, iovs, count, written) {{
  const view = new DataView(exports.memory.buffer);
  let total = 0;
  for (let i = 0; i < count; i++) {{
    const p = view.getUint32(iovs + 8 * i, true), n = view.getUint32(iovs + 8 * i + 4, true);
    lines[fd] = (lines[fd] ?? '') + str(p, n);
    total += n;
  }}
  let nl;
  while ((nl = lines[fd].indexOf('\n')) >= 0) {{
    (fd === 2 ? console.error : console.log)(lines[fd].slice(0, nl));
    lines[fd] = lines[fd].slice(nl + 1);
  }}
  view.setUint32(written, total, true);
  return 0;
}}
const jspi = typeof WebAssembly.Suspending === 'function';
const nanos = () => BigInt(Math.round(performance.now() * 1e6));
async function poll(subs, events, count, nevents) {{
  let view = new DataView(exports.memory.buffer);
  const subscriptions = [];
  for (let i = 0; i < count; i++) {{
    const at = subs + 48 * i;
    const clock = view.getUint8(at + 8) === 0;
    subscriptions.push({{ userdata: view.getBigUint64(at, true), tag: view.getUint8(at + 8), wait: clock ? Number(view.getBigUint64(at + 24, true)) / 1e6 : 0 }});
  }}
  const ms = Math.min(...subscriptions.map((s) => s.wait));
  await new Promise((resolve) => setTimeout(resolve, Math.max(0, Math.ceil(ms))));
  view = new DataView(exports.memory.buffer);
  subscriptions.forEach((s, n) => {{
    const at = events + 32 * n;
    for (let j = 0; j < 32; j += 4) view.setUint32(at + j, 0, true);
    view.setBigUint64(at, s.userdata, true);
    view.setUint8(at + 10, s.tag);
  }});
  view.setUint32(nevents, subscriptions.length, true);
  return 0;
}}
const wasi = {{
  fd_write: fdWrite,
  fd_read: (fd, iovs, count, read) => {{ new DataView(exports.memory.buffer).setUint32(read, 0, true); return 0; }},
  path_open: () => 44,
  fd_close: () => 0,
  poll_oneoff: jspi ? new WebAssembly.Suspending(poll) : () => {{ throw new Error('Time.sleep needs a browser with JS promise integration (JSPI).'); }},
  clock_time_get: (id, precision, out) => {{ new DataView(exports.memory.buffer).setBigUint64(out, nanos(), true); return 0; }},
  proc_exit: (code) => {{ throw new Exit(code); }},
  args_sizes_get: (count, size) => {{
    const view = new DataView(exports.memory.buffer);
    view.setUint32(count, 0, true);
    view.setUint32(size, 0, true);
    return 0;
  }},
  args_get: () => 0,
  fd_readdir: () => 52,
}};

const value = (ev) => ev === 'input' || ev === 'change';
let current = null;
const dom = {{
  query: (p, n) => document.querySelector(str(p, n)),
  create: (p, n) => document.createElement(str(p, n)),
  text: (p, n) => document.createTextNode(str(p, n)),
  setAttr: (node, p, n, q, m) => {{
    const name = str(p, n), v = str(q, m);
    if (name === 'value' || name === 'checked') node[name] = name === 'checked' ? v !== 'false' : v;
    node.setAttribute(name, v);
  }},
  removeAttr: (node, p, n) => node.removeAttribute(str(p, n)),
  setText: (node, p, n) => {{ node.data = str(p, n); }},
  append: (parent, child) => parent.appendChild(child),
  replace: (old, node) => old.replaceWith(node),
  remove: (node) => node.remove(),
  listen: (node, p, n, handler) => {{
    const ev = str(p, n);
    node.__forg ??= {{}};
    if (!node.__forg[ev]) node.addEventListener(ev, (e) => fire(node, ev, e));
    node.__forg[ev] = {{ app: current, handler }};
  }},
  unlisten: (node, p, n) => {{ if (node.__forg) node.__forg[str(p, n)] = null; }},
  mount: (root, node) => root.replaceChildren(node),
  start: (app) => queueMicrotask(() => step(app)),
  pending: () => {{ throw PENDING; }},
}};

function report(e) {{
  if (!(e instanceof Exit)) console.error(e);
}}

function step(app) {{
  current = app;
  try {{ exports.step(app); }}
  catch (e) {{ if (e !== PENDING) report(e); }}
  finally {{ exports.unwind(); current = null; }}
}}

const queue = [];
let busy = false;
function fire(node, ev, e) {{
  const h = node.__forg && node.__forg[ev];
  if (!h) return;
  queue.push([h, value(ev) ? String(e.target.value ?? '') : '']);
  if (busy) return;
  busy = true;
  try {{
    while (queue.length) {{
      const [{{ app, handler }}, text] = queue.shift();
      const {{ written }} = encoder.encodeInto(text, bytes({Dom.ValueBuf}, {Dom.ValueBufSize}));
      try {{ exports.dispatch(app, handler, written); }} catch (err) {{ report(err); continue; }}
      step(app);
    }}
  }} finally {{ busy = false; }}
}}

const url = new URL('./{wasmFile}', import.meta.url);
const code = url.protocol === 'file:'
  ? await (await import('node:fs/promises')).readFile(url)
  : await (await fetch(url)).arrayBuffer();
const {{ instance }} = await WebAssembly.instantiate(code, {{ wasi_snapshot_preview1: wasi, dom }});
exports = instance.exports;
try {{ await (jspi ? WebAssembly.promising(exports._start) : exports._start)(); }} catch (e) {{ report(e); }}
"""

let private indexHtml (name: string) (script: string) =
    $"""<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{name}</title>
</head>
<body>
<div id="root"></div>
<script type="module" src="./{script}"></script>
</body>
</html>
"""

let compileBrowser (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let bytes = Compiler(p.Name, [], false, None, true).Compile p
    let wasm = Path.Combine(outDir, p.Name + ".wasm")
    File.WriteAllBytes(wasm, bytes)
    File.WriteAllText(Path.Combine(outDir, p.Name + ".mjs"), browserGlue (p.Name + ".wasm"))
    File.WriteAllText(Path.Combine(outDir, "index.html"), indexHtml p.Name (p.Name + ".mjs"))
    wasm

