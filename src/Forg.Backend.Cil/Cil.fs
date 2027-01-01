module Forg.Backend.Cil

open System
open System.IO
open System.Numerics
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open System.Collections.Generic
open Forg.Core
open Forg.Runtime

let private inlineSlots = 3

let private thunkType (size: int) =
    match size with
    | 0 -> typeof<Thunk>
    | 1 -> typeof<Thunk1>
    | 2 -> typeof<Thunk2>
    | 3 -> typeof<Thunk3>
    | _ -> typeof<ThunkN>

let private thunkCtor (size: int) =
    let slots =
        if size <= inlineSlots then List.replicate size typeof<obj> else [ typeof<obj[]> ]

    (thunkType size).GetConstructor(Array.ofList (typeof<Func<Thunk, obj>> :: slots))

let private thunkSlot (size: int) (i: int) =
    if size <= inlineSlots then (thunkType size).GetField(sprintf "E%d" i) else typeof<ThunkN>.GetField("Env")
let private force = typeof<Thunk>.GetMethod("Force")

let private closureType (size: int) =
    match size with
    | 0 -> typeof<Closure>
    | 1 -> typeof<Closure1>
    | 2 -> typeof<Closure2>
    | 3 -> typeof<Closure3>
    | _ -> typeof<ClosureN>

let private closureCtor (size: int) =
    let slots =
        if size <= inlineSlots then List.replicate size typeof<obj> else [ typeof<obj[]> ]

    (closureType size).GetConstructor(Array.ofList (typeof<Func<Fn, obj, obj>> :: slots))

let private closureSlot (size: int) (i: int) =
    if size <= inlineSlots then (closureType size).GetField(sprintf "E%d" i) else typeof<ClosureN>.GetField("Env")

let private loadSlot (il: ILGenerator) (holder: Type) (slot: FieldInfo) (size: int) (i: int) =
    il.Emit(OpCodes.Ldarg_0)
    il.Emit(OpCodes.Castclass, holder)
    il.Emit(OpCodes.Ldfld, slot)

    if size > inlineSlots then
        il.Emit(OpCodes.Ldc_I4, i)
        il.Emit(OpCodes.Ldelem_Ref)

let private loadClosureSlot (il: ILGenerator) (size: int) (i: int) =
    loadSlot il (closureType size) (closureSlot size i) size i

let private fnCall = typeof<Fn>.GetMethod("Call")
let private fnCall2 = typeof<Fn>.GetMethod("Call2")
let private fnCall3 = typeof<Fn>.GetMethod("Call3")
let private fnCode = typeof<Fn>.GetField("Code")
let private func2Invoke = typeof<Func<Fn, obj, obj>>.GetMethod("Invoke")
let private inlineDataFields = 5

let private dataType (arity: int) =
    match arity with
    | 0 -> typeof<Data0>
    | 1 -> typeof<Data1>
    | 2 -> typeof<Data2>
    | 3 -> typeof<Data3>
    | 4 -> typeof<Data4>
    | 5 -> typeof<Data5>
    | _ -> typeof<DataN>

let private dataCtor (arity: int) =
    let fields =
        if arity <= inlineDataFields then List.replicate arity typeof<obj> else [ typeof<obj[]> ]

    (dataType arity).GetConstructor(Array.ofList (typeof<Shape> :: fields))

let private dataShape = typeof<Data>.GetField("Shape")
let private shapeTag = typeof<Shape>.GetField("Tag")
let private shapeCtor = typeof<Shape>.GetConstructor([| typeof<int>; typeof<string>; typeof<string[]> |])
let private dataSetItem = typeof<Data>.GetMethod("set_Item")

let private loadDataField (il: ILGenerator) (arity: int) (i: int) =
    il.Emit(OpCodes.Castclass, dataType arity)

    if arity <= inlineDataFields then
        il.Emit(OpCodes.Ldfld, (dataType arity).GetField(sprintf "F%d" i))
    else
        il.Emit(OpCodes.Ldfld, typeof<DataN>.GetField("Fields"))
        il.Emit(OpCodes.Ldc_I4, i)
        il.Emit(OpCodes.Ldelem_Ref)
let private func1Ctor = typeof<Func<Thunk, obj>>.GetConstructors()[0]
let private func2Ctor = typeof<Func<Fn, obj, obj>>.GetConstructors()[0]
let private parseInt = typeof<Builtins>.GetMethod("ParseInt")
let private builtinGet = typeof<Builtins>.GetMethod("Get")
let private prim name = typeof<Prims>.GetMethod(name: string)
let private effect name = typeof<Effects>.GetMethod(name: string)
let private primTrue = typeof<Prims>.GetField("True")
let private primFalse = typeof<Prims>.GetField("False")
let private intOf = typeof<Prims>.GetMethod("IntOf")
let private intEquals = typeof<Prims>.GetMethod("IntEquals")
let rec private lambdas (e: CExpr) : VarId list * CExpr =
    match e with
    | CLam(v, body) ->
        let ps, b = lambdas body
        v :: ps, b
    | _ -> [], e

let private rebuiltBy (args: CPat list) : CExpr list option =
    let field p =
        match p with
        | CPBind v -> Some(CLocal v)
        | CPBool b -> Some(CBool b)
        | _ -> None

    let fields = List.map field args
    if not args.IsEmpty && List.forall Option.isSome fields then Some(List.map Option.get fields) else None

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

let private testName (op: PrimOp) =
    match op with
    | Eq -> "Equal"
    | Neq -> "NotEqual"
    | Lt -> "Less"
    | Le -> "LessOrEqual"
    | Gt -> "Greater"
    | _ -> "GreaterOrEqual"

let private lazyField = typeof<Prims>.GetMethod("LazyField")
let private runtimeError = typeof<ForgRuntimeException>.GetConstructor([| typeof<string> |])

type private Location =
    | Arg
    | Param of int
    | ClosureSlot of size: int * index: int
    | ThunkSlot of size: int * index: int
    | IlLocal of LocalBuilder

type private MethodCtx =
    { IL: ILGenerator
      Vars: Dictionary<VarId, Location> }

type private Compiler(name: string) =
    let assembly = PersistedAssemblyBuilder(AssemblyName(name), typeof<obj>.Assembly)
    let modul = assembly.DefineDynamicModule(name)

    let program =
        modul.DefineType("ForgProgram", TypeAttributes.Public ||| TypeAttributes.Abstract ||| TypeAttributes.Sealed ||| TypeAttributes.Class)

    let globals = Dictionary<string, FieldBuilder>()
    let builtins = Dictionary<string, FieldBuilder>()
    let mutable methodCount = 0
    let mutable currentGlobal = ""
    let extraHosts = List<TypeBuilder>()
    let mutable hosted = 0

    let methodHost () =
        hosted <- hosted + 1
        let index = (hosted - 1) / 50000

        if index = 0 then
            program
        else
            while extraHosts.Count < index do
                extraHosts.Add(
                    modul.DefineType(
                        sprintf "ForgProgram%d" (extraHosts.Count + 1),
                        TypeAttributes.Public ||| TypeAttributes.Abstract ||| TypeAttributes.Sealed ||| TypeAttributes.Class
                    )
                )

            extraHosts[index - 1]

    let fieldHosts = List<TypeBuilder>()
    let mutable fieldCount = 0

    let fieldHost () =
        fieldCount <- fieldCount + 1
        let index = (fieldCount - 1) / 50000

        if index = 0 then
            program
        else
            while fieldHosts.Count < index do
                fieldHosts.Add(
                    modul.DefineType(
                        sprintf "ForgData%d" (fieldHosts.Count + 1),
                        TypeAttributes.Public ||| TypeAttributes.Abstract ||| TypeAttributes.Sealed ||| TypeAttributes.Class
                    )
                )

            fieldHosts[index - 1]

    let newMethod (prefix: string) (parameters: Type[]) =
        methodCount <- methodCount + 1

        methodHost().DefineMethod(
            sprintf "%s_%s_%d" currentGlobal prefix methodCount,
            MethodAttributes.Assembly ||| MethodAttributes.Static,
            typeof<obj>,
            parameters
        )

    let ints = Dictionary<BigInteger, FieldBuilder>()
    let directs = Dictionary<string, MethodBuilder * VarId list * CExpr>()
    let delegates = Dictionary<MethodInfo, FieldBuilder * ConstructorInfo>()

    let intField (i: BigInteger) =
        match ints.TryGetValue i with
        | true, f -> f
        | _ ->
            let f = fieldHost().DefineField(sprintf "I_%d" ints.Count, typeof<obj>, FieldAttributes.Assembly ||| FieldAttributes.Static)
            ints[i] <- f
            f

    let loadDelegate (il: ILGenerator) (m: MethodInfo) (ctor: ConstructorInfo) =
        let f =
            match delegates.TryGetValue m with
            | true, (f, _) -> f
            | _ ->
                let f = fieldHost().DefineField("D_" + m.Name, ctor.DeclaringType, FieldAttributes.Assembly ||| FieldAttributes.Static)
                delegates[m] <- (f, ctor)
                f

        let ready = il.DefineLabel()
        il.Emit(OpCodes.Ldsfld, f)
        il.Emit(OpCodes.Dup)
        il.Emit(OpCodes.Brtrue, ready)
        il.Emit(OpCodes.Pop)
        il.Emit(OpCodes.Ldnull)
        il.Emit(OpCodes.Ldftn, m)
        il.Emit(OpCodes.Newobj, ctor)
        il.Emit(OpCodes.Dup)
        il.Emit(OpCodes.Stsfld, f)
        il.MarkLabel ready

    let nullaries = Dictionary<int * string * string list option, FieldBuilder>()
    let matched = Dictionary<ILGenerator * string, LocalBuilder>(HashIdentity.Structural)
    let shapes = Dictionary<int * string * string list option, FieldBuilder>()

    let shapeField (key: int * string * string list option) =
        match shapes.TryGetValue key with
        | true, f -> f
        | _ ->
            let f = fieldHost().DefineField(sprintf "S_%d" shapes.Count, typeof<Shape>, FieldAttributes.Assembly ||| FieldAttributes.Static)
            shapes[key] <- f
            f

    let nullaryField (key: int * string * string list option) =
        match nullaries.TryGetValue key with
        | true, f -> f
        | _ ->
            shapeField key |> ignore
            let f = fieldHost().DefineField(sprintf "C_%d" nullaries.Count, typeof<obj>, FieldAttributes.Assembly ||| FieldAttributes.Static)
            nullaries[key] <- f
            f

    let builtinField (n: string) =
        match builtins.TryGetValue n with
        | true, f -> f
        | _ ->
            let f =
                fieldHost().DefineField("B_" + n.Replace(".", "_"), typeof<obj>, FieldAttributes.Assembly ||| FieldAttributes.Static)

            builtins[n] <- f
            f

    let loadVar (ctx: MethodCtx) (v: VarId) =
        match ctx.Vars[v] with
        | Arg -> ctx.IL.Emit(OpCodes.Ldarg_1)
        | Param i -> ctx.IL.Emit(OpCodes.Ldarg, int16 i)
        | ClosureSlot(size, i) -> loadClosureSlot ctx.IL size i
        | ThunkSlot(size, i) -> loadSlot ctx.IL (thunkType size) (thunkSlot size i) size i
        | IlLocal l -> ctx.IL.Emit(OpCodes.Ldloc, l)

    let emitEnv (ctx: MethodCtx) (vars: VarId list) =
        match vars with
        | [] -> ctx.IL.Emit(OpCodes.Ldnull)
        | _ ->
            ctx.IL.Emit(OpCodes.Ldc_I4, vars.Length)
            ctx.IL.Emit(OpCodes.Newarr, typeof<obj>)

            vars
            |> List.iteri (fun i v ->
                ctx.IL.Emit(OpCodes.Dup)
                ctx.IL.Emit(OpCodes.Ldc_I4, i)
                loadVar ctx v
                ctx.IL.Emit(OpCodes.Stelem_Ref))

    let emitCaptured (ctx: MethodCtx) (vars: VarId list) =
        if vars.Length <= inlineSlots then
            vars |> List.iter (loadVar ctx)
        else
            emitEnv ctx vars

    let newThunk (ctx: MethodCtx) (vars: VarId list) =
        emitCaptured ctx vars
        ctx.IL.Emit(OpCodes.Newobj, thunkCtor vars.Length)

    let newEmptyThunk (il: ILGenerator) (size: int) =
        for _ in 1 .. (if size <= inlineSlots then size else 1) do
            il.Emit(OpCodes.Ldnull)

        il.Emit(OpCodes.Newobj, thunkCtor size)

    let fillThunk (ctx: MethodCtx) (thunk: LocalBuilder) (vars: VarId list) =
        let size = vars.Length
        let store (i: int) (load: unit -> unit) =
            ctx.IL.Emit(OpCodes.Ldloc, thunk)
            ctx.IL.Emit(OpCodes.Castclass, thunkType size)
            load ()
            ctx.IL.Emit(OpCodes.Stfld, thunkSlot size i)

        if size <= inlineSlots then
            vars |> List.iteri (fun i v -> store i (fun () -> loadVar ctx v))
        else
            store 0 (fun () -> emitEnv ctx vars)

    let thunkVars (vars: VarId list) =
        let d = Dictionary<VarId, Location>()
        vars |> List.iteri (fun i v -> d[v] <- ThunkSlot(vars.Length, i))
        d

    let closureVars (vars: VarId list) =
        let d = Dictionary<VarId, Location>()
        vars |> List.iteri (fun i v -> d[v] <- ClosureSlot(vars.Length, i))
        d

    member this.Emit(ctx: MethodCtx, e: CExpr) : unit =
        let il = ctx.IL

        match e with
        | CLocal v -> loadVar ctx v
        | CGlobal n -> il.Emit(OpCodes.Ldsfld, globals[n])
        | CBuiltin n -> il.Emit(OpCodes.Ldsfld, builtinField n)
        | CInt i -> il.Emit(OpCodes.Ldsfld, intField i)
        | CFloat f ->
            il.Emit(OpCodes.Ldc_R8, f)
            il.Emit(OpCodes.Box, typeof<float>)
        | CString s -> il.Emit(OpCodes.Ldstr, s)
        | CBool b -> il.Emit(OpCodes.Ldsfld, (if b then primTrue else primFalse))
        | CApp _ when this.EmitDirect(ctx, e, false) -> ()
        | CApp _ when this.EmitApplied(ctx, e, false) -> ()
        | CApp _ when this.EmitBuiltinCall(ctx, e, false) -> ()
        | CApp(f, a) ->
            this.Emit(ctx, f)
            this.EmitLazy(ctx, a)
            il.Emit(OpCodes.Call, fnCall)
        | CLam(v, body) ->
            let free = freeVars e
            let m = this.Lambda(free, v, body)
            loadDelegate il m func2Ctor
            emitCaptured ctx free
            il.Emit(OpCodes.Newobj, closureCtor free.Length)
        | CLet(binds, body) ->
            this.EmitBinds(ctx, binds)
            this.Emit(ctx, body)
        | CCon(tag, n, fieldNames, []) -> il.Emit(OpCodes.Ldsfld, nullaryField (tag, n, fieldNames))
        | CCon(_, n, _, args) when this.Matched(ctx, n, args).IsSome -> il.Emit(OpCodes.Ldloc, (this.Matched(ctx, n, args)).Value)
        | CCon(tag, n, fieldNames, args) ->
            il.Emit(OpCodes.Ldsfld, shapeField (tag, n, fieldNames))

            if args.Length <= inlineDataFields then
                args |> List.iter (fun a -> this.EmitLazy(ctx, a))
            else
                il.Emit(OpCodes.Ldc_I4, args.Length)
                il.Emit(OpCodes.Newarr, typeof<obj>)

                args
                |> List.iteri (fun i a ->
                    il.Emit(OpCodes.Dup)
                    il.Emit(OpCodes.Ldc_I4, i)
                    this.EmitLazy(ctx, a)
                    il.Emit(OpCodes.Stelem_Ref))

            il.Emit(OpCodes.Newobj, dataCtor args.Length)
        | CPrim(op, args) ->
            args
            |> List.iteri (fun i a ->
                match op with
                | Add | Sub | Mul | Div | Mod | Eq | Neq | Lt | Le | Gt | Ge -> this.EmitStrict(ctx, a)
                | Append when i = 0 -> this.EmitStrict(ctx, a)
                | _ -> this.EmitLazy(ctx, a))

            let m =
                match op with
                | Add -> prim "Add"
                | Sub -> prim "Sub"
                | Mul -> prim "Mul"
                | Div -> prim "Div"
                | Mod -> prim "Mod"
                | Eq -> prim "Eq"
                | Neq -> prim "Neq"
                | Lt -> prim "Lt"
                | Le -> prim "Le"
                | Gt -> prim "Gt"
                | Ge -> prim "Ge"
                | Append -> prim "Append"
                | Merge -> effect "Merge"
                | Then -> effect "Then"
                | Barrier -> effect "Barrier"

            il.Emit(OpCodes.Call, m)

            match op with
            | Eq
            | Neq
            | Lt
            | Le
            | Gt
            | Ge ->
                if m.ReturnType = typeof<bool> then il.Emit(OpCodes.Box, typeof<bool>)
            | _ -> ()
        | CIf(c, t, f) ->
            let elseLabel = il.DefineLabel()
            let endLabel = il.DefineLabel()
            this.EmitCondition(ctx, c, elseLabel)
            this.Emit(ctx, t)
            il.Emit(OpCodes.Br, endLabel)
            il.MarkLabel elseLabel
            this.Emit(ctx, f)
            il.MarkLabel endLabel
        | CMatch(s, arms) ->
            let endLabel = il.DefineLabel()
            let value = il.DeclareLocal(typeof<obj>)
            this.Emit(ctx, s)
            il.Emit(OpCodes.Call, force)
            il.Emit(OpCodes.Stloc, value)

            for pat, body in arms do
                let next = il.DefineLabel()
                this.Test(ctx, value, pat, next)

                if rebuildsScrutinee pat body then
                    il.Emit(OpCodes.Ldloc, value)
                else
                    this.Emit(ctx, body)

                il.Emit(OpCodes.Br, endLabel)
                il.MarkLabel next

            il.Emit(OpCodes.Ldstr, "Internal error: no branch of a match applied.")
            il.Emit(OpCodes.Newobj, runtimeError)
            il.Emit(OpCodes.Throw)
            il.MarkLabel endLabel
        | CField(r, i) ->
            this.Emit(ctx, r)
            il.Emit(OpCodes.Ldc_I4, i)
            il.Emit(OpCodes.Call, prim "Field")
        | CForce x ->
            this.Emit(ctx, x)
            il.Emit(OpCodes.Call, force)
        | CUpdate(r, fields) ->
            this.Emit(ctx, r)
            il.Emit(OpCodes.Call, prim "Copy")

            for i, v in fields do
                il.Emit(OpCodes.Dup)
                il.Emit(OpCodes.Castclass, typeof<Data>)
                il.Emit(OpCodes.Ldc_I4, i)
                this.EmitLazy(ctx, v)
                il.Emit(OpCodes.Callvirt, dataSetItem)
        | CConcat parts ->
            il.Emit(OpCodes.Ldc_I4, parts.Length)
            il.Emit(OpCodes.Newarr, typeof<obj>)

            parts
            |> List.iteri (fun i p ->
                il.Emit(OpCodes.Dup)
                il.Emit(OpCodes.Ldc_I4, i)

                match p with
                | Choice1Of2 s -> il.Emit(OpCodes.Ldstr, s)
                | Choice2Of2 x ->
                    this.Emit(ctx, x)
                    il.Emit(OpCodes.Call, prim "ShowInterpolated")

                il.Emit(OpCodes.Stelem_Ref))

            il.Emit(OpCodes.Call, prim "Concat")

    member this.EmitBinds(ctx: MethodCtx, binds: (VarId * CExpr) list) : unit =
        let il = ctx.IL
        let eager, deferred = binds |> List.partition (fun (_, x) -> match x with CForce _ -> true | _ -> false)
        let locals =
            deferred
            |> List.map (fun (v, x) ->
                let free = freeVars x
                let m = this.ThunkMethod(free, x)
                let l = il.DeclareLocal(typeof<obj>)
                loadDelegate il m func1Ctor
                newEmptyThunk il free.Length
                il.Emit(OpCodes.Stloc, l)
                ctx.Vars[v] <- IlLocal l
                l, free)

        for l, free in locals do
            fillThunk ctx l free

        for v, x in eager do
            let l = il.DeclareLocal(typeof<obj>)
            this.Emit(ctx, x)
            il.Emit(OpCodes.Stloc, l)
            ctx.Vars[v] <- IlLocal l

    member this.EmitCondition(ctx: MethodCtx, e: CExpr, fail: Label) : unit =
        let il = ctx.IL

        match e with
        | CBool true -> ()
        | CBool false -> il.Emit(OpCodes.Br, fail)
        | CPrim((Eq | Neq | Lt | Le | Gt | Ge) as op, [ a; b ]) ->
            this.EmitStrict(ctx, a)
            this.EmitStrict(ctx, b)
            il.Emit(OpCodes.Call, prim (testName op))
            il.Emit(OpCodes.Brfalse, fail)
        | CIf(c, t, f) ->
            let elseLabel = il.DefineLabel()
            let endLabel = il.DefineLabel()
            this.EmitCondition(ctx, c, elseLabel)
            this.EmitCondition(ctx, t, fail)
            il.Emit(OpCodes.Br, endLabel)
            il.MarkLabel elseLabel
            this.EmitCondition(ctx, f, fail)
            il.MarkLabel endLabel
        | _ ->
            this.Emit(ctx, e)
            il.Emit(OpCodes.Call, prim "IsTrue")
            il.Emit(OpCodes.Brfalse, fail)

    member this.EmitTail(ctx: MethodCtx, e: CExpr) : unit =
        let il = ctx.IL

        match e with
        | CApp _ when this.EmitDirect(ctx, e, true) -> ()
        | CApp _ when this.EmitApplied(ctx, e, true) -> ()
        | CApp _ when this.EmitBuiltinCall(ctx, e, true) -> ()
        | CApp(f, a) ->
            let fn = il.DeclareLocal(typeof<Fn>)
            this.Emit(ctx, f)
            il.Emit(OpCodes.Call, force)
            il.Emit(OpCodes.Castclass, typeof<Fn>)
            il.Emit(OpCodes.Stloc, fn)
            il.Emit(OpCodes.Ldloc, fn)
            il.Emit(OpCodes.Ldfld, fnCode)
            il.Emit(OpCodes.Ldloc, fn)
            this.EmitLazy(ctx, a)
            il.Emit(OpCodes.Tailcall)
            il.Emit(OpCodes.Callvirt, func2Invoke)
            il.Emit(OpCodes.Ret)
        | CIf(c, t, f) ->
            let elseLabel = il.DefineLabel()
            this.EmitCondition(ctx, c, elseLabel)
            this.EmitTail(ctx, t)
            il.MarkLabel elseLabel
            this.EmitTail(ctx, f)
        | CLet(binds, body) ->
            this.EmitBinds(ctx, binds)
            this.EmitTail(ctx, body)
        | CMatch(s, arms) ->
            let value = il.DeclareLocal(typeof<obj>)
            this.Emit(ctx, s)
            il.Emit(OpCodes.Call, force)
            il.Emit(OpCodes.Stloc, value)

            for pat, body in arms do
                let next = il.DefineLabel()
                this.Test(ctx, value, pat, next)

                if rebuildsScrutinee pat body then
                    il.Emit(OpCodes.Ldloc, value)
                    il.Emit(OpCodes.Ret)
                else
                    this.EmitTail(ctx, body)

                il.MarkLabel next

            il.Emit(OpCodes.Ldstr, "Internal error: no branch of a match applied.")
            il.Emit(OpCodes.Newobj, runtimeError)
            il.Emit(OpCodes.Throw)
        | _ ->
            this.Emit(ctx, e)
            il.Emit(OpCodes.Ret)

    member this.EmitDirect(ctx: MethodCtx, e: CExpr, tail: bool) : bool =
        match spine e [] with
        | CGlobal n, args when directs.ContainsKey n && args.Length >= (let _, ps, _ = directs[n] in ps.Length) ->
            let m, ps, _ = directs[n]
            let il = ctx.IL
            let now, rest = List.splitAt ps.Length args

            for a in now do
                this.EmitLazy(ctx, a)

            if tail && rest.IsEmpty then
                il.Emit(OpCodes.Tailcall)
                il.Emit(OpCodes.Call, m)
                il.Emit(OpCodes.Ret)
            else
                il.Emit(OpCodes.Call, m)

                for a in rest do
                    this.EmitLazy(ctx, a)
                    il.Emit(OpCodes.Call, fnCall)

                if tail then il.Emit(OpCodes.Ret)

            true
        | _ -> false

    member this.EmitBuiltinCall(ctx: MethodCtx, e: CExpr, tail: bool) : bool =
        match spine e [] with
        | (CBuiltin _ as f), args when args.Length >= 2 ->
            let il = ctx.IL
            let now, rest = List.splitAt (min 3 args.Length) args
            this.Emit(ctx, f)

            for a in now do
                this.EmitLazy(ctx, a)

            il.Emit(OpCodes.Call, (if now.Length = 2 then fnCall2 else fnCall3))

            for a in rest do
                this.EmitLazy(ctx, a)
                il.Emit(OpCodes.Call, fnCall)

            if tail then il.Emit(OpCodes.Ret)
            true
        | _ -> false

    member this.EmitApplied(ctx: MethodCtx, e: CExpr, tail: bool) : bool =
        match spine e [] with
        | (CLam _ as f), args ->
            let ps, body = lambdas f
            let n = min ps.Length args.Length
            let bound, unbound = List.splitAt n ps
            let given, extra = List.splitAt n args

            for p, a in List.zip bound given do
                match a with
                | CLocal v -> ctx.Vars[p] <- ctx.Vars[v]
                | _ ->
                    let l = ctx.IL.DeclareLocal(typeof<obj>)
                    this.EmitLazy(ctx, a)
                    ctx.IL.Emit(OpCodes.Stloc, l)
                    ctx.Vars[p] <- IlLocal l

            let rest = List.foldBack (fun p b -> CLam(p, b)) unbound body
            let applied = List.fold (fun acc a -> CApp(acc, a)) rest extra
            if tail then this.EmitTail(ctx, applied) else this.Emit(ctx, applied)
            true
        | _ -> false

    member this.Curried(m: MethodBuilder, arity: int) : MethodBuilder =
        let rec step (i: int) : MethodBuilder =
            let w = newMethod "curried" [| typeof<Fn>; typeof<obj> |]
            let il = w.GetILGenerator()

            if i = arity then
                for j in 0 .. arity - 2 do
                    loadClosureSlot il (arity - 1) j

                il.Emit(OpCodes.Ldarg_1)
                il.Emit(OpCodes.Tailcall)
                il.Emit(OpCodes.Call, m)
                il.Emit(OpCodes.Ret)
            else
                let next = step (i + 1)
                loadDelegate il next func2Ctor

                if i <= inlineSlots then
                    for j in 0 .. i - 2 do
                        loadClosureSlot il (i - 1) j

                    il.Emit(OpCodes.Ldarg_1)
                else
                    il.Emit(OpCodes.Ldc_I4, i)
                    il.Emit(OpCodes.Newarr, typeof<obj>)

                    for j in 0 .. i - 2 do
                        il.Emit(OpCodes.Dup)
                        il.Emit(OpCodes.Ldc_I4, j)
                        loadClosureSlot il (i - 1) j
                        il.Emit(OpCodes.Stelem_Ref)

                    il.Emit(OpCodes.Dup)
                    il.Emit(OpCodes.Ldc_I4, i - 1)
                    il.Emit(OpCodes.Ldarg_1)
                    il.Emit(OpCodes.Stelem_Ref)

                il.Emit(OpCodes.Newobj, closureCtor i)
                il.Emit(OpCodes.Ret)

            w

        step 1

    member this.EmitStrict(ctx: MethodCtx, e: CExpr) : unit =
        match e with
        | CInt _
        | CFloat _
        | CString _
        | CBool _ -> this.Emit(ctx, e)
        | _ ->
            this.Emit(ctx, e)
            ctx.IL.Emit(OpCodes.Call, force)

    member this.EmitLazy(ctx: MethodCtx, e: CExpr) : unit =
        match e with
        | CLocal _
        | CGlobal _
        | CBuiltin _
        | CInt _
        | CFloat _
        | CString _
        | CBool _
        | CLam _ -> this.Emit(ctx, e)
        | CCon(_, _, _, args) when args.IsEmpty -> this.Emit(ctx, e)
        | CForce _ -> this.Emit(ctx, e)
        | CField((CLocal _ | CGlobal _) as r, i) ->
            this.Emit(ctx, r)
            ctx.IL.Emit(OpCodes.Ldc_I4, i)
            ctx.IL.Emit(OpCodes.Call, lazyField)
        | _ ->
            let free = freeVars e
            let m = this.ThunkMethod(free, e)
            loadDelegate ctx.IL m func1Ctor
            newThunk ctx free

    member this.Test(ctx: MethodCtx, value: LocalBuilder, pat: CPat, fail: Label) : unit =
        let il = ctx.IL

        match pat with
        | CPAny -> ()
        | CPBind v ->
            let l = il.DeclareLocal(typeof<obj>)
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Stloc, l)
            ctx.Vars[v] <- IlLocal l
        | CPBool b ->
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Unbox_Any, typeof<bool>)
            il.Emit((if b then OpCodes.Brfalse else OpCodes.Brtrue), fail)
        | CPInt i ->
            il.Emit(OpCodes.Ldloc, value)
            this.Emit(ctx, CInt i)
            il.Emit(OpCodes.Call, intEquals)
            il.Emit(OpCodes.Brfalse, fail)
        | CPString s ->
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Ldstr, s)
            il.Emit(OpCodes.Call, prim "Equal")
            il.Emit(OpCodes.Brfalse, fail)
        | CPCon(tag, n, args) ->
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Castclass, typeof<Data>)
            il.Emit(OpCodes.Ldfld, dataShape)
            il.Emit(OpCodes.Ldfld, shapeTag)
            il.Emit(OpCodes.Ldc_I4, tag)
            il.Emit(OpCodes.Bne_Un, fail)

            args
            |> List.iteri (fun i sub ->
                let loadField () =
                    il.Emit(OpCodes.Ldloc, value)
                    loadDataField il args.Length i

                match sub with
                | CPAny -> ()
                | CPBind v ->
                    let l = il.DeclareLocal(typeof<obj>)
                    loadField ()
                    il.Emit(OpCodes.Stloc, l)
                    ctx.Vars[v] <- IlLocal l
                | _ ->
                    let l = il.DeclareLocal(typeof<obj>)
                    loadField ()
                    il.Emit(OpCodes.Call, force)
                    il.Emit(OpCodes.Stloc, l)
                    this.Test(ctx, l, sub, fail))

            match this.RebuildKey(ctx, n, rebuiltBy args) with
            | Some key -> matched[(il, key)] <- value
            | None -> ()

    member _.RebuildKey(ctx: MethodCtx, n: string, args: CExpr list option) : string option =
        let part a =
            match a with
            | CLocal v ->
                match ctx.Vars.TryGetValue v with
                | true, IlLocal l -> Some(sprintf "L%d" l.LocalIndex)
                | _ -> None
            | CBool b -> Some(sprintf "B%b" b)
            | _ -> None

        match args with
        | Some(_ :: _ as args) ->
            let parts = List.map part args
            if List.forall Option.isSome parts then Some(String.Join(" ", n :: List.map Option.get parts)) else None
        | _ -> None

    member this.Matched(ctx: MethodCtx, n: string, args: CExpr list) : LocalBuilder option =
        match this.RebuildKey(ctx, n, Some args) with
        | Some key ->
            match matched.TryGetValue((ctx.IL, key)) with
            | true, value -> Some value
            | _ -> None
        | None -> None

    member this.Lambda(free: VarId list, param: VarId, body: CExpr) : MethodInfo =
        let m = newMethod "lambda" [| typeof<Fn>; typeof<obj> |]
        let vars = closureVars free
        vars[param] <- Arg
        let ctx = { IL = m.GetILGenerator(); Vars = vars }
        this.EmitTail(ctx, body)
        m

    member this.ThunkMethod(free: VarId list, body: CExpr) : MethodInfo =
        let m = newMethod "thunk" [| typeof<Thunk> |]
        let ctx = { IL = m.GetILGenerator(); Vars = thunkVars free }
        this.Emit(ctx, body)
        ctx.IL.Emit(OpCodes.Ret)
        m

    member _.Builtins = builtins.Keys |> List.ofSeq

    member _.ExportClass(p: Program) : TypeBuilder =
        let exports =
            modul.DefineType("Forg.Exports." + p.Name, TypeAttributes.Public ||| TypeAttributes.Abstract ||| TypeAttributes.Sealed ||| TypeAttributes.Class)

        let helper name = typeof<Forg.Runtime.Exports>.GetMethod(name: string)

        let clrType (t: Forg.Wit.WType) =
            match t with
            | Forg.Wit.WS64 -> typeof<BigInteger>
            | Forg.Wit.WF64 -> typeof<float>
            | Forg.Wit.WBool -> typeof<bool>
            | Forg.Wit.WString -> typeof<string>
            | _ -> typeof<obj>

        let toForg (il: ILGenerator) (t: Forg.Wit.WType) =
            match t with
            | Forg.Wit.WS64 -> il.Emit(OpCodes.Call, helper "Int")
            | Forg.Wit.WF64 -> il.Emit(OpCodes.Box, typeof<float>)
            | Forg.Wit.WBool -> il.Emit(OpCodes.Box, typeof<bool>)
            | _ -> ()

        let fromForg (il: ILGenerator) (t: Forg.Wit.WType) =
            match t with
            | Forg.Wit.WS64 -> il.Emit(OpCodes.Call, helper "Big")
            | Forg.Wit.WF64 -> il.Emit(OpCodes.Unbox_Any, typeof<float>)
            | Forg.Wit.WBool -> il.Emit(OpCodes.Unbox_Any, typeof<bool>)
            | Forg.Wit.WString -> il.Emit(OpCodes.Castclass, typeof<string>)
            | _ -> ()

        for e in p.Wit.Exports do
            let f = e.Func
            let name = string (Char.ToUpperInvariant e.ForgName[0]) + e.ForgName.Substring 1
            let result = f.Result |> Option.map clrType |> Option.defaultValue typeof<Void>
            let m = exports.DefineMethod(name, MethodAttributes.Public ||| MethodAttributes.Static, result, f.Params |> List.map (snd >> clrType) |> Array.ofList)

            f.Params |> List.iteri (fun i (n, _) -> m.DefineParameter(i + 1, ParameterAttributes.None, Forg.Wit.camel n) |> ignore)

            let il = m.GetILGenerator()
            il.Emit(OpCodes.Ldsfld, globals[e.ForgName])

            f.Params
            |> List.iteri (fun i (_, t) ->
                il.Emit(OpCodes.Ldarg, i)
                toForg il t
                il.Emit(OpCodes.Call, fnCall))

            match e.Effect, f.Result with
            | true, None -> il.Emit(OpCodes.Call, helper "Run")
            | true, Some r ->
                il.Emit(OpCodes.Call, helper "RunFor")
                fromForg il r
            | false, None -> il.Emit(OpCodes.Pop)
            | false, Some r ->
                il.Emit(OpCodes.Call, helper "Value")
                fromForg il r

            il.Emit(OpCodes.Ret)

        exports

    member this.Compile(p: Program, outputPath: string) =
        for n, _ in p.Globals do
            globals[n] <- fieldHost().DefineField("G_" + n, typeof<obj>, FieldAttributes.Public ||| FieldAttributes.Static)

        for n, e in p.Globals do
            match lambdas e with
            | [], _ -> ()
            | ps, body ->
                let m =
                    methodHost().DefineMethod(n + "_direct", MethodAttributes.Assembly ||| MethodAttributes.Static, typeof<obj>, Array.create ps.Length typeof<obj>)

                directs[n] <- (m, ps, body)

        let bodies =
            p.Globals
            |> List.map (fun (n, e) ->
                currentGlobal <- n

                match directs.TryGetValue n with
                | true, (m, ps, body) ->
                    let vars = Dictionary<VarId, Location>()
                    ps |> List.iteri (fun i v -> vars[v] <- Param i)
                    this.EmitTail({ IL = m.GetILGenerator(); Vars = vars }, body)
                    n, Choice2Of2(this.Curried(m, ps.Length))
                | _ -> n, Choice1Of2(this.ThunkMethod([], e)))

        let builtinInits =
            [ for KeyValue(n, f) in builtins ->
                  fun (il: ILGenerator) ->
                      il.Emit(OpCodes.Ldstr, n)
                      il.Emit(OpCodes.Call, builtinGet)
                      il.Emit(OpCodes.Stsfld, f) ]

        let intInits =
            [ for KeyValue(i, f) in ints ->
                  fun (il: ILGenerator) ->
                      if i >= BigInteger(Int64.MinValue) && i <= BigInteger(Int64.MaxValue) then
                          il.Emit(OpCodes.Ldc_I8, int64 i)
                          il.Emit(OpCodes.Call, intOf)
                      else
                          il.Emit(OpCodes.Ldstr, string i)
                          il.Emit(OpCodes.Call, parseInt)

                      il.Emit(OpCodes.Stsfld, f) ]

        let nullaryInits =
            [ for KeyValue(key, f) in nullaries ->
                  fun (il: ILGenerator) ->
                      il.Emit(OpCodes.Ldsfld, shapes[key])
                      il.Emit(OpCodes.Newobj, dataCtor 0)
                      il.Emit(OpCodes.Stsfld, f) ]

        let shapeInits =
            [ for KeyValue((tag, n, fieldNames), f) in shapes ->
                  fun (il: ILGenerator) ->
                      il.Emit(OpCodes.Ldc_I4, tag)
                      il.Emit(OpCodes.Ldstr, n)

                      match fieldNames with
                      | None -> il.Emit(OpCodes.Ldnull)
                      | Some names ->
                          il.Emit(OpCodes.Ldc_I4, names.Length)
                          il.Emit(OpCodes.Newarr, typeof<string>)

                          names
                          |> List.iteri (fun i s ->
                              il.Emit(OpCodes.Dup)
                              il.Emit(OpCodes.Ldc_I4, i)
                              il.Emit(OpCodes.Ldstr, s)
                              il.Emit(OpCodes.Stelem_Ref))

                      il.Emit(OpCodes.Newobj, shapeCtor)
                      il.Emit(OpCodes.Stsfld, f) ]

        let globalInits =
            [ for n, body in bodies ->
                  fun (il: ILGenerator) ->
                      match body with
                      | Choice1Of2 m ->
                          loadDelegate il m func1Ctor
                          il.Emit(OpCodes.Newobj, thunkCtor 0)
                      | Choice2Of2 curried ->
                          loadDelegate il curried func2Ctor
                          il.Emit(OpCodes.Newobj, closureCtor 0)

                      il.Emit(OpCodes.Stsfld, globals[n]) ]

        let initChunks =
            builtinInits @ intInits @ shapeInits @ nullaryInits @ globalInits
            |> List.chunkBySize 64
            |> List.mapi (fun i inits ->
                let m = program.DefineMethod(sprintf "init_%d" i, MethodAttributes.Private ||| MethodAttributes.Static, typeof<Void>, Type.EmptyTypes)
                let il = m.GetILGenerator()

                for init in inits do
                    init il

                il.Emit(OpCodes.Ret)
                m)

        let cctor = program.DefineTypeInitializer()
        let il = cctor.GetILGenerator()

        for m in initChunks do
            il.Emit(OpCodes.Call, m)

        il.Emit(OpCodes.Ret)

        let main =
            if globals.ContainsKey "main" then
                let main =
                    program.DefineMethod("Main", MethodAttributes.Public ||| MethodAttributes.Static, typeof<int>, [| typeof<string[]> |])

                let mil = main.GetILGenerator()
                mil.Emit(OpCodes.Ldsfld, globals["main"])
                mil.Emit(OpCodes.Ldarg_0)
                mil.Emit(OpCodes.Call, effect "RunMain")
                mil.Emit(OpCodes.Ret)
                Some main
            else
                None

        program.CreateType() |> ignore

        for h in extraHosts do
            h.CreateType() |> ignore

        for h in fieldHosts do
            h.CreateType() |> ignore

        if not p.Wit.Exports.IsEmpty then
            this.ExportClass(p).CreateType() |> ignore

        let metadata, ilStream, fieldData = assembly.GenerateMetadata()

        let header =
            PEHeaderBuilder(imageCharacteristics = (if main.IsSome then Characteristics.ExecutableImage else Characteristics.ExecutableImage ||| Characteristics.Dll))

        let pe =
            ManagedPEBuilder(
                header = header,
                metadataRootBuilder = MetadataRootBuilder(metadata),
                ilStream = ilStream,
                mappedFieldData = fieldData,
                entryPoint =
                    match main with
                    | Some m -> MetadataTokens.MethodDefinitionHandle(m.MetadataToken)
                    | None -> MethodDefinitionHandle()
            )

        let blob = BlobBuilder()
        pe.Serialize(blob) |> ignore
        use fs = File.Create(outputPath)
        blob.WriteContentTo(fs)

let private runtimeConfig (frameworks: string list) =
    let entries =
        frameworks
        |> List.map (fun f -> sprintf "      { \"name\": \"%s\", \"version\": \"10.0.0\" }" f)
        |> String.concat ",\n"

    sprintf "{\n  \"runtimeOptions\": {\n    \"tfm\": \"net10.0\",\n    \"frameworks\": [\n%s\n    ],\n    \"configProperties\": { \"System.GC.Server\": true }\n  }\n}" entries

let private frameworkOf (assemblyQualifiedName: string) =
    match Type.GetType(assemblyQualifiedName, false) with
    | null -> None
    | t ->
        let dir = Path.GetDirectoryName t.Assembly.Location
        let framework = Path.GetFileName(Path.GetDirectoryName dir)
        if framework.StartsWith "Microsoft." && framework.EndsWith ".App" then Some framework else None

let frameworksFor (builtins: string seq) =
    let used =
        builtins
        |> Seq.filter (fun n -> n.StartsWith "interop:")
        |> Seq.collect (fun n ->
            let parts = n.Substring("interop:".Length).Split(';')
            Seq.append [ parts[1] ] (parts[3].Split('|', StringSplitOptions.RemoveEmptyEntries)))
        |> Seq.choose frameworkOf
        |> Set.ofSeq
        |> Set.remove "Microsoft.NETCore.App"

    "Microsoft.NETCore.App" :: Set.toList used

let compile (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let dll = Path.Combine(outDir, p.Name + ".dll")
    let compiler = Compiler(p.Name)
    compiler.Compile(p, dll)
    File.WriteAllText(Path.Combine(outDir, p.Name + ".runtimeconfig.json"), runtimeConfig (frameworksFor compiler.Builtins))
    let runtimeDll = typeof<Thunk>.Assembly.Location
    File.Copy(runtimeDll, Path.Combine(outDir, Path.GetFileName runtimeDll), true)
    dll
