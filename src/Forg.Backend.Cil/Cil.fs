/// Compiles the core IR to a .NET assembly with System.Reflection.Emit.PersistedAssemblyBuilder.
///
/// Representation: every value is an `object`. Lazy values are `Thunk`s, functions are `Fn`s, data is
/// `Data`, Int is `BigInteger`, Float is `double`, Bool is `bool` and String is `string`.
/// Every lambda body and every thunk body becomes a static method that takes its captured variables
/// as an `object[]` environment.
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

let private thunkCtor = typeof<Thunk>.GetConstructor([| typeof<Func<obj[], obj>>; typeof<obj[]> |])
let private thunkEnv = typeof<Thunk>.GetField("Env")
let private force = typeof<Thunk>.GetMethod("Force")
let private closureCtor = typeof<Closure>.GetConstructor([| typeof<obj[]>; typeof<Func<obj[], obj, obj>> |])
let private fnCall = typeof<Fn>.GetMethod("Call")
let private closureCode = typeof<Closure>.GetField("Code")
let private closureEnv = typeof<Closure>.GetField("Env")
let private func2Invoke = typeof<Func<obj[], obj, obj>>.GetMethod("Invoke")
let private dataCtor = typeof<Data>.GetConstructor([| typeof<int>; typeof<string>; typeof<obj[]>; typeof<string[]> |])
let private dataTag = typeof<Data>.GetField("Tag")
let private dataFields = typeof<Data>.GetField("Fields")
let private func1Ctor = typeof<Func<obj[], obj>>.GetConstructors()[0]
let private func2Ctor = typeof<Func<obj[], obj, obj>>.GetConstructors()[0]
let private bigFromLong = typeof<BigInteger>.GetConstructor([| typeof<int64> |])
let private parseInt = typeof<Builtins>.GetMethod("ParseInt")
let private builtinGet = typeof<Builtins>.GetMethod("Get")
let private prim name = typeof<Prims>.GetMethod(name: string)
let private effect name = typeof<Effects>.GetMethod(name: string)
let private runtimeError = typeof<ForgRuntimeException>.GetConstructor([| typeof<string> |])

/// Where a variable lives inside the method being generated.
type private Location =
    | Arg
    | EnvSlot of int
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

    let newMethod (prefix: string) (parameters: Type[]) =
        methodCount <- methodCount + 1

        program.DefineMethod(
            sprintf "%s_%d" prefix methodCount,
            MethodAttributes.Private ||| MethodAttributes.Static,
            typeof<obj>,
            parameters
        )

    let builtinField (n: string) =
        match builtins.TryGetValue n with
        | true, f -> f
        | _ ->
            let f =
                program.DefineField("B_" + n.Replace(".", "_"), typeof<obj>, FieldAttributes.Private ||| FieldAttributes.Static)

            builtins[n] <- f
            f

    let loadVar (ctx: MethodCtx) (v: VarId) =
        match ctx.Vars[v] with
        | Arg -> ctx.IL.Emit(OpCodes.Ldarg_1)
        | EnvSlot i ->
            ctx.IL.Emit(OpCodes.Ldarg_0)
            ctx.IL.Emit(OpCodes.Ldc_I4, i)
            ctx.IL.Emit(OpCodes.Ldelem_Ref)
        | IlLocal l -> ctx.IL.Emit(OpCodes.Ldloc, l)

    /// Build the environment array for a closure or thunk capturing `vars`.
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

    let envVars (vars: VarId list) =
        let d = Dictionary<VarId, Location>()
        vars |> List.iteri (fun i v -> d[v] <- EnvSlot i)
        d

    member this.Emit(ctx: MethodCtx, e: CExpr) : unit =
        let il = ctx.IL

        match e with
        | CLocal v -> loadVar ctx v
        | CGlobal n -> il.Emit(OpCodes.Ldsfld, globals[n])
        | CBuiltin n -> il.Emit(OpCodes.Ldsfld, builtinField n)
        | CInt i when i >= BigInteger(Int64.MinValue) && i <= BigInteger(Int64.MaxValue) ->
            il.Emit(OpCodes.Ldc_I8, int64 i)
            il.Emit(OpCodes.Newobj, bigFromLong)
            il.Emit(OpCodes.Box, typeof<BigInteger>)
        | CInt i ->
            il.Emit(OpCodes.Ldstr, string i)
            il.Emit(OpCodes.Call, parseInt)
        | CFloat f ->
            il.Emit(OpCodes.Ldc_R8, f)
            il.Emit(OpCodes.Box, typeof<float>)
        | CString s -> il.Emit(OpCodes.Ldstr, s)
        | CBool b ->
            il.Emit(if b then OpCodes.Ldc_I4_1 else OpCodes.Ldc_I4_0)
            il.Emit(OpCodes.Box, typeof<bool>)
        | CApp(f, a) ->
            this.Emit(ctx, f)
            this.EmitLazy(ctx, a)
            il.Emit(OpCodes.Call, fnCall)
        | CLam(v, body) ->
            let free = freeVars e
            let m = this.Lambda(free, v, body)
            emitEnv ctx free
            il.Emit(OpCodes.Ldnull)
            il.Emit(OpCodes.Ldftn, m)
            il.Emit(OpCodes.Newobj, func2Ctor)
            il.Emit(OpCodes.Newobj, closureCtor)
        | CLet(binds, body) ->
            this.EmitBinds(ctx, binds)
            this.Emit(ctx, body)
        | CCon(tag, n, fieldNames, args) ->
            il.Emit(OpCodes.Ldc_I4, tag)
            il.Emit(OpCodes.Ldstr, n)
            il.Emit(OpCodes.Ldc_I4, args.Length)
            il.Emit(OpCodes.Newarr, typeof<obj>)

            args
            |> List.iteri (fun i a ->
                il.Emit(OpCodes.Dup)
                il.Emit(OpCodes.Ldc_I4, i)
                this.EmitLazy(ctx, a)
                il.Emit(OpCodes.Stelem_Ref))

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

            il.Emit(OpCodes.Newobj, dataCtor)
        | CPrim(op, args) ->
            for a in args do
                this.EmitLazy(ctx, a)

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
            this.Emit(ctx, c)
            il.Emit(OpCodes.Call, prim "IsTrue")
            il.Emit(OpCodes.Brfalse, elseLabel)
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

            for i, v in fields do
                il.Emit(OpCodes.Ldc_I4, i)
                this.EmitLazy(ctx, v)
                il.Emit(OpCodes.Call, prim "Update")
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

    /// Recursive, lazy bindings: a thunk per binding, then their environments.
    member this.EmitBinds(ctx: MethodCtx, binds: (VarId * CExpr) list) : unit =
        let il = ctx.IL
        // Allocate a thunk per binding first, then fill in environments, so bindings can refer
        // to each other (and themselves).
        let locals =
            binds
            |> List.map (fun (v, x) ->
                let free = freeVars x
                let m = this.ThunkMethod(free, x)
                let l = il.DeclareLocal(typeof<obj>)
                il.Emit(OpCodes.Ldnull)
                il.Emit(OpCodes.Ldftn, m)
                il.Emit(OpCodes.Newobj, func1Ctor)
                il.Emit(OpCodes.Ldnull)
                il.Emit(OpCodes.Newobj, thunkCtor)
                il.Emit(OpCodes.Stloc, l)
                ctx.Vars[v] <- IlLocal l
                l, free)

        for l, free in locals do
            if not free.IsEmpty then
                il.Emit(OpCodes.Ldloc, l)
                il.Emit(OpCodes.Castclass, typeof<Thunk>)
                emitEnv ctx free
                il.Emit(OpCodes.Stfld, thunkEnv)

    /// Emit `e` in tail position: every path ends with `ret`, and a call ends with a `tail.` call to the
    /// closure's code, so loops written as recursion do not grow the stack.
    member this.EmitTail(ctx: MethodCtx, e: CExpr) : unit =
        let il = ctx.IL

        match e with
        | CApp(f, a) ->
            let native = il.DefineLabel()
            let fn = il.DeclareLocal(typeof<obj>)
            this.Emit(ctx, f)
            il.Emit(OpCodes.Call, force)
            il.Emit(OpCodes.Stloc, fn)
            il.Emit(OpCodes.Ldloc, fn)
            il.Emit(OpCodes.Isinst, typeof<Closure>)
            il.Emit(OpCodes.Brfalse, native)
            il.Emit(OpCodes.Ldloc, fn)
            il.Emit(OpCodes.Castclass, typeof<Closure>)
            il.Emit(OpCodes.Ldfld, closureCode)
            il.Emit(OpCodes.Ldloc, fn)
            il.Emit(OpCodes.Castclass, typeof<Closure>)
            il.Emit(OpCodes.Ldfld, closureEnv)
            this.EmitLazy(ctx, a)
            il.Emit(OpCodes.Tailcall)
            il.Emit(OpCodes.Callvirt, func2Invoke)
            il.Emit(OpCodes.Ret)
            // A built-in function: an ordinary call.
            il.MarkLabel native
            il.Emit(OpCodes.Ldloc, fn)
            this.EmitLazy(ctx, a)
            il.Emit(OpCodes.Call, fnCall)
            il.Emit(OpCodes.Ret)
        | CIf(c, t, f) ->
            let elseLabel = il.DefineLabel()
            this.Emit(ctx, c)
            il.Emit(OpCodes.Call, prim "IsTrue")
            il.Emit(OpCodes.Brfalse, elseLabel)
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
                this.EmitTail(ctx, body)
                il.MarkLabel next

            il.Emit(OpCodes.Ldstr, "Internal error: no branch of a match applied.")
            il.Emit(OpCodes.Newobj, runtimeError)
            il.Emit(OpCodes.Throw)
        | _ ->
            this.Emit(ctx, e)
            il.Emit(OpCodes.Ret)

    /// Push `e` without evaluating it: cheap expressions directly, everything else as a thunk.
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
        | _ ->
            let free = freeVars e
            let m = this.ThunkMethod(free, e)
            ctx.IL.Emit(OpCodes.Ldnull)
            ctx.IL.Emit(OpCodes.Ldftn, m)
            ctx.IL.Emit(OpCodes.Newobj, func1Ctor)
            emitEnv ctx free
            ctx.IL.Emit(OpCodes.Newobj, thunkCtor)

    /// Test the (forced) value in `value` against a pattern, binding variables; jump to `fail` on mismatch.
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
            il.Emit(OpCodes.Call, prim "Equal")
            il.Emit(OpCodes.Brfalse, fail)
        | CPString s ->
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Ldstr, s)
            il.Emit(OpCodes.Call, prim "Equal")
            il.Emit(OpCodes.Brfalse, fail)
        | CPCon(tag, _, args) ->
            il.Emit(OpCodes.Ldloc, value)
            il.Emit(OpCodes.Castclass, typeof<Data>)
            il.Emit(OpCodes.Ldfld, dataTag)
            il.Emit(OpCodes.Ldc_I4, tag)
            il.Emit(OpCodes.Bne_Un, fail)

            args
            |> List.iteri (fun i sub ->
                let loadField () =
                    il.Emit(OpCodes.Ldloc, value)
                    il.Emit(OpCodes.Castclass, typeof<Data>)
                    il.Emit(OpCodes.Ldfld, dataFields)
                    il.Emit(OpCodes.Ldc_I4, i)
                    il.Emit(OpCodes.Ldelem_Ref)

                match sub with
                | CPAny -> ()
                | CPBind v ->
                    // Bind without forcing: the field stays lazy.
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

    member this.Lambda(free: VarId list, param: VarId, body: CExpr) : MethodInfo =
        let m = newMethod "lambda" [| typeof<obj[]>; typeof<obj> |]
        let vars = envVars free
        vars[param] <- Arg
        let ctx = { IL = m.GetILGenerator(); Vars = vars }
        this.EmitTail(ctx, body)
        m

    member this.ThunkMethod(free: VarId list, body: CExpr) : MethodInfo =
        let m = newMethod "thunk" [| typeof<obj[]> |]
        let ctx = { IL = m.GetILGenerator(); Vars = envVars free }
        this.Emit(ctx, body)
        ctx.IL.Emit(OpCodes.Ret)
        m

    member this.Compile(p: Program, outputPath: string) =
        for n, _ in p.Globals do
            globals[n] <- program.DefineField("G_" + n, typeof<obj>, FieldAttributes.Public ||| FieldAttributes.Static)

        // Each global is a thunk, created in the static constructor.
        let bodies = p.Globals |> List.map (fun (n, e) -> n, this.ThunkMethod([], e))

        let cctor = program.DefineTypeInitializer()
        let il = cctor.GetILGenerator()

        for KeyValue(n, f) in builtins do
            il.Emit(OpCodes.Ldstr, n)
            il.Emit(OpCodes.Call, builtinGet)
            il.Emit(OpCodes.Stsfld, f)

        for n, m in bodies do
            il.Emit(OpCodes.Ldnull)
            il.Emit(OpCodes.Ldftn, m)
            il.Emit(OpCodes.Newobj, func1Ctor)
            il.Emit(OpCodes.Ldnull)
            il.Emit(OpCodes.Newobj, thunkCtor)
            il.Emit(OpCodes.Stsfld, globals[n])

        il.Emit(OpCodes.Ret)

        let main =
            program.DefineMethod("Main", MethodAttributes.Public ||| MethodAttributes.Static, typeof<int>, [| typeof<string[]> |])

        let mil = main.GetILGenerator()
        mil.Emit(OpCodes.Ldsfld, globals["main"])
        mil.Emit(OpCodes.Ldarg_0)
        mil.Emit(OpCodes.Call, effect "RunMain")
        mil.Emit(OpCodes.Ret)

        program.CreateType() |> ignore

        let metadata, ilStream, fieldData = assembly.GenerateMetadata()
        let header = PEHeaderBuilder(imageCharacteristics = Characteristics.ExecutableImage)

        let pe =
            ManagedPEBuilder(
                header = header,
                metadataRootBuilder = MetadataRootBuilder(metadata),
                ilStream = ilStream,
                mappedFieldData = fieldData,
                entryPoint = MetadataTokens.MethodDefinitionHandle(main.MetadataToken)
            )

        let blob = BlobBuilder()
        pe.Serialize(blob) |> ignore
        use fs = File.Create(outputPath)
        blob.WriteContentTo(fs)


let private runtimeConfig =
    """{
  "runtimeOptions": {
    "tfm": "net10.0",
    "framework": { "name": "Microsoft.NETCore.App", "version": "10.0.0" }
  }
}"""

/// Compile a program to `<outDir>/<name>.dll`, with the runtime library and a runtimeconfig next to it.
/// Run it with `dotnet <name>.dll`.
let compile (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let dll = Path.Combine(outDir, p.Name + ".dll")
    Compiler(p.Name).Compile(p, dll)
    File.WriteAllText(Path.Combine(outDir, p.Name + ".runtimeconfig.json"), runtimeConfig)
    let runtimeDll = typeof<Thunk>.Assembly.Location
    File.Copy(runtimeDll, Path.Combine(outDir, Path.GetFileName runtimeDll), true)
    dll
