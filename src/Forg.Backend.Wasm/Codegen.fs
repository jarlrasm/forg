/// Compiles the core IR to a WasmGC module that runs with WASI preview 1 (wasmtime, Node).
module Forg.Backend.Wasm.Codegen

open System
open System.Collections.Generic
open System.IO
open System.Numerics
open Forg.Core
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder
open Forg.Backend.Wasm.Runtime

/// Something the program uses that the wasm target does not have: a message, and the name used
/// (a built-in, or "import" for .NET imports), so the error can point at it.
exception NotOnWasm of string * string option

/// Where a variable lives in the function being generated.
type private Location =
    | Arg
    | EnvSlot of int
    | Local of int

type private Fn =
    { Vars: Dictionary<VarId, Location>
      Locals: List<ValType>
      /// Number of parameters (locals are numbered after them).
      Params: int }

    member f.NewLocal(t: ValType) =
        f.Locals.Add t
        f.Params + f.Locals.Count - 1

type private Compiler(name: string) =
    let b = Builder()
    let rt = Runtime(b)
    let globals = Dictionary<string, int>()
    let builtins = Dictionary<string, int>()
    let pending = Queue<unit -> unit>()

    let builtinGlobal (n: string) =
        match builtins.TryGetValue n with
        | true, g -> g
        | _ ->
            if n.StartsWith "interop:" then
                raise (NotOnWasm("Imported .NET members (`import dotnet`) are not available on wasm.", Some "import"))

            if not (builtinArity.ContainsKey n) then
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
        | CInt i when i >= BigInteger(Int64.MinValue) && i <= BigInteger(Int64.MaxValue) -> [ I64Const(int64 i); StructNew T.Int ]
        | CInt i ->
            // A big literal: sign and 32-bit limbs, least significant first.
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
        | CApp(fn, a) -> this.Expr(f, fn) @ this.Lazy(f, a) @ [ Call rt.Apply ]
        | CLam(v, body) ->
            let free = freeVars e
            let index = this.Lambda(free, v, body)
            [ b.RefFunc index ] @ envOf f free @ [ StructNew T.Closure ]
        | CLet(binds, body) ->
            // A thunk per binding first, then their environments, so they can refer to each other.
            let locals =
                binds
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

            create @ fill @ this.Expr(f, body)
        | CCon(tag, n, fieldNames, args) ->
            let fields =
                match args with
                | [] -> [ GlobalGet rt.EmptyEnv ]
                | _ -> (args |> List.collect (fun a -> this.Lazy(f, a))) @ [ ArrayNewFixed(T.Env, args.Length) ]

            let names =
                match fieldNames with
                | None -> [ RefNull(Idx T.Env) ]
                | Some ns -> (ns |> List.collect b.Str) @ [ ArrayNewFixed(T.Env, ns.Length) ]

            [ I32Const tag ] @ b.Str n @ fields @ names @ [ StructNew T.Data ]
        | CPrim(op, args) ->
            (args |> List.collect (fun a -> this.Lazy(f, a))) @ [ Call(rt.Prim(sprintf "%A" op)) ]
        | CIf(c, t, e) ->
            this.Expr(f, c) @ [ Call rt.IsTrue; If(Result anyref, this.Expr(f, t), this.Expr(f, e)) ]
        | CMatch(s, arms) ->
            let value = f.NewLocal anyref

            let armCode =
                arms
                |> List.map (fun (pat, body) ->
                    // Inside the arm's block: `br 0` tries the next arm, `br 1` leaves the match with a value.
                    Block(NoResult, this.Test(f, value, pat) @ this.Expr(f, body) @ [ Br 1 ]))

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

    /// `e` in tail position: a call becomes `return_call_ref` to the closure's code, so loops written as
    /// recursion do not grow the stack.
    member this.Tail(f: Fn, e: CExpr) : Instr list =
        match e with
        | CApp(fn, a) ->
            let closure = f.NewLocal(refNull T.Closure)

            this.Expr(f, fn)
            @ [ Call rt.Force; RefCast(Idx T.Closure); LocalTee closure; StructGet(T.Closure, 1) ]
            @ this.Lazy(f, a)
            @ [ LocalGet closure; StructGet(T.Closure, 0); ReturnCallRef T.Code ]
        | CIf(c, t, e) -> this.Expr(f, c) @ [ Call rt.IsTrue; If(Result anyref, this.Tail(f, t), this.Tail(f, e)) ]
        | CLet(binds, body) ->
            // The bindings as for an ordinary let, then the body in tail position.
            match this.Expr(f, CLet(binds, CBool false)) |> List.rev with
            | _ :: _ :: bindsRev -> (List.rev bindsRev) @ this.Tail(f, body)
            | _ -> this.Expr(f, e)
        | CMatch(s, arms) ->
            let value = f.NewLocal anyref

            let armCode =
                arms |> List.map (fun (pat, body) -> Block(NoResult, this.Test(f, value, pat) @ this.Tail(f, body) @ [ Br 1 ]))

            this.Expr(f, s)
            @ [ Call rt.Force
                LocalSet value
                Block(Result anyref, armCode @ b.Str "Internal error: no branch of a match applied." @ [ Call rt.Panic; Unreachable ]) ]
        | _ -> this.Expr(f, e)

    /// Push `e` without evaluating it: cheap expressions directly, everything else as a thunk.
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
        | CCon(_, _, _, []) -> this.Expr(f, e)
        | CForce _ -> this.Expr(f, e)
        | _ ->
            let free = freeVars e
            let index = this.ThunkFn(free, e)
            [ b.RefFunc index ] @ envOf f free @ [ Call rt.MkThunk ]

    /// Test the forced value in local `value`; `br 0` (out of the arm's block) when it does not match.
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
                       // Bind without forcing: the field stays lazy.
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

    member this.ThunkFn(free: VarId list, body: CExpr) : int =
        let index = b.DeclareWithType("thunk", T.ThunkCode)

        pending.Enqueue(fun () ->
            let f = { Vars = envVars free; Locals = List(); Params = 1 }
            let code = this.Expr(f, body)
            b.Define(index, List.ofSeq f.Locals, code))

        index

    member this.Compile(p: Program) : byte[] =
        for n, _ in p.Globals do
            globals[n] <- b.Global(anyref, [ RefNull Any ])

        let bodies = p.Globals |> List.map (fun (n, e) -> n, this.ThunkFn([], e))
        let start = b.Declare("_start", [], [])

        // Generate function bodies until no new functions appear.
        while pending.Count > 0 do
            pending.Dequeue () ()

        rt.Define()

        let builtinInit =
            builtins
            |> Seq.collect (fun (KeyValue(n, g)) ->
                [ b.RefFunc rt.BuiltinStep
                  b.RefFunc(rt.Impl n)
                  I32Const builtinArity[n]
                  I32Const 0
                  ArrayNewDefault T.Env
                  StructNew T.Partial
                  ArrayNewFixed(T.Env, 1)
                  StructNew T.Closure
                  GlobalSet g ])
            |> List.ofSeq

        let globalInit =
            bodies
            |> List.collect (fun (n, index) ->
                [ I32Const 0; b.RefFunc index; RefNull(Idx T.Env); RefNull Any; StructNew T.Thunk; GlobalSet globals[n] ])

        b.Define(
            start,
            [],
            rt.Init
            @ builtinInit
            @ globalInit
            @ [ GlobalGet globals["main"]; GlobalGet rt.WorldGlobal; Call rt.Apply; Call rt.Force; Drop ]
        )

        encode (b.Build([ "_start", start ], MemoryPages))

/// A Node.js script that runs the module with WASI.
let private nodeRunner (wasmFile: string) =
    $"""import {{ readFile }} from 'node:fs/promises';
import {{ WASI }} from 'node:wasi';
import process from 'node:process';

const wasi = new WASI({{ version: 'preview1', args: process.argv.slice(1), env: process.env, preopens: {{ '.': '.' }}, returnOnExit: true }});
const module = await WebAssembly.compile(await readFile(new URL('./{wasmFile}', import.meta.url)));
const instance = await WebAssembly.instantiate(module, wasi.getImportObject());
process.exitCode = wasi.start(instance);
"""

/// Compile a program to `<outDir>/<name>.wasm`, with a Node runner `<name>.mjs` next to it.
/// Run it with `wasmtime run --dir . <name>.wasm` or `node --no-warnings <name>.mjs`.
let compile (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let bytes = Compiler(p.Name).Compile p
    let wasm = Path.Combine(outDir, p.Name + ".wasm")
    File.WriteAllBytes(wasm, bytes)
    File.WriteAllText(Path.Combine(outDir, p.Name + ".mjs"), nodeRunner (p.Name + ".wasm"))
    wasm
