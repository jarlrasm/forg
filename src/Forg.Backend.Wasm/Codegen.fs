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

let rec private collect (pick: CExpr -> string option) (e: CExpr) : string list =
    (pick e |> Option.toList) @ (children e |> List.collect (collect pick))

let private reachableGlobals (p: Program) =
    let bodies = dict p.Globals
    let seen = HashSet<string>()

    let rec visit (n: string) =
        if bodies.ContainsKey n && seen.Add n then
            bodies[n]
            |> collect (function
                | CGlobal g -> Some g
                | _ -> None)
            |> List.iter visit

    visit "main"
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

type private Compiler(name: string, jsImports: JsImport list, jsMode: bool) =
    let b = Builder()

    let jsImportFns =
        jsImports
        |> List.mapi (fun i js ->
            let results = if js.Form = 'v' then [] else [ anyref ]
            js.Spec, b.Import("js", string i, List.replicate js.JsParams anyref, results))
        |> dict

    let rt = Runtime(b, jsMode)
    let globals = Dictionary<string, int>()
    let builtins = Dictionary<string, int>()
    let jsBuiltins = Dictionary<string, int * int>()
    let pending = Queue<unit -> unit>()

    let defineJsImpl (js: JsImport) =
        let impl = b.DeclareWithType("js:" + string jsImportFns[js.Spec], (if js.Arity = 0 then T.ThunkCode else T.Impl))
        let arg i = [ LocalGet 0; I32Const i; ArrayGet T.Env ]
        let args = List.init js.JsParams arg |> List.concat
        let save = [ GlobalGet rt.CurrentStack; LocalSet 1 ]
        let restore = [ LocalGet 1; GlobalSet rt.CurrentStack ]
        let callJs = save @ args @ [ Call jsImportFns[js.Spec] ] @ restore
        let forceWorld i = arg i @ [ Call rt.Force; Drop ]

        let body =
            match js.Form with
            | 'p' -> callJs
            | 'v' -> forceWorld js.JsParams @ callJs @ [ GlobalGet rt.WorldGlobal ]
            | _ -> forceWorld (js.JsParams + 1) @ arg js.JsParams @ callJs @ [ Call rt.Apply; GlobalGet rt.WorldGlobal; Call rt.Apply ]

        b.Define(impl, [ I32 ], body)
        impl

    let builtinGlobal (n: string) =
        match builtins.TryGetValue n with
        | true, g -> g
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

        let bodies = p.Globals |> List.map (fun (n, e) -> n, this.ThunkFn([], e))
        let start = b.Declare("_start", [], [])

        while pending.Count > 0 do
            pending.Dequeue () ()

        rt.Define()

        let builtinInit =
            builtins
            |> Seq.collect (fun (KeyValue(n, g)) ->
                let impl, arity =
                    match jsBuiltins.TryGetValue n with
                    | true, ia -> ia
                    | _ -> rt.Impl n, builtinArity[n]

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

        encode (b.Build(("_start", start) :: rt.Exports, MemoryPages))

let private nodeRunner (wasmFile: string) =
    $"""import {{ readFile }} from 'node:fs/promises';
import {{ WASI }} from 'node:wasi';
import process from 'node:process';

const wasi = new WASI({{ version: 'preview1', args: process.argv.slice(1), env: process.env, preopens: {{ '.': '.' }}, returnOnExit: true }});
const module = await WebAssembly.compile(await readFile(new URL('./{wasmFile}', import.meta.url)));
const instance = await WebAssembly.instantiate(module, wasi.getImportObject());
process.exitCode = wasi.start(instance);
"""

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

const imports = {
  wasi_snapshot_preview1: wasi.wasiImport,
  forg: {
    panic: n => { throw new ForgPanic(fromScratch(n)); },
    yield: new WebAssembly.Suspending(() => new Promise(resolve => setImmediate(resolve))),
    sleep: new WebAssembly.Suspending(ms => new Promise(resolve => setTimeout(resolve, ms)))
  },
  js: Object.fromEntries(specs.map((s, i) => [String(i), wrap(s)]))
};

const module = await WebAssembly.compile(await readFile(new URL('./__WASM__', import.meta.url)));
const instance = await WebAssembly.instantiate(module, imports);
ex = instance.exports;
wasi.initialize({ exports: { memory: ex.memory } });
const runEffect = WebAssembly.promising(ex.forg_run);
const runEff = WebAssembly.promising(ex.forg_run_eff);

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

let compileFor (host: string option) (p: Program) (outDir: string) : string =
    Directory.CreateDirectory(outDir) |> ignore
    let jsMode = host = Some "node"
    let jsImports = jsImportsOf (reachableGlobals p)
    let bytes = Compiler(p.Name, jsImports, jsMode).Compile p
    let wasm = Path.Combine(outDir, p.Name + ".wasm")
    File.WriteAllBytes(wasm, bytes)
    let runner = if jsMode then jsRunner (p.Name + ".wasm") jsImports else nodeRunner (p.Name + ".wasm")
    File.WriteAllText(Path.Combine(outDir, p.Name + ".mjs"), runner)
    wasm

let compile (p: Program) (outDir: string) : string = compileFor None p outDir
