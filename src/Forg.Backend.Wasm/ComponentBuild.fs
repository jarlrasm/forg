module Forg.Backend.Wasm.ComponentBuild

open System.Collections.Generic
open Forg.Wit
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder
open Forg.Backend.Wasm.Component

let HeapBase = Runtime.MemoryPages * 65536
let private RetPtr = 448
let private ChunkSize = 4096

let private L = LocalGet
let private S = LocalSet

let private whileLoop (cond: Instr list) (body: Instr list) =
    Block(NoResult, [ Loop(NoResult, cond @ [ I32Eqz; BrIf 1 ] @ body @ [ Br 0 ]) ])

type HostImports =
    { Realloc: int
      Mark: int
      Release: int
      Wasi: IDictionary<string, int>
      DropPollable: int }

let importHost (b: Builder) : HostImports =
    let realloc = b.Import("mem", "cabi_realloc", [ I32; I32; I32; I32 ], [ I32 ])
    let mark = b.Import("mem", "mark", [], [ I32 ])
    let release = b.Import("mem", "release", [ I32 ], [])

    let wasi =
        wasiFuncs
        |> List.map (fun wf ->
            let ps, rs = Canon.loweredType wf.Func
            wf.Func.Name, b.Import(wf.Interface, wf.Func.Name, ps, rs))
        |> dict

    let drop = b.Import("wasi:io/poll" + wasiVersion, "[resource-drop]pollable", [ I32 ], [])

    { Realloc = realloc
      Mark = mark
      Release = release
      Wasi = wasi
      DropPollable = drop }

let declareShims (b: Builder) : int list =
    Runtime.wasiPreview1 |> List.map (fun (n, ps, rs) -> b.Declare("shim:" + n, ps, rs))

let defineShims (b: Builder) (h: HostImports) (shims: int list) =
    let handle (getter: string) =
        let g = b.Global(I32, [ I32Const -1 ])
        [ GlobalGet g; I32Const -1; I32Eq; If(NoResult, [ Call h.Wasi[getter]; GlobalSet g ], []); GlobalGet g ]

    let stdout = handle "get-stdout"
    let stderr = handle "get-stderr"
    let stdin = handle "get-stdin"
    let def i locals body = b.Define(shims[i], locals, body)

    def 0 [ I32; I32; I32; I32; I32; I32; I32 ] (
        [ L 0; I32Const 1; I32Eq
          If(NoResult, stdout @ [ S 4 ], [ L 0; I32Const 2; I32Eq; If(NoResult, stderr @ [ S 4 ], [ I32Const 8; Return ]) ])
          I32Const 0; S 10; I32Const 0; S 5
          whileLoop
              [ L 5; L 2; I32LtU ]
              [ L 1; L 5; I32Const 8; I32Mul; I32Add; I32Load 0; S 6
                L 1; L 5; I32Const 8; I32Mul; I32Add; I32Load 4; S 7
                I32Const 0; S 8
                whileLoop
                    [ L 8; L 7; I32LtU ]
                    [ L 7; L 8; I32Sub; S 9
                      L 9; I32Const ChunkSize; I32GtU; If(NoResult, [ I32Const ChunkSize; S 9 ], [])
                      L 4; L 6; L 8; I32Add; L 9; I32Const RetPtr; Call h.Wasi["[method]output-stream.blocking-write-and-flush"]
                      L 8; L 9; I32Add; S 8 ]
                L 10; L 7; I32Add; S 10
                L 5; I32Const 1; I32Add; S 5 ]
          L 3; L 10; I32Store 0
          I32Const 0 ]
    )

    def 1 [ I32; I32; I32; I32; I32; I32 ] (
        [ L 0; If(NoResult, [ I32Const 8; Return ], [])
          L 1; I32Load 0; S 4; L 1; I32Load 4; S 5
          Call h.Mark; S 6
          Seq stdin; L 5; I64ExtendI32U; I32Const RetPtr; Call h.Wasi["[method]input-stream.blocking-read"]
          I32Const RetPtr; I32Load8U 0; I32Eqz
          If(
              NoResult,
              [ I32Const RetPtr; I32Load 4; S 8; I32Const RetPtr; I32Load 8; S 7
                I32Const 0; S 9
                whileLoop [ L 9; L 7; I32LtU ] [ L 4; L 9; I32Add; L 8; L 9; I32Add; I32Load8U 0; I32Store8 0; L 9; I32Const 1; I32Add; S 9 ] ],
              [ I32Const 0; S 7 ]
          )
          L 6; Call h.Release
          L 3; L 7; I32Store 0
          I32Const 0 ]
    )

    def 2 [] [ I32Const 76 ]
    def 3 [] [ I32Const 0 ]

    let subscribe =
        [ L 7; I32Load8U 8
          If(
              Result I32,
              stdin @ [ Call h.Wasi["[method]input-stream.subscribe"] ],
              [ L 7; I64Load 24; Call h.Wasi["subscribe-duration"] ]
          ) ]

    let report =
        [ I32Const RetPtr; I32Load 0; L 6; I32Const 4; I32Mul; I32Add; I32Load 0; I32Const 48; I32Mul; L 0; I32Add; S 7
          L 1; L 9; I32Const 32; I32Mul; I32Add; S 8
          L 8; L 7; I64Load 0; I64Store 0
          L 8; I32Const 0; I32Store16 8
          L 8; L 7; I32Load8U 8; I32Store8 10
          L 8; I64Const 1L; I64Store 16
          L 9; I32Const 1; I32Add; S 9 ]

    def 4 [ I32; I32; I32; I32; I32; I32 ] (
        [ L 3; I32Const 0; I32Store 0
          L 2; I32Eqz; If(NoResult, [ I32Const 0; Return ], [])
          Call h.Mark; S 4
          I32Const 0; I32Const 0; I32Const 4; L 2; I32Const 4; I32Mul; Call h.Realloc; S 5
          I32Const 0; S 6
          whileLoop
              [ L 6; L 2; I32LtU ]
              ([ L 0; L 6; I32Const 48; I32Mul; I32Add; S 7; L 5; L 6; I32Const 4; I32Mul; I32Add ]
               @ subscribe
               @ [ I32Store 0; L 6; I32Const 1; I32Add; S 6 ])
          L 5; L 2; I32Const RetPtr; Call h.Wasi["poll"]
          I32Const 0; S 6; I32Const 0; S 9
          whileLoop [ L 6; I32Const RetPtr; I32Load 4; I32LtU ] (report @ [ L 6; I32Const 1; I32Add; S 6 ])
          L 3; L 9; I32Store 0
          I32Const 0; S 6
          whileLoop [ L 6; L 2; I32LtU ] [ L 5; L 6; I32Const 4; I32Mul; I32Add; I32Load 0; Call h.DropPollable; L 6; I32Const 1; I32Add; S 6 ]
          L 4; Call h.Release
          I32Const 0 ]
    )

    def 5 [] [ L 0; I32Const 0; I32Ne; Call h.Wasi["exit"]; Unreachable ]
    def 6 [] [ L 0; I32Const 0; I32Store 0; L 1; I32Const 0; I32Store 0; I32Const 0 ]
    def 7 [] [ I32Const 8 ]
    def 8 [] [ I32Const 0 ]
    def 9 [] [ L 2; Call h.Wasi["now"]; I64Store 0; I32Const 0 ]

let memModule () : byte[] =
    let b = Builder()
    let heap = b.Global(I32, [ I32Const HeapBase ])
    let realloc = b.Declare("cabi_realloc", [ I32; I32; I32; I32 ], [ I32 ])
    let mark = b.Declare("mark", [], [ I32 ])
    let release = b.Declare("release", [ I32 ], [])

    b.Define(
        realloc,
        [ I32; I32 ],
        [ GlobalGet heap; L 2; I32Add; I32Const 1; I32Sub; I32Const 0; L 2; I32Sub; I32And; S 4
          L 4; L 3; I32Add; GlobalSet heap
          whileLoop [ GlobalGet heap; MemorySize; I32Const 16; I32Shl; I32GtU ] [ I32Const 1; MemoryGrow; Drop ]
          L 0
          If(
              NoResult,
              [ I32Const 0; S 5
                whileLoop [ L 5; L 1; I32LtU; L 5; L 3; I32LtU; I32And ] [ L 4; L 5; I32Add; L 0; L 5; I32Add; I32Load8U 0; I32Store8 0; L 5; I32Const 1; I32Add; S 5 ] ],
              []
          )
          L 4 ]
    )

    b.Define(mark, [], [ GlobalGet heap ])
    b.Define(release, [], [ L 0; GlobalSet heap ])
    encode (b.Build([ "cabi_realloc", realloc; "mark", mark; "release", release ], Runtime.MemoryPages + 1))

type CoreExport =
    { Func: WFunc
      CoreName: string }

let assemble (core: byte[]) (imports: Imported list) (exportName: string) (exports: CoreExport list) (hasRun: bool) : byte[] =
    let w = Writer()
    let wasi = importWasi w
    let wasiInstance = dict wasi.Instances

    let userFuncs = imports |> List.distinctBy (fun i -> i.Interface.FullName, i.Func.Name)

    let userInstances =
        userFuncs
        |> List.groupBy (fun i -> i.Interface.FullName)
        |> List.map (fun (name, fs) -> name, importInterface w fs.Head.Interface (fs |> List.map (fun i -> i.Func)))
        |> dict

    let memMod = w.CoreModule(memModule ())
    let mainMod = w.CoreModule core
    let memInst = w.CoreInstantiate(memMod, [])
    let memory = w.AliasCoreExport(memInst, "memory", CoreMemory)
    let realloc = w.AliasCoreExport(memInst, "cabi_realloc", CoreFunc)
    let mark = w.AliasCoreExport(memInst, "mark", CoreFunc)
    let release = w.AliasCoreExport(memInst, "release", CoreFunc)

    let lower (instance: int) (name: string) =
        let f = w.AliasExport(instance, name, Func)
        w.CanonLower(f, memory, realloc)

    let wasiLowered =
        wasiFuncs |> List.map (fun wf -> wf.Interface, (wf.Func.Name, CoreFunc, lower wasiInstance[wf.Interface] wf.Func.Name))

    let dropPollable = w.ResourceDrop wasi.Pollable

    let userLowered =
        userFuncs
        |> List.map (fun i -> i.Interface.FullName, (i.Func.Name, CoreFunc, lower userInstances[i.Interface.FullName] i.Func.Name))

    let byModule =
        (wasiLowered @ userLowered @ [ "wasi:io/poll" + wasiVersion, ("[resource-drop]pollable", CoreFunc, dropPollable) ])
        |> List.groupBy fst
        |> List.map (fun (m, items) -> m, w.CoreInline(items |> List.map snd))

    let env = w.CoreInline [ "memory", CoreMemory, memory ]
    let mem = w.CoreInline [ "cabi_realloc", CoreFunc, realloc; "mark", CoreFunc, mark; "release", CoreFunc, release ]
    let mainInst = w.CoreInstantiate(mainMod, ("env", env) :: ("mem", mem) :: byModule)

    let lifted =
        exports
        |> List.map (fun e ->
            let cf = w.AliasCoreExport(mainInst, e.CoreName, CoreFunc)
            e.Func, w.CanonLift(cf, memory, realloc, liftType w e.Func))

    if not lifted.IsEmpty then exportInterface w exportName lifted

    if hasRun then
        let run = { Name = "run"; Params = []; Result = Some(WResult(None, None)) }
        let cf = w.AliasCoreExport(mainInst, "run", CoreFunc)
        let f = w.CanonLift(cf, memory, realloc, liftType w run)
        let inst = w.InlineInstance [ "run", Func, f ]
        w.Export("wasi:cli/run" + wasiVersion, Instance, inst, None) |> ignore

    w.Bytes

let compose (providers: byte[] list) (consumer: byte[]) (consumerImports: string list) : Result<byte[], string> =
    let w = Writer()
    let wasi = importWasi w
    let wasiArgs = wasi.Instances |> List.map (fun (n, i) -> n, Instance, i)
    let available = Dictionary<string, int>()

    for p in providers do
        let c = w.NestedComponent p
        let inst = w.Instantiate(c, wasiArgs)

        for name in readExportNames p do
            available[name] <- w.AliasExport(inst, name, Instance)

    match consumerImports |> List.tryFind (available.ContainsKey >> not) with
    | Some missing -> Error missing
    | None ->
        let c = w.NestedComponent consumer
        let inst = w.Instantiate(c, wasiArgs @ (consumerImports |> List.map (fun n -> n, Instance, available[n])))

        for name in readExportNames consumer do
            let e = w.AliasExport(inst, name, Instance)
            w.Export(name, Instance, e, None) |> ignore

        Ok w.Bytes
