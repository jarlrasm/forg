module Forg.Backend.Wasm.Component

open System
open System.Collections.Generic
open System.IO
open System.Text
open Forg.Wit

type W() =
    let ms = new MemoryStream()

    member _.Byte(b: byte) = ms.WriteByte b
    member _.Bytes(bs: byte[]) = ms.Write(bs, 0, bs.Length)

    member w.U32(v: uint32) =
        let mutable v = v
        let mutable go = true

        while go do
            let b = byte (v &&& 0x7Fu)
            v <- v >>> 7

            if v = 0u then
                w.Byte b
                go <- false
            else
                w.Byte(b ||| 0x80uy)

    member w.S64(v: int64) =
        let mutable v = v
        let mutable go = true

        while go do
            let b = byte (v &&& 0x7FL)
            v <- v >>> 7
            let signBit = b &&& 0x40uy <> 0uy

            if (v = 0L && not signBit) || (v = -1L && signBit) then
                w.Byte b
                go <- false
            else
                w.Byte(b ||| 0x80uy)

    member w.Len(n: int) = w.U32(uint32 n)

    member w.Name(s: string) =
        let bs = Encoding.UTF8.GetBytes(s.Replace("%", ""))
        w.Len bs.Length
        w.Bytes bs

    member w.ExternName(s: string) =
        w.Byte 0x00uy
        w.Name s

    member _.ToArray() = ms.ToArray()

let private build (f: W -> unit) =
    let w = W()
    f w
    w.ToArray()

type Sort =
    | CoreFunc
    | CoreMemory
    | CoreInstance
    | CoreModule
    | Func
    | Type
    | Instance
    | Component

let private writeSort (w: W) (s: Sort) =
    match s with
    | CoreFunc ->
        w.Byte 0x00uy
        w.Byte 0x00uy
    | CoreMemory ->
        w.Byte 0x00uy
        w.Byte 0x02uy
    | CoreInstance ->
        w.Byte 0x00uy
        w.Byte 0x12uy
    | CoreModule ->
        w.Byte 0x00uy
        w.Byte 0x11uy
    | Func -> w.Byte 0x01uy
    | Type -> w.Byte 0x03uy
    | Instance -> w.Byte 0x05uy
    | Component -> w.Byte 0x04uy

type ValRef =
    | Prim of byte
    | Ref of int

let private writeVal (w: W) (v: ValRef) =
    match v with
    | Prim b -> w.Byte b
    | Ref i -> w.S64(int64 i)

let private primCode (t: WType) =
    match t with
    | WBool -> Some 0x7Fuy
    | WS8 -> Some 0x7Euy
    | WU8 -> Some 0x7Duy
    | WS16 -> Some 0x7Cuy
    | WU16 -> Some 0x7Buy
    | WS32 -> Some 0x7Auy
    | WU32 -> Some 0x79uy
    | WS64 -> Some 0x78uy
    | WU64 -> Some 0x77uy
    | WF32 -> Some 0x76uy
    | WF64 -> Some 0x75uy
    | WChar -> Some 0x74uy
    | WString -> Some 0x73uy
    | _ -> None

[<AbstractClass>]
type TypeScope() =
    let named = Dictionary<string, int>()
    let structural = Dictionary<string, int>()
    let resources = Dictionary<string, int>()

    abstract Define: byte[] -> int
    abstract Name: string * int -> int

    member _.Resources = resources
    member _.Named = named

    member s.Val(t: WType) : ValRef =
        match primCode t with
        | Some b -> Prim b
        | None ->
            match t with
            | WRecord(n, _)
            | WVariant(n, _)
            | WEnum(n, _)
            | WFlags(n, _) ->
                match named.TryGetValue n with
                | true, i -> Ref i
                | _ ->
                    let i = s.Define(s.Structure t)
                    let exported = s.Name(n, i)
                    named[n] <- exported
                    Ref exported
            | _ ->
                let key = sprintf "%A" t

                match structural.TryGetValue key with
                | true, i -> Ref i
                | _ ->
                    let i = s.Define(s.Structure t)
                    structural[key] <- i
                    Ref i

    member s.Structure(t: WType) : byte[] =
        let opt (w: W) (x: WType option) =
            match x with
            | None -> w.Byte 0x00uy
            | Some x ->
                let v = s.Val x
                w.Byte 0x01uy
                writeVal w v

        match t with
        | WRecord(_, fs) ->
            let vs = fs |> List.map (fun (n, ft) -> n, s.Val ft)

            build (fun w ->
                w.Byte 0x72uy
                w.Len vs.Length

                for n, v in vs do
                    w.Name n
                    writeVal w v)
        | WVariant(_, cs) ->
            let vs = cs |> List.map (fun (n, ct) -> n, ct |> Option.map s.Val)

            build (fun w ->
                w.Byte 0x71uy
                w.Len vs.Length

                for n, v in vs do
                    w.Name n

                    match v with
                    | None -> w.Byte 0x00uy
                    | Some v ->
                        w.Byte 0x01uy
                        writeVal w v

                    w.Byte 0x00uy)
        | WEnum(_, cs) ->
            build (fun w ->
                w.Byte 0x6Duy
                w.Len cs.Length

                for c in cs do
                    w.Name c)
        | WFlags(_, fs) ->
            build (fun w ->
                w.Byte 0x6Euy
                w.Len fs.Length

                for f in fs do
                    w.Name f)
        | WList e ->
            let v = s.Val e

            build (fun w ->
                w.Byte 0x70uy
                writeVal w v)
        | WTuple ts ->
            let vs = ts |> List.map s.Val

            build (fun w ->
                w.Byte 0x6Fuy
                w.Len vs.Length
                vs |> List.iter (writeVal w))
        | WOption e ->
            let v = s.Val e

            build (fun w ->
                w.Byte 0x6Buy
                writeVal w v)
        | WResult(a, e) ->
            let a = a |> Option.map s.Val
            let e = e |> Option.map s.Val

            build (fun w ->
                w.Byte 0x6Auy

                for x in [ a; e ] do
                    match x with
                    | None -> w.Byte 0x00uy
                    | Some v ->
                        w.Byte 0x01uy
                        writeVal w v)
        | WOwn r ->
            build (fun w ->
                w.Byte 0x69uy
                w.Len resources[r])
        | WBorrow r ->
            build (fun w ->
                w.Byte 0x68uy
                w.Len resources[r])
        | _ -> failwithf "not a defined type: %A" t

    member s.FuncType(ps: (string * WType) list, result: WType option) : int =
        let pvs = ps |> List.map (fun (n, t) -> n, s.Val t)
        let rv = result |> Option.map s.Val

        s.Define(
            build (fun w ->
                w.Byte 0x40uy
                w.Len pvs.Length

                for n, v in pvs do
                    w.Name n
                    writeVal w v

                match rv with
                | Some v ->
                    w.Byte 0x00uy
                    writeVal w v
                | None ->
                    w.Byte 0x01uy
                    w.Byte 0x00uy)
        )

type InstanceType() =
    inherit TypeScope()
    let decls = List<byte[]>()
    let mutable types = 0

    let add (bytes: byte[]) =
        decls.Add bytes
        types <- types + 1
        types - 1

    override _.Define(bytes) = add (Array.append [| 0x01uy |] bytes)

    override _.Name(name, index) =
        add (
            build (fun w ->
                w.Byte 0x04uy
                w.ExternName name
                w.Byte 0x03uy
                w.Byte 0x00uy
                w.Len index)
        )

    member s.AliasOuter(index: int) =
        add (
            build (fun w ->
                w.Byte 0x02uy
                w.Byte 0x03uy
                w.Byte 0x02uy
                w.Len 1
                w.Len index)
        )

    member s.ExportResource(name: string) =
        let i =
            add (
                build (fun w ->
                    w.Byte 0x04uy
                    w.ExternName name
                    w.Byte 0x03uy
                    w.Byte 0x01uy)
            )

        s.Resources[name] <- i
        i

    member s.UseResource(name: string, outerIndex: int) =
        let local = s.AliasOuter outerIndex
        s.Resources[name] <- s.Name(name, local)

    member s.Func(name: string, ps, result) =
        let t = s.FuncType(ps, result)

        decls.Add(
            build (fun w ->
                w.Byte 0x04uy
                w.ExternName name
                w.Byte 0x01uy
                w.Len t)
        )

    member _.Bytes =
        build (fun w ->
            w.Byte 0x42uy
            w.Len decls.Count

            for d in decls do
                w.Bytes d)

type Writer() =
    let out = W()
    let counts = Dictionary<Sort, int>()

    let next (s: Sort) =
        let n =
            match counts.TryGetValue s with
            | true, n -> n
            | _ -> 0

        counts[s] <- n + 1
        n

    let section (id: byte) (body: byte[]) =
        out.Byte id
        out.Len body.Length
        out.Bytes body

    let one (id: byte) (item: byte[]) =
        section id (Array.append (build (fun w -> w.Len 1)) item)

    member _.Next(s: Sort) = next s

    member _.Type(bytes: byte[]) =
        one 7uy bytes
        next Type

    member w.Import(name: string, sort: Sort, desc: W -> unit) =
        one 10uy (build (fun x -> x.ExternName name; desc x))
        next sort

    member w.ImportInstance(name: string, t: InstanceType) =
        let ti = w.Type t.Bytes

        w.Import(
            name,
            Instance,
            fun x ->
                x.Byte 0x05uy
                x.Len ti
        )

    member w.ImportType(name: string, eqIndex: int) =
        w.Import(
            name,
            Type,
            fun x ->
                x.Byte 0x03uy
                x.Byte 0x00uy
                x.Len eqIndex
        )

    member w.ImportFunc(name: string, typeIndex: int) =
        w.Import(
            name,
            Func,
            fun x ->
                x.Byte 0x01uy
                x.Len typeIndex
        )

    member _.AliasExport(instance: int, name: string, sort: Sort) =
        one
            6uy
            (build (fun x ->
                writeSort x sort
                x.Byte 0x00uy
                x.Len instance
                x.Name name))

        next sort

    member _.AliasCoreExport(instance: int, name: string, sort: Sort) =
        one
            6uy
            (build (fun x ->
                writeSort x sort
                x.Byte 0x01uy
                x.Len instance
                x.Name name))

        next sort

    member _.CoreModule(bytes: byte[]) =
        section 1uy bytes
        next CoreModule

    member _.NestedComponent(bytes: byte[]) =
        section 4uy bytes
        next Component

    member _.CoreInstantiate(modul: int, args: (string * int) list) =
        one
            2uy
            (build (fun x ->
                x.Byte 0x00uy
                x.Len modul
                x.Len args.Length

                for n, i in args do
                    x.Name n
                    x.Byte 0x12uy
                    x.Len i))

        next CoreInstance

    member _.CoreInline(exports: (string * Sort * int) list) =
        one
            2uy
            (build (fun x ->
                x.Byte 0x01uy
                x.Len exports.Length

                for n, s, i in exports do
                    x.Name n

                    x.Byte(
                        match s with
                        | CoreFunc -> 0x00uy
                        | CoreMemory -> 0x02uy
                        | _ -> failwith "core sort"
                    )

                    x.Len i))

        next CoreInstance

    member _.CanonLower(func: int, memory: int, realloc: int) =
        one
            8uy
            (build (fun x ->
                x.Byte 0x01uy
                x.Byte 0x00uy
                x.Len func
                x.Len 3
                x.Byte 0x00uy
                x.Byte 0x03uy
                x.Len memory
                x.Byte 0x04uy
                x.Len realloc))

        next CoreFunc

    member _.CanonLift(coreFunc: int, memory: int, realloc: int, typeIndex: int) =
        one
            8uy
            (build (fun x ->
                x.Byte 0x00uy
                x.Byte 0x00uy
                x.Len coreFunc
                x.Len 3
                x.Byte 0x00uy
                x.Byte 0x03uy
                x.Len memory
                x.Byte 0x04uy
                x.Len realloc
                x.Len typeIndex))

        next Func

    member _.ResourceDrop(typeIndex: int) =
        one
            8uy
            (build (fun x ->
                x.Byte 0x03uy
                x.Len typeIndex))

        next CoreFunc

    member _.Instantiate(comp: int, args: (string * Sort * int) list) =
        one
            5uy
            (build (fun x ->
                x.Byte 0x00uy
                x.Len comp
                x.Len args.Length

                for n, s, i in args do
                    x.Name n
                    writeSort x s
                    x.Len i))

        next Instance

    member _.InlineInstance(exports: (string * Sort * int) list) =
        one
            5uy
            (build (fun x ->
                x.Byte 0x01uy
                x.Len exports.Length

                for n, s, i in exports do
                    x.ExternName n
                    writeSort x s
                    x.Len i))

        next Instance

    member _.Export(name: string, sort: Sort, index: int, ascribed: int option) =
        one
            11uy
            (build (fun x ->
                x.ExternName name
                writeSort x sort
                x.Len index

                match ascribed with
                | None -> x.Byte 0x00uy
                | Some t ->
                    x.Byte 0x01uy

                    match sort with
                    | Type ->
                        x.Byte 0x03uy
                        x.Byte 0x00uy
                    | _ -> x.Byte 0x01uy

                    x.Len t))

        next sort

    member _.Bytes =
        Array.append [| 0x00uy; 0x61uy; 0x73uy; 0x6Duy; 0x0Duy; 0x00uy; 0x01uy; 0x00uy |] (out.ToArray())

type ComponentScope(w: Writer, importNamed: bool) =
    inherit TypeScope()

    override _.Define(bytes) = w.Type bytes

    override _.Name(name, index) =
        if importNamed then w.ImportType("import-type-" + name, index) else index

let wasiVersion = "@0.2.0"

type WasiFunc =
    { Interface: string
      Func: WFunc }

let private streamError = WVariant("stream-error", [ "last-operation-failed", Some(WOwn "error"); "closed", None ])

let wasiFuncs =
    let f i name ps result =
        { Interface = sprintf "wasi:%s%s" i wasiVersion
          Func = { Name = name; Params = ps; Result = result } }

    [ f "cli/stdout" "get-stdout" [] (Some(WOwn "output-stream"))
      f "cli/stderr" "get-stderr" [] (Some(WOwn "output-stream"))
      f "cli/stdin" "get-stdin" [] (Some(WOwn "input-stream"))
      f "io/streams" "[method]output-stream.blocking-write-and-flush" [ "self", WBorrow "output-stream"; "contents", WList WU8 ] (Some(WResult(None, Some streamError)))
      f "io/streams" "[method]input-stream.blocking-read" [ "self", WBorrow "input-stream"; "len", WU64 ] (Some(WResult(Some(WList WU8), Some streamError)))
      f "cli/exit" "exit" [ "status", WResult(None, None) ] None
      f "clocks/monotonic-clock" "subscribe-duration" [ "when", WU64 ] (Some(WOwn "pollable"))
      f "io/poll" "[method]pollable.block" [ "self", WBorrow "pollable" ] None
      f "io/poll" "poll" [ "in", WList(WBorrow "pollable") ] (Some(WList WU32))
      f "io/streams" "[method]input-stream.subscribe" [ "self", WBorrow "input-stream" ] (Some(WOwn "pollable"))
      f "clocks/monotonic-clock" "now" [] (Some WU64) ]

type WasiImports =
    { Instances: (string * int) list
      Pollable: int }

let importWasi (w: Writer) : WasiImports =
    let iface name = sprintf "wasi:%s%s" name wasiVersion

    let funcsOf name (t: InstanceType) =
        for wf in wasiFuncs |> List.filter (fun f -> f.Interface = iface name) do
            t.Func(wf.Func.Name, wf.Func.Params, wf.Func.Result)

    let errorT = InstanceType()
    errorT.ExportResource "error" |> ignore
    let errorI = w.ImportInstance(iface "io/error", errorT)
    let errorType = w.AliasExport(errorI, "error", Type)

    let pollT = InstanceType()
    pollT.ExportResource "pollable" |> ignore
    funcsOf "io/poll" pollT
    let pollI = w.ImportInstance(iface "io/poll", pollT)
    let pollable = w.AliasExport(pollI, "pollable", Type)

    let streamsT = InstanceType()
    streamsT.UseResource("error", errorType)
    streamsT.UseResource("pollable", pollable)
    streamsT.ExportResource "input-stream" |> ignore
    streamsT.ExportResource "output-stream" |> ignore
    funcsOf "io/streams" streamsT
    let streamsI = w.ImportInstance(iface "io/streams", streamsT)
    let inputStream = w.AliasExport(streamsI, "input-stream", Type)
    let outputStream = w.AliasExport(streamsI, "output-stream", Type)

    let stdio name resource outer =
        let t = InstanceType()
        t.UseResource(resource, outer)
        funcsOf name t
        name, w.ImportInstance(iface name, t)

    let stdin = stdio "cli/stdin" "input-stream" inputStream
    let stdout = stdio "cli/stdout" "output-stream" outputStream
    let stderr = stdio "cli/stderr" "output-stream" outputStream

    let exitT = InstanceType()
    funcsOf "cli/exit" exitT
    let exitI = w.ImportInstance(iface "cli/exit", exitT)

    let clockT = InstanceType()
    clockT.UseResource("pollable", pollable)
    funcsOf "clocks/monotonic-clock" clockT
    let clockI = w.ImportInstance(iface "clocks/monotonic-clock", clockT)

    { Instances =
        [ "io/error", errorI
          "io/poll", pollI
          "io/streams", streamsI
          stdin
          stdout
          stderr
          "cli/exit", exitI
          "clocks/monotonic-clock", clockI ]
        |> List.map (fun (n, i) -> iface n, i)
      Pollable = pollable }

let importInterface (w: Writer) (iface: WInterface) (funcs: WFunc list) : int =
    let t = InstanceType()

    for r in iface.Resources do
        t.ExportResource r |> ignore

    for f in funcs do
        t.Func(f.Name, f.Params, f.Result)

    w.ImportInstance(iface.FullName, t)

let exportInterface (w: Writer) (name: string) (funcs: (WFunc * int) list) : unit =
    let outer = ComponentScope(w, false)
    let typesUsed = typesOf (funcs |> List.map fst)

    for t in typesUsed do
        outer.Val t |> ignore

    let lifted = funcs |> List.map (fun (f, coreFunc) -> f, coreFunc)

    let inner = Writer()
    let importScope = ComponentScope(inner, true)

    for t in typesUsed do
        importScope.Val t |> ignore

    let importedFuncs =
        funcs
        |> List.map (fun (f, _) -> f, inner.ImportFunc("import-func-" + f.Name, importScope.FuncType(f.Params, f.Result)))

    let exportScope =
        { new TypeScope() with
            member _.Define(bytes) = inner.Type bytes
            member _.Name(_, index) = index }

    for t in typesUsed do
        let n = typeName t
        let ascribed = inner.Type(exportScope.Structure t)
        exportScope.Named[n] <- inner.Export(n, Type, importScope.Named[n], Some ascribed)

    for f, fi in importedFuncs do
        let ft = exportScope.FuncType(f.Params, f.Result)
        inner.Export(f.Name, Func, fi, Some ft) |> ignore

    let nested = w.NestedComponent inner.Bytes

    let args =
        (typesUsed |> List.map (fun t -> "import-type-" + typeName t, Type, outer.Named[typeName t]))
        @ (lifted |> List.map (fun (f, fi) -> "import-func-" + f.Name, Func, fi))

    let instance = w.Instantiate(nested, args)
    w.Export(name, Instance, instance, None) |> ignore

let liftType (w: Writer) (f: WFunc) =
    ComponentScope(w, false).FuncType(f.Params, f.Result)

let readExportNames (bytes: byte[]) : string list =
    let mutable pos = 8
    let names = List<string>()

    let u32 () =
        let mutable result = 0u
        let mutable shift = 0
        let mutable go = true

        while go do
            let b = bytes[pos]
            pos <- pos + 1
            result <- result ||| (uint32 (b &&& 0x7Fuy) <<< shift)
            shift <- shift + 7
            go <- b &&& 0x80uy <> 0uy

        int result

    while pos < bytes.Length do
        let id = bytes[pos]
        pos <- pos + 1
        let len = u32 ()
        let start = pos

        if id = 11uy then
            let count = u32 ()

            for _ in 1..count do
                pos <- pos + 1
                let n = u32 ()
                names.Add(Encoding.UTF8.GetString(bytes, pos, n))
                pos <- pos + n
                pos <- start + len

        pos <- start + len

    List.ofSeq names
