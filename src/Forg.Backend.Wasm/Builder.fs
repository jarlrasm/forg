module Forg.Backend.Wasm.Builder

open System.Collections.Generic
open System.Text
open Forg.Backend.Wasm.Wasm

module T =
    let Env = 0
    let Str = 1
    let Code = 2
    let ThunkCode = 3
    let Closure = 4
    let Thunk = 5
    let Int = 6
    let Float = 7
    let Data = 8
    let World = 9
    let Ref = 10
    let Impl = 11
    let Partial = 12
    let Limbs = 13
    let Big = 14
    let Node = 15
    let NodeList = 16
    let CallInfo = 17
    let Cleanups = 18

let private baseTypes: CompType list =
    [ ArrayT(mutField anyref)
      ArrayT { Storage = I8; Mutable = true }
      FuncT([ refNull T.Env; anyref ], [ anyref ])
      FuncT([ refNull T.Env ], [ anyref ])
      StructT [ field (refOf T.Code); field (refNull T.Env) ]
      StructT [ mutField I32; mutField (refNull T.ThunkCode); mutField (refNull T.Env); mutField anyref ]
      StructT [ field I64 ]
      StructT [ field F64 ]
      StructT [ field I32; field (refOf T.Str); field (refNull T.Env); field (refNull T.Env) ]
      StructT [ field (refNull T.Node); field (refNull T.NodeList); field (refNull T.CallInfo) ]
      StructT [ mutField anyref ]
      FuncT([ refOf T.Env ], [ anyref ])
      StructT [ field (refOf T.Impl); field I32; field (refOf T.Env) ]
      ArrayT(mutField I32)
      StructT [ field I32; field (refOf T.Limbs) ]
      StructT
          [ mutField I32
            mutField I32
            mutField (refNull T.NodeList)
            field I32
            field (refNull T.Env)
            mutField anyref
            mutField I32
            mutField I64
            mutField (refNull T.CallInfo) ]
      StructT [ field (refNull T.Node); mutField (refNull T.NodeList) ]
      StructT [ field I32; mutField anyref; mutField I32; mutField (refNull T.Cleanups); mutField (refNull T.Node) ]
      StructT [ field anyref; field (refNull T.Cleanups) ] ]

type Builder() =
    let types = List<CompType>(baseTypes)
    let imports = List<Import>()
    let funcs = List<string * int>()
    let bodies = Dictionary<int, ValType list * Instr list>()
    let globals = List<Global>()
    let data = List<byte[]>()
    let dataIndex = Dictionary<string, int>()
    let declared = HashSet<int>()
    let tags = List<int>()
    let names = Dictionary<string, int>()
    let nameLists = Dictionary<string list, int>()

    let constant (t: ValType) (init: Instr list) =
        globals.Add { Type = t; Mutable = false; Init = init }
        globals.Count - 1

    member _.FuncType(ps: ValType list, rs: ValType list) =
        let t = FuncT(ps, rs)

        match Seq.tryFindIndex ((=) t) types with
        | Some i -> i
        | None ->
            types.Add t
            types.Count - 1

    member b.Import(modul: string, name: string, ps: ValType list, rs: ValType list) =
        if funcs.Count > 0 then failwith "imports must come before functions"
        imports.Add { Module = modul; Name = name; Type = b.FuncType(ps, rs) }
        imports.Count - 1

    member b.Declare(name: string, ps: ValType list, rs: ValType list) =
        funcs.Add(name, b.FuncType(ps, rs))
        imports.Count + funcs.Count - 1

    member _.DeclareWithType(name: string, typ: int) =
        funcs.Add(name, typ)
        imports.Count + funcs.Count - 1

    member _.Define(index: int, locals: ValType list, body: Instr list) = bodies[index] <- (locals, body)

    member _.Global(t: ValType, init: Instr list) =
        globals.Add { Type = t; Mutable = true; Init = init }
        globals.Count - 1

    member b.Tag(ps: ValType list) =
        tags.Add(b.FuncType(ps, []))
        tags.Count - 1

    member _.RefFunc(index: int) =
        declared.Add index |> ignore
        RefFunc index

    member _.Name(s: string) : Instr list =
        match names.TryGetValue s with
        | true, g -> [ GlobalGet g ]
        | _ ->
            let bytes = Encoding.UTF8.GetBytes s
            let g = constant (refOf T.Str) ([ for x in bytes -> I32Const(int x) ] @ [ ArrayNewFixed(T.Str, bytes.Length) ])
            names[s] <- g
            [ GlobalGet g ]

    member b.Names(ns: string list) : Instr list =
        match nameLists.TryGetValue ns with
        | true, g -> [ GlobalGet g ]
        | _ ->
            let init = (ns |> List.collect b.Name) @ [ ArrayNewFixed(T.Env, ns.Length) ]
            let g = constant (refOf T.Env) init
            nameLists[ns] <- g
            [ GlobalGet g ]

    member _.Str(s: string) : Instr list =
        let bytes = Encoding.UTF8.GetBytes s

        let index =
            match dataIndex.TryGetValue s with
            | true, i -> i
            | _ ->
                data.Add bytes
                dataIndex[s] <- data.Count - 1
                data.Count - 1

        [ I32Const 0; I32Const bytes.Length; ArrayNewData(T.Str, index) ]

    member _.Build(exports: (string * int) list, memoryPages: int, ?importMemory: bool) : Module =
        let functions =
            funcs
            |> Seq.mapi (fun i (name, typ) ->
                let index = imports.Count + i

                let locals, body =
                    match bodies.TryGetValue index with
                    | true, lb -> lb
                    | _ -> failwithf "function %s was declared but not defined" name

                { Name = name
                  Type = typ
                  Locals = locals
                  Body = body })
            |> List.ofSeq

        { Types = List.ofSeq types
          RecGroupSize = baseTypes.Length
          Imports = List.ofSeq imports
          Functions = functions
          Globals = List.ofSeq globals
          MemoryPages = memoryPages
          ImportMemory = defaultArg importMemory false
          Data = List.ofSeq data
          Exports = exports
          Declared = List.ofSeq declared
          Tags = List.ofSeq tags }
