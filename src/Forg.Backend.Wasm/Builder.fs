/// Builds a wasm module step by step: types, imports, functions (declared first, defined later),
/// globals and string literals.
module Forg.Backend.Wasm.Builder

open System.Collections.Generic
open System.Text
open Forg.Backend.Wasm.Wasm

/// Fixed type indices. Every value is an `anyref`; these are the shapes it can have.
module T =
    /// array (mut anyref): environments, fields, arguments
    let Env = 0
    /// array (mut i8): UTF-8 strings
    let Str = 1
    /// func (env, arg) -> anyref: the body of a lambda
    let Code = 2
    /// func (env) -> anyref: the body of a thunk
    let ThunkCode = 3
    /// struct (code, env): a function value
    let Closure = 4
    /// struct (state, code, env, value): a lazy value. state 0 = not evaluated, 1 = evaluating, 2 = done
    let Thunk = 5
    /// struct (i64)
    let Int = 6
    /// struct (f64)
    let Float = 7
    /// struct (tag, name, fields, field names): records, sum types, lists, Maybe, Result
    let Data = 8
    /// struct (i32): the World
    let World = 9
    /// struct (mut anyref): Ref
    let Ref = 10
    /// func (args) -> anyref: a built-in function, given all its arguments
    let Impl = 11
    /// struct (impl, arity, args): a partly applied built-in
    let Partial = 12
    /// array (mut i32): the magnitude of a big integer, 32-bit limbs, least significant first, no leading zeros
    let Limbs = 13
    /// struct (sign, magnitude): an Int that does not fit in 64 bits. sign 1 = negative
    let Big = 14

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
      StructT [ field I32 ]
      StructT [ mutField anyref ]
      FuncT([ refOf T.Env ], [ anyref ])
      StructT [ field (refOf T.Impl); field I32; field (refOf T.Env) ]
      ArrayT(mutField I32)
      StructT [ field I32; field (refOf T.Limbs) ] ]

type Builder() =
    let types = List<CompType>(baseTypes)
    let imports = List<Import>()
    let funcs = List<string * int>()
    let bodies = Dictionary<int, ValType list * Instr list>()
    let globals = List<Global>()
    let data = List<byte[]>()
    let dataIndex = Dictionary<string, int>()
    let declared = HashSet<int>()

    /// The index of a function type, added if new.
    member _.FuncType(ps: ValType list, rs: ValType list) =
        let t = FuncT(ps, rs)

        match Seq.tryFindIndex ((=) t) types with
        | Some i -> i
        | None ->
            types.Add t
            types.Count - 1

    /// Imports must all be added before any function is declared.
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

    /// A reference to a function, for closures and thunks.
    member _.RefFunc(index: int) =
        declared.Add index |> ignore
        RefFunc index

    /// Instructions that create a new string with this text.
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

    member _.Build(exports: (string * int) list, memoryPages: int) : Module =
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
          Data = List.ofSeq data
          Exports = exports
          Declared = List.ofSeq declared }
