module Forg.Backend.Wasm.Canon

open System.Collections.Generic
open Forg.Wit
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder
open Forg.Backend.Wasm.Runtime

let cases (t: WType) : (string * WType option) list =
    match t with
    | WOption a -> [ "none", None; "some", Some a ]
    | WResult(a, e) -> [ "ok", a; "error", e ]
    | WVariant(_, cs) -> cs
    | WEnum(_, cs) -> cs |> List.map (fun c -> c, None)
    | _ -> []

let private isVariant (t: WType) =
    match t with
    | WOption _
    | WResult _
    | WVariant _
    | WEnum _ -> true
    | _ -> false

let private discSize (n: int) = if n <= 256 then 1 elif n <= 65536 then 2 else 4

let alignTo (x: int) (a: int) = (x + a - 1) / a * a

let rec alignment (t: WType) : int =
    match t with
    | WBool
    | WS8
    | WU8 -> 1
    | WS16
    | WU16 -> 2
    | WS32
    | WU32
    | WF32
    | WChar
    | WOwn _
    | WBorrow _
    | WString
    | WList _ -> 4
    | WS64
    | WU64
    | WF64 -> 8
    | WRecord(_, fs) -> fs |> List.map (snd >> alignment) |> List.fold max 1
    | WTuple ts -> ts |> List.map alignment |> List.fold max 1
    | WFlags(_, fs) -> if fs.Length <= 8 then 1 elif fs.Length <= 16 then 2 else 4
    | _ when isVariant t ->
        let cs = cases t
        max (discSize cs.Length) (caseAlignment cs)
    | _ -> 1

and private caseAlignment (cs: (string * WType option) list) =
    cs |> List.choose snd |> List.map alignment |> List.fold max 1

and size (t: WType) : int =
    match t with
    | WBool
    | WS8
    | WU8 -> 1
    | WS16
    | WU16 -> 2
    | WS32
    | WU32
    | WF32
    | WChar
    | WOwn _
    | WBorrow _ -> 4
    | WS64
    | WU64
    | WF64
    | WString
    | WList _ -> 8
    | WRecord(_, fs) -> alignTo (fieldOffsets (List.map snd fs) |> List.last |> fun (o, ft) -> o + size ft) (alignment t)
    | WTuple ts -> alignTo (fieldOffsets ts |> List.last |> fun (o, ft) -> o + size ft) (alignment t)
    | WFlags(_, fs) -> if fs.Length <= 8 then 1 elif fs.Length <= 16 then 2 else 4
    | _ when isVariant t ->
        let cs = cases t
        let payload = cs |> List.choose snd |> List.map size |> List.fold max 0
        alignTo (payloadOffset t + payload) (alignment t)
    | _ -> 0

and fieldOffsets (ts: WType list) : (int * WType) list =
    let mutable offset = 0

    [ for ft in ts do
          offset <- alignTo offset (alignment ft)
          yield offset, ft
          offset <- offset + size ft ]

and payloadOffset (t: WType) =
    let cs = cases t
    alignTo (discSize cs.Length) (caseAlignment cs)

let private join (a: ValType) (b: ValType) =
    if a = b then a
    elif (a = I32 && b = F32) || (a = F32 && b = I32) then I32
    else I64

let rec flat (t: WType) : ValType list =
    match t with
    | WS64
    | WU64 -> [ I64 ]
    | WF32 -> [ F32 ]
    | WF64 -> [ F64 ]
    | WString
    | WList _ -> [ I32; I32 ]
    | WRecord(_, fs) -> fs |> List.collect (snd >> flat)
    | WTuple ts -> ts |> List.collect flat
    | _ when isVariant t -> I32 :: joined (cases t)
    | _ -> [ I32 ]

and private joined (cs: (string * WType option) list) : ValType list =
    cs
    |> List.choose snd
    |> List.fold
        (fun (acc: ValType list) pt ->
            let f = flat pt
            let n = max acc.Length f.Length

            List.init n (fun i ->
                match List.tryItem i acc, List.tryItem i f with
                | Some a, Some b -> join a b
                | Some a, None -> a
                | None, Some b -> b
                | None, None -> I32))
        []

let MaxFlatParams = 16
let MaxFlatResults = 1

let paramsRecord (ps: (string * WType) list) = WRecord("params", ps)

let loweredType (f: WFunc) : ValType list * ValType list =
    let ps = f.Params |> List.collect (snd >> flat)
    let ps = if ps.Length > MaxFlatParams then [ I32 ] else ps

    match f.Result |> Option.map flat with
    | None -> ps, []
    | Some rs when rs.Length > MaxFlatResults -> ps @ [ I32 ], []
    | Some rs -> ps, rs

let liftedType (f: WFunc) : ValType list * ValType list =
    let ps = f.Params |> List.collect (snd >> flat)
    let ps = if ps.Length > MaxFlatParams then [ I32 ] else ps

    match f.Result |> Option.map flat with
    | None -> ps, []
    | Some rs when rs.Length > MaxFlatResults -> ps, [ I32 ]
    | Some rs -> ps, rs

let private L = LocalGet
let private S = LocalSet

let private whileLoop (cond: Instr list) (body: Instr list) =
    Block(NoResult, [ Loop(NoResult, cond @ [ I32Eqz; BrIf 1 ] @ body @ [ Br 0 ]) ])

let private zero (t: ValType) =
    match t with
    | I64 -> I64Const 0L
    | F32 -> Seq [ I32Const 0; F32ReinterpretI32 ]
    | F64 -> F64Const 0.0
    | _ -> I32Const 0

let private widen (have: ValType) (want: ValType) =
    match have, want with
    | a, b when a = b -> []
    | F32, I32 -> [ I32ReinterpretF32 ]
    | I32, I64 -> [ I64ExtendI32U ]
    | F32, I64 -> [ I32ReinterpretF32; I64ExtendI32U ]
    | F64, I64 -> [ I64ReinterpretF64 ]
    | _ -> failwithf "cannot widen %A to %A" have want

let private narrow (want: ValType) (have: ValType) =
    match want, have with
    | a, b when a = b -> []
    | I32, F32 -> [ F32ReinterpretI32 ]
    | I64, I32 -> [ I32WrapI64 ]
    | I64, F32 -> [ I32WrapI64; F32ReinterpretI32 ]
    | I64, F64 -> [ F64ReinterpretI64 ]
    | _ -> failwithf "cannot narrow %A to %A" want have

let private ctorName (t: WType) (index: int) =
    match t with
    | WOption _ -> if index = 0 then "Nothing" else "Just"
    | WResult _ -> if index = 0 then "Ok" else "Err"
    | _ -> (cases t)[index] |> fst |> pascal

let private forgTag (t: WType) (index: int) =
    match t with
    | WOption _ -> 1 - index
    | _ -> index

type Gen(b: Builder, rt: Runtime, realloc: int, firstLocal: int, context: string) =
    let locals = List<ValType>()

    let fieldsOf = [ RefCast(Idx T.Data); StructGet(T.Data, 2) ]
    let tagOf = [ RefCast(Idx T.Data); StructGet(T.Data, 0) ]
    let panic (msg: string) = b.Str msg @ [ Call rt.Panic; Unreachable ]

    member _.Local(t: ValType) =
        locals.Add t
        firstLocal + locals.Count - 1

    member _.Locals = List.ofSeq locals

    member g.Forced(v: int) =
        let d = g.Local anyref
        [ L v; Call rt.Force; S d ], d

    member _.Check(t: WType, i: int) : Instr list =
        let range lo hi =
            [ L i; I64Const lo; I64LtS; L i; I64Const hi; I64GtS; I32Or
              If(NoResult, panic (sprintf "A number given to %s does not fit in the WIT type %A." context t), []) ]

        match t with
        | WU8 -> range 0L 255L
        | WS8 -> range -128L 127L
        | WU16 -> range 0L 65535L
        | WS16 -> range -32768L 32767L
        | WU32 -> range 0L 4294967295L
        | WS32 -> range -2147483648L 2147483647L
        | WU64 -> [ L i; I64Const 0L; I64LtS; If(NoResult, panic (sprintf "A negative number was given to %s, where WIT needs a u64." context), []) ]
        | _ -> []

    member g.LowerString(v: int) =
        let s = g.Local(refNull T.Str)
        let len = g.Local I32
        let ptr = g.Local I32
        let i = g.Local I32

        [ L v; Call rt.StrOf; S s; L s; ArrayLen; S len
          I32Const 0; I32Const 0; I32Const 1; L len; Call realloc; S ptr
          I32Const 0; S i
          whileLoop [ L i; L len; I32LtS ] [ L ptr; L i; I32Add; L s; L i; ArrayGetU T.Str; I32Store8 0; L i; I32Const 1; I32Add; S i ] ],
        ptr,
        len

    member g.LowerList(e: WType, v: int) =
        let cur = g.Local anyref
        let len = g.Local I32
        let ptr = g.Local I32
        let i = g.Local I32
        let addr = g.Local I32
        let elem = g.Local anyref
        let isCons = [ L cur; Call rt.Force; S cur; L cur ] @ tagOf
        let next = [ L cur ] @ fieldsOf @ [ I32Const 1; ArrayGet T.Env; S cur ]

        [ L v; S cur; I32Const 0; S len
          whileLoop isCons ([ L len; I32Const 1; I32Add; S len ] @ next)
          I32Const 0; I32Const 0; I32Const(alignment e); L len; I32Const(size e); I32Mul; Call realloc; S ptr
          L v; S cur; I32Const 0; S i
          whileLoop
              isCons
              ([ L cur ] @ fieldsOf @ [ I32Const 0; ArrayGet T.Env; S elem; L ptr; L i; I32Const(size e); I32Mul; I32Add; S addr ]
               @ g.Store(e, elem, addr, 0)
               @ next
               @ [ L i; I32Const 1; I32Add; S i ]) ],
        ptr,
        len

    member private _.Disc(t: WType, d: int, disc: int) =
        match t with
        | WOption _ -> [ I32Const 1; L d ] @ tagOf @ [ I32Sub; S disc ]
        | _ -> [ L d ] @ tagOf @ [ S disc ]

    member g.LowerFlat(t: WType, v: int) : Instr list * int list =
        match t with
        | WBool ->
            let x = g.Local I32
            [ L v; Call rt.IsTrue; S x ], [ x ]
        | WS8
        | WU8
        | WS16
        | WU16
        | WS32
        | WU32 ->
            let i = g.Local I64
            let x = g.Local I32
            [ L v; Call rt.IntOf; S i ] @ g.Check(t, i) @ [ L i; I32WrapI64; S x ], [ x ]
        | WS64
        | WU64 ->
            let i = g.Local I64
            [ L v; Call rt.IntOf; S i ] @ g.Check(t, i), [ i ]
        | WF32 ->
            let x = g.Local F32
            [ L v; Call rt.FloatOf; F32DemoteF64; S x ], [ x ]
        | WF64 ->
            let x = g.Local F64
            [ L v; Call rt.FloatOf; S x ], [ x ]
        | WString ->
            let code, ptr, len = g.LowerString v
            code, [ ptr; len ]
        | WList e ->
            let code, ptr, len = g.LowerList(e, v)
            code, [ ptr; len ]
        | WRecord(_, fs) ->
            let force, d = g.Forced v

            let parts =
                fs
                |> List.mapi (fun i (_, ft) ->
                    let f = g.Local anyref
                    let code, ls = g.LowerFlat(ft, f)
                    [ L d ] @ fieldsOf @ [ I32Const i; ArrayGet T.Env; S f ] @ code, ls)

            force @ List.collect fst parts, List.collect snd parts
        | WOwn _
        | WBorrow _ ->
            let force, d = g.Forced v
            let x = g.Local I32
            force @ [ L d ] @ fieldsOf @ [ I32Const 0; ArrayGet T.Env; Call rt.IntOf; I32WrapI64; S x ], [ x ]
        | _ when isVariant t ->
            let cs = cases t
            let slotTypes = joined cs
            let force, d = g.Forced v
            let disc = g.Local I32
            let slots = slotTypes |> List.map g.Local
            let init = List.zip slotTypes slots |> List.collect (fun (st, s) -> [ zero st; S s ])

            let perCase =
                cs
                |> List.indexed
                |> List.collect (fun (k, (_, payload)) ->
                    match payload with
                    | None -> []
                    | Some pt ->
                        let p = g.Local anyref
                        let code, ls = g.LowerFlat(pt, p)
                        let have = flat pt

                        let store =
                            List.zip3 ls have (List.take ls.Length (List.zip slotTypes slots))
                            |> List.collect (fun (l, h, (st, s)) -> [ L l ] @ widen h st @ [ S s ])

                        [ L disc; I32Const k; I32Eq
                          If(NoResult, [ L d ] @ fieldsOf @ [ I32Const 0; ArrayGet T.Env; S p ] @ code @ store, []) ])

            force @ g.Disc(t, d, disc) @ init @ perCase, disc :: slots
        | _ -> failwithf "WIT type %A is not supported" t

    member g.Store(t: WType, v: int, addr: int, offset: int) : Instr list =
        let int32 store =
            let i = g.Local I64
            [ L v; Call rt.IntOf; S i ] @ g.Check(t, i) @ [ L addr; L i; I32WrapI64; store ]

        match t with
        | WBool -> [ L addr; L v; Call rt.IsTrue; I32Store8 offset ]
        | WS8
        | WU8 -> int32 (I32Store8 offset)
        | WS16
        | WU16 -> int32 (I32Store16 offset)
        | WS32
        | WU32 -> int32 (I32Store offset)
        | WS64
        | WU64 ->
            let i = g.Local I64
            [ L v; Call rt.IntOf; S i ] @ g.Check(t, i) @ [ L addr; L i; I64Store offset ]
        | WF32 -> [ L addr; L v; Call rt.FloatOf; F32DemoteF64; F32Store offset ]
        | WF64 -> [ L addr; L v; Call rt.FloatOf; F64Store offset ]
        | WString
        | WList _ ->
            let code, ptr, len =
                match t with
                | WList e -> g.LowerList(e, v)
                | _ -> g.LowerString v

            code @ [ L addr; L ptr; I32Store offset; L addr; L len; I32Store(offset + 4) ]
        | WRecord(_, fs) ->
            let force, d = g.Forced v

            force
            @ (List.zip fs (fieldOffsets (List.map snd fs))
               |> List.indexed
               |> List.collect (fun (i, ((_, ft), (o, _))) ->
                   let f = g.Local anyref
                   [ L d ] @ fieldsOf @ [ I32Const i; ArrayGet T.Env; S f ] @ g.Store(ft, f, addr, offset + o)))
        | WOwn _
        | WBorrow _ ->
            let force, d = g.Forced v
            force @ [ L addr; L d ] @ fieldsOf @ [ I32Const 0; ArrayGet T.Env; Call rt.IntOf; I32WrapI64; I32Store offset ]
        | _ when isVariant t ->
            let cs = cases t
            let force, d = g.Forced v
            let disc = g.Local I32

            let storeDisc =
                match discSize cs.Length with
                | 1 -> I32Store8 offset
                | 2 -> I32Store16 offset
                | _ -> I32Store offset

            force
            @ g.Disc(t, d, disc)
            @ [ L addr; L disc; storeDisc ]
            @ (cs
               |> List.indexed
               |> List.collect (fun (k, (_, payload)) ->
                   match payload with
                   | None -> []
                   | Some pt ->
                       let p = g.Local anyref

                       [ L disc; I32Const k; I32Eq
                         If(NoResult, [ L d ] @ fieldsOf @ [ I32Const 0; ArrayGet T.Env; S p ] @ g.Store(pt, p, addr, offset + payloadOffset t), []) ]))
        | _ -> failwithf "WIT type %A is not supported" t

    member g.LiftString(ptr: Instr list, len: Instr list) =
        let p = g.Local I32
        let n = g.Local I32
        let arr = g.Local(refNull T.Str)
        let i = g.Local I32

        ptr
        @ [ S p ]
        @ len
        @ [ S n; L n; ArrayNewDefault T.Str; S arr; I32Const 0; S i
            whileLoop [ L i; L n; I32LtS ] [ L arr; L i; L p; L i; I32Add; I32Load8U 0; ArraySet T.Str; L i; I32Const 1; I32Add; S i ]
            L arr ]

    member g.LiftList(e: WType, ptr: Instr list, len: Instr list) =
        let p = g.Local I32
        let i = g.Local I32
        let acc = g.Local anyref
        let addr = g.Local I32

        ptr
        @ [ S p ]
        @ len
        @ [ S i; Call rt.Nil; S acc
            whileLoop
                [ L i; I32Const 0; I32GtS ]
                ([ L i; I32Const 1; I32Sub; S i; L p; L i; I32Const(size e); I32Mul; I32Add; S addr ]
                 @ g.Load(e, addr, 0)
                 @ [ L acc; Call rt.Cons; S acc ])
            L acc ]

    member private _.Data(t: WType, index: int, fields: Instr list list) : Instr list =
        match t with
        | WRecord(name, fs) ->
            [ I32Const 0 ]
            @ b.Name(pascal name)
            @ List.concat fields
            @ [ ArrayNewFixed(T.Env, fields.Length) ]
            @ b.Names(fs |> List.map (fst >> camel))
            @ [ StructNew T.Data ]
        | WOption _ when index = 0 -> [ Call rt.Nothing ]
        | WOption _ -> fields.Head @ [ Call rt.Just ]
        | WResult _ ->
            let payload = if fields.IsEmpty then [ I32Const 0; RefI31 ] else fields.Head
            payload @ [ Call(if index = 0 then rt.Ok else rt.Err) ]
        | _ ->
            let env =
                match fields with
                | [] -> [ GlobalGet rt.EmptyEnv ]
                | f :: _ -> f @ [ Call rt.Env1 ]

            [ I32Const(forgTag t index) ] @ b.Name(ctorName t index) @ env @ [ Call rt.MkData ]

    member private _.ByCase(t: WType, disc: int, perCase: int -> Instr list) : Instr list =
        let cs = cases t

        let rec chain k =
            if k >= cs.Length then
                panic (sprintf "A value from %s has an unknown case." context)
            else
                [ L disc; I32Const k; I32Eq; If(Result anyref, perCase k, chain (k + 1)) ]

        chain 0

    member g.LiftFlat(t: WType, flats: Queue<int>) : Instr list =
        let next () = flats.Dequeue()

        let int32 (conv: Instr list) =
            let x = next ()
            [ L x ] @ conv @ [ Call rt.MkInt ]

        match t with
        | WBool -> [ L(next ()); I32Const 0; I32Ne; RefI31 ]
        | WU8 -> int32 [ I32Const 0xFF; I32And; I64ExtendI32U ]
        | WS8 -> int32 [ I32Extend8S; I64ExtendI32S ]
        | WU16 -> int32 [ I32Const 0xFFFF; I32And; I64ExtendI32U ]
        | WS16 -> int32 [ I32Extend16S; I64ExtendI32S ]
        | WU32 -> int32 [ I64ExtendI32U ]
        | WS32 -> int32 [ I64ExtendI32S ]
        | WS64 -> [ L(next ()); Call rt.MkInt ]
        | WU64 ->
            let x = next ()
            [ L x; I64Const 0L; I64LtS; If(NoResult, panic (sprintf "A u64 from %s is too large for Int on wasm." context), []); L x; Call rt.MkInt ]
        | WF32 -> [ L(next ()); F64PromoteF32; Call rt.MkFloat ]
        | WF64 -> [ L(next ()); Call rt.MkFloat ]
        | WString ->
            let p = next ()
            let n = next ()
            g.LiftString([ L p ], [ L n ])
        | WList e ->
            let p = next ()
            let n = next ()
            g.LiftList(e, [ L p ], [ L n ])
        | WRecord(_, fs) -> g.Data(t, 0, fs |> List.map (fun (_, ft) -> g.LiftFlat(ft, flats)))
        | WOwn r
        | WBorrow r ->
            [ I32Const 0 ] @ b.Name(pascal r + "$") @ [ L(next ()); I64ExtendI32U; Call rt.MkInt; Call rt.Env1; Call rt.MkData ]
        | _ when isVariant t ->
            let cs = cases t
            let disc = next ()
            let slotTypes = joined cs
            let slots = slotTypes |> List.map (fun _ -> next ())

            g.ByCase(
                t,
                disc,
                fun k ->
                    match snd cs[k] with
                    | None -> g.Data(t, k, [])
                    | Some pt ->
                        let have = flat pt
                        let temps = have |> List.map g.Local

                        let unpack =
                            List.zip3 temps have (List.take have.Length (List.zip slotTypes slots))
                            |> List.collect (fun (tmp, h, (st, s)) -> [ L s ] @ narrow st h @ [ S tmp ])

                        unpack @ g.Data(t, k, [ g.LiftFlat(pt, Queue temps) ])
            )
        | _ -> failwithf "WIT type %A is not supported" t

    member g.Load(t: WType, addr: int, offset: int) : Instr list =
        let int32 (load: Instr) (conv: Instr list) = [ L addr; load ] @ conv @ [ Call rt.MkInt ]

        match t with
        | WBool -> [ L addr; I32Load8U offset; I32Const 0; I32Ne; RefI31 ]
        | WU8 -> int32 (I32Load8U offset) [ I64ExtendI32U ]
        | WS8 -> int32 (I32Load8S offset) [ I64ExtendI32S ]
        | WU16 -> int32 (I32Load16U offset) [ I64ExtendI32U ]
        | WS16 -> int32 (I32Load16S offset) [ I64ExtendI32S ]
        | WU32 -> int32 (I32Load offset) [ I64ExtendI32U ]
        | WS32 -> int32 (I32Load offset) [ I64ExtendI32S ]
        | WS64 -> [ L addr; I64Load offset; Call rt.MkInt ]
        | WU64 ->
            [ L addr; I64Load offset; I64Const 0L; I64LtS
              If(NoResult, panic (sprintf "A u64 from %s is too large for Int on wasm." context), [])
              L addr; I64Load offset; Call rt.MkInt ]
        | WF32 -> [ L addr; F32Load offset; F64PromoteF32; Call rt.MkFloat ]
        | WF64 -> [ L addr; F64Load offset; Call rt.MkFloat ]
        | WString -> g.LiftString([ L addr; I32Load offset ], [ L addr; I32Load(offset + 4) ])
        | WList e -> g.LiftList(e, [ L addr; I32Load offset ], [ L addr; I32Load(offset + 4) ])
        | WRecord(_, fs) ->
            g.Data(t, 0, fieldOffsets (List.map snd fs) |> List.map (fun (o, ft) -> g.Load(ft, addr, offset + o)))
        | WOwn r
        | WBorrow r ->
            [ I32Const 0 ] @ b.Name(pascal r + "$") @ [ L addr; I32Load offset; I64ExtendI32U; Call rt.MkInt; Call rt.Env1; Call rt.MkData ]
        | _ when isVariant t ->
            let cs = cases t
            let disc = g.Local I32

            let loadDisc =
                match discSize cs.Length with
                | 1 -> I32Load8U offset
                | 2 -> I32Load16U offset
                | _ -> I32Load offset

            [ L addr; loadDisc; S disc ]
            @ g.ByCase(
                t,
                disc,
                fun k ->
                    match snd cs[k] with
                    | None -> g.Data(t, k, [])
                    | Some pt -> g.Data(t, k, [ g.Load(pt, addr, offset + payloadOffset t) ])
            )
        | _ -> failwithf "WIT type %A is not supported" t
