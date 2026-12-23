module Forg.Backend.Wasm.Wasm

open System
open System.IO
open System.Text

type HeapType =
    | Any
    | Eq
    | I31
    | StructH
    | ArrayH
    | Func
    | Extern
    | NoneH
    | Idx of int

type ValType =
    | I32
    | I64
    | F32
    | F64
    | Ref of nullable: bool * HeapType

let anyref = Ref(true, Any)
let refNull t = Ref(true, Idx t)
let refOf t = Ref(false, Idx t)

type StorageType =
    | Val of ValType
    | I8

type FieldType = { Storage: StorageType; Mutable: bool }

let field t = { Storage = Val t; Mutable = false }
let mutField t = { Storage = Val t; Mutable = true }

type CompType =
    | StructT of FieldType list
    | ArrayT of FieldType
    | FuncT of ValType list * ValType list

type BlockType =
    | NoResult
    | Result of ValType

type Catch = CatchTag of tag: int * label: int

type Instr =
    | Seq of Instr list
    | Unreachable
    | Nop
    | Block of BlockType * Instr list
    | Loop of BlockType * Instr list
    | If of BlockType * Instr list * Instr list
    | Br of int
    | BrIf of int
    | Return
    | Throw of int
    | TryTable of BlockType * Catch list * Instr list
    | Call of int
    | CallRef of int
    | ReturnCall of int
    | ReturnCallRef of int
    | Drop
    | Select
    | LocalGet of int
    | LocalSet of int
    | LocalTee of int
    | GlobalGet of int
    | GlobalSet of int
    | I32Load8U of offset: int
    | I32Load of offset: int
    | I64Load of offset: int
    | I32Store8 of offset: int
    | I32Store of offset: int
    | I64Store of offset: int
    | MemorySize
    | MemoryGrow
    | I32Load8S of offset: int
    | I32Load16S of offset: int
    | I32Load16U of offset: int
    | F32Load of offset: int
    | F64Load of offset: int
    | I32Store16 of offset: int
    | F32Store of offset: int
    | F64Store of offset: int
    | I32Const of int
    | I64Const of int64
    | F64Const of float
    | I32Eqz
    | I32Clz
    | I32Eq
    | I32Ne
    | I32LtS
    | I32LtU
    | I32GtS
    | I32GtU
    | I32LeS
    | I32LeU
    | I32GeS
    | I32GeU
    | I64Eqz
    | I64Eq
    | I64Ne
    | I64LtS
    | I64LtU
    | I64GtS
    | I64GtU
    | I64LeS
    | I64LeU
    | I64GeS
    | I64GeU
    | F64Eq
    | F64Ne
    | F64Lt
    | F64Gt
    | F64Le
    | F64Ge
    | I32Add
    | I32Sub
    | I32Mul
    | I32DivU
    | I32RemU
    | I32And
    | I32Or
    | I32Xor
    | I32Shl
    | I32ShrU
    | I64Add
    | I64Sub
    | I64Mul
    | I64DivS
    | I64RemS
    | I64DivU
    | I64RemU
    | I64And
    | I64Or
    | I64Xor
    | I64Shl
    | I64ShrS
    | I64ShrU
    | F64Abs
    | F64Neg
    | F64Ceil
    | F64Floor
    | F64Trunc
    | F64Nearest
    | F64Sqrt
    | F64Add
    | F64Sub
    | F64Mul
    | F64Div
    | I32WrapI64
    | I64ExtendI32S
    | I64ExtendI32U
    | I64TruncF64S
    | F64ConvertI64S
    | F64ConvertI64U
    | I64ReinterpretF64
    | F64ReinterpretI64
    | F32DemoteF64
    | F64PromoteF32
    | I32ReinterpretF32
    | F32ReinterpretI32
    | I32Extend8S
    | I32Extend16S
    | RefNull of HeapType
    | RefIsNull
    | RefFunc of int
    | RefEq
    | RefAsNonNull
    | StructNew of int
    | StructGet of typ: int * field: int
    | StructSet of typ: int * field: int
    | ArrayNew of int
    | ArrayNewDefault of int
    | ArrayNewFixed of typ: int * count: int
    | ArrayNewData of typ: int * data: int
    | ArrayGet of int
    | ArrayGetU of int
    | ArraySet of int
    | ArrayLen
    | ArrayCopy of dst: int * src: int
    | RefTest of HeapType
    | RefTestNull of HeapType
    | RefCast of HeapType
    | RefCastNull of HeapType
    | RefI31
    | AnyConvertExtern
    | ExternConvertAny
    | I31GetS
    | I31GetU

type Import =
    { Module: string
      Name: string
      Type: int }

type Function =
    { Name: string
      Type: int
      Locals: ValType list
      Body: Instr list }

type Global =
    { Type: ValType
      Mutable: bool
      Init: Instr list }

type Module =
    { Types: CompType list
      RecGroupSize: int
      Imports: Import list
      Functions: Function list
      Globals: Global list
      MemoryPages: int
      ImportMemory: bool
      Data: byte[] list
      Exports: (string * int) list
      Declared: int list
      Tags: int list }

type private Writer() =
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

    member w.S32(v: int) = w.S64(int64 v)
    member w.Len(n: int) = w.U32(uint32 n)

    member w.Name(s: string) =
        let bs = Encoding.UTF8.GetBytes s
        w.Len bs.Length
        w.Bytes bs

    member _.ToArray() = ms.ToArray()

let private heapType (w: Writer) (h: HeapType) =
    match h with
    | Any -> w.Byte 0x6Euy
    | Eq -> w.Byte 0x6Duy
    | I31 -> w.Byte 0x6Cuy
    | StructH -> w.Byte 0x6Buy
    | ArrayH -> w.Byte 0x6Auy
    | Func -> w.Byte 0x70uy
    | Extern -> w.Byte 0x6Fuy
    | NoneH -> w.Byte 0x71uy
    | Idx i -> w.S64(int64 i)

let private valType (w: Writer) (t: ValType) =
    match t with
    | I32 -> w.Byte 0x7Fuy
    | I64 -> w.Byte 0x7Euy
    | F32 -> w.Byte 0x7Duy
    | F64 -> w.Byte 0x7Cuy
    | Ref(nullable, h) ->
        w.Byte(if nullable then 0x63uy else 0x64uy)
        heapType w h

let private fieldType (w: Writer) (f: FieldType) =
    match f.Storage with
    | Val t -> valType w t
    | I8 -> w.Byte 0x78uy

    w.Byte(if f.Mutable then 1uy else 0uy)

let private blockType (w: Writer) (b: BlockType) =
    match b with
    | NoResult -> w.Byte 0x40uy
    | Result t -> valType w t

let private gc (w: Writer) (op: int) =
    w.Byte 0xFBuy
    w.U32(uint32 op)

let rec private instr (w: Writer) (i: Instr) =
    let op (b: int) = w.Byte(byte b)
    let mem align offset =
        w.U32 align
        w.U32(uint32 offset)

    match i with
    | Seq is -> List.iter (instr w) is
    | Unreachable -> op 0x00
    | Nop -> op 0x01
    | Block(bt, body) ->
        op 0x02
        blockType w bt
        List.iter (instr w) body
        op 0x0B
    | Loop(bt, body) ->
        op 0x03
        blockType w bt
        List.iter (instr w) body
        op 0x0B
    | If(bt, t, e) ->
        op 0x04
        blockType w bt
        List.iter (instr w) t

        if not e.IsEmpty then
            op 0x05
            List.iter (instr w) e

        op 0x0B
    | Br d ->
        op 0x0C
        w.U32(uint32 d)
    | BrIf d ->
        op 0x0D
        w.U32(uint32 d)
    | Return -> op 0x0F
    | Throw t ->
        op 0x08
        w.U32(uint32 t)
    | TryTable(bt, catches, body) ->
        op 0x1F
        blockType w bt
        w.Len catches.Length

        for CatchTag(t, l) in catches do
            w.Byte 0x00uy
            w.U32(uint32 t)
            w.U32(uint32 l)

        List.iter (instr w) body
        op 0x0B
    | Call f ->
        op 0x10
        w.U32(uint32 f)
    | CallRef t ->
        op 0x14
        w.U32(uint32 t)
    | ReturnCall f ->
        op 0x12
        w.U32(uint32 f)
    | ReturnCallRef t ->
        op 0x15
        w.U32(uint32 t)
    | Drop -> op 0x1A
    | Select -> op 0x1B
    | LocalGet n ->
        op 0x20
        w.U32(uint32 n)
    | LocalSet n ->
        op 0x21
        w.U32(uint32 n)
    | LocalTee n ->
        op 0x22
        w.U32(uint32 n)
    | GlobalGet n ->
        op 0x23
        w.U32(uint32 n)
    | GlobalSet n ->
        op 0x24
        w.U32(uint32 n)
    | I32Load o ->
        op 0x28
        mem 2u o
    | I64Load o ->
        op 0x29
        mem 3u o
    | I32Load8U o ->
        op 0x2D
        mem 0u o
    | I32Store o ->
        op 0x36
        mem 2u o
    | I64Store o ->
        op 0x37
        mem 3u o
    | I32Store8 o ->
        op 0x3A
        mem 0u o
    | I32Load8S o ->
        op 0x2C
        mem 0u o
    | I32Load16S o ->
        op 0x2E
        mem 1u o
    | I32Load16U o ->
        op 0x2F
        mem 1u o
    | F32Load o ->
        op 0x2A
        mem 2u o
    | F64Load o ->
        op 0x2B
        mem 3u o
    | I32Store16 o ->
        op 0x3B
        mem 1u o
    | F32Store o ->
        op 0x38
        mem 2u o
    | F64Store o ->
        op 0x39
        mem 3u o
    | MemorySize ->
        op 0x3F
        op 0x00
    | MemoryGrow ->
        op 0x40
        op 0x00
    | I32Const v ->
        op 0x41
        w.S32 v
    | I64Const v ->
        op 0x42
        w.S64 v
    | F64Const v ->
        op 0x44
        w.Bytes(BitConverter.GetBytes v)
    | I32Eqz -> op 0x45
    | I32Clz -> op 0x67
    | I32Eq -> op 0x46
    | I32Ne -> op 0x47
    | I32LtS -> op 0x48
    | I32LtU -> op 0x49
    | I32GtS -> op 0x4A
    | I32GtU -> op 0x4B
    | I32LeS -> op 0x4C
    | I32LeU -> op 0x4D
    | I32GeS -> op 0x4E
    | I32GeU -> op 0x4F
    | I64Eqz -> op 0x50
    | I64Eq -> op 0x51
    | I64Ne -> op 0x52
    | I64LtS -> op 0x53
    | I64LtU -> op 0x54
    | I64GtS -> op 0x55
    | I64GtU -> op 0x56
    | I64LeS -> op 0x57
    | I64LeU -> op 0x58
    | I64GeS -> op 0x59
    | I64GeU -> op 0x5A
    | F64Eq -> op 0x61
    | F64Ne -> op 0x62
    | F64Lt -> op 0x63
    | F64Gt -> op 0x64
    | F64Le -> op 0x65
    | F64Ge -> op 0x66
    | I32Add -> op 0x6A
    | I32Sub -> op 0x6B
    | I32Mul -> op 0x6C
    | I32DivU -> op 0x6E
    | I32RemU -> op 0x70
    | I32And -> op 0x71
    | I32Or -> op 0x72
    | I32Xor -> op 0x73
    | I32Shl -> op 0x74
    | I32ShrU -> op 0x76
    | I64Add -> op 0x7C
    | I64Sub -> op 0x7D
    | I64Mul -> op 0x7E
    | I64DivS -> op 0x7F
    | I64DivU -> op 0x80
    | I64RemS -> op 0x81
    | I64RemU -> op 0x82
    | I64And -> op 0x83
    | I64Or -> op 0x84
    | I64Xor -> op 0x85
    | I64Shl -> op 0x86
    | I64ShrS -> op 0x87
    | I64ShrU -> op 0x88
    | F64Abs -> op 0x99
    | F64Neg -> op 0x9A
    | F64Ceil -> op 0x9B
    | F64Floor -> op 0x9C
    | F64Trunc -> op 0x9D
    | F64Nearest -> op 0x9E
    | F64Sqrt -> op 0x9F
    | F64Add -> op 0xA0
    | F64Sub -> op 0xA1
    | F64Mul -> op 0xA2
    | F64Div -> op 0xA3
    | I32WrapI64 -> op 0xA7
    | I64ExtendI32S -> op 0xAC
    | I64ExtendI32U -> op 0xAD
    | I64TruncF64S -> op 0xB0
    | F64ConvertI64S -> op 0xB9
    | F64ConvertI64U -> op 0xBA
    | I64ReinterpretF64 -> op 0xBD
    | F64ReinterpretI64 -> op 0xBF
    | F32DemoteF64 -> op 0xB6
    | F64PromoteF32 -> op 0xBB
    | I32ReinterpretF32 -> op 0xBC
    | F32ReinterpretI32 -> op 0xBE
    | I32Extend8S -> op 0xC0
    | I32Extend16S -> op 0xC1
    | RefNull h ->
        op 0xD0
        heapType w h
    | RefIsNull -> op 0xD1
    | RefFunc f ->
        op 0xD2
        w.U32(uint32 f)
    | RefEq -> op 0xD3
    | RefAsNonNull -> op 0xD4
    | StructNew t ->
        gc w 0
        w.U32(uint32 t)
    | StructGet(t, f) ->
        gc w 2
        w.U32(uint32 t)
        w.U32(uint32 f)
    | StructSet(t, f) ->
        gc w 5
        w.U32(uint32 t)
        w.U32(uint32 f)
    | ArrayNew t ->
        gc w 6
        w.U32(uint32 t)
    | ArrayNewDefault t ->
        gc w 7
        w.U32(uint32 t)
    | ArrayNewFixed(t, n) ->
        gc w 8
        w.U32(uint32 t)
        w.U32(uint32 n)
    | ArrayNewData(t, d) ->
        gc w 9
        w.U32(uint32 t)
        w.U32(uint32 d)
    | ArrayGet t ->
        gc w 11
        w.U32(uint32 t)
    | ArrayGetU t ->
        gc w 13
        w.U32(uint32 t)
    | ArraySet t ->
        gc w 14
        w.U32(uint32 t)
    | ArrayLen -> gc w 15
    | ArrayCopy(d, s) ->
        gc w 17
        w.U32(uint32 d)
        w.U32(uint32 s)
    | RefTest h ->
        gc w 20
        heapType w h
    | RefTestNull h ->
        gc w 21
        heapType w h
    | RefCast h ->
        gc w 22
        heapType w h
    | RefCastNull h ->
        gc w 23
        heapType w h
    | RefI31 -> gc w 28
    | I31GetS -> gc w 29
    | I31GetU -> gc w 30
    | AnyConvertExtern -> gc w 26
    | ExternConvertAny -> gc w 27

let private section (out: Writer) (id: byte) (build: Writer -> unit) =
    let w = Writer()
    build w
    let bytes = w.ToArray()
    out.Byte id
    out.Len bytes.Length
    out.Bytes bytes

let encode (m: Module) : byte[] =
    let out = Writer()
    out.Bytes [| 0x00uy; 0x61uy; 0x73uy; 0x6Duy; 0x01uy; 0x00uy; 0x00uy; 0x00uy |]

    section out 1uy (fun w ->
        let compType (t: CompType) =
            match t with
            | StructT fields ->
                w.Byte 0x5Fuy
                w.Len fields.Length
                List.iter (fieldType w) fields
            | ArrayT f ->
                w.Byte 0x5Euy
                fieldType w f
            | FuncT(ps, rs) ->
                w.Byte 0x60uy
                w.Len ps.Length
                List.iter (valType w) ps
                w.Len rs.Length
                List.iter (valType w) rs

        let rest = m.Types |> List.skip m.RecGroupSize
        w.Len(1 + rest.Length)
        w.Byte 0x4Euy
        w.Len m.RecGroupSize
        m.Types |> List.take m.RecGroupSize |> List.iter compType
        List.iter compType rest)

    section out 2uy (fun w ->
        w.Len(m.Imports.Length + (if m.ImportMemory then 1 else 0))

        if m.ImportMemory then
            w.Name "env"
            w.Name "memory"
            w.Byte 0x02uy
            w.Byte 0x00uy
            w.U32(uint32 m.MemoryPages)

        for i in m.Imports do
            w.Name i.Module
            w.Name i.Name
            w.Byte 0x00uy
            w.U32(uint32 i.Type))

    section out 3uy (fun w ->
        w.Len m.Functions.Length

        for f in m.Functions do
            w.U32(uint32 f.Type))

    if not m.ImportMemory then
        section out 5uy (fun w ->
            w.Len 1
            w.Byte 0x00uy
            w.U32(uint32 m.MemoryPages))

    if not m.Tags.IsEmpty then
        section out 13uy (fun w ->
            w.Len m.Tags.Length

            for t in m.Tags do
                w.Byte 0x00uy
                w.U32(uint32 t))

    section out 6uy (fun w ->
        w.Len m.Globals.Length

        for g in m.Globals do
            valType w g.Type
            w.Byte(if g.Mutable then 1uy else 0uy)
            List.iter (instr w) g.Init
            w.Byte 0x0Buy)

    section out 7uy (fun w ->
        w.Len(m.Exports.Length + 1)
        w.Name "memory"
        w.Byte 0x02uy
        w.U32 0u

        for name, f in m.Exports do
            w.Name name
            w.Byte 0x00uy
            w.U32(uint32 f))

    if not m.Declared.IsEmpty then
        section out 9uy (fun w ->
            w.Len 1
            w.Byte 0x03uy
            w.Byte 0x00uy
            w.Len m.Declared.Length

            for f in m.Declared do
                w.U32(uint32 f))

    section out 12uy (fun w -> w.Len m.Data.Length)

    section out 10uy (fun w ->
        w.Len m.Functions.Length

        for f in m.Functions do
            let body = Writer()
            body.Len f.Locals.Length

            for l in f.Locals do
                body.Len 1
                valType body l

            List.iter (instr body) f.Body
            body.Byte 0x0Buy
            let bytes = body.ToArray()
            w.Len bytes.Length
            w.Bytes bytes)

    section out 11uy (fun w ->
        w.Len m.Data.Length

        for d in m.Data do
            w.Byte 0x01uy
            w.Len d.Length
            w.Bytes d)

    section out 0uy (fun w ->
        w.Name "name"
        let names = Writer()
        let all = (m.Imports |> List.map (fun i -> i.Name)) @ (m.Functions |> List.map (fun f -> f.Name))
        names.Len all.Length

        all
        |> List.iteri (fun i n ->
            names.U32(uint32 i)
            names.Name n)

        let bytes = names.ToArray()
        w.Byte 1uy
        w.Len bytes.Length
        w.Bytes bytes)

    out.ToArray()
