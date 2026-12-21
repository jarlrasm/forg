/// The forg runtime for wasm, written as wasm instructions: evaluation (force, apply), numbers, strings,
/// show, equality, lazy lists, the World, WASI input/output and the built-in functions.
///
/// Effects run one at a time, in the order they are added to the World (like `simulate`, but for real),
/// which respects every barrier and data dependency.
module Forg.Backend.Wasm.Runtime

open System.Collections.Generic
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder

// Memory layout (all host I/O goes through linear memory):
//   0..64        scratch: iovecs and results of WASI calls
//   256..512     poll_oneoff subscription and event
//   1024..       output buffer and paths (64 KiB)
//   131072..     stdin buffer (64 KiB)
//   196608..     file buffer (64 KiB)
let private OutBuf = 1024
let private InBuf = 131072
let private FileBuf = 196608
let private BufSize = 65536
let MemoryPages = 5

let private L = LocalGet
let private S = LocalSet
let private Tee = LocalTee

/// Text of the built-ins available on wasm, with their number of arguments.
let builtinArity =
    [ "Console.print", 2
      "Console.readLine", 2
      "File.readText", 3
      "File.writeText", 3
      "Time.sleep", 2
      "show", 1
      "String.length", 1
      "String.trim", 1
      "String.toUpper", 1
      "String.toLower", 1
      "String.join", 2
      "String.split", 2
      "String.toInt", 1
      "String.fromInt", 1
      "Int.toFloat", 1
      "Float.round", 1
      "negate", 1
      "List.length", 1
      "List.head", 1
      "List.map", 2
      "List.filter", 2
      "List.foldl", 3
      "List.range", 2
      "List.repeat", 2
      "List.reverse", 1
      "List.take", 2
      "List.sum", 1
      "List.cons", 2
      "Ref.new", 3
      "Ref.read", 3
      "Ref.write", 3
      "Ref.modify", 4
      "Console.lines", 2 ]
    |> Map.ofList

type Runtime(b: Builder) =
    // ---- WASI imports (must be first) ----
    let fdWrite = b.Import("wasi_snapshot_preview1", "fd_write", [ I32; I32; I32; I32 ], [ I32 ])
    let fdRead = b.Import("wasi_snapshot_preview1", "fd_read", [ I32; I32; I32; I32 ], [ I32 ])
    let pathOpen = b.Import("wasi_snapshot_preview1", "path_open", [ I32; I32; I32; I32; I32; I64; I64; I32; I32 ], [ I32 ])
    let fdClose = b.Import("wasi_snapshot_preview1", "fd_close", [ I32 ], [ I32 ])
    let pollOneoff = b.Import("wasi_snapshot_preview1", "poll_oneoff", [ I32; I32; I32; I32 ], [ I32 ])
    let procExit = b.Import("wasi_snapshot_preview1", "proc_exit", [ I32 ], [])

    let a = anyref
    let str = refNull T.Str
    let fn name ps rs = b.Declare(name, ps, rs)

    // ---- declarations (so functions can call each other) ----
    let force = fn "force" [ a ] [ a ]
    let thunkEval = fn "thunkEval" [ a ] [ a ]
    let apply = fn "apply" [ a; a ] [ a ]
    let panic = fn "panic" [ str ] []
    let writeStr = fn "writeStr" [ I32; str ] []
    let concat2 = fn "concat2" [ str; str ] [ refOf T.Str ]
    let strOf = fn "strOf" [ a ] [ str ]
    let intOf = fn "intOf" [ a ] [ I64 ]
    let floatOf = fn "floatOf" [ a ] [ F64 ]
    let isTrue = fn "isTrue" [ a ] [ I32 ]
    let mkInt = fn "mkInt" [ I64 ] [ a ]
    let mkFloat = fn "mkFloat" [ F64 ] [ a ]
    let mkData = fn "mkData" [ I32; refOf T.Str; refNull T.Env ] [ a ]
    let cons = fn "cons" [ a; a ] [ a ]
    let nil = fn "nil" [] [ a ]
    let just = fn "just" [ a ] [ a ]
    let nothing = fn "nothing" [] [ a ]
    let ok = fn "ok" [ a ] [ a ]
    let err = fn "err" [ a ] [ a ]
    let mkThunk = fn "mkThunk" [ refOf T.ThunkCode; refNull T.Env ] [ a ]
    let env1 = fn "env1" [ a ] [ refOf T.Env ]
    let env2 = fn "env2" [ a; a ] [ refOf T.Env ]
    let strEq = fn "strEq" [ str; str ] [ I32 ]
    let strCompare = fn "strCompare" [ str; str ] [ I32 ]
    let substr = fn "substr" [ str; I32; I32 ] [ refOf T.Str ]

    let add = fn "prim.add" [ a; a ] [ a ]
    let sub = fn "prim.sub" [ a; a ] [ a ]
    let mul = fn "prim.mul" [ a; a ] [ a ]
    let div = fn "prim.div" [ a; a ] [ a ]
    let rem = fn "prim.mod" [ a; a ] [ a ]
    let equal = fn "equal" [ a; a ] [ I32 ]
    let compare = fn "compare" [ a; a ] [ I32 ]
    let eq = fn "prim.eq" [ a; a ] [ a ]
    let neq = fn "prim.neq" [ a; a ] [ a ]
    let lt = fn "prim.lt" [ a; a ] [ a ]
    let le = fn "prim.le" [ a; a ] [ a ]
    let gt = fn "prim.gt" [ a; a ] [ a ]
    let ge = fn "prim.ge" [ a; a ] [ a ]
    let append = fn "prim.append" [ a; a ] [ a ]
    let appendList = fn "appendList" [ a; a ] [ a ]
    let appendT = b.DeclareWithType("appendT", T.ThunkCode)
    let field = fn "field" [ a; I32 ] [ a ]
    let update = fn "update" [ a; I32; a ] [ a ]

    let showInt = fn "showInt" [ I64 ] [ refOf T.Str ]
    let showFloat = fn "showFloat" [ F64 ] [ refOf T.Str ]
    let showString = fn "showString" [ str ] [ refOf T.Str ]
    let show = fn "show" [ a ] [ refOf T.Str ]
    let showArg = fn "showArg" [ a ] [ refOf T.Str ]
    let showInterp = fn "showInterp" [ a ] [ a ]
    let concatParts = fn "concatParts" [ refOf T.Env ] [ a ]

    let merge = fn "world.merge" [ a; a ] [ a ]
    let barrier = fn "world.barrier" [ a ] [ a ]
    let thenOp = fn "world.then" [ a; a ] [ a ]
    let mergeCode = b.DeclareWithType("mergeCode", T.Code)
    let barrierCode = b.DeclareWithType("barrierCode", T.Code)
    let thenCode = b.DeclareWithType("thenCode", T.Code)
    let builtinStep = b.DeclareWithType("builtinStep", T.Code)

    let readByte = fn "readByte" [] [ I32 ]
    let readLine = fn "readLine" [] [ str ]
    let copyToMem = fn "copyToMem" [ str; I32 ] []
    let readFile = fn "readFile" [ a ] [ a ]
    let writeFile = fn "writeFile" [ a; a ] []

    let mapList = fn "mapList" [ a; a ] [ a ]
    let mapT = b.DeclareWithType("mapT", T.ThunkCode)
    let applyT = b.DeclareWithType("applyT", T.ThunkCode)
    let filterList = fn "filterList" [ a; a ] [ a ]
    let filterT = b.DeclareWithType("filterT", T.ThunkCode)
    let rangeList = fn "rangeList" [ a; a ] [ a ]
    let rangeT = b.DeclareWithType("rangeT", T.ThunkCode)
    let takeList = fn "takeList" [ a; a ] [ a ]
    let takeT = b.DeclareWithType("takeT", T.ThunkCode)
    let linesT = b.DeclareWithType("linesT", T.ThunkCode)

    let impls = Dictionary<string, int>()

    do
        for KeyValue(name, _) in builtinArity do
            impls[name] <- b.DeclareWithType("builtin:" + name, T.Impl)

    let worldGlobal = b.Global(anyref, [ RefNull Any ])
    let inPos = b.Global(I32, [ I32Const 0 ])
    let inLen = b.Global(I32, [ I32Const 0 ])
    let emptyEnv = b.Global(refNull T.Env, [ RefNull(Idx T.Env) ])

    // ---- small helpers for writing instructions ----
    let panicWith (msg: string) = b.Str msg @ [ Call panic; Unreachable ]
    let world = [ GlobalGet worldGlobal ]
    let arg i = [ L 0; I32Const i; ArrayGet T.Env ]
    let forceI = Call force
    let ifA cond thenI elseI = cond @ [ If(Result anyref, thenI, elseI) ]
    let isA t = [ RefTest(Idx t) ]
    let fieldsOf = [ RefCast(Idx T.Data); StructGet(T.Data, 2) ]
    let tagOf = [ RefCast(Idx T.Data); StructGet(T.Data, 0) ]
    let nameOf = [ RefCast(Idx T.Data); StructGet(T.Data, 1) ]
    let thunk code env = [ b.RefFunc code ] @ env @ [ Call mkThunk ]

    let whileLoop (cond: Instr list) (body: Instr list) =
        Block(NoResult, [ Loop(NoResult, cond @ [ I32Eqz; BrIf 1 ] @ body @ [ Br 0 ]) ])

    member _.Force = force
    member _.Apply = apply
    member _.WorldGlobal = worldGlobal
    member _.Panic = panic
    member _.IsTrue = isTrue
    member _.Field = field
    member _.Update = update
    member _.ShowInterp = showInterp
    member _.ConcatParts = concatParts
    member _.MkThunk = mkThunk
    member _.EmptyEnv = emptyEnv
    member _.BuiltinStep = builtinStep
    member _.Impl(name: string) = impls[name]
    member _.StrEq = strEq
    member _.Equal = equal

    member _.Prim(name: string) =
        match name with
        | "Add" -> add
        | "Sub" -> sub
        | "Mul" -> mul
        | "Div" -> div
        | "Mod" -> rem
        | "Eq" -> eq
        | "Neq" -> neq
        | "Lt" -> lt
        | "Le" -> le
        | "Gt" -> gt
        | "Ge" -> ge
        | "Append" -> append
        | "Merge" -> merge
        | "Then" -> thenOp
        | "Barrier" -> barrier
        | other -> failwithf "unknown primitive %s" other

    /// Instructions run first in `_start`: create the World.
    member _.Init: Instr list =
        [ I32Const 0; StructNew T.World; GlobalSet worldGlobal; I32Const 0; ArrayNewDefault T.Env; GlobalSet emptyEnv ]

    /// Define all runtime functions.
    member this.Define() =
        let def index locals body = b.Define(index, locals, body)

        // ---- evaluation ----
        def force [] [ L 0; RefTest(Idx T.Thunk); If(Result anyref, [ L 0; Call thunkEval ], [ L 0 ]) ]

        // locals: 1 thunk, 2 value
        def thunkEval [ refNull T.Thunk; anyref ] (
            [ L 0; RefCast(Idx T.Thunk); S 1
              L 1; StructGet(T.Thunk, 0); I32Const 2; I32Eq
              If(NoResult, [ L 1; StructGet(T.Thunk, 3); Return ], [])
              L 1; StructGet(T.Thunk, 0); I32Const 1; I32Eq
              If(NoResult, panicWith "This value depends on itself (an infinite loop).", [])
              L 1; I32Const 1; StructSet(T.Thunk, 0)
              L 1; StructGet(T.Thunk, 2); L 1; StructGet(T.Thunk, 1); CallRef T.ThunkCode; Call force; S 2
              L 1; L 2; StructSet(T.Thunk, 3)
              L 1; I32Const 2; StructSet(T.Thunk, 0)
              L 1; RefNull(Idx T.ThunkCode); StructSet(T.Thunk, 1)
              L 1; RefNull(Idx T.Env); StructSet(T.Thunk, 2)
              L 2 ]
        )

        // locals: 2 closure
        def apply [ refNull T.Closure ] (
            [ L 0; Call force; RefCast(Idx T.Closure); S 2
              L 2; StructGet(T.Closure, 1); L 1; L 2; StructGet(T.Closure, 0); CallRef T.Code ]
        )

        def panic [] (
            [ I32Const 2 ; Seq(b.Str "forg: "); Call writeStr; I32Const 2; L 0; Call writeStr; I32Const 2 ; Seq(b.Str "\n"); Call writeStr; I32Const 1; Call procExit; Unreachable ]
        )

        // writeStr(fd, s) locals: 2 i, 3 n, 4 chunk, 5 j
        def writeStr [ I32; I32; I32; I32 ] (
            [ L 1; ArrayLen; S 3; I32Const 0; S 2
              whileLoop [ L 2; L 3; I32LtS ] [
                  L 3; L 2; I32Sub; S 4
                  L 4; I32Const BufSize; I32GtS; If(NoResult, [ I32Const BufSize; S 4 ], [])
                  I32Const 0; S 5
                  whileLoop [ L 5; L 4; I32LtS ] [
                      L 5; I32Const OutBuf; I32Add; L 1; L 2; L 5; I32Add; ArrayGetU T.Str; I32Store8 0
                      L 5; I32Const 1; I32Add; S 5 ]
                  I32Const 0; I32Const OutBuf; I32Store 0
                  I32Const 4; L 4; I32Store 0
                  L 0; I32Const 0; I32Const 1; I32Const 8; Call fdWrite; Drop
                  L 2; L 4; I32Add; S 2 ] ]
        )

        // concat2(a, b) locals: 2 result
        def concat2 [ refNull T.Str ] (
            [ L 0; ArrayLen; L 1; ArrayLen; I32Add; ArrayNewDefault T.Str; S 2
              L 2; I32Const 0; L 0; I32Const 0; L 0; ArrayLen; ArrayCopy(T.Str, T.Str)
              L 2; L 0; ArrayLen; L 1; I32Const 0; L 1; ArrayLen; ArrayCopy(T.Str, T.Str)
              L 2; RefAsNonNull ]
        )

        def strOf [] [ L 0; forceI; RefCast(Idx T.Str) ]
        def intOf [] [ L 0; forceI; RefCast(Idx T.Int); StructGet(T.Int, 0) ]
        def floatOf [] [ L 0; forceI; RefCast(Idx T.Float); StructGet(T.Float, 0) ]
        def isTrue [] [ L 0; forceI; RefCast I31; I31GetU ]
        def mkInt [] [ L 0; StructNew T.Int ]
        def mkFloat [] [ L 0; StructNew T.Float ]
        def mkData [] [ L 0; L 1; L 2; RefNull(Idx T.Env); StructNew T.Data ]
        def nil [] ([ I32Const 0 ; Seq(b.Str "Nil"); GlobalGet emptyEnv; Call mkData ])
        def cons [] ([ I32Const 1 ; Seq(b.Str "Cons"); L 0; L 1; Call env2; Call mkData ])
        def just [] ([ I32Const 0 ; Seq(b.Str "Just"); L 0; Call env1; Call mkData ])
        def nothing [] ([ I32Const 1 ; Seq(b.Str "Nothing"); GlobalGet emptyEnv; Call mkData ])
        def ok [] ([ I32Const 0 ; Seq(b.Str "Ok"); L 0; Call env1; Call mkData ])
        def err [] ([ I32Const 1 ; Seq(b.Str "Err"); L 0; Call env1; Call mkData ])
        def mkThunk [] [ I32Const 0; L 0; L 1; RefNull Any; StructNew T.Thunk ]
        def env1 [] [ L 0; ArrayNewFixed(T.Env, 1) ]
        def env2 [] [ L 0; L 1; ArrayNewFixed(T.Env, 2) ]

        // strEq locals: 2 i
        def strEq [ I32 ] (
            [ L 0; ArrayLen; L 1; ArrayLen; I32Ne; If(NoResult, [ I32Const 0; Return ], [])
              I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 0; L 2; ArrayGetU T.Str; L 1; L 2; ArrayGetU T.Str; I32Ne; If(NoResult, [ I32Const 0; Return ], [])
                  L 2; I32Const 1; I32Add; S 2 ]
              I32Const 1 ]
        )

        // strCompare (bytewise, unsigned) locals: 2 i, 3 x, 4 y
        def strCompare [ I32; I32; I32 ] (
            [ I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS; L 2; L 1; ArrayLen; I32LtS; I32And ] [
                  L 0; L 2; ArrayGetU T.Str; S 3; L 1; L 2; ArrayGetU T.Str; S 4
                  L 3; L 4; I32LtU; If(NoResult, [ I32Const -1; Return ], [])
                  L 3; L 4; I32GtU; If(NoResult, [ I32Const 1; Return ], [])
                  L 2; I32Const 1; I32Add; S 2 ]
              L 0; ArrayLen; L 1; ArrayLen; I32LtS; If(NoResult, [ I32Const -1; Return ], [])
              L 0; ArrayLen; L 1; ArrayLen; I32GtS; If(NoResult, [ I32Const 1; Return ], [])
              I32Const 0 ]
        )

        // substr(s, start, length) locals: 3 r
        def substr [ refNull T.Str ] (
            [ L 2; ArrayNewDefault T.Str; S 3
              L 3; I32Const 0; L 0; L 1; L 2; ArrayCopy(T.Str, T.Str)
              L 3; RefAsNonNull ]
        )

        // ---- arithmetic ----
        let intOrFloat (intOp: Instr list) (floatOp: Instr list) =
            // locals: 2 x (i64), 3 y (i64), 4 r (i64)
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Int)
              If(
                  Result anyref,
                  [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2
                    L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); S 3 ]
                  @ intOp,
                  [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0) ] @ floatOp
              ) ]

        let overflow = panicWith "Int overflow: Int has 64 bits on wasm (arbitrary precision is not implemented there yet)."

        def add [ I64; I64; I64 ] (
            intOrFloat
                [ L 2; L 3; I64Add; S 4
                  L 2; L 4; I64Xor; L 3; L 4; I64Xor; I64And; I64Const 0L; I64LtS; If(NoResult, overflow, [])
                  L 4; Call mkInt ]
                [ F64Add; Call mkFloat ]
        )

        def sub [ I64; I64; I64 ] (
            intOrFloat
                [ L 2; L 3; I64Sub; S 4
                  L 2; L 3; I64Xor; L 2; L 4; I64Xor; I64And; I64Const 0L; I64LtS; If(NoResult, overflow, [])
                  L 4; Call mkInt ]
                [ F64Sub; Call mkFloat ]
        )

        def mul [ I64; I64; I64 ] (
            intOrFloat
                [ L 2; L 3; I64Mul; S 4
                  L 2; I64Eqz; I32Eqz
                  If(
                      NoResult,
                      [ L 2; I64Const -1L; I64Eq
                        If(
                            NoResult,
                            [ L 3; I64Const System.Int64.MinValue; I64Eq; If(NoResult, overflow, []) ],
                            [ L 4; L 2; I64DivS; L 3; I64Ne; If(NoResult, overflow, []) ]
                        ) ],
                      []
                  )
                  L 4; Call mkInt ]
                [ F64Mul; Call mkFloat ]
        )

        let divLike (intOp: Instr) (floatOp: Instr list) =
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Int)
              If(
                  Result anyref,
                  [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2
                    L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); S 3
                    L 3; I64Eqz
                    If(
                        Result anyref,
                        [ Seq(b.Str "division by zero"); Call err ],
                        [ L 2; I64Const System.Int64.MinValue; I64Eq; L 3; I64Const -1L; I64Eq; I32And; If(NoResult, overflow, [])
                          L 2; L 3; intOp; Call mkInt; Call ok ]
                    ) ],
                  [ L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Const 0.0; F64Eq
                    If(
                        Result anyref,
                        [ Seq(b.Str "division by zero"); Call err ],
                        [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0) ]
                        @ floatOp
                        @ [ Call mkFloat; Call ok ]
                    ) ]
              ) ]

        def div [ I64; I64 ] (divLike I64DivS [ F64Div ])
        // x % y for floats: x - y * trunc(x / y), which keeps the sign of x like .NET.
        def rem [ I64; I64; F64; F64 ] (
            divLike I64RemS [ S 5; S 4; L 4; L 4; L 5; F64Div; F64Trunc; L 5; F64Mul; F64Sub ]
        )

        // equal(a, b) locals: 2 i, 3 n, 4 fa, 5 fb
        def equal [ I32; I32; refNull T.Env; refNull T.Env ] (
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Int)
              If(NoResult, [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64Eq; Return ], [])
              L 0; RefTest(Idx T.Float)
              If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Eq; Return ], [])
              L 0; RefTest(Idx T.Str)
              If(NoResult, [ L 0; RefCast(Idx T.Str); L 1; RefCast(Idx T.Str); Call strEq; Return ], [])
              L 0; RefTest I31
              If(NoResult, [ L 0; RefCast I31; I31GetU; L 1; RefCast I31; I31GetU; I32Eq; Return ], [])
              L 0; RefTest(Idx T.Closure)
              If(NoResult, panicWith "Functions cannot be compared.", [])
              L 0; RefTest(Idx T.Data)
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Data); StructGet(T.Data, 0); L 1; RefCast(Idx T.Data); StructGet(T.Data, 0); I32Ne
                    If(NoResult, [ I32Const 0; Return ], [])
                    L 0; nameOf.[0]; nameOf.[1]; L 1; nameOf.[0]; nameOf.[1]; Call strEq; I32Eqz
                    If(NoResult, [ I32Const 0; Return ], [])
                    L 0; fieldsOf.[0]; fieldsOf.[1]; S 4; L 1; fieldsOf.[0]; fieldsOf.[1]; S 5
                    L 4; ArrayLen; S 3; I32Const 0; S 2
                    whileLoop [ L 2; L 3; I32LtS ] [
                        L 4; L 2; ArrayGet T.Env; L 5; L 2; ArrayGet T.Env; Call equal; I32Eqz
                        If(NoResult, [ I32Const 0; Return ], [])
                        L 2; I32Const 1; I32Add; S 2 ]
                    I32Const 1; Return ],
                  []
              )
              L 0; RefCast Eq; L 1; RefCast Eq; RefEq ]
        )

        // compare(a, b): -1, 0 or 1
        def compare [ F64; F64 ] (
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Int)
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64LtS
                    If(NoResult, [ I32Const -1; Return ], [])
                    L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64GtS
                    If(NoResult, [ I32Const 1; Return ], [])
                    I32Const 0; Return ],
                  []
              )
              L 0; RefTest(Idx T.Float)
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); S 2; L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); S 3
                    L 2; L 3; F64Lt; If(NoResult, [ I32Const -1; Return ], [])
                    L 2; L 3; F64Gt; If(NoResult, [ I32Const 1; Return ], [])
                    I32Const 0; Return ],
                  []
              )
              L 0; RefCast(Idx T.Str); L 1; RefCast(Idx T.Str); Call strCompare ]
        )

        let boolResult (body: Instr list) = body @ [ RefI31 ]
        def eq [] (boolResult [ L 0; L 1; Call equal ])
        def neq [] (boolResult [ L 0; L 1; Call equal; I32Eqz ])
        def lt [] (boolResult [ L 0; L 1; Call compare; I32Const 0; I32LtS ])
        def le [] (boolResult [ L 0; L 1; Call compare; I32Const 0; I32LeS ])
        def gt [] (boolResult [ L 0; L 1; Call compare; I32Const 0; I32GtS ])
        def ge [] (boolResult [ L 0; L 1; Call compare; I32Const 0; I32GeS ])

        def append [] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.Str)
              If(Result anyref, [ L 0; RefCast(Idx T.Str); L 1; Call strOf; Call concat2 ], [ L 0; L 1; Call appendList ]) ]
        )

        // appendList(xs, ys) locals: 2 d
        def appendList [ anyref ] (
            [ L 0; forceI; S 2
              L 2; tagOf.[0]; tagOf.[1]; I32Eqz
              If(
                  Result anyref,
                  [ L 1; forceI ],
                  [ L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env ]
                  @ thunk appendT [ L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; L 1; Call env2 ]
                  @ [ Call cons ]
              ) ]
        )

        def appendT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call appendList ]

        def field [] [ L 0; forceI; fieldsOf.[0]; fieldsOf.[1]; L 1; ArrayGet T.Env ]

        // update(record, index, value) locals: 3 data, 4 fields
        def update [ refNull T.Data; refNull T.Env ] (
            [ L 0; forceI; RefCast(Idx T.Data); S 3
              L 3; StructGet(T.Data, 2); ArrayLen; ArrayNewDefault T.Env; S 4
              L 4; I32Const 0; L 3; StructGet(T.Data, 2); I32Const 0; L 3; StructGet(T.Data, 2); ArrayLen; ArrayCopy(T.Env, T.Env)
              L 4; L 1; L 2; ArraySet T.Env
              L 3; StructGet(T.Data, 0); L 3; StructGet(T.Data, 1); L 4; L 3; StructGet(T.Data, 3); StructNew T.Data ]
        )

        // ---- show ----
        // showInt locals: 1 buf, 2 i, 3 neg
        def showInt [ refNull T.Str; I32; I32 ] (
            [ L 0; I64Const System.Int64.MinValue; I64Eq ]
            @ [ If(NoResult, [ Seq(b.Str "-9223372036854775808"); Return ], []) ]
            @ [ I32Const 20; ArrayNewDefault T.Str; S 1; I32Const 20; S 2
                L 0; I64Const 0L; I64LtS; S 3
                L 3; If(NoResult, [ I64Const 0L; L 0; I64Sub; S 0 ], [])
                Block(
                    NoResult,
                    [ Loop(
                          NoResult,
                          [ L 2; I32Const 1; I32Sub; S 2
                            L 1; L 2; L 0; I64Const 10L; I64RemU; I32WrapI64; I32Const 48; I32Add; ArraySet T.Str
                            L 0; I64Const 10L; I64DivU; S 0
                            L 0; I64Eqz; BrIf 1; Br 0 ]
                      ) ]
                )
                L 3; If(NoResult, [ L 2; I32Const 1; I32Sub; S 2; L 1; L 2; I32Const 45; ArraySet T.Str ], [])
                L 1; L 2; I32Const 20; L 2; I32Sub; Call substr ]
        )

        // showFloat: integral values print like "12.0"; others with up to 15 significant digits.
        // locals: 1 mantissa (i64), 2 exponent (i32), 3 x (f64), 4 digits string, 5 sign string, 6 n, 7 point
        def showFloat [ I64; I32; F64; refNull T.Str; refNull T.Str; I32; I32 ] (
            [ L 0; L 0; F64Ne; If(NoResult, [ Seq(b.Str "NaN"); Return ], [])
              L 0; F64Const System.Double.PositiveInfinity; F64Eq; If(NoResult, [ Seq(b.Str "∞"); Return ], [])
              L 0; F64Const System.Double.NegativeInfinity; F64Eq; If(NoResult, [ Seq(b.Str "-∞"); Return ], [])
              L 0; F64Const 0.0; F64Eq; If(NoResult, [ Seq(b.Str "0.0"); Return ], []) ; Seq(b.Str ""); S 5 ]
            @ [ L 0; F64Const 0.0; F64Lt; If(NoResult, [ Seq(b.Str "-"); S 5; L 0; F64Neg; S 0 ], [])
                // Whole numbers below 2^53.
                L 0; L 0; F64Trunc; F64Eq; L 0; F64Const 9007199254740992.0; F64Lt; I32And
                If(NoResult, [ L 5; L 0; I64TruncF64S; Call showInt; Call concat2 ; Seq(b.Str ".0"); Call concat2; Return ], [])
                // Scale into [1, 10) and take 15 digits.
                L 0; S 3; I32Const 0; S 2
                whileLoop [ L 3; F64Const 10.0; F64Ge ] [ L 3; F64Const 10.0; F64Div; S 3; L 2; I32Const 1; I32Add; S 2 ]
                whileLoop [ L 3; F64Const 1.0; F64Lt ] [ L 3; F64Const 10.0; F64Mul; S 3; L 2; I32Const 1; I32Sub; S 2 ]
                L 3; F64Const 1e14; F64Mul; F64Nearest; I64TruncF64S; S 1
                L 1; I64Const 1000000000000000L; I64GeS; If(NoResult, [ L 1; I64Const 10L; I64DivS; S 1; L 2; I32Const 1; I32Add; S 2 ], [])
                // Drop trailing zeros.
                I32Const 15; S 6
                whileLoop [ L 1; I64Const 10L; I64RemS; I64Eqz; L 6; I32Const 1; I32GtS; I32And ] [ L 1; I64Const 10L; I64DivS; S 1; L 6; I32Const 1; I32Sub; S 6 ]
                L 1; Call showInt; S 4
                // The decimal point goes after (exponent + 1) digits.
                L 2; I32Const 1; I32Add; S 7
                L 7; I32Const 0; I32LeS
                If(
                    NoResult,
                    // 0.000ddd
                    [ L 5; Seq(b.Str "0."); Call concat2; S 5
                      whileLoop [ L 7; I32Const 0; I32LtS ] ([ L 5; Seq(b.Str "0"); Call concat2; S 5; L 7; I32Const 1; I32Add; S 7 ])
                      L 5; L 4; Call concat2; Return ],
                    []
                )
                L 7; L 6; I32GeS
                If(
                    NoResult,
                    // ddd000.0
                    [ whileLoop [ L 6; L 7; I32LtS ] ([ L 4 ; Seq(b.Str "0"); Call concat2; S 4; L 6; I32Const 1; I32Add; S 6 ])
                      L 5; L 4; Call concat2 ; Seq(b.Str ".0"); Call concat2; Return ],
                    []
                )
                // ddd.ddd
                L 5; L 4; I32Const 0; L 7; Call substr; Call concat2 ; Seq(b.Str "."); Call concat2
                L 4; L 7; L 6; L 7; I32Sub; Call substr; Call concat2 ]
        )

        // showString: quoted, with \ and " escaped. locals: 1 out, 2 i, 3 c
        def showString [ refNull T.Str; I32; I32 ] (
            [ Seq(b.Str "\""); S 1; I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] (
                  [ L 0; L 2; ArrayGetU T.Str; S 3
                    L 3; I32Const 34; I32Eq; L 3; I32Const 92; I32Eq; I32Or
                    If(NoResult, [ L 1 ; Seq(b.Str "\\"); Call concat2; S 1 ], [])
                    L 1; L 0; L 2; I32Const 1; Call substr; Call concat2; S 1
                    L 2; I32Const 1; I32Add; S 2 ])
              L 1 ; Seq(b.Str "\""); Call concat2 ]
        )

        // show(v) locals: 1 data, 2 out, 3 i, 4 n, 5 cur, 6 first
        def show [ refNull T.Data; refNull T.Str; I32; I32; anyref; I32 ] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.Str); If(NoResult, [ L 0; RefCast(Idx T.Str); Call showString; Return ], [])
              L 0; RefTest(Idx T.Int); If(NoResult, [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); Call showInt; Return ], [])
              L 0; RefTest(Idx T.Float); If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); Call showFloat; Return ], [])
              L 0; RefTest I31
              If(NoResult, [ L 0; RefCast I31; I31GetU; If(Result(refOf T.Str), b.Str "True", b.Str "False"); Return ], [])
              L 0; RefTest(Idx T.Closure); If(NoResult, [ Seq(b.Str "<function>"); Return ], [])
              L 0; RefTest(Idx T.World); If(NoResult, [ Seq(b.Str "<world>"); Return ], [])
              L 0; RefTest(Idx T.Ref); If(NoResult, [ Seq(b.Str "<ref>"); Return ], [])
              L 0; RefCast(Idx T.Data); S 1 ]
            // Lists
            @ [ L 1; StructGet(T.Data, 1) ; Seq(b.Str "Nil"); Call strEq ]
            @ [ L 1; StructGet(T.Data, 1) ; Seq(b.Str "Cons"); Call strEq; I32Or ]
            @ [ If(
                    NoResult,
                    [ Seq(b.Str "["); S 2; L 0; S 5; I32Const 1; S 6
                      whileLoop
                          [ L 5; forceI; Tee 5; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ]
                          ([ L 6; I32Eqz; If(NoResult, [ L 2 ; Seq(b.Str ", "); Call concat2; S 2 ], [])
                             I32Const 0; S 6
                             L 2; L 5; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call show; Call concat2; S 2
                             L 5; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 5 ])
                      L 2 ; Seq(b.Str "]"); Call concat2; Return ],
                    []
                ) ]
            // Records
            @ [ L 1; StructGet(T.Data, 3); RefIsNull; I32Eqz
                If(
                    NoResult,
                    [ Seq(b.Str "{ "); S 2; I32Const 0; S 3; L 1; StructGet(T.Data, 2); ArrayLen; S 4
                      whileLoop
                          [ L 3; L 4; I32LtS ]
                          ([ L 3; If(NoResult, [ L 2 ; Seq(b.Str ", "); Call concat2; S 2 ], [])
                             L 2; L 1; StructGet(T.Data, 3); L 3; ArrayGet T.Env; RefCast(Idx T.Str); Call concat2; Seq(b.Str " = "); Call concat2
                             L 1; StructGet(T.Data, 2); L 3; ArrayGet T.Env; Call show; Call concat2; S 2
                             L 3; I32Const 1; I32Add; S 3 ])
                      L 2 ; Seq(b.Str " }"); Call concat2; Return ],
                    []
                ) ]
            // Constructors
            @ [ L 1; StructGet(T.Data, 1); S 2; I32Const 0; S 3; L 1; StructGet(T.Data, 2); ArrayLen; S 4
                whileLoop
                    [ L 3; L 4; I32LtS ]
                    ([ L 2; Seq(b.Str " "); Call concat2; L 1; StructGet(T.Data, 2); L 3; ArrayGet T.Env; Call showArg; Call concat2; S 2
                       L 3; I32Const 1; I32Add; S 3 ])
                L 2; RefAsNonNull ]
        )

        // showArg: like show, with parentheses around constructors with arguments and negative numbers.
        // locals: 1 s
        def showArg [ refNull T.Str ] (
            [ L 0; Call show; S 1
              L 0; forceI; S 0
              L 0; RefTest(Idx T.Data)
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Data); StructGet(T.Data, 2); ArrayLen; I32Const 0; I32GtS
                    L 0; RefCast(Idx T.Data); StructGet(T.Data, 3); RefIsNull; I32And
                    L 0; RefCast(Idx T.Data); StructGet(T.Data, 1); Seq(b.Str "Cons"); Call strEq; I32Eqz; I32And
                    If(NoResult, [ Seq(b.Str "("); L 1; Call concat2; Seq(b.Str ")"); Call concat2; Return ], []) ],
                  []
              )
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 45; I32Eq
              L 0; RefTest(Idx T.Int); L 0; RefTest(Idx T.Float); I32Or; I32And
              If(NoResult, [ Seq(b.Str "("); L 1; Call concat2 ; Seq(b.Str ")"); Call concat2; Return ], [])
              L 1; RefAsNonNull ]
        )

        def showInterp [] [ L 0; forceI; S 0; L 0; RefTest(Idx T.Str); If(Result anyref, [ L 0 ], [ L 0; Call show ]) ]

        // concatParts(parts) locals: 1 out, 2 i
        def concatParts [ refNull T.Str; I32 ] (
            [ Seq(b.Str ""); S 1; I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 1; L 0; L 2; ArrayGet T.Env; Call strOf; Call concat2; S 1
                  L 2; I32Const 1; I32Add; S 2 ]
              L 1 ]
        )

        // ---- the World ----
        def merge [] (
            [ L 0; forceI; RefTest(Idx T.World)
              If(Result anyref, [ L 1; forceI; Drop ] @ world, [ b.RefFunc mergeCode; L 0; L 1; Call env2; StructNew T.Closure ]) ]
        )

        def mergeCode [] (
            [ L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; forceI; Drop
              L 0; I32Const 1; ArrayGet T.Env; L 1; Call apply; forceI; Drop ] @ world
        )

        def barrier [] [ L 0; forceI; S 0; L 0; RefTest(Idx T.World); If(Result anyref, [ L 0 ], [ b.RefFunc barrierCode; L 0; Call env1; StructNew T.Closure ]) ]
        def barrierCode [] [ L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; forceI ]

        def thenOp [] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.World)
              If(Result anyref, [ L 1; L 0; Call apply ], [ b.RefFunc thenCode; L 0; L 1; Call env2; StructNew T.Closure ]) ]
        )

        def thenCode [] [ L 0; I32Const 1; ArrayGet T.Env; L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; forceI; Call apply ]

        // builtinStep(env = [partial], arg) locals: 2 partial, 3 args
        def builtinStep [ refNull T.Partial; refNull T.Env ] (
            [ L 0; I32Const 0; ArrayGet T.Env; RefCast(Idx T.Partial); S 2
              L 2; StructGet(T.Partial, 2); ArrayLen; I32Const 1; I32Add; ArrayNewDefault T.Env; S 3
              L 3; I32Const 0; L 2; StructGet(T.Partial, 2); I32Const 0; L 2; StructGet(T.Partial, 2); ArrayLen; ArrayCopy(T.Env, T.Env)
              L 3; L 2; StructGet(T.Partial, 2); ArrayLen; L 1; ArraySet T.Env
              L 3; ArrayLen; L 2; StructGet(T.Partial, 1); I32Eq
              If(
                  Result anyref,
                  [ L 3; RefAsNonNull; L 2; StructGet(T.Partial, 0); CallRef T.Impl ],
                  [ b.RefFunc builtinStep; L 2; StructGet(T.Partial, 0); L 2; StructGet(T.Partial, 1); L 3; RefAsNonNull; StructNew T.Partial; Call env1; StructNew T.Closure ]
              ) ]
        )

        // ---- input and output ----
        def readByte [] (
            [ GlobalGet inPos; GlobalGet inLen; I32GeS
              If(
                  NoResult,
                  [ I32Const 16; I32Const InBuf; I32Store 0; I32Const 20; I32Const BufSize; I32Store 0
                    I32Const 0; I32Const 16; I32Const 1; I32Const 24; Call fdRead
                    If(NoResult, [ I32Const -1; Return ], [])
                    I32Const 24; I32Load 0; I32Eqz; If(NoResult, [ I32Const -1; Return ], [])
                    I32Const 24; I32Load 0; GlobalSet inLen; I32Const 0; GlobalSet inPos ],
                  []
              )
              GlobalGet inPos; I32Const InBuf; I32Add; I32Load8U 0
              GlobalGet inPos; I32Const 1; I32Add; GlobalSet inPos ]
        )

        // readLine: a line without its line break, or null at the end of input.
        // locals: 0 c, 1 buf, 2 len, 3 bigger
        def readLine [ I32; refNull T.Str; I32; refNull T.Str ] (
            [ Call readByte; S 0
              L 0; I32Const -1; I32Eq; If(NoResult, [ RefNull(Idx T.Str); Return ], [])
              I32Const 64; ArrayNewDefault T.Str; S 1; I32Const 0; S 2
              whileLoop [ L 0; I32Const -1; I32Ne; L 0; I32Const 10; I32Ne; I32And ] [
                  L 0; I32Const 13; I32Ne
                  If(
                      NoResult,
                      [ L 2; L 1; ArrayLen; I32Eq
                        If(
                            NoResult,
                            [ L 1; ArrayLen; I32Const 2; I32Mul; ArrayNewDefault T.Str; S 3
                              L 3; I32Const 0; L 1; I32Const 0; L 2; ArrayCopy(T.Str, T.Str); L 3; S 1 ],
                            []
                        )
                        L 1; L 2; L 0; ArraySet T.Str; L 2; I32Const 1; I32Add; S 2 ],
                      []
                  )
                  Call readByte; S 0 ]
              L 1; I32Const 0; L 2; Call substr ]
        )

        def copyToMem [ I32 ] (
            [ I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 1; L 2; I32Add; L 0; L 2; ArrayGetU T.Str; I32Store8 0; L 2; I32Const 1; I32Add; S 2 ] ]
        )

        // readFile(path): Ok text or Err message. locals: 1 path, 2 fd, 3 out, 4 n, 5 chunk, 6 i
        def readFile [ refNull T.Str; I32; refNull T.Str; I32; refNull T.Str; I32 ] (
            [ L 0; Call strOf; S 1; L 1; I32Const OutBuf; Call copyToMem
              I32Const 3; I32Const 1; I32Const OutBuf; L 1; ArrayLen; I32Const 0; I64Const 0x200006L; I64Const 0L; I32Const 0; I32Const 8; Call pathOpen
              If(NoResult, [ Seq(b.Str "Could not find file '"); L 1; Call concat2 ; Seq(b.Str "'."); Call concat2; Call err; Return ], [])
              I32Const 8; I32Load 0; S 2 ; Seq(b.Str ""); S 3 ]
            @ [ Block(
                    NoResult,
                    [ Loop(
                          NoResult,
                          [ I32Const 0; I32Const FileBuf; I32Store 0; I32Const 4; I32Const BufSize; I32Store 0
                            L 2; I32Const 0; I32Const 1; I32Const 12; Call fdRead; BrIf 1
                            I32Const 12; I32Load 0; Tee 4; I32Eqz; BrIf 1
                            L 4; ArrayNewDefault T.Str; S 5; I32Const 0; S 6
                            whileLoop [ L 6; L 4; I32LtS ] [ L 5; L 6; L 6; I32Const FileBuf; I32Add; I32Load8U 0; ArraySet T.Str; L 6; I32Const 1; I32Add; S 6 ]
                            L 3; L 5; Call concat2; S 3
                            Br 0 ]
                      ) ]
                )
                L 2; Call fdClose; Drop
                L 3; Call ok ]
        )

        // writeFile(path, text) locals: 2 path, 3 fd
        def writeFile [ refNull T.Str; I32 ] (
            [ L 0; Call strOf; S 2; L 2; I32Const OutBuf; Call copyToMem
              I32Const 3; I32Const 1; I32Const OutBuf; L 2; ArrayLen; I32Const 9; I64Const 0x200040L; I64Const 0L; I32Const 0; I32Const 8; Call pathOpen
              If(NoResult, [ Seq(b.Str "Could not write file '"); L 2; Call concat2 ; Seq(b.Str "'."); Call concat2; Call panic; Unreachable ], [])
              I32Const 8; I32Load 0; S 3
              L 3; L 1; Call strOf; Call writeStr
              L 3; Call fdClose; Drop ]
        )

        // ---- lazy lists ----
        def applyT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call apply ]

        // mapList(f, xs) locals: 2 d
        def mapList [ anyref ] (
            [ L 1; forceI; S 2
              L 2; tagOf.[0]; tagOf.[1]; I32Eqz
              If(
                  Result anyref,
                  [ Call nil ],
                  thunk applyT [ L 0; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call env2 ]
                  @ thunk mapT [ L 0; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; Call env2 ]
                  @ [ Call cons ]
              ) ]
        )

        def mapT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call mapList ]

        // filterList(p, xs) locals: 2 d
        def filterList [ anyref ] (
            [ Block(
                  NoResult,
                  [ Loop(
                        NoResult,
                        [ L 1; forceI; S 2
                          L 2; tagOf.[0]; tagOf.[1]; I32Eqz; BrIf 1
                          L 0; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call apply; Call isTrue
                          If(
                              NoResult,
                              [ L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env ]
                              @ thunk filterT [ L 0; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; Call env2 ]
                              @ [ Call cons; Return ],
                              []
                          )
                          L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1
                          Br 0 ]
                    ) ]
              )
              Call nil ]
        )

        def filterT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call filterList ]

        def rangeList [] (
            [ L 0; Call intOf; L 1; Call intOf; I64GtS
              If(
                  Result anyref,
                  [ Call nil ],
                  [ L 0 ] @ thunk rangeT [ L 0; Call intOf; I64Const 1L; I64Add; Call mkInt; L 1; Call env2 ] @ [ Call cons ]
              ) ]
        )

        def rangeT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call rangeList ]

        // takeList(n, xs) locals: 2 d
        def takeList [ anyref ] (
            [ L 0; Call intOf; I64Const 0L; I64LeS; If(NoResult, [ Call nil; Return ], [])
              L 1; forceI; S 2
              L 2; tagOf.[0]; tagOf.[1]; I32Eqz
              If(
                  Result anyref,
                  [ Call nil ],
                  [ L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env ]
                  @ thunk takeT [ L 0; Call intOf; I64Const 1L; I64Sub; Call mkInt; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; Call env2 ]
                  @ [ Call cons ]
              ) ]
        )

        def takeT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call takeList ]

        // linesT: the next line of input, followed by a thunk for the rest. locals: 1 line
        def linesT [ refNull T.Str ] (
            [ Call readLine; S 1
              L 1; RefIsNull
              If(Result anyref, [ Call nil ], [ L 1 ] @ thunk linesT [ RefNull(Idx T.Env) ] @ [ Call cons ]) ]
        )

        this.DefineBuiltins()

    member private this.DefineBuiltins() =
        let def name locals body = b.Define(impls[name], locals, body)
        let worldArg i = arg i @ [ forceI; Drop ]
        let continueWith k result = arg k @ result @ [ Call apply ] @ world @ [ Call apply ]

        def "Console.print" [] (worldArg 1 @ [ I32Const 1 ; Seq(arg 0); Call strOf; Call writeStr; I32Const 1 ; Seq(b.Str "\n"); Call writeStr ] @ world)

        def "Console.readLine" [ refNull T.Str ] (
            worldArg 1 @ [ Call readLine; S 1; L 1; RefIsNull; If(NoResult, [ Seq(b.Str ""); S 1 ], []) ] @ continueWith 0 [ L 1 ]
        )

        def "File.readText" [] (worldArg 2 @ continueWith 1 ([ Seq(arg 0); Call readFile ]))
        def "File.writeText" [] (worldArg 2 @ arg 0 @ [ Seq(arg 1); Call writeFile ] @ world)

        // poll_oneoff with one relative clock subscription.
        def "Time.sleep" [] (
            worldArg 1
            @ [ I32Const 256; I64Const 0L; I64Store 0
                I32Const 264; I32Const 0; I32Store 0
                I32Const 272; I32Const 1; I32Store 0 ]
            @ [ I32Const 280; Seq(arg 0); Call intOf; I64Const 1000000L; I64Mul; I64Store 0
                I32Const 288; I64Const 0L; I64Store 0
                I32Const 296; I32Const 0; I32Store 0
                I32Const 256; I32Const 320; I32Const 1; I32Const 400; Call pollOneoff; Drop ]
            @ world
        )

        def "show" [] ([ Seq(arg 0); Call show ])

        // Counts code points (bytes that are not UTF-8 continuation bytes). locals: 1 s, 2 i, 3 n
        def "String.length" [ refNull T.Str; I32; I32 ] (
            [ Seq(arg 0); Call strOf; S 1; I32Const 0; S 2; I32Const 0; S 3
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; ArrayGetU T.Str; I32Const 0xC0; I32And; I32Const 0x80; I32Ne
                  If(NoResult, [ L 3; I32Const 1; I32Add; S 3 ], [])
                  L 2; I32Const 1; I32Add; S 2 ]
              L 3; I64ExtendI32S; Call mkInt ]
        )

        // Trims ASCII whitespace. locals: 1 s, 2 start, 3 end
        let isSpace (c: Instr list) = c @ [ I32Const 32; I32Eq ] @ c @ [ I32Const 9; I32Sub; I32Const 5; I32LtU; I32Or ]

        def "String.trim" [ refNull T.Str; I32; I32 ] (
            [ Seq(arg 0); Call strOf; S 1; I32Const 0; S 2; L 1; ArrayLen; S 3
              whileLoop ([ L 2; L 3; I32LtS ] @ isSpace [ L 1; L 2; ArrayGetU T.Str ] @ [ I32And ]) [ L 2; I32Const 1; I32Add; S 2 ]
              whileLoop ([ L 3; L 2; I32GtS ] @ isSpace [ L 1; L 3; I32Const 1; I32Sub; ArrayGetU T.Str ] @ [ I32And ]) [ L 3; I32Const 1; I32Sub; S 3 ]
              L 1; L 2; L 3; L 2; I32Sub; Call substr ]
        )

        let mapAscii lo hi delta =
            // locals: 1 s, 2 out, 3 i, 4 c
            [ Seq(arg 0); Call strOf; S 1; L 1; ArrayLen; ArrayNewDefault T.Str; S 2; I32Const 0; S 3
              whileLoop [ L 3; L 1; ArrayLen; I32LtS ] [
                  L 1; L 3; ArrayGetU T.Str; S 4
                  L 4; I32Const lo; I32Sub; I32Const(hi - lo + 1); I32LtU; If(NoResult, [ L 4; I32Const delta; I32Add; S 4 ], [])
                  L 2; L 3; L 4; ArraySet T.Str; L 3; I32Const 1; I32Add; S 3 ]
              L 2 ]

        def "String.toUpper" [ refNull T.Str; refNull T.Str; I32; I32 ] (mapAscii 97 122 -32)
        def "String.toLower" [ refNull T.Str; refNull T.Str; I32; I32 ] (mapAscii 65 90 32)

        // join(sep, xs) locals: 1 out, 2 cur, 3 first
        def "String.join" [ refNull T.Str; anyref; I32 ] (
            [ Seq(b.Str ""); S 1 ; Seq(arg 1); S 2; I32Const 1; S 3
              whileLoop [ L 2; forceI; Tee 2; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] (
                  [ L 3; I32Eqz; If(NoResult, [ L 1 ; Seq(arg 0); Call strOf; Call concat2; S 1 ], [])
                    I32Const 0; S 3
                    L 1; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call strOf; Call concat2; S 1
                    L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 2 ])
              L 1 ]
        )

        // split(sep, s): the pieces between occurrences of sep, as a list. locals: 1 sep, 2 s, 3 pieces (reversed), 4 start, 5 i, 6 j, 7 match, 8 result
        def "String.split" [ refNull T.Str; refNull T.Str; anyref; I32; I32; I32; I32; anyref ] (
            [ Seq(arg 0); Call strOf; S 1 ; Seq(arg 1); Call strOf; S 2
              Call nil; S 3; I32Const 0; S 4; I32Const 0; S 5
              L 1; ArrayLen; I32Eqz; If(NoResult, [ L 2; Call nil; Call cons; Return ], [])
              whileLoop [ L 5; L 1; ArrayLen; I32Add; L 2; ArrayLen; I32LeS ] [
                  I32Const 1; S 7; I32Const 0; S 6
                  whileLoop [ L 6; L 1; ArrayLen; I32LtS ] [
                      L 2; L 5; L 6; I32Add; ArrayGetU T.Str; L 1; L 6; ArrayGetU T.Str; I32Ne
                      If(NoResult, [ I32Const 0; S 7 ], [])
                      L 6; I32Const 1; I32Add; S 6 ]
                  L 7
                  If(
                      NoResult,
                      [ L 2; L 4; L 5; L 4; I32Sub; Call substr; L 3; Call cons; S 3
                        L 5; L 1; ArrayLen; I32Add; S 5; L 5; S 4 ],
                      [ L 5; I32Const 1; I32Add; S 5 ]
                  ) ]
              L 2; L 4; L 2; ArrayLen; L 4; I32Sub; Call substr; L 3; Call cons; S 3
              // Reverse the pieces.
              Call nil; S 8
              whileLoop [ L 3; forceI; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 3; forceI; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; L 8; Call cons; S 8
                  L 3; forceI; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 3 ]
              L 8 ]
        )

        // toInt: optional sign and digits, with surrounding whitespace. locals: 1 s, 2 i, 3 n (i64), 4 neg, 5 c, 6 digits
        def "String.toInt" [ refNull T.Str; I32; I64; I32; I32; I32 ] (
            [ Seq(arg 0); Call env1; Call(impls["String.trim"]); RefCast(Idx T.Str); S 1
              I32Const 0; S 2; I64Const 0L; S 3; I32Const 0; S 4; I32Const 0; S 6
              L 1; ArrayLen; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 45; I32Eq; If(NoResult, [ I32Const 1; S 4; I32Const 1; S 2 ], [])
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 43; I32Eq; If(NoResult, [ I32Const 1; S 2 ], [])
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; ArrayGetU T.Str; I32Const 48; I32Sub; S 5
                  L 5; I32Const 10; I32GeU; If(NoResult, [ Call nothing; Return ], [])
                  L 3; I64Const 922337203685477580L; I64GtS; If(NoResult, [ Call nothing; Return ], [])
                  L 3; I64Const 10L; I64Mul; L 5; I64ExtendI32U; I64Add; S 3
                  L 3; I64Const 0L; I64LtS; If(NoResult, [ Call nothing; Return ], [])
                  L 6; I32Const 1; I32Add; S 6; L 2; I32Const 1; I32Add; S 2 ]
              L 6; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
              L 4; If(NoResult, [ I64Const 0L; L 3; I64Sub; S 3 ], [])
              L 3; Call mkInt; Call just ]
        )

        def "String.fromInt" [] ([ Seq(arg 0); Call intOf; Call showInt ])
        def "Int.toFloat" [] ([ Seq(arg 0); Call intOf; F64ConvertI64S; Call mkFloat ])
        def "Float.round" [] ([ Seq(arg 0); Call floatOf; F64Nearest; I64TruncF64S; Call mkInt ])

        def "negate" [ anyref ] (
            [ Seq(arg 0); forceI; S 1
              L 1; RefTest(Idx T.Int)
              If(
                  Result anyref,
                  [ L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64Const System.Int64.MinValue; I64Eq
                    If(NoResult, panicWith "Int overflow: Int has 64 bits on wasm.", [])
                    I64Const 0L; L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64Sub; Call mkInt ],
                  [ L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Neg; Call mkFloat ]
              ) ]
        )

        // locals: 1 cur, 2 n
        def "List.length" [ anyref; I64 ] (
            [ Seq(arg 0); S 1; I64Const 0L; S 2
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 2; I64Const 1L; I64Add; S 2; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ]
              L 2; Call mkInt ]
        )

        def "List.head" [ anyref ] (
            [ Seq(arg 0); forceI; S 1
              L 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq
              If(Result anyref, [ L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call just ], [ Call nothing ]) ]
        )

        def "List.map" [] (arg 0 @ [ Seq(arg 1); Call mapList ])
        def "List.filter" [] (arg 0 @ [ Seq(arg 1); Call filterList ])

        // foldl(f, acc, xs) locals: 1 acc, 2 cur
        def "List.foldl" [ anyref; anyref ] (
            [ Seq(arg 1); S 1 ; Seq(arg 2); S 2
              whileLoop [ L 2; forceI; Tee 2; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] (
                  [ Seq(arg 0); L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call apply; L 1; Call apply; forceI; S 1
                    L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 2 ])
              L 1 ]
        )

        def "List.range" [] (arg 0 @ [ Seq(arg 1); Call rangeList ])

        // locals: 1 n, 2 out
        def "List.repeat" [ I64; anyref ] (
            [ Seq(arg 0); Call intOf; S 1; Call nil; S 2
              whileLoop [ L 1; I64Const 0L; I64GtS ] ([ Seq(arg 1); L 2; Call cons; S 2; L 1; I64Const 1L; I64Sub; S 1 ])
              L 2 ]
        )

        // locals: 1 cur, 2 out
        def "List.reverse" [ anyref; anyref ] (
            [ Seq(arg 0); S 1; Call nil; S 2
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; L 2; Call cons; S 2
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ]
              L 2 ]
        )

        def "List.take" [] (arg 0 @ [ Seq(arg 1); Call takeList ])

        // locals: 1 cur, 2 sum
        def "List.sum" [ anyref; anyref ] (
            [ Seq(arg 0); S 1; I64Const 0L; Call mkInt; S 2
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 2; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call add; S 2
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ]
              L 2 ]
        )

        def "List.cons" [] (arg 0 @ [ Seq(arg 1); Call cons ])

        def "Ref.new" [] (worldArg 2 @ continueWith 1 ([ Seq(arg 0); StructNew T.Ref ]))
        def "Ref.read" [] (worldArg 2 @ continueWith 1 ([ Seq(arg 0); forceI; RefCast(Idx T.Ref); StructGet(T.Ref, 0) ]))
        def "Ref.write" [] (worldArg 2 @ [ Seq(arg 0); forceI; RefCast(Idx T.Ref) ; Seq(arg 1); StructSet(T.Ref, 0) ] @ world)

        // locals: 1 ref, 2 next
        def "Ref.modify" [ refNull T.Ref; anyref ] (
            worldArg 3
            @ [ Seq(arg 0); forceI; RefCast(Idx T.Ref); S 1 ; Seq(arg 1); L 1; StructGet(T.Ref, 0); Call apply; forceI; S 2; L 1; L 2; StructSet(T.Ref, 0) ]
            @ continueWith 2 [ L 2 ]
        )

        def "Console.lines" [] (worldArg 1 @ continueWith 0 (thunk linesT [ RefNull(Idx T.Env) ]))
