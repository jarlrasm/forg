module Forg.Backend.Wasm.Runtime

open System.Collections.Generic
open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder

let private OutBuf = 1024
let private InBuf = 131072
let private FileBuf = 196608
let private BufSize = 65536
let private ErrnoAgain = 6
let MemoryPages = 5

let private L = LocalGet
let private S = LocalSet
let private Tee = LocalTee

let builtinArity =
    [ "Console.print", 2
      "Console.printError", 2
      "File.writeBytes", 3
      "File.list", 3
      "Process.args", 2
      "Process.exit", 2
      "Float.toBytes", 1
      "Console.readLine", 2
      "File.readText", 3
      "File.writeText", 3
      "Time.sleep", 2
      "show", 1
      "compare", 2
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
      "List.scan", 3
      "Ref.new", 3
      "Ref.read", 3
      "Ref.write", 3
      "Ref.modify", 4
      "Console.lines", 2
      "String.codePoints", 1
      "String.fromCodePoints", 1
      "String.chars", 1
      "String.slice", 3
      "String.contains", 2
      "String.startsWith", 2
      "String.endsWith", 2
      "String.indexOf", 2
      "String.replace", 3
      "String.repeat", 2
      "String.toFloat", 1
      "Char.isDigit", 1
      "Char.isAlpha", 1
      "Char.isAlphaNum", 1
      "Char.isSpace", 1
      "Char.isUpper", 1
      "Char.isLower", 1
      "Call.current", 2
      "Call.cancel", 2
      "Call.timeout", 2
      "Call.onCancel", 2
      "Call.label", 2 ]
    |> Map.ofList

let wasiPreview1 =
    [ "fd_write", [ I32; I32; I32; I32 ], [ I32 ]
      "fd_read", [ I32; I32; I32; I32 ], [ I32 ]
      "path_open", [ I32; I32; I32; I32; I32; I64; I64; I32; I32 ], [ I32 ]
      "fd_close", [ I32 ], [ I32 ]
      "poll_oneoff", [ I32; I32; I32; I32 ], [ I32 ]
      "proc_exit", [ I32 ], []
      "args_sizes_get", [ I32; I32 ], [ I32 ]
      "fd_readdir", [ I32; I32; I32; I64; I32 ], [ I32 ]
      "args_get", [ I32; I32 ], [ I32 ]
      "clock_time_get", [ I32; I64; I32 ], [ I32 ] ]

module K =
    let Join = 0
    let Cont = 1
    let Build = 2
    let Call = 3
    let JsCall = 4
    let Sleep = 5
    let ReadLine = 6
    let Cancel = 7
    let Timeout = 8
    let Timer = 9

type Runtime(b: Builder, jsMode: bool, ?wasi: int list, ?trackEval: bool) =
    let trackEval = defaultArg trackEval false
    let restarts = wasi.IsNone && not jsMode && not trackEval
    let deepLimit = 1000
    let catchDepth = 900
    let mostStops = 4
    let mostWaiting = 100000

    let wasiFns =
        match wasi with
        | Some fs -> fs
        | None -> wasiPreview1 |> List.map (fun (n, ps, rs) -> b.Import("wasi_snapshot_preview1", n, ps, rs))

    let fdWrite = wasiFns[0]
    let fdRead = wasiFns[1]
    let pathOpen = wasiFns[2]
    let fdClose = wasiFns[3]
    let pollOneoff = wasiFns[4]
    let procExit = wasiFns[5]
    let argsSizesGet = wasiFns[6]
    let fdReaddir = wasiFns[7]
    let argsGet = wasiFns[8]
    let clockTimeGet = wasiFns[9]
    let jsPanic = if jsMode then b.Import("forg", "panic", [ I32 ], []) else -1
    let jsYield = if jsMode then b.Import("forg", "yield", [], []) else -1
    let jsSpawn = if jsMode then b.Import("forg", "spawn", [ anyref ], []) else -1
    let jsWake = if jsMode then b.Import("forg", "wake", [], []) else -1
    let jsAwait = if jsMode then b.Import("forg", "await_node", [ anyref ], []) else -1
    let jsNotify = if jsMode then b.Import("forg", "notify", [ anyref ], []) else -1

    let a = anyref
    let str = refNull T.Str
    let fn name ps rs = b.Declare(name, ps, rs)

    let force = fn "force" [ a ] [ a ]
    let thunkEval = fn "thunkEval" [ a ] [ a ]
    let thunkRun = if restarts then fn "thunkRun" [ a ] [ a ] else -1
    let thunkCatching = if restarts then fn "thunkCatching" [ a ] [ a ] else -1
    let deepTag = if restarts then b.Tag [ a ] else -1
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

    let node = refNull T.Node
    let nodes = refNull T.NodeList
    let wld = refNull T.World
    let newNode = fn "newNode" [ I32; refNull T.Env ] [ node ]
    let addDep = fn "addDep" [ node; node ] []
    let arm = fn "arm" [ node ] []
    let complete = fn "complete" [ node; a ] []
    let release = fn "release" [ node ] []
    let enqueue = fn "enqueue" [ node ] []
    let dequeue = fn "dequeue" [] [ node ]
    let waitPush = fn "waitPush" [ node ] []
    let waitPop = fn "waitPop" [] [ node ]
    let worldOf = fn "worldOf" [ a ] [ wld ]
    let worldAdd = fn "worldAdd" [ wld; node ] [ wld ]
    let worldBar = fn "worldBar" [ wld ] [ wld ]
    let worldMerge = fn "worldMerge" [ wld; wld ] [ wld ]
    let effect = fn "effect" [ a; I32; refNull T.Env ] [ node ]
    let doEffect = fn "doEffect" [ a; I32; refNull T.Env ] [ a ]
    let withResult = fn "withResult" [ a; I32; refNull T.Env; a ] [ a ]
    let runNode = fn "runNode" [ node ] []
    let runWorld = fn "runWorld" [ a ] []
    let freshWorld = fn "freshWorld" [] [ wld ]
    let callInfo = refNull T.CallInfo
    let newCall = fn "newCall" [] [ callInfo ]
    let worldFor = fn "worldFor" [ callInfo ] [ wld ]
    let callCancel = fn "callCancel" [ callInfo ] []
    let callOnCancel = fn "callOnCancel" [ callInfo; a ] []
    let startCleanup = fn "startCleanup" [ callInfo; a ] []
    let callEnded = fn "callEnded" [ callInfo ] [ I32 ]
    let deadlineOf = fn "deadlineOf" [ node ] [ I64 ]
    let wake = fn "wake" [ node ] []
    let jsRunNode = fn "forg_run_node" [ a ] []
    let jsFail = fn "forg_fail" [ a; a ] []
    let failNode = fn "failNode" [ node; a ] []
    let now = fn "now" [] [ I64 ]
    let waitHost = fn "waitHost" [] []
    let fillStdin = fn "fillStdin" [] []
    let tryReadLine = fn "tryReadLine" [] [ I32 ]
    let serveStdin = fn "serveStdin" [] []
    let readLine = fn "readLine" [] [ str ]
    let copyToMem = fn "copyToMem" [ str; I32 ] []
    let readFile = fn "readFile" [ a ] [ a ]
    let writeFile = fn "writeFile" [ a; a ] []
    let writeBytes = fn "writeBytes" [ a; a ] []
    let argsList = fn "argsList" [] [ a ]
    let listFiles = fn "listFiles" [ a ] [ a ]

    let mapList = fn "mapList" [ a; a ] [ a ]
    let mapT = b.DeclareWithType("mapT", T.ThunkCode)
    let applyT = b.DeclareWithType("applyT", T.ThunkCode)
    let filterList = fn "filterList" [ a; a ] [ a ]
    let filterT = b.DeclareWithType("filterT", T.ThunkCode)
    let rangeList = fn "rangeList" [ a; a ] [ a ]
    let rangeT = b.DeclareWithType("rangeT", T.ThunkCode)
    let takeList = fn "takeList" [ a; a ] [ a ]
    let takeT = b.DeclareWithType("takeT", T.ThunkCode)
    let scanList = fn "scanList" [ a; a; a ] [ a ]
    let scanT = b.DeclareWithType("scanT", T.ThunkCode)
    let apply2T = b.DeclareWithType("apply2T", T.ThunkCode)
    let evalPush = if trackEval then fn "evalPush" [ a ] [] else -1
    let evalReset = if trackEval then fn "evalReset" [ I32 ] [] else -1
    let linesT = b.DeclareWithType("linesT", T.ThunkCode)

    let utf8Len = fn "utf8.len" [ I32 ] [ I32 ]
    let utf8Decode = fn "utf8.decode" [ str; I32 ] [ I32 ]
    let utf8EncodedLen = fn "utf8.encodedLen" [ I32 ] [ I32 ]
    let utf8Encode = fn "utf8.encode" [ str; I32; I32 ] [ I32 ]
    let cpCount = fn "str.cpCount" [ str ] [ I32 ]
    let cpToByte = fn "str.cpToByte" [ str; I32 ] [ I32 ]
    let find = fn "str.find" [ str; str; I32 ] [ I32 ]
    let clampIndex = fn "str.clamp" [ anyref; I32 ] [ I32 ]
    let treeKind = fn "tree.kind" [ anyref ] [ I32 ]
    let treeWalk = fn "tree.walk" [ anyref; I32; anyref ] [ anyref ]
    let treeItems = fn "tree.items" [ anyref ] [ anyref ]
    let caseMap = fn "str.caseMap" [ refNull T.Limbs; I32 ] [ I32 ]
    let mapCase = fn "str.mapCase" [ str; refNull T.Limbs ] [ refOf T.Str ]
    let isWhite = fn "str.isWhite" [ I32 ] [ I32 ]

    let strToMem = fn "js.strToMem" [ str ] [ I32 ]
    let jsScratch = fn "forg_scratch" [ I32 ] [ I32 ]
    let jsStrOut = fn "forg_str_out" [ a ] [ I32 ]
    let jsStrIn = fn "forg_str_in" [ I32 ] [ a ]
    let jsMkBool = fn "forg_mk_bool" [ I32 ] [ a ]
    let jsTag = fn "forg_tag" [ a ] [ I32 ]
    let jsField = fn "forg_field" [ a; I32 ] [ a ]
    let jsRun = fn "forg_run" [ a ] [ a ]
    let jsRunEff = fn "forg_run_eff" [ a ] [ a ]
    let captureCode = b.DeclareWithType("captureCode", T.Code)
    let worldIdCode = b.DeclareWithType("worldIdCode", T.Code)

    let big = Bignum.Bignum(b, mkInt, concat2, showInt)
    do big.SubstrFn <- substr

    let impls = Dictionary<string, int>()

    do
        for KeyValue(name, _) in builtinArity do
            impls[name] <- b.DeclareWithType("builtin:" + name, T.Impl)

    let inPos = b.Global(I32, [ I32Const 0 ])
    let inLen = b.Global(I32, [ I32Const 0 ])
    let emptyEnv = b.Global(refNull T.Env, [ RefNull(Idx T.Env) ])
    let currentStack = b.Global(I32, [ I32Const 0 ])
    let evalStack = if trackEval then b.Global(refNull T.Env, [ RefNull(Idx T.Env) ]) else -1
    let evalDepth = if trackEval then b.Global(I32, [ I32Const 0 ]) else -1
    let nextStack = b.Global(I32, [ I32Const 0 ])
    let inEof = b.Global(I32, [ I32Const 0 ])
    let acc = b.Global(str, [ RefNull(Idx T.Str) ])
    let accLen = b.Global(I32, [ I32Const 0 ])
    let accStarted = b.Global(I32, [ I32Const 0 ])
    let lineOut = b.Global(str, [ RefNull(Idx T.Str) ])
    let inBlocking = b.Global(I32, [ I32Const 0 ])
    let readyHead = b.Global(nodes, [ RefNull(Idx T.NodeList) ])
    let readyTail = b.Global(nodes, [ RefNull(Idx T.NodeList) ])
    let waitHead = b.Global(nodes, [ RefNull(Idx T.NodeList) ])
    let waitTail = b.Global(nodes, [ RefNull(Idx T.NodeList) ])
    let sleeps = b.Global(nodes, [ RefNull(Idx T.NodeList) ])
    let epoch = b.Global(I32, [ I32Const 0 ])
    let loopActive = b.Global(I32, [ I32Const 0 ])
    let awaiting = b.Global(I32, [ I32Const 0 ])
    let jsPending = b.Global(I32, [ I32Const 0 ])
    let smallInts = b.Global(refNull T.Env, [ RefNull(Idx T.Env) ])
    let callCount = b.Global(I32, [ I32Const 0 ])
    let nodeCount = b.Global(I32, [ I32Const 0 ])
    let forceDepth = b.Global(I32, [ I32Const 0 ])
    let effectsAtAttempt = b.Global(I32, [ I32Const 0 ])
    let restartsOff = b.Global(I32, [ I32Const 0 ])

    let panicWith (msg: string) = b.Str msg @ [ Call panic; Unreachable ]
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
    member _.RunWorld = runWorld
    member _.FreshWorld = freshWorld
    member _.DoEffect = doEffect
    member _.WithResult = withResult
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
    member _.Compare = compare
    member _.CurrentStack = currentStack
    member _.Concat2 = concat2
    member _.CopyToMem = copyToMem
    member _.EvalReset = evalReset
    member _.EvalDepth = evalDepth

    member _.Exports: (string * int) list =
        if not jsMode then
            []
        else
            [ "forg_force", force
              "forg_int", intOf
              "forg_mk_int", mkInt
              "forg_float", floatOf
              "forg_mk_float", mkFloat
              "forg_bool", isTrue
              "forg_mk_bool", jsMkBool
              "forg_str_out", jsStrOut
              "forg_str_in", jsStrIn
              "forg_scratch", jsScratch
              "forg_tag", jsTag
              "forg_field", jsField
              "forg_cons", cons
              "forg_nil", nil
              "forg_just", just
              "forg_nothing", nothing
              "forg_ok", ok
              "forg_err", err
              "forg_apply", apply
              "forg_run", jsRun
              "forg_run_eff", jsRunEff
              "forg_run_node", jsRunNode
              "forg_fail", jsFail ]

    member _.IntOf = intOf
    member _.MkInt = mkInt
    member _.FloatOf = floatOf
    member _.MkFloat = mkFloat
    member _.StrOf = strOf
    member _.Nil = nil
    member _.Cons = cons
    member _.Just = just
    member _.Nothing = nothing
    member _.Ok = ok
    member _.Err = err
    member _.MkData = mkData
    member _.Env1 = env1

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

    member _.Init: Instr list =
        [ I32Const 0; ArrayNewDefault T.Env; GlobalSet emptyEnv; I32Const 263168; ArrayNewDefault T.Env; GlobalSet smallInts
          I32Const 64; ArrayNewDefault T.Str; GlobalSet acc ]

    member this.Define() =
        let def index locals body = b.Define(index, locals, body)

        def force [] [ L 0; RefTest(Idx T.Thunk); If(Result anyref, [ L 0; Call thunkEval ], [ L 0 ]) ]

        let loopPanic = panicWith "This value depends on itself (an infinite loop)."

        let waitForOtherStack =
            if not jsMode then
                loopPanic
            else
                [ whileLoop [ L 1; StructGet(T.Thunk, 0); I32Const 1; I32Eq ] [
                      L 1; StructGet(T.Thunk, 3); RefCast I31; I31GetU; GlobalGet currentStack; I32Eq
                      If(NoResult, loopPanic, [])
                      GlobalGet currentStack; S 3; Call jsYield; L 3; GlobalSet currentStack ]
                  L 1; StructGet(T.Thunk, 3); Return ]

        let resumeWaiting loopDepth =
            [ L 2; I32Eqz; If(NoResult, [ L 5; GlobalSet effectsAtAttempt; L 6; Return ], [])
              L 2; I32Const 2; I32Sub; S 2
              L 1; L 2; ArrayGet T.Env; S 3
              L 1; L 2; I32Const 1; I32Add; ArrayGet T.Env; RefCast I31; I31GetU; S 4
              Br loopDepth ]

        let leaveThunk =
            [ GlobalGet forceDepth; I32Const 1; I32Sub; GlobalSet forceDepth ]

        if restarts then
            def thunkEval [ refNull T.Thunk ] (
                [ L 0; RefCast(Idx T.Thunk); S 1
                  L 1; StructGet(T.Thunk, 0); I32Const 2; I32Eq
                  If(NoResult, [ L 1; StructGet(T.Thunk, 3); Return ], [])
                  GlobalGet forceDepth; I32Eqz; GlobalGet forceDepth; I32Const catchDepth; I32Eq; I32Or
                  If(NoResult, [ L 0; ReturnCall thunkCatching ], [])
                  L 0; ReturnCall thunkRun ]
            )

            def thunkRun [ refNull T.Thunk; anyref; anyref ] (
                [ L 0; RefCast(Idx T.Thunk); S 1
                  L 1; StructGet(T.Thunk, 0); I32Const 2; I32Eq
                  If(NoResult, [ L 1; StructGet(T.Thunk, 3); Return ], [])
                  GlobalGet restartsOff; I32Eqz; GlobalGet forceDepth; I32Const deepLimit; I32GeU; I32And
                  GlobalGet nodeCount; GlobalGet effectsAtAttempt; I32Eq; I32And
                  If(NoResult, [ L 0; Throw deepTag ], [])
                  L 1; StructGet(T.Thunk, 0); I32Const 1; I32Eq
                  If(NoResult, loopPanic, [])
                  L 1; I32Const 1; StructSet(T.Thunk, 0)
                  GlobalGet forceDepth; I32Const 1; I32Add; GlobalSet forceDepth
                  Block(
                      Result anyref,
                      [ TryTable(Result anyref, [ CatchTag(deepTag, 0) ], [ L 1; StructGet(T.Thunk, 2); L 1; StructGet(T.Thunk, 1); CallRef T.ThunkCode; Call force ])
                        S 2; L 1; L 2; StructSet(T.Thunk, 3); L 1; I32Const 2; StructSet(T.Thunk, 0) ]
                      @ leaveThunk
                      @ [ L 1; RefNull(Idx T.ThunkCode); StructSet(T.Thunk, 1); L 1; RefNull(Idx T.Env); StructSet(T.Thunk, 2); L 2; Return ]
                  )
                  S 3; L 1; I32Const 0; StructSet(T.Thunk, 0) ]
                @ leaveThunk
                @ [ L 3; Throw deepTag ]
            )

            def thunkCatching [ refNull T.Env; I32; anyref; I32; I32; anyref; anyref; I32; refNull T.Env ] [
                GlobalGet effectsAtAttempt; S 5; L 0; S 3
                Loop(
                    NoResult,
                    [ GlobalGet nodeCount; GlobalSet effectsAtAttempt
                      Block(Result anyref, [ TryTable(Result anyref, [ CatchTag(deepTag, 0) ], [ L 3; Call thunkRun ]); S 6 ] @ resumeWaiting 1)
                      S 7
                      L 7; RefCast Eq; L 3; RefCast Eq; RefEq
                      If(NoResult, [ L 5; GlobalSet effectsAtAttempt; L 7; Throw deepTag ], [])
                      L 4; I32Const 1; I32Add; Tee 4; I32Const mostStops; I32GtU
                      If(
                          NoResult,
                          [ GlobalGet restartsOff; S 8; I32Const 1; GlobalSet restartsOff; L 3; Call thunkRun; S 6; L 8; GlobalSet restartsOff ]
                          @ resumeWaiting 1,
                          []
                      )
                      L 1; RefIsNull; If(NoResult, [ I32Const 32; ArrayNewDefault T.Env; S 1 ], [])
                      L 2; L 1; ArrayLen; I32Eq
                      If(
                          NoResult,
                          [ L 2; I32Const mostWaiting; I32GeU
                            If(NoResult, panicWith "This value is nested too deeply to compute (probably an infinite loop).", [])
                            L 2; I32Const 2; I32Mul; ArrayNewDefault T.Env; S 9
                            L 9; I32Const 0; L 1; I32Const 0; L 2; ArrayCopy(T.Env, T.Env)
                            L 9; S 1 ],
                          []
                      )
                      L 1; L 2; L 3; ArraySet T.Env; L 1; L 2; I32Const 1; I32Add; L 4; RefI31; ArraySet T.Env
                      L 2; I32Const 2; I32Add; S 2
                      L 7; S 3; I32Const 0; S 4
                      Br 0 ]
                )
                Unreachable ]
        else
            def thunkEval [ refNull T.Thunk; anyref; I32 ] (
                [ L 0; RefCast(Idx T.Thunk); S 1
                  L 1; StructGet(T.Thunk, 0); I32Const 2; I32Eq
                  If(NoResult, [ L 1; StructGet(T.Thunk, 3); Return ], [])
                  L 1; StructGet(T.Thunk, 0); I32Const 1; I32Eq
                  If(NoResult, waitForOtherStack, [])
                  L 1; I32Const 1; StructSet(T.Thunk, 0)
                  Seq(if jsMode then [ L 1; GlobalGet currentStack; RefI31; StructSet(T.Thunk, 3) ] else [])
                  Seq(if trackEval then [ L 1; Call evalPush ] else [])
                  L 1; StructGet(T.Thunk, 2); L 1; StructGet(T.Thunk, 1); CallRef T.ThunkCode; Call force; S 2
                  L 1; L 2; StructSet(T.Thunk, 3)
                  L 1; I32Const 2; StructSet(T.Thunk, 0)
                  Seq(if trackEval then [ GlobalGet evalDepth; I32Const 1; I32Sub; GlobalSet evalDepth ] else [])
                  L 1; RefNull(Idx T.ThunkCode); StructSet(T.Thunk, 1)
                  L 1; RefNull(Idx T.Env); StructSet(T.Thunk, 2)
                  L 2 ]
            )

        if trackEval then
            def evalPush [ refNull T.Env ] (
                [ GlobalGet evalStack; RefIsNull
                  If(NoResult, [ I32Const 64; ArrayNewDefault T.Env; GlobalSet evalStack ], [])
                  GlobalGet evalDepth; GlobalGet evalStack; ArrayLen; I32Eq
                  If(
                      NoResult,
                      [ GlobalGet evalStack; ArrayLen; I32Const 2; I32Mul; ArrayNewDefault T.Env; S 1
                        L 1; I32Const 0; GlobalGet evalStack; I32Const 0; GlobalGet evalDepth; ArrayCopy(T.Env, T.Env)
                        L 1; GlobalSet evalStack ],
                      []
                  )
                  GlobalGet evalStack; GlobalGet evalDepth; L 0; ArraySet T.Env
                  GlobalGet evalDepth; I32Const 1; I32Add; GlobalSet evalDepth ]
            )

            def evalReset [ I32; refNull T.Thunk ] (
                [ L 0; S 1
                  whileLoop [ L 1; GlobalGet evalDepth; I32LtS ] [
                      GlobalGet evalStack; L 1; ArrayGet T.Env; RefCast(Idx T.Thunk); S 2
                      L 2; StructGet(T.Thunk, 0); I32Const 1; I32Eq; If(NoResult, [ L 2; I32Const 0; StructSet(T.Thunk, 0) ], [])
                      GlobalGet evalStack; L 1; RefNull Any; ArraySet T.Env
                      L 1; I32Const 1; I32Add; S 1 ]
                  L 0; GlobalSet evalDepth ]
            )

        def apply [ refNull T.Closure ] (
            [ L 0; Call force; RefCast(Idx T.Closure); S 2
              L 2; StructGet(T.Closure, 1); L 1; L 2; StructGet(T.Closure, 0); ReturnCallRef T.Code ]
        )

        if jsMode then
            def panic [] [ L 0; Call strToMem; Call jsPanic; Unreachable ]
        else
            def panic [] (
                [ I32Const 2 ; Seq(b.Str "forg: "); Call writeStr; I32Const 2; L 0; Call writeStr; I32Const 2 ; Seq(b.Str "\n"); Call writeStr; I32Const 1; Call procExit; Unreachable ]
            )

        let scratch = MemoryPages * 65536

        def jsScratch [ I32 ] (
            [ L 0; I32Const(scratch + 65535); I32Add; I32Const 16; I32ShrU; S 1
              L 1; MemorySize; I32GtU
              If(NoResult, [ L 1; MemorySize; I32Sub; MemoryGrow; Drop ], [])
              I32Const scratch ]
        )

        def strToMem [ I32; I32 ] (
            [ L 0; ArrayLen; Call jsScratch; Drop
              whileLoop [ L 1; L 0; ArrayLen; I32LtS ] [
                  L 1; I32Const scratch; I32Add; L 0; L 1; ArrayGetU T.Str; I32Store8 0
                  L 1; I32Const 1; I32Add; S 1 ]
              L 0; ArrayLen ]
        )

        def jsStrOut [] [ L 0; Call strOf; Call strToMem ]

        def jsStrIn [ refNull T.Str; I32 ] (
            [ L 0; ArrayNewDefault T.Str; S 1
              whileLoop [ L 2; L 0; I32LtS ] [
                  L 1; L 2; L 2; I32Const scratch; I32Add; I32Load8U 0; ArraySet T.Str
                  L 2; I32Const 1; I32Add; S 2 ]
              L 1 ]
        )

        def jsMkBool [] [ L 0; RefI31 ]
        def jsTag [] [ L 0; forceI; tagOf.[0]; tagOf.[1] ]
        def jsField [] [ L 0; forceI; fieldsOf.[0]; fieldsOf.[1]; L 1; ArrayGet T.Env ]

        let enterNewStack = [ GlobalGet nextStack; I32Const 1; I32Add; GlobalSet nextStack; GlobalGet nextStack; GlobalSet currentStack ]

        def jsRun [] (enterNewStack @ [ L 0; Call freshWorld; Call apply; Call runWorld; RefNull Any ])

        def jsRunEff [ refNull T.Ref ] (
            enterNewStack
            @ [ RefNull Any; StructNew T.Ref; S 1
                L 0; b.RefFunc captureCode; L 1; Call env1; StructNew T.Closure; Call apply
                Call freshWorld; Call apply; Call runWorld; L 1; StructGet(T.Ref, 0) ]
        )

        def captureCode [] (
            [ L 0; I32Const 0; ArrayGet T.Env; RefCast(Idx T.Ref); L 1; StructSet(T.Ref, 0)
              b.RefFunc worldIdCode; RefNull(Idx T.Env); StructNew T.Closure ]
        )

        def worldIdCode [] [ L 1 ]

        def writeStr [ I32; I32; I32; I32; I32 ] (
            [ L 1; ArrayLen; S 3; I32Const 0; S 2
              whileLoop [ L 2; L 3; I32LtS ] [
                  L 3; L 2; I32Sub; S 4
                  L 4; I32Const BufSize; I32GtS; If(NoResult, [ I32Const BufSize; S 4 ], [])
                  I32Const 0; S 5
                  whileLoop [ L 5; L 4; I32LtS ] [
                      L 5; I32Const OutBuf; I32Add; L 1; L 2; L 5; I32Add; ArrayGetU T.Str; I32Store8 0
                      L 5; I32Const 1; I32Add; S 5 ]
                  I32Const 0; S 5
                  whileLoop [ L 5; L 4; I32LtS ] [
                      I32Const 0; I32Const OutBuf; L 5; I32Add; I32Store 0
                      I32Const 4; L 4; L 5; I32Sub; I32Store 0
                      L 0; I32Const 0; I32Const 1; I32Const 8; Call fdWrite; S 6
                      L 6; I32Eqz
                      If(NoResult, [ L 5; I32Const 8; I32Load 0; I32Add; S 5 ], [
                          L 6; I32Const ErrnoAgain; I32Eq; I32Eqz; If(NoResult, [ L 4; S 5 ], []) ]) ]
                  L 2; L 4; I32Add; S 2 ] ]
        )

        def concat2 [ refNull T.Str ] (
            [ L 0; ArrayLen; L 1; ArrayLen; I32Add; ArrayNewDefault T.Str; S 2
              L 2; I32Const 0; L 0; I32Const 0; L 0; ArrayLen; ArrayCopy(T.Str, T.Str)
              L 2; L 0; ArrayLen; L 1; I32Const 0; L 1; ArrayLen; ArrayCopy(T.Str, T.Str)
              L 2; RefAsNonNull ]
        )

        def strOf [] [ L 0; forceI; RefCast(Idx T.Str) ]
        def intOf [] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.Big)
              If(NoResult, panicWith "This number is too large here: it has to fit in 64 bits.", [])
              L 0; RefCast(Idx T.Int); StructGet(T.Int, 0) ]
        )
        def floatOf [] [ L 0; forceI; RefCast(Idx T.Float); StructGet(T.Float, 0) ]
        def isTrue [] [ L 0; forceI; RefCast I31; I31GetU ]
        def mkInt [ I32; anyref ] (
            [ L 0; I64Const 1024L; I64Add; I64Const 263168L; I64LtU
              If(
                  Result anyref,
                  [ L 0; I64Const 1024L; I64Add; I32WrapI64; S 1
                    GlobalGet smallInts; L 1; ArrayGet T.Env; Tee 2; RefIsNull
                    If(Result anyref, [ L 0; StructNew T.Int; S 2; GlobalGet smallInts; L 1; L 2; ArraySet T.Env; L 2 ], [ L 2 ]) ],
                  [ L 0; StructNew T.Int ]
              ) ]
        )
        def mkFloat [] [ L 0; StructNew T.Float ]
        def mkData [] [ L 0; L 1; L 2; RefNull(Idx T.Env); StructNew T.Data ]
        def nil [] ([ I32Const 0 ; Seq(b.Name "Nil"); GlobalGet emptyEnv; Call mkData ])
        def cons [] ([ I32Const 1 ; Seq(b.Name "Cons"); L 0; L 1; Call env2; Call mkData ])
        def just [] ([ I32Const 0 ; Seq(b.Name "Just"); L 0; Call env1; Call mkData ])
        def nothing [] ([ I32Const 1 ; Seq(b.Name "Nothing"); GlobalGet emptyEnv; Call mkData ])
        def ok [] ([ I32Const 0 ; Seq(b.Name "Ok"); L 0; Call env1; Call mkData ])
        def err [] ([ I32Const 1 ; Seq(b.Name "Err"); L 0; Call env1; Call mkData ])
        def mkThunk [] [ I32Const 0; L 0; L 1; RefNull Any; StructNew T.Thunk ]
        def env1 [] [ L 0; ArrayNewFixed(T.Env, 1) ]
        def env2 [] [ L 0; L 1; ArrayNewFixed(T.Env, 2) ]

        def strEq [ I32 ] (
            [ L 0; ArrayLen; L 1; ArrayLen; I32Ne; If(NoResult, [ I32Const 0; Return ], [])
              I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 0; L 2; ArrayGetU T.Str; L 1; L 2; ArrayGetU T.Str; I32Ne; If(NoResult, [ I32Const 0; Return ], [])
                  L 2; I32Const 1; I32Add; S 2 ]
              I32Const 1 ]
        )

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

        def substr [ refNull T.Str ] (
            [ L 2; ArrayNewDefault T.Str; S 3
              L 3; I32Const 0; L 0; L 1; L 2; ArrayCopy(T.Str, T.Str)
              L 3; RefAsNonNull ]
        )

        let floatCase (op: Instr) =
            [ L 0; RefTest(Idx T.Float)
              If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); op; Call mkFloat; Return ], []) ]

        let intCase (compute: Instr list) (overflows: Instr list) =
            [ L 0; RefTest(Idx T.Int); L 1; RefTest(Idx T.Int); I32And
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2
                    L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); S 3 ]
                  @ compute
                  @ overflows
                  @ [ I32Eqz; If(NoResult, [ L 4; Call mkInt; Return ], []) ],
                  []
              ) ]

        let arith (op: Instr) (compute: Instr list) (overflows: Instr list) (bigOp: int) =
            [ L 0; forceI; S 0; L 1; forceI; S 1 ] @ floatCase op @ intCase compute overflows @ [ L 0; L 1; Call bigOp ]

        def add [ I64; I64; I64 ] (
            arith F64Add [ L 2; L 3; I64Add; S 4 ] [ L 2; L 4; I64Xor; L 3; L 4; I64Xor; I64And; I64Const 0L; I64LtS ] big.Add
        )

        def sub [ I64; I64; I64 ] (
            arith F64Sub [ L 2; L 3; I64Sub; S 4 ] [ L 2; L 3; I64Xor; L 2; L 4; I64Xor; I64And; I64Const 0L; I64LtS ] big.Sub
        )

        def mul [ I64; I64; I64 ] (
            arith
                F64Mul
                [ L 2; L 3; I64Mul; S 4 ]
                [ L 2; I64Eqz
                  If(
                      Result I32,
                      [ I32Const 0 ],
                      [ L 2; I64Const -1L; I64Eq
                        If(Result I32, [ L 3; I64Const System.Int64.MinValue; I64Eq ], [ L 4; L 2; I64DivS; L 3; I64Ne ]) ]
                  ) ]
                big.Mul
        )

        let divLike (intOp: Instr) (floatOp: Instr list) (bigOp: int) =
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Float)
              If(
                  NoResult,
                  [ L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Const 0.0; F64Eq
                    If(NoResult, b.Str "division by zero" @ [ Call err; Return ], [])
                    L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0) ]
                  @ floatOp
                  @ [ Call mkFloat; Call ok; Return ],
                  []
              )
              L 1; RefTest(Idx T.Int)
              If(
                  NoResult,
                  [ L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64Eqz
                    If(NoResult, b.Str "division by zero" @ [ Call err; Return ], []) ],
                  []
              )
              L 0; RefTest(Idx T.Int); L 1; RefTest(Idx T.Int); I32And
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2
                    L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); S 3
                    L 2; I64Const System.Int64.MinValue; I64Eq; L 3; I64Const -1L; I64Eq; I32And; I32Eqz
                    If(NoResult, [ L 2; L 3; intOp; Call mkInt; Call ok; Return ], []) ],
                  []
              )
              L 0; L 1; Call bigOp; Call ok ]

        def div [ I64; I64 ] (divLike I64DivS [ F64Div ] big.Div)
        def rem [ I64; I64; F64; F64 ] (
            divLike I64RemS [ S 5; S 4; L 4; L 4; L 5; F64Div; F64Trunc; L 5; F64Mul; F64Sub ] big.Mod
        )

        def equal [ I32; I32; refNull T.Env; refNull T.Env ] (
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Int); L 1; RefTest(Idx T.Big); I32And; L 0; RefTest(Idx T.Big); L 1; RefTest(Idx T.Int); I32And; I32Or
              If(NoResult, [ I32Const 0; Return ], [])
              L 0; RefTest(Idx T.Int)
              If(NoResult, [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); I64Eq; Return ], [])
              L 0; RefTest(Idx T.Big)
              If(NoResult, [ L 0; L 1; Call big.Cmp; I32Eqz; Return ], [])
              L 0; RefTest(Idx T.Float)
              If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Eq; Return ], [])
              L 0; RefTest(Idx T.Str)
              If(NoResult, [ L 0; RefCast(Idx T.Str); L 1; RefCast(Idx T.Str); Call strEq; Return ], [])
              L 0; RefTest I31
              If(NoResult, [ L 0; RefCast I31; I31GetU; L 1; RefCast I31; I31GetU; I32Eq; Return ], [])
              L 0; RefTest(Idx T.Closure)
              If(NoResult, panicWith "Functions cannot be compared.", [])
              L 0; Call treeKind; If(NoResult, [ L 0; Call treeItems; L 1; Call treeItems; Call equal; Return ], [])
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

        def compare [ F64; F64; I32; I32; I32 ] (
            [ L 0; forceI; S 0; L 1; forceI; S 1
              L 0; RefTest(Idx T.Big); L 1; RefTest(Idx T.Big); I32Or
              If(NoResult, [ L 0; L 1; Call big.Cmp; Return ], [])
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
                    L 2; L 2; F64Ne; If(NoResult, [ L 3; L 3; F64Ne; If(Result I32, [ I32Const 0 ], [ I32Const -1 ]); Return ], [])
                    L 3; L 3; F64Ne; If(NoResult, [ I32Const 1; Return ], [])
                    L 2; L 3; F64Lt; If(NoResult, [ I32Const -1; Return ], [])
                    L 2; L 3; F64Gt; If(NoResult, [ I32Const 1; Return ], [])
                    I32Const 0; Return ],
                  []
              )
              L 0; RefTest(Idx T.Str); If(NoResult, [ L 0; RefCast(Idx T.Str); L 1; RefCast(Idx T.Str); Call strCompare; Return ], [])
              L 0; RefTest I31
              If(
                  NoResult,
                  [ L 0; RefCast I31; I31GetU; L 1; RefCast I31; I31GetU; I32LtU; If(NoResult, [ I32Const -1; Return ], [])
                    L 0; RefCast I31; I31GetU; L 1; RefCast I31; I31GetU; I32GtU; If(NoResult, [ I32Const 1; Return ], [])
                    I32Const 0; Return ],
                  []
              )
              L 0; RefTest(Idx T.Closure); If(NoResult, panicWith "Functions cannot be compared.", [])
              L 0; RefTest(Idx T.Data); I32Eqz; If(NoResult, panicWith "These values cannot be compared.", [])
              L 0; Call treeKind; If(NoResult, [ L 0; Call treeItems; L 1; Call treeItems; Call compare; Return ], [])
              L 0; RefCast(Idx T.Data); StructGet(T.Data, 0); L 1; RefCast(Idx T.Data); StructGet(T.Data, 0); I32LtS; If(NoResult, [ I32Const -1; Return ], [])
              L 0; RefCast(Idx T.Data); StructGet(T.Data, 0); L 1; RefCast(Idx T.Data); StructGet(T.Data, 0); I32GtS; If(NoResult, [ I32Const 1; Return ], [])
              L 0; RefCast(Idx T.Data); StructGet(T.Data, 2); ArrayLen; S 5
              whileLoop [ L 4; L 5; I32LtS ] [
                  L 0; RefCast(Idx T.Data); StructGet(T.Data, 2); L 4; ArrayGet T.Env
                  L 1; RefCast(Idx T.Data); StructGet(T.Data, 2); L 4; ArrayGet T.Env
                  Call compare; Tee 6; If(NoResult, [ L 6; Return ], [])
                  L 4; I32Const 1; I32Add; S 4 ]
              I32Const 0 ]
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

        def update [ refNull T.Data; refNull T.Env ] (
            [ L 0; forceI; RefCast(Idx T.Data); S 3
              L 3; StructGet(T.Data, 2); ArrayLen; ArrayNewDefault T.Env; S 4
              L 4; I32Const 0; L 3; StructGet(T.Data, 2); I32Const 0; L 3; StructGet(T.Data, 2); ArrayLen; ArrayCopy(T.Env, T.Env)
              L 4; L 1; L 2; ArraySet T.Env
              L 3; StructGet(T.Data, 0); L 3; StructGet(T.Data, 1); L 4; L 3; StructGet(T.Data, 3); StructNew T.Data ]
        )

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

        def show [ refNull T.Data; refNull T.Str; I32; I32; anyref; I32 ] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.Str); If(NoResult, [ L 0; RefCast(Idx T.Str); Call showString; Return ], [])
              L 0; RefTest(Idx T.Int); If(NoResult, [ L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); Call showInt; Return ], [])
              L 0; RefTest(Idx T.Big); If(NoResult, [ L 0; Call big.Show; Return ], [])
              L 0; RefTest(Idx T.Float); If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); Call big.ShowFloat; Return ], [])
              L 0; RefTest I31
              If(NoResult, [ L 0; RefCast I31; I31GetU; If(Result(refOf T.Str), b.Str "True", b.Str "False"); Return ], [])
              L 0; RefTest(Idx T.Closure); If(NoResult, [ Seq(b.Str "<function>"); Return ], [])
              L 0; RefTest(Idx T.World); If(NoResult, [ Seq(b.Str "<world>"); Return ], [])
              L 0; RefTest(Idx T.Ref); If(NoResult, [ Seq(b.Str "<ref>"); Return ], [])
              Seq(if trackEval then [ L 0; RefTest(Idx T.Data); I32Eqz; If(NoResult, [ Seq(b.Str "<node>"); Return ], []) ] else [])
              L 0; RefCast(Idx T.Data); S 1
              L 0; Call treeKind; S 3
              L 3
              If(
                  NoResult,
                  [ L 3; I32Const 1; I32Eq
                    If(Result(refOf T.Str), b.Str "Map.fromList ", [ L 3; I32Const 2; I32Eq; If(Result(refOf T.Str), b.Str "Set.fromList ", b.Str "Vector.fromList ") ])
                    L 0; Call treeItems; Call show; Call concat2; Return ],
                  []
              ) ]
            @ [ L 1; StructGet(T.Data, 1) ; Seq(b.Name "Nil"); Call strEq ]
            @ [ L 1; StructGet(T.Data, 1) ; Seq(b.Name "Cons"); Call strEq; I32Or ]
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
            @ [ L 1; StructGet(T.Data, 1); S 2; I32Const 0; S 3; L 1; StructGet(T.Data, 2); ArrayLen; S 4
                whileLoop
                    [ L 3; L 4; I32LtS ]
                    ([ L 2; Seq(b.Str " "); Call concat2; L 1; StructGet(T.Data, 2); L 3; ArrayGet T.Env; Call showArg; Call concat2; S 2
                       L 3; I32Const 1; I32Add; S 3 ])
                L 2; RefAsNonNull ]
        )

        def showArg [ refNull T.Str ] (
            [ L 0; Call show; S 1
              L 0; forceI; S 0
              L 0; Call treeKind; If(NoResult, [ Seq(b.Str "("); L 1; Call concat2; Seq(b.Str ")"); Call concat2; Return ], [])
              L 0; RefTest(Idx T.Data)
              If(
                  NoResult,
                  [ L 0; RefCast(Idx T.Data); StructGet(T.Data, 2); ArrayLen; I32Const 0; I32GtS
                    L 0; RefCast(Idx T.Data); StructGet(T.Data, 3); RefIsNull; I32And
                    L 0; RefCast(Idx T.Data); StructGet(T.Data, 1); Seq(b.Name "Cons"); Call strEq; I32Eqz; I32And
                    If(NoResult, [ Seq(b.Str "("); L 1; Call concat2; Seq(b.Str ")"); Call concat2; Return ], []) ],
                  []
              )
              L 0; RefTest(Idx T.Float)
              If(NoResult, [ L 0; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Const 0.0; F64Lt; If(NoResult, [ Seq(b.Str "("); L 1; Call concat2; Seq(b.Str ")"); Call concat2; Return ], []) ], [])
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 45; I32Eq
              L 0; RefTest(Idx T.Int); L 0; RefTest(Idx T.Big); I32Or; I32And
              If(NoResult, [ Seq(b.Str "("); L 1; Call concat2 ; Seq(b.Str ")"); Call concat2; Return ], [])
              L 1; RefAsNonNull ]
        )

        def showInterp [] [ L 0; forceI; S 0; L 0; RefTest(Idx T.Str); If(Result anyref, [ L 0 ], [ L 0; Call show ]) ]

        def concatParts [ refNull T.Str; I32; I32; I32; refNull T.Str ] (
            [ I32Const 0; S 3; I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 3; L 0; L 2; ArrayGet T.Env; Call strOf; ArrayLen; I32Add; S 3
                  L 2; I32Const 1; I32Add; S 2 ]
              L 3; ArrayNewDefault T.Str; S 1; I32Const 0; S 2; I32Const 0; S 4
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 0; L 2; ArrayGet T.Env; Call strOf; S 5
                  L 1; L 4; L 5; I32Const 0; L 5; ArrayLen; ArrayCopy(T.Str, T.Str)
                  L 4; L 5; ArrayLen; I32Add; S 4
                  L 2; I32Const 1; I32Add; S 2 ]
              L 1 ]
        )

        def merge [] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.World)
              If(Result anyref, [ L 0; RefCast(Idx T.World); L 1; Call worldOf; Call worldMerge ], [ b.RefFunc mergeCode; L 0; L 1; Call env2; StructNew T.Closure ]) ]
        )

        def mergeCode [] (
            [ L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; Call worldOf
              L 0; I32Const 1; ArrayGet T.Env; L 1; Call apply; Call worldOf
              Call worldMerge ]
        )

        def barrier [] [ L 0; forceI; S 0; L 0; RefTest(Idx T.World); If(Result anyref, [ L 0; RefCast(Idx T.World); Call worldBar ], [ b.RefFunc barrierCode; L 0; Call env1; StructNew T.Closure ]) ]
        def barrierCode [] [ L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; Call worldOf; Call worldBar ]

        def thenOp [] (
            [ L 0; forceI; S 0
              L 0; RefTest(Idx T.World)
              If(Result anyref, [ L 1; L 0; RefCast(Idx T.World); Call worldBar; Call apply ], [ b.RefFunc thenCode; L 0; L 1; Call env2; StructNew T.Closure ]) ]
        )

        def thenCode [] [ L 0; I32Const 1; ArrayGet T.Env; L 0; I32Const 0; ArrayGet T.Env; L 1; Call apply; Call worldOf; Call worldBar; Call apply ]

        let nodeField i = StructGet(T.Node, i)
        let notNull = [ RefIsNull; I32Eqz ]
        let forEach cur body =
            whileLoop ([ L cur ] @ notNull) (body @ [ L cur; StructGet(T.NodeList, 1); S cur ])
        let item cur = [ L cur; StructGet(T.NodeList, 0) ]

        def newNode [] [ GlobalGet nodeCount; I32Const 1; I32Add; GlobalSet nodeCount; I32Const 0; I32Const 0; RefNull(Idx T.NodeList); L 0; L 1; RefNull Any; I32Const 0; I64Const 0L; RefNull(Idx T.CallInfo); StructNew T.Node ]

        def newCall [] [ GlobalGet callCount; I32Const 1; I32Add; GlobalSet callCount; GlobalGet callCount; RefNull Any; I32Const 0; RefNull(Idx T.Cleanups); RefNull(Idx T.Node); StructNew T.CallInfo ]

        def callEnded [] [ L 0; StructGet(T.CallInfo, 4); RefIsNull; If(Result I32, [ I32Const 0 ], [ L 0; StructGet(T.CallInfo, 4); StructGet(T.Node, 0); I32Const 2; I32GeS ]) ]

        def callCancel [ refNull T.Cleanups ] (
            [ L 0; StructGet(T.CallInfo, 2); If(NoResult, [ Return ], [])
              L 0; Call callEnded; If(NoResult, [ Return ], [])
              L 0; I32Const 1; StructSet(T.CallInfo, 2)
              L 0; StructGet(T.CallInfo, 3); S 1
              L 0; RefNull(Idx T.Cleanups); StructSet(T.CallInfo, 3)
              whileLoop [ L 1; RefIsNull; I32Eqz ] [
                  L 0; L 1; StructGet(T.Cleanups, 0); Call startCleanup
                  L 1; StructGet(T.Cleanups, 1); S 1 ] ]
        )

        def callOnCancel [] (
            [ L 0; Call callEnded; If(NoResult, [ Return ], [])
              L 0; StructGet(T.CallInfo, 2)
              If(NoResult, [ L 0; L 1; Call startCleanup ], [ L 0; L 1; L 0; StructGet(T.CallInfo, 3); StructNew T.Cleanups; StructSet(T.CallInfo, 3) ]) ]
        )

        def startCleanup [ callInfo; node; node ] (
            [ Call newCall; S 2
              L 2; L 0; StructGet(T.CallInfo, 1); StructSet(T.CallInfo, 1)
              L 1; L 2; Call worldFor; Call apply; Call worldOf; Call worldBar; StructGet(T.World, 0); S 3
              L 2; L 3; StructSet(T.CallInfo, 4)
              L 0; StructGet(T.CallInfo, 4); S 4
              L 4; L 3; Call addDep ]
        )

        def deadlineOf [] (
            [ L 0; nodeField 8; RefIsNull
              If(Result I64, [ L 0; nodeField 7 ], [ L 0; nodeField 8; StructGet(T.CallInfo, 2); If(Result I64, [ I64Const 0L ], [ L 0; nodeField 7 ]) ]) ]
        )

        def wake [] (
            [ L 0; nodeField 3; I32Const K.Timer; I32Eq
              If(NoResult, [ L 0; I32Const 2; StructSet(T.Node, 0); L 0; nodeField 8; Call callCancel ], [ L 0; RefNull Any; Call complete ]) ]
        )

        def addDep [] (
            [ L 1; RefIsNull; If(NoResult, [ Return ], [])
              L 1; nodeField 0; I32Const 2; I32Eq; If(NoResult, [ Return ], [])
              L 1; nodeField 0; I32Const 3; I32Eq; If(NoResult, [ L 0; I32Const 3; StructSet(T.Node, 0); L 0; L 1; nodeField 5; StructSet(T.Node, 5); Return ], [])
              L 0; L 0; nodeField 1; I32Const 1; I32Add; StructSet(T.Node, 1)
              L 1; L 0; L 1; nodeField 2; StructNew T.NodeList; StructSet(T.Node, 2) ]
        )

        def arm [] (
            [ L 0; nodeField 1; I32Eqz; L 0; nodeField 0; I32Eqz; I32And
              If(
                  NoResult,
                  [ L 0; nodeField 3; I32Const K.Join; I32Eq
                    If(NoResult, [ L 0; RefNull Any; Call complete ], [ L 0; Call enqueue ]) ],
                  []
              ) ]
        )

        let notifyAwaited =
            if not jsMode then
                []
            else
                [ L 0; nodeField 7; I64Const -1L; I64Eq
                  If(NoResult, [ GlobalGet awaiting; I32Const 1; I32Sub; GlobalSet awaiting; L 0; Call jsNotify ], []) ]

        def complete [ nodes; node ] (
            [ L 0; I32Const 2; StructSet(T.Node, 0); L 0; L 1; StructSet(T.Node, 5)
              L 0; nodeField 2; S 2; L 0; RefNull(Idx T.NodeList); StructSet(T.Node, 2)
              forEach 2 (
                  item 2
                  @ [ S 3
                      L 3; L 3; nodeField 1; I32Const 1; I32Sub; StructSet(T.Node, 1)
                      L 3; nodeField 1; I32Eqz; L 3; nodeField 0; I32Eqz; I32And; If(NoResult, [ L 3; Call enqueue ], []) ]
              ) ]
            @ notifyAwaited
        )

        def failNode [ nodes ] (
            [ L 0; nodeField 0; I32Const 2; I32GeS; If(NoResult, [ Return ], [])
              L 0; I32Const 3; StructSet(T.Node, 0); L 0; L 1; StructSet(T.Node, 5)
              L 0; nodeField 2; S 2; L 0; RefNull(Idx T.NodeList); StructSet(T.Node, 2)
              forEach 2 (item 2 @ [ L 1; Call failNode ]) ]
            @ notifyAwaited
        )

        def release [] (
            [ L 0; L 0; nodeField 1; I32Const 1; I32Sub; StructSet(T.Node, 1)
              L 0; nodeField 1; I32Eqz; L 0; nodeField 0; I32Eqz; I32And; If(NoResult, [ L 0; Call enqueue ], []) ]
        )

        let queue push pop head tail =
            def push [ nodes ] (
                [ L 0; RefNull(Idx T.NodeList); StructNew T.NodeList; S 1
                  GlobalGet tail; RefIsNull
                  If(NoResult, [ L 1; GlobalSet head ], [ GlobalGet tail; L 1; StructSet(T.NodeList, 1) ])
                  L 1; GlobalSet tail ]
            )
            def pop [ nodes ] (
                [ GlobalGet head; S 0
                  L 0; RefIsNull; If(NoResult, [ RefNull(Idx T.Node); Return ], [])
                  L 0; StructGet(T.NodeList, 1); GlobalSet head
                  GlobalGet head; RefIsNull; If(NoResult, [ RefNull(Idx T.NodeList); GlobalSet tail ], [])
                  L 0; StructGet(T.NodeList, 0) ]
            )

        queue enqueue dequeue readyHead readyTail
        queue waitPush waitPop waitHead waitTail

        def worldOf [] [ L 0; forceI; RefCast(Idx T.World) ]
        def worldAdd [] [ L 0; StructGet(T.World, 0); L 1; L 0; StructGet(T.World, 1); StructNew T.NodeList; L 0; StructGet(T.World, 2); StructNew T.World ]

        def worldBar [ node; nodes ] (
            [ L 0; StructGet(T.World, 1); RefIsNull; If(NoResult, [ L 0; Return ], [])
              I32Const K.Join; RefNull(Idx T.Env); Call newNode; S 1
              L 1; L 0; StructGet(T.World, 0); Call addDep
              L 0; StructGet(T.World, 1); S 2
              forEach 2 ([ L 1 ] @ item 2 @ [ Call addDep ])
              L 1; Call arm
              L 1; RefNull(Idx T.NodeList); L 0; StructGet(T.World, 2); StructNew T.World ]
        )

        def worldMerge [ nodes; nodes; node; node ] (
            [ L 0; StructGet(T.World, 2); L 1; StructGet(T.World, 2); RefEq; I32Eqz
              If(NoResult, panicWith "These two Worlds belong to different calls, so they cannot be merged. A World cannot be kept and used by another call.", [])
              GlobalGet epoch; I32Const 1; I32Add; GlobalSet epoch
              L 0; StructGet(T.World, 1); S 2
              forEach 2 (item 2 @ [ GlobalGet epoch; StructSet(T.Node, 6) ])
              L 0; StructGet(T.World, 1); S 3
              L 1; StructGet(T.World, 1); S 2
              forEach 2 (
                  item 2
                  @ [ S 5
                      L 5; nodeField 6; GlobalGet epoch; I32Ne
                      If(NoResult, [ L 5; GlobalGet epoch; StructSet(T.Node, 6); L 5; L 3; StructNew T.NodeList; S 3 ], []) ]
              )
              L 0; StructGet(T.World, 0); L 1; StructGet(T.World, 0); RefEq
              If(NoResult, [ L 0; StructGet(T.World, 0); L 3; L 0; StructGet(T.World, 2); StructNew T.World; Return ], [])
              I32Const K.Join; RefNull(Idx T.Env); Call newNode; S 4
              L 4; L 0; StructGet(T.World, 0); Call addDep
              L 4; L 1; StructGet(T.World, 0); Call addDep
              L 4; Call arm
              L 4; L 3; L 0; StructGet(T.World, 2); StructNew T.World ]
        )

        def effect [ node ] (
            [ L 0; Call worldOf; StructGet(T.World, 2); Call callEnded
              If(NoResult, panicWith "This World belongs to a call that has ended. A World cannot be kept and used by another call.", [])
              L 1; L 2; Call newNode; S 3
              L 3; L 0; Call worldOf; StructGet(T.World, 2); StructSet(T.Node, 8)
              L 3; L 0; Call worldOf; StructGet(T.World, 0); Call addDep
              L 3; Call arm
              L 3 ]
        )

        def doEffect [] [ L 0; Call worldOf; L 0; L 1; L 2; Call effect; Call worldAdd ]

        def withResult [ node; wld; node; node; node ] (
            [ L 0; L 1; L 2; Call effect; S 4
              L 0; Call worldOf; L 4; Call worldAdd; S 5
              I32Const K.Cont; RefNull(Idx T.Env); Call newNode; S 6; L 6; I32Const 1; StructSet(T.Node, 1)
              I32Const K.Cont; RefNull(Idx T.Env); Call newNode; S 7; L 7; I32Const 1; StructSet(T.Node, 1)
              I32Const K.Build; L 3; L 4; L 5; L 6; L 7; ArrayNewFixed(T.Env, 5); Call newNode; S 8
              L 8; L 5; StructGet(T.World, 2); StructSet(T.Node, 8)
              L 8; L 4; Call addDep; L 8; Call arm
              L 6; L 7; L 5; StructGet(T.World, 1); StructNew T.NodeList; L 5; StructGet(T.World, 2); StructNew T.World ]
        )

        let argN i = [ L 1; I32Const i; ArrayGet T.Env ]
        let nodeArg i = argN i @ [ RefCast(Idx T.Node) ]
        let callPartial = argN 0 @ [ RefCast(Idx T.Partial); StructGet(T.Partial, 2) ] @ argN 0 @ [ RefCast(Idx T.Partial); StructGet(T.Partial, 0); CallRef T.Impl ]
        let done' = [ L 0; RefNull Any; Call complete; Return ]
        let case k body = [ L 2; I32Const k; I32Eq; If(NoResult, body, []) ]

        let spawnUserCode =
            if not jsMode then
                []
            else
                [ L 0; nodeField 0; I32Eqz
                  L 2; I32Const K.Call; I32Eq; L 2; I32Const K.JsCall; I32Eq; I32Or; L 2; I32Const K.Build; I32Eq; I32Or
                  I32And
                  If(NoResult, [ GlobalGet jsPending; I32Const 1; I32Add; GlobalSet jsPending; L 0; I32Const 1; StructSet(T.Node, 0); L 0; Call jsSpawn; Return ], []) ]

        let skipCancelled =
            [ L 0; nodeField 8; RefIsNull; I32Eqz
              If(
                  NoResult,
                  [ L 0; nodeField 8; StructGet(T.CallInfo, 2)
                    If(NoResult, [ L 2; I32Const K.Build; I32Eq; If(NoResult, nodeArg 3 @ [ Call release ] @ nodeArg 4 @ [ Call release ], []) ] @ done', []) ],
                  []
              ) ]

        def runNode [ refNull T.Env; I32; anyref; refNull T.Ref; wld; nodes; I32; node ] (
            [ L 0; nodeField 4; S 1; L 0; nodeField 3; S 2 ]
            @ skipCancelled
            @ spawnUserCode
            @ [ L 2; I32Const K.Call; I32Eq; L 2; I32Const K.JsCall; I32Eq; I32Or
                If(NoResult, [ L 0 ] @ callPartial @ [ Call complete; Return ], []) ]
            @ case
                K.Sleep
                (argN 0 @ [ Call intOf; I64Const 0L; I64LeS; If(NoResult, done', []) ]
                 @ [ L 0; Call now ]
                 @ argN 0
                 @ [ Call intOf; I64Const 1000000L; I64Mul; I64Add; StructSet(T.Node, 7)
                     L 0; I32Const 1; StructSet(T.Node, 0)
                     L 0; GlobalGet sleeps; StructNew T.NodeList; GlobalSet sleeps; Return ])
            @ case K.Cancel (argN 0 @ [ forceI; RefCast(Idx T.CallInfo); Call callCancel ] @ done')
            @ case
                K.Timeout
                (argN 0 @ [ Call intOf; I64Const 0L; I64LeS; If(NoResult, done', []) ]
                 @ [ I32Const K.Timer; RefNull(Idx T.Env); Call newNode; S 8
                     L 8; Call now ]
                 @ argN 0
                 @ [ Call intOf; I64Const 1000000L; I64Mul; I64Add; StructSet(T.Node, 7)
                     L 8; I32Const 1; StructSet(T.Node, 0)
                     L 8; L 0; nodeField 8; StructSet(T.Node, 8)
                     L 8; GlobalGet sleeps; StructNew T.NodeList; GlobalSet sleeps ]
                 @ done')
            @ case
                K.ReadLine
                [ GlobalGet waitHead; RefIsNull
                  If(
                      NoResult,
                      [ Call tryReadLine; S 7
                        L 7
                        If(NoResult, [ L 0; L 7; I32Const 1; I32Eq; If(Result anyref, [ GlobalGet lineOut ], [ Seq(b.Str "") ]); Call complete; Return ], []) ],
                      []
                  )
                  L 0; I32Const 1; StructSet(T.Node, 0)
                  L 0; Call waitPush; Return ]
            @ case
                K.Build
                (argN 0 @ nodeArg 1 @ [ nodeField 5; Call apply ] @ argN 2 @ [ Call apply; Call worldOf; S 5 ]
                 @ nodeArg 3 @ [ L 5; StructGet(T.World, 0); Call addDep ]
                 @ nodeArg 4 @ [ L 5; StructGet(T.World, 0); Call addDep ]
                 @ [ L 5; StructGet(T.World, 1); S 6 ]
                 @ [ forEach 6 (nodeArg 4 @ item 6 @ [ Call addDep ]) ]
                 @ nodeArg 3 @ [ Call release ] @ nodeArg 4 @ [ Call release ]
                 @ done')
            @ done'
        )

        def worldFor [ node ] (
            [ I32Const K.Join; RefNull(Idx T.Env); Call newNode; S 1; L 1; I32Const 2; StructSet(T.Node, 0)
              L 1; RefNull(Idx T.NodeList); L 0; StructNew T.World ]
        )

        def freshWorld [] [ Call newCall; Call worldFor ]

        let idle =
            if jsMode then
                [ Call waitHost ]
            else
                [ GlobalGet sleeps; RefIsNull; GlobalGet waitHead; RefIsNull; I32And
                  If(NoResult, panicWith "Internal error: effects are waiting for each other and can never finish.", [])
                  Call waitHost ]

        let failed = [ L 1; nodeField 0; I32Const 3; I32Eq; If(NoResult, [ L 1; nodeField 5; Call strOf; Call panic ], []) ]

        let awaitOnOtherLoop =
            if not jsMode then
                []
            else
                [ GlobalGet loopActive
                  If(
                      NoResult,
                      [ L 1; nodeField 0; I32Const 2; I32GeS; If(NoResult, failed @ [ Return ], [])
                        L 1; I64Const -1L; StructSet(T.Node, 7)
                        GlobalGet awaiting; I32Const 1; I32Add; GlobalSet awaiting
                        Call jsWake
                        GlobalGet currentStack; S 3; L 1; Call jsAwait; L 3; GlobalSet currentStack ]
                      @ failed
                      @ [ Return ],
                      []
                  ) ]

        def runWorld [ node; node; I32 ] (
            [ L 0; Call worldOf; Call worldBar; StructGet(T.World, 0); S 1
              L 0; Call worldOf; StructGet(T.World, 2); L 1; StructSet(T.CallInfo, 4) ]
            @ awaitOnOtherLoop
            @ [ I32Const 1; GlobalSet loopActive
                whileLoop [ L 1; nodeField 0; I32Const 2; I32LtS; GlobalGet awaiting; I32Or; GlobalGet readyHead; RefIsNull; I32Eqz; I32Or ] [
                    Call dequeue; S 2
                    L 2; RefIsNull
                    If(NoResult, idle, [ L 2; Call runNode ]) ]
                I32Const 0; GlobalSet loopActive ]
            @ failed
        )

        def jsRunNode [] (
            [ GlobalGet nextStack; I32Const 1; I32Add; GlobalSet nextStack; GlobalGet nextStack; GlobalSet currentStack
              L 0; RefCast(Idx T.Node); Call runNode
              GlobalGet jsPending; I32Const 1; I32Sub; GlobalSet jsPending ]
        )

        def jsFail [] [ GlobalGet jsPending; I32Const 1; I32Sub; GlobalSet jsPending; L 0; RefCast(Idx T.Node); L 1; Call failNode ]

        def now [] [ I32Const 1; I64Const 1L; I32Const 40; Call clockTimeGet; Drop; I32Const 40; I64Load 0 ]

        def waitHost [ I32; I64; nodes; I64; nodes; I32; I32; I32; I32 ] (
            [ I32Const 0; S 0
              GlobalGet sleeps; RefIsNull; I32Eqz
              If(
                  NoResult,
                  [ I64Const System.Int64.MaxValue; S 1; GlobalGet sleeps; S 2
                    forEach 2 (item 2 @ [ Call deadlineOf; S 3; L 3; L 1; I64LtS; If(NoResult, [ L 3; S 1 ], []) ])
                    L 1; Call now; I64Sub; S 1
                    L 1; I64Const 0L; I64LtS; If(NoResult, [ I64Const 0L; S 1 ], [])
                    I32Const 256; I64Const 0L; I64Store 0
                    I32Const 264; I32Const 0; I32Store 0
                    I32Const 272; I32Const 1; I32Store 0
                    I32Const 280; L 1; I64Store 0
                    I32Const 288; I64Const 0L; I64Store 0
                    I32Const 296; I32Const 0; I32Store 0
                    I32Const 1; S 0 ],
                  []
              )
              GlobalGet waitHead; RefIsNull; I32Eqz; GlobalGet inBlocking; I32Or
              If(
                  NoResult,
                  [ I32Const 256; L 0; I32Const 48; I32Mul; I32Add; S 7
                    L 7; I64Const 1L; I64Store 0
                    L 7; I32Const 1; I32Store 8
                    L 7; I32Const 0; I32Store 16
                    L 0; I32Const 1; I32Add; S 0 ],
                  []
              )
              Seq(if jsMode then [] else [ L 0; I32Eqz; If(NoResult, [ Return ], []) ])
              GlobalGet currentStack; S 8
              I32Const 256; I32Const 352; L 0; I32Const 416; Call pollOneoff; Drop
              L 8; GlobalSet currentStack
              I32Const 0; S 6; I32Const 0; S 5
              whileLoop [ L 5; I32Const 416; I32Load 0; I32LtS ] [
                  I32Const 352; L 5; I32Const 32; I32Mul; I32Add; I64Load 0; I64Const 1L; I64Eq; If(NoResult, [ I32Const 1; S 6 ], [])
                  L 5; I32Const 1; I32Add; S 5 ]
              GlobalGet sleeps; RefIsNull; I32Eqz
              If(
                  NoResult,
                  [ Call now; S 3; GlobalGet sleeps; S 2; RefNull(Idx T.NodeList); S 4
                    forEach 2 (
                        item 2 @ [ Call deadlineOf; L 3; I64LeS ]
                        @ [ If(NoResult, item 2 @ [ Call wake ], item 2 @ [ L 4; StructNew T.NodeList; S 4 ]) ]
                    )
                    L 4; GlobalSet sleeps ],
                  []
              )
              L 6; If(NoResult, [ Call fillStdin; Call serveStdin ], []) ]
        )

        def fillStdin [ I32 ] (
            [ GlobalGet inPos; GlobalGet inLen; I32LtS; GlobalGet inEof; I32Or; If(NoResult, [ Return ], [])
              I32Const 16; I32Const InBuf; I32Store 0; I32Const 20; I32Const BufSize; I32Store 0
              I32Const 0; I32Const 16; I32Const 1; I32Const 24; Call fdRead; S 0
              L 0; I32Const 6; I32Eq; If(NoResult, [ Return ], [])
              L 0; If(NoResult, [ I32Const 1; GlobalSet inEof; Return ], [])
              I32Const 24; I32Load 0; I32Eqz; If(NoResult, [ I32Const 1; GlobalSet inEof; Return ], [])
              I32Const 24; I32Load 0; GlobalSet inLen; I32Const 0; GlobalSet inPos ]
        )

        let lineDone =
            [ GlobalGet acc; I32Const 0; GlobalGet accLen; Call substr; GlobalSet lineOut
              I32Const 0; GlobalSet accLen; I32Const 0; GlobalSet accStarted ]

        def tryReadLine [ I32; str ] (
            [ Block(
                  NoResult,
                  [ Loop(
                        NoResult,
                        [ GlobalGet inPos; GlobalGet inLen; I32GeS
                          If(
                              NoResult,
                              [ GlobalGet inEof; I32Eqz; If(NoResult, [ I32Const 0; Return ], [])
                                GlobalGet accStarted; I32Eqz; If(NoResult, [ I32Const 2; Return ], []) ]
                              @ lineDone @ [ I32Const 1; Return ],
                              []
                          )
                          GlobalGet inPos; I32Const InBuf; I32Add; I32Load8U 0; S 0
                          GlobalGet inPos; I32Const 1; I32Add; GlobalSet inPos
                          I32Const 1; GlobalSet accStarted
                          L 0; I32Const 10; I32Eq; If(NoResult, lineDone @ [ I32Const 1; Return ], [])
                          L 0; I32Const 13; I32Ne
                          If(
                              NoResult,
                              [ GlobalGet accLen; GlobalGet acc; ArrayLen; I32Eq
                                If(
                                    NoResult,
                                    [ GlobalGet acc; ArrayLen; I32Const 2; I32Mul; ArrayNewDefault T.Str; S 1
                                      L 1; I32Const 0; GlobalGet acc; I32Const 0; GlobalGet accLen; ArrayCopy(T.Str, T.Str)
                                      L 1; GlobalSet acc ],
                                    []
                                )
                                GlobalGet acc; GlobalGet accLen; L 0; ArraySet T.Str
                                GlobalGet accLen; I32Const 1; I32Add; GlobalSet accLen ],
                              []
                          )
                          Br 0 ]
                    ) ]
              )
              I32Const 0 ]
        )

        def serveStdin [ I32 ] (
            [ whileLoop [ GlobalGet waitHead; RefIsNull; I32Eqz ] [
                  Call tryReadLine; S 0; L 0; I32Eqz; BrIf 1
                  Call waitPop; L 0; I32Const 1; I32Eq; If(Result anyref, [ GlobalGet lineOut ], [ Seq(b.Str "") ]); Call complete ] ]
        )

        def readLine [ I32 ] (
            [ Block(
                  NoResult,
                  [ Loop(
                        NoResult,
                        [ Call tryReadLine; S 0
                          L 0; I32Const 1; I32Eq; If(NoResult, [ GlobalGet lineOut; Return ], [])
                          L 0; I32Const 2; I32Eq; If(NoResult, [ RefNull(Idx T.Str); Return ], [])
                          I32Const 1; GlobalSet inBlocking; Call waitHost; I32Const 0; GlobalSet inBlocking
                          Br 0 ]
                    ) ]
              )
              RefNull(Idx T.Str) ]
        )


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

        def copyToMem [ I32 ] (
            [ I32Const 0; S 2
              whileLoop [ L 2; L 0; ArrayLen; I32LtS ] [
                  L 1; L 2; I32Add; L 0; L 2; ArrayGetU T.Str; I32Store8 0; L 2; I32Const 1; I32Add; S 2 ] ]
        )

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

        def writeFile [ refNull T.Str; I32 ] (
            [ L 0; Call strOf; S 2; L 2; I32Const OutBuf; Call copyToMem
              I32Const 3; I32Const 1; I32Const OutBuf; L 2; ArrayLen; I32Const 9; I64Const 0x200040L; I64Const 0L; I32Const 0; I32Const 8; Call pathOpen
              If(NoResult, [ Seq(b.Str "Could not write file '"); L 2; Call concat2 ; Seq(b.Str "'."); Call concat2; Call panic; Unreachable ], [])
              I32Const 8; I32Load 0; S 3
              L 3; L 1; Call strOf; Call writeStr
              L 3; Call fdClose; Drop ]
        )

        def writeBytes [ refNull T.Str; I32; anyref; I32; refNull T.Str; I32 ] (
            [ L 0; Call strOf; S 2; L 2; I32Const OutBuf; Call copyToMem
              I32Const 3; I32Const 1; I32Const OutBuf; L 2; ArrayLen; I32Const 9; I64Const 0x200040L; I64Const 0L; I32Const 0; I32Const 8; Call pathOpen
              If(NoResult, [ Seq(b.Str "Could not write file '"); L 2; Call concat2 ; Seq(b.Str "'."); Call concat2; Call panic; Unreachable ], [])
              I32Const 8; I32Load 0; S 3
              L 1; S 4; I32Const 0; S 5
              whileLoop [ L 4; forceI; Tee 4; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 5; I32Const 1; I32Add; S 5; L 4; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 4 ]
              L 5; ArrayNewDefault T.Str; S 6; I32Const 0; S 7; L 1; S 4
              whileLoop [ L 7; L 5; I32LtS ] [
                  L 4; forceI; S 4
                  L 6; L 7; L 4; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call intOf; I32WrapI64; ArraySet T.Str
                  L 4; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 4
                  L 7; I32Const 1; I32Add; S 7 ]
              L 3; L 6; Call writeStr
              L 3; Call fdClose; Drop ]
        )

        def listFiles [ refNull T.Str; I32; I64; I32; I32; I32; refNull T.Str; I32; anyref; I32 ] (
            [ L 0; Call strOf; S 1; L 1; I32Const OutBuf; Call copyToMem
              I32Const 3; I32Const 1; I32Const OutBuf; L 1; ArrayLen; I32Const 2; I64Const 0x4000L; I64Const 0L; I32Const 0; I32Const 8; Call pathOpen
              If(NoResult, [ Seq(b.Str "Could not find a part of the path '"); L 1; Call concat2 ; Seq(b.Str "'."); Call concat2; Call err; Return ], [])
              I32Const 8; I32Load 0; S 2
              Call nil; S 9; I64Const 0L; S 3; I32Const 0; S 10
              whileLoop [ L 10; I32Eqz ] [
                  L 2; I32Const FileBuf; I32Const BufSize; L 3; I32Const 12; Call fdReaddir; Drop
                  I32Const 12; I32Load 0; S 4
                  L 4; I32Const BufSize; I32LtS; S 10
                  I32Const 0; S 5
                  whileLoop [ L 5; I32Const 24; I32Add; L 4; I32LeS ] [
                      L 5; I32Const(FileBuf + 16); I32Add; I32Load 0; S 6
                      L 5; I32Const 24; I32Add; L 6; I32Add; L 4; I32GtS
                      If(
                          NoResult,
                          [ L 4; S 5 ],
                          [ L 5; I32Const FileBuf; I32Add; I64Load 0; S 3
                            L 5; I32Const(FileBuf + 20); I32Add; I32Load8U 0; I32Const 4; I32Eq
                            If(
                                NoResult,
                                [ L 6; ArrayNewDefault T.Str; S 7; I32Const 0; S 8
                                  whileLoop [ L 8; L 6; I32LtS ] [
                                      L 7; L 8; L 5; I32Const(FileBuf + 24); I32Add; L 8; I32Add; I32Load8U 0; ArraySet T.Str
                                      L 8; I32Const 1; I32Add; S 8 ]
                                  L 7; L 9; Call cons; S 9 ],
                                []
                            )
                            L 5; I32Const 24; I32Add; L 6; I32Add; S 5 ]
                      ) ] ]
              L 2; Call fdClose; Drop
              L 9; Call ok ]
        )

        def argsList [ I32; I32; I32; I32; refNull T.Str; anyref; I32 ] (
            [ I32Const FileBuf; I32Const(FileBuf + 4); Call argsSizesGet; Drop
              I32Const FileBuf; I32Load 0; S 0
              I32Const(FileBuf + 16); I32Const(FileBuf + 8192); Call argsGet; Drop
              Call nil; S 5
              L 0; I32Const 1; I32Sub; S 1
              whileLoop [ L 1; I32Const 1; I32GeS ] [
                  L 1; I32Const 4; I32Mul; I32Const(FileBuf + 16); I32Add; I32Load 0; S 2
                  I32Const 0; S 3
                  whileLoop [ L 2; L 3; I32Add; I32Load8U 0; I32Const 0; I32Ne ] [ L 3; I32Const 1; I32Add; S 3 ]
                  L 3; ArrayNewDefault T.Str; S 4; I32Const 0; S 6
                  whileLoop [ L 6; L 3; I32LtS ] [
                      L 4; L 6; L 2; L 6; I32Add; I32Load8U 0; ArraySet T.Str; L 6; I32Const 1; I32Add; S 6 ]
                  L 4; L 5; Call cons; S 5
                  L 1; I32Const 1; I32Sub; S 1 ]
              L 5 ]
        )

        def utf8Len [] [
            L 0; I32Const 0x80; I32LtU; If(NoResult, [ I32Const 1; Return ], [])
            L 0; I32Const 0xE0; I32LtU; If(NoResult, [ I32Const 2; Return ], [])
            L 0; I32Const 0xF0; I32LtU; If(NoResult, [ I32Const 3; Return ], [])
            I32Const 4 ]

        def utf8Decode [ I32; I32; I32 ] [
            L 0; L 1; ArrayGetU T.Str; Call utf8Len; S 2
            L 2; I32Const 1; I32Eq; If(NoResult, [ L 0; L 1; ArrayGetU T.Str; Return ], [])
            L 0; L 1; ArrayGetU T.Str; I32Const 0xFF; L 2; I32Const 1; I32Add; I32ShrU; I32And; S 3
            I32Const 1; S 4
            whileLoop [ L 4; L 2; I32LtS; L 1; L 4; I32Add; L 0; ArrayLen; I32LtS; I32And ] [
                L 3; I32Const 6; I32Shl; L 0; L 1; L 4; I32Add; ArrayGetU T.Str; I32Const 0x3F; I32And; I32Or; S 3
                L 4; I32Const 1; I32Add; S 4 ]
            L 3 ]

        def utf8EncodedLen [] [
            L 0; I32Const 0x80; I32LtU; If(NoResult, [ I32Const 1; Return ], [])
            L 0; I32Const 0x800; I32LtU; If(NoResult, [ I32Const 2; Return ], [])
            L 0; I32Const 0x10000; I32LtU; If(NoResult, [ I32Const 3; Return ], [])
            I32Const 4 ]

        def utf8Encode [] [
            L 2; I32Const 0x80; I32LtU; If(NoResult, [ L 0; L 1; L 2; ArraySet T.Str; L 1; I32Const 1; I32Add; Return ], [])
            L 2; I32Const 0x800; I32LtU
            If(
                NoResult,
                [ L 0; L 1; L 2; I32Const 6; I32ShrU; I32Const 0xC0; I32Or; ArraySet T.Str
                  L 0; L 1; I32Const 1; I32Add; L 2; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
                  L 1; I32Const 2; I32Add; Return ],
                []
            )
            L 2; I32Const 0x10000; I32LtU
            If(
                NoResult,
                [ L 0; L 1; L 2; I32Const 12; I32ShrU; I32Const 0xE0; I32Or; ArraySet T.Str
                  L 0; L 1; I32Const 1; I32Add; L 2; I32Const 6; I32ShrU; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
                  L 0; L 1; I32Const 2; I32Add; L 2; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
                  L 1; I32Const 3; I32Add; Return ],
                []
            )
            L 0; L 1; L 2; I32Const 18; I32ShrU; I32Const 0xF0; I32Or; ArraySet T.Str
            L 0; L 1; I32Const 1; I32Add; L 2; I32Const 12; I32ShrU; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
            L 0; L 1; I32Const 2; I32Add; L 2; I32Const 6; I32ShrU; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
            L 0; L 1; I32Const 3; I32Add; L 2; I32Const 0x3F; I32And; I32Const 0x80; I32Or; ArraySet T.Str
            L 1; I32Const 4; I32Add ]

        def cpCount [ I32; I32 ] [
            whileLoop [ L 1; L 0; ArrayLen; I32LtS ] [ L 1; L 0; L 1; ArrayGetU T.Str; Call utf8Len; I32Add; S 1; L 2; I32Const 1; I32Add; S 2 ]
            L 2 ]

        def cpToByte [ I32; I32 ] [
            whileLoop [ L 2; L 0; ArrayLen; I32LtS; L 3; L 1; I32LtS; I32And ] [
                L 2; L 0; L 2; ArrayGetU T.Str; Call utf8Len; I32Add; S 2; L 3; I32Const 1; I32Add; S 3 ]
            L 2; L 0; ArrayLen; I32GtS; If(Result I32, [ L 0; ArrayLen ], [ L 2 ]) ]

        def find [ I32; I32 ] [
            whileLoop [ L 2; L 1; ArrayLen; I32Add; L 0; ArrayLen; I32LeS ] [
                I32Const 1; S 4; I32Const 0; S 3
                whileLoop [ L 3; L 1; ArrayLen; I32LtS; L 4; I32And ] [
                    L 0; L 2; L 3; I32Add; ArrayGetU T.Str; L 1; L 3; ArrayGetU T.Str; I32Ne; If(NoResult, [ I32Const 0; S 4 ], [])
                    L 3; I32Const 1; I32Add; S 3 ]
                L 4; If(NoResult, [ L 2; Return ], [])
                L 2; I32Const 1; I32Add; S 2 ]
            I32Const -1 ]

        def clampIndex [ I64 ] [
            L 0; forceI; S 0
            L 0; RefTest(Idx T.Big)
            If(NoResult, [ L 0; RefCast(Idx T.Big); StructGet(T.Big, 0); If(Result I32, [ I32Const 0 ], [ L 1 ]); Return ], [])
            L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2
            L 2; I64Const 0L; I64LtS; If(NoResult, [ I32Const 0; Return ], [])
            L 2; L 1; I64ExtendI32S; I64GtS; If(NoResult, [ L 1; Return ], [])
            L 2; I32WrapI64 ]

        let named (n: string) = [ L 1; Seq(b.Str n); Call strEq ]

        def treeKind [ refNull T.Str ] (
            [ L 0; RefTest(Idx T.Data); I32Eqz; If(NoResult, [ I32Const 0; Return ], [])
              L 0; RefCast(Idx T.Data); StructGet(T.Data, 1); S 1 ]
            @ named "Map.MapNode" @ named "Map.MapEmpty" @ [ I32Or; If(NoResult, [ I32Const 1; Return ], []) ]
            @ named "Set.SetOf" @ [ If(NoResult, [ I32Const 2; Return ], []) ]
            @ named "Vector.VecNode" @ named "Vector.VecEmpty" @ [ I32Or; If(NoResult, [ I32Const 3; Return ], []) ]
            @ [ I32Const 0 ]
        )

        let field i = [ L 4; I32Const i; ArrayGet T.Env ]

        let entry =
            [ I32Const 0; Seq(b.Name "Entry") ] @ field 1 @ field 2
            @ [ ArrayNewFixed(T.Env, 2); Seq(b.Names [ "key"; "value" ]); StructNew T.Data ]

        def treeWalk [ refNull T.Data; refNull T.Env ] (
            [ L 0; forceI; RefCast(Idx T.Data); S 3; L 3; StructGet(T.Data, 2); S 4
              L 3; StructGet(T.Data, 1); Seq(b.Name "Map.MapNode"); Call strEq
              If(
                  NoResult,
                  field 0 @ [ L 1; L 1; If(Result anyref, field 1, entry) ] @ field 3 @ [ L 1; L 2; Call treeWalk; Call cons; Call treeWalk; Return ],
                  []
              )
              L 3; StructGet(T.Data, 1); Seq(b.Name "Vector.VecNode"); Call strEq
              If(NoResult, field 0 @ [ L 1 ] @ field 1 @ field 2 @ [ L 1; L 2; Call treeWalk; Call cons; Call treeWalk; Return ], [])
              L 2 ]
        )

        def treeItems [] (
            [ L 0; forceI; S 0
              L 0; RefCast(Idx T.Data); StructGet(T.Data, 1); Seq(b.Name "Set.SetOf"); Call strEq
              If(
                  Result anyref,
                  [ L 0; RefCast(Idx T.Data); StructGet(T.Data, 2); I32Const 0; ArrayGet T.Env; I32Const 1; Call nil; Call treeWalk ],
                  [ L 0; I32Const 0; Call nil; Call treeWalk ]
              ) ]
        )

        let limb i = [ L 0; L 5; I32Const i; I32Add; ArrayGet T.Limbs ]

        def caseMap [ I32; I32; I32; I32 ] (
            [ I32Const 0; S 2; L 0; ArrayLen; I32Const 2; I32ShrU; I32Const 1; I32Sub; S 3; I32Const -1; S 5
              whileLoop [ L 2; L 3; I32LeS ] [
                  L 2; L 3; I32Add; I32Const 1; I32ShrU; S 4
                  L 0; L 4; I32Const 2; I32Shl; ArrayGet T.Limbs; L 1; I32LeU
                  If(NoResult, [ L 4; S 5; L 4; I32Const 1; I32Add; S 2 ], [ L 4; I32Const 1; I32Sub; S 3 ]) ]
              L 5; I32Const 0; I32LtS; If(NoResult, [ L 1; Return ], [])
              L 5; I32Const 2; I32Shl; S 5
              L 1 ; Seq(limb 1); I32GtU; If(NoResult, [ L 1; Return ], [])
              L 1 ; Seq(limb 0); I32Sub ; Seq(limb 3); I32RemU; If(NoResult, [ L 1; Return ], [])
              L 1 ; Seq(limb 2); I32Add ]
        )

        def mapCase [ refNull T.Str; I32; I32 ] (
            [ L 0; ArrayLen; I32Const 2; I32Mul; ArrayNewDefault T.Str; S 2
              whileLoop [ L 3; L 0; ArrayLen; I32LtS ] [
                  L 2; L 4; L 1; L 0; L 3; Call utf8Decode; Call caseMap; Call utf8Encode; S 4
                  L 3; L 0; L 3; ArrayGetU T.Str; Call utf8Len; I32Add; S 3 ]
              L 2; I32Const 0; L 4; Call substr ]
        )

        let whiteRanges = Unicode.whiteSpace.Value |> List.chunkBySize 2

        def isWhite [] (
            whiteRanges
            |> List.mapi (fun i range ->
                [ L 0; I32Const range[0]; I32Sub; I32Const(range[1] - range[0] + 1); I32LtU ] @ (if i > 0 then [ I32Or ] else []))
            |> List.concat
        )

        def applyT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call apply ]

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
            [ L 0; L 1; Call compare; I32Const 0; I32GtS
              If(
                  Result anyref,
                  [ Call nil ],
                  [ L 0 ] @ thunk rangeT [ L 0; I64Const 1L; Call mkInt; Call add; L 1; Call env2 ] @ [ Call cons ]
              ) ]
        )

        def rangeT [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call rangeList ]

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

        def linesT [ refNull T.Str ] (
            [ Call readLine; S 1
              L 1; RefIsNull
              If(Result anyref, [ Call nil ], [ L 1 ] @ thunk linesT [ RefNull(Idx T.Env) ] @ [ Call cons ]) ]
        )

        big.Define()

        def scanList [] ([ L 1 ] @ thunk scanT [ L 0; L 1; L 2; ArrayNewFixed(T.Env, 3) ] @ [ Call cons ])

        def scanT [ anyref ] (
            [ L 0; I32Const 2; ArrayGet T.Env; forceI; S 1
              L 1; tagOf.[0]; tagOf.[1]; I32Eqz
              If(
                  Result anyref,
                  [ Call nil ],
                  [ L 0; I32Const 0; ArrayGet T.Env ]
                  @ thunk apply2T [ L 0; I32Const 0; ArrayGet T.Env; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; ArrayNewFixed(T.Env, 3) ]
                  @ [ L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; Call scanList ]
              ) ]
        )

        def apply2T [] [ L 0; I32Const 0; ArrayGet T.Env; L 0; I32Const 1; ArrayGet T.Env; Call apply; L 0; I32Const 2; ArrayGet T.Env; Call apply ]

        this.DefineBuiltins()

    member private this.DefineBuiltins() =
        let def name locals body = b.Define(impls[name], locals, body)
        let action name locals body =
            let f = b.DeclareWithType("action:" + name, T.Impl)
            b.Define(f, locals, body)
            f

        let call name locals body =
            [ I32Const K.Call; b.RefFunc(action name locals body); I32Const 0; L 0; StructNew T.Partial; Call env1 ]

        let refOfArg = arg 0 @ [ forceI; RefCast(Idx T.Ref) ]
        let doCall w name locals body = arg w @ call name locals body @ [ Call doEffect ]
        let withCall w k name locals body = arg w @ call name locals body @ arg k @ [ Call withResult ]
        let none = [ RefNull Any ]
        let printTo fd = [ I32Const fd ] @ arg 0 @ [ Call strOf; Call writeStr; I32Const fd; Seq(b.Str "\n"); Call writeStr ] @ none

        def "Console.print" [] (doCall 1 "print" [] (printTo 1))

        def "Console.readLine" [] (arg 1 @ [ I32Const K.ReadLine; RefNull(Idx T.Env) ] @ arg 0 @ [ Call withResult ])

        def "Console.printError" [] (doCall 1 "printError" [] (printTo 2))
        def "File.writeBytes" [] (doCall 2 "writeBytes" [] (arg 0 @ arg 1 @ [ Call writeBytes ] @ none))
        def "File.list" [] (withCall 2 1 "list" [] (arg 0 @ [ Call listFiles ]))
        def "Process.args" [] (withCall 1 0 "args" [] [ Call argsList ])
        def "Process.exit" [] (doCall 1 "exit" [] (arg 0 @ [ Call intOf; I32WrapI64; Call procExit ] @ none))

        def "Float.toBytes" [ I64; anyref; I32 ] (
            [ Seq(arg 0); Call floatOf; I64ReinterpretF64; S 1; Call nil; S 2; I32Const 7; S 3
              whileLoop [ L 3; I32Const 0; I32GeS ] [
                  L 1; L 3; I64ExtendI32U; I64Const 8L; I64Mul; I64ShrU; I64Const 255L; I64And; Call mkInt; L 2; Call cons; S 2
                  L 3; I32Const 1; I32Sub; S 3 ]
              L 2 ]
        )

        def "File.readText" [] (withCall 2 1 "readText" [] (arg 0 @ [ Call readFile ]))
        def "File.writeText" [] (doCall 2 "writeText" [] (arg 0 @ arg 1 @ [ Call writeFile ] @ none))

        def "Time.sleep" [] (arg 1 @ [ I32Const K.Sleep ] @ arg 0 @ [ Call env1; Call doEffect ])

        let callOfWorld = arg 1 @ [ Call worldOf; StructGet(T.World, 2) ]
        def "Call.current" [] (arg 0 @ callOfWorld @ [ Call apply ] @ arg 1 @ [ Call apply ])
        def "Call.cancel" [] (arg 1 @ [ I32Const K.Cancel ] @ arg 0 @ [ Call env1; Call doEffect ])
        def "Call.timeout" [] (arg 1 @ [ I32Const K.Timeout ] @ arg 0 @ [ Call env1; Call doEffect ])
        def "Call.onCancel" [] (callOfWorld @ arg 0 @ [ Call callOnCancel ] @ arg 1)
        def "Call.label" [] (callOfWorld @ arg 0 @ [ StructSet(T.CallInfo, 1) ] @ arg 1)

        def "show" [] ([ Seq(arg 0); Call show ])

        def "String.length" [ refNull T.Str; I32; I32 ] (
            [ Seq(arg 0); Call strOf; S 1; I32Const 0; S 2; I32Const 0; S 3
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; ArrayGetU T.Str; I32Const 0xC0; I32And; I32Const 0x80; I32Ne
                  If(NoResult, [ L 3; I32Const 1; I32Add; S 3 ], [])
                  L 2; I32Const 1; I32Add; S 2 ]
              L 3; I64ExtendI32S; Call mkInt ]
        )

        def "String.trim" [ refNull T.Str; I32; I32; I32 ] (
            [ Seq(arg 0); Call strOf; S 1; I32Const 0; S 2; L 1; ArrayLen; S 3
              whileLoop (Bignum.andThen [ L 2; L 3; I32LtS ] [ L 1; L 2; Call utf8Decode; Call isWhite ]) [ L 2; L 1; L 2; ArrayGetU T.Str; Call utf8Len; I32Add; S 2 ]
              Block(
                  NoResult,
                  [ Loop(
                        NoResult,
                        [ L 3; L 2; I32LeS; BrIf 1
                          L 3; I32Const 1; I32Sub; S 4
                          whileLoop (Bignum.andThen [ L 4; L 2; I32GtS ] [ L 1; L 4; ArrayGetU T.Str; I32Const 0xC0; I32And; I32Const 0x80; I32Eq ]) [ L 4; I32Const 1; I32Sub; S 4 ]
                          L 1; L 4; Call utf8Decode; Call isWhite; I32Eqz; BrIf 1
                          L 4; S 3; Br 0 ]
                    ) ]
              )
              L 1; L 2; L 3; L 2; I32Sub; Call substr ]
        )

        let caseTable (runs: int list) = (runs |> List.map I32Const) @ [ ArrayNewFixed(T.Limbs, runs.Length) ]

        def "String.toUpper" [] ([ Seq(arg 0); Call strOf ] @ caseTable Unicode.upper.Value @ [ Call mapCase ])
        def "String.toLower" [] ([ Seq(arg 0); Call strOf ] @ caseTable Unicode.lower.Value @ [ Call mapCase ])

        def "String.join" [ refNull T.Str; anyref; I32; I32; refNull T.Str; I32; refNull T.Str ] (
            [ Seq(arg 1); S 2; I32Const 0; S 3; I32Const 0; S 4
              whileLoop [ L 2; forceI; Tee 2; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 3; L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call strOf; ArrayLen; I32Add; S 3
                  L 4; I32Const 1; I32Add; S 4
                  L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 2 ]
              L 4; I32Const 1; I32GtS
              If(NoResult, [ Seq(arg 0); Call strOf; S 1; L 3; L 1; ArrayLen; L 4; I32Const 1; I32Sub; I32Mul; I32Add; S 3 ], [])
              L 3; ArrayNewDefault T.Str; S 5; I32Const 0; S 6; I32Const 0; S 4; Seq(arg 1); S 2
              whileLoop [ L 2; forceI; Tee 2; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 4; If(NoResult, [ L 5; L 6; L 1; I32Const 0; L 1; ArrayLen; ArrayCopy(T.Str, T.Str); L 6; L 1; ArrayLen; I32Add; S 6 ], [])
                  I32Const 1; S 4
                  L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call strOf; S 7
                  L 5; L 6; L 7; I32Const 0; L 7; ArrayLen; ArrayCopy(T.Str, T.Str)
                  L 6; L 7; ArrayLen; I32Add; S 6
                  L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 2 ]
              L 5 ]
        )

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
              Call nil; S 8
              whileLoop [ L 3; forceI; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 3; forceI; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; L 8; Call cons; S 8
                  L 3; forceI; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 3 ]
              L 8 ]
        )

        def "String.toInt" [ refNull T.Str; I32; refNull T.Limbs; I32; I32; I32 ] (
            [ Seq(arg 0); Call env1; Call(impls["String.trim"]); RefCast(Idx T.Str); S 1
              I32Const 0; S 2; I32Const 0; ArrayNewDefault T.Limbs; S 3; I32Const 0; S 4; I32Const 0; S 6
              L 1; ArrayLen; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 45; I32Eq; If(NoResult, [ I32Const 1; S 4; I32Const 1; S 2 ], [])
              L 1; I32Const 0; ArrayGetU T.Str; I32Const 43; I32Eq; If(NoResult, [ I32Const 1; S 2 ], [])
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; ArrayGetU T.Str; I32Const 48; I32Sub; S 5
                  L 5; I32Const 10; I32GeU; If(NoResult, [ Call nothing; Return ], [])
                  L 3; I64Const 10L; L 5; I64ExtendI32U; Call big.MulSmall; S 3
                  L 6; I32Const 1; I32Add; S 6; L 2; I32Const 1; I32Add; S 2 ]
              L 6; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
              L 4; L 3; RefAsNonNull; Call big.Normalize; Call just ]
        )

        def "String.fromInt" [] ([ Seq(arg 0); Call show ])

        def "Int.toFloat" [ anyref ] (
            [ Seq(arg 0); forceI; S 1
              L 1; RefTest(Idx T.Big)
              If(Result F64, [ L 1; Call big.ToFloat ], [ L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); F64ConvertI64S ])
              Call mkFloat ]
        )

        def "Float.round" [] ([ Seq(arg 0); Call floatOf; F64Nearest; Call big.OfFloat ])

        def "negate" [ anyref ] (
            [ Seq(arg 0); forceI; S 1
              L 1; RefTest(Idx T.Float)
              If(Result anyref, [ L 1; RefCast(Idx T.Float); StructGet(T.Float, 0); F64Neg; Call mkFloat ], [ I64Const 0L; Call mkInt; L 1; Call sub ]) ]
        )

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

        def "List.foldl" [ anyref; anyref ] (
            [ Seq(arg 1); S 1 ; Seq(arg 2); S 2
              whileLoop [ L 2; forceI; Tee 2; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] (
                  [ Seq(arg 0); L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call apply; L 1; Call apply; forceI; S 1
                    L 2; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 2 ])
              L 1 ]
        )

        def "List.range" [] (arg 0 @ [ Seq(arg 1); Call rangeList ])

        def "List.repeat" [ I64; anyref ] (
            [ Seq(arg 0); Call intOf; S 1; Call nil; S 2
              whileLoop [ L 1; I64Const 0L; I64GtS ] ([ Seq(arg 1); L 2; Call cons; S 2; L 1; I64Const 1L; I64Sub; S 1 ])
              L 2 ]
        )

        def "List.reverse" [ anyref; anyref ] (
            [ Seq(arg 0); S 1; Call nil; S 2
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; L 2; Call cons; S 2
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ]
              L 2 ]
        )

        def "List.take" [] (arg 0 @ [ Seq(arg 1); Call takeList ])

        def "List.sum" [ anyref; anyref ] (
            [ Seq(arg 0); S 1; I64Const 0L; Call mkInt; S 2
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] [
                  L 2; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; Call add; S 2
                  L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ]
              L 2 ]
        )

        def "List.cons" [] (arg 0 @ [ Seq(arg 1); Call cons ])
        def "List.scan" [] (arg 0 @ arg 1 @ [ Seq(arg 2); Call scanList ])

        def "Ref.new" [] (withCall 2 1 "refNew" [] (arg 0 @ [ StructNew T.Ref ]))
        def "Ref.read" [] (withCall 2 1 "refRead" [] (refOfArg @ [ StructGet(T.Ref, 0) ]))
        def "Ref.write" [] (doCall 2 "refWrite" [] (refOfArg @ arg 1 @ [ StructSet(T.Ref, 0) ] @ none))

        def "Ref.modify" [] (
            withCall 3 2 "refModify" [ refNull T.Ref; anyref ]
                (refOfArg @ [ S 1 ] @ arg 1 @ [ L 1; StructGet(T.Ref, 0); Call apply; forceI; S 2; L 1; L 2; StructSet(T.Ref, 0); L 2 ])
        )

        def "Console.lines" [] (withCall 1 0 "lines" [] (thunk linesT [ RefNull(Idx T.Env) ]))

        let revList = [ Call env1; Call(impls["List.reverse"]) ]

        def "String.codePoints" [ refNull T.Str; I32; anyref ] (
            [ Seq(arg 0); Call strOf; S 1; Call nil; S 3
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; Call utf8Decode; I64ExtendI32U; Call mkInt; L 3; Call cons; S 3
                  L 2; L 1; L 2; ArrayGetU T.Str; Call utf8Len; I32Add; S 2 ]
              L 3 ] @ revList
        )

        def "String.chars" [ refNull T.Str; I32; anyref ] (
            [ Seq(arg 0); Call strOf; S 1; Call nil; S 3
              whileLoop [ L 2; L 1; ArrayLen; I32LtS ] [
                  L 1; L 2; L 1; L 2; ArrayGetU T.Str; Call utf8Len; Call substr; L 3; Call cons; S 3
                  L 2; L 1; L 2; ArrayGetU T.Str; Call utf8Len; I32Add; S 2 ]
              L 3 ] @ revList
        )

        let validCp (v: Instr list) =
            v @ [ RefTest(Idx T.Int)
                  If(
                      Result I32,
                      v @ [ RefCast(Idx T.Int); StructGet(T.Int, 0); S 4
                            L 4; I64Const 0L; I64GeS; L 4; I64Const 0x10FFFFL; I64LeS; I32And
                            L 4; I64Const 0xD800L; I64LtS; L 4; I64Const 0xDFFFL; I64GtS; I32Or; I32And
                            If(Result I32, [ L 4; I32WrapI64 ], [ I32Const 0xFFFD ]) ],
                      [ I32Const 0xFFFD ]
                  ) ]

        def "String.fromCodePoints" [ anyref; I32; refNull T.Str; I64; anyref ] (
            [ Seq(arg 0); S 1
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] (
                  [ L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; forceI; S 5 ]
                  @ validCp [ L 5 ]
                  @ [ Call utf8EncodedLen; L 2; I32Add; S 2; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ])
              L 2; ArrayNewDefault T.Str; S 3; I32Const 0; S 2; Seq(arg 0); S 1
              whileLoop [ L 1; forceI; Tee 1; tagOf.[0]; tagOf.[1]; I32Const 1; I32Eq ] (
                  [ L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 0; ArrayGet T.Env; forceI; S 5; L 3; L 2 ]
                  @ validCp [ L 5 ]
                  @ [ Call utf8Encode; S 2; L 1; fieldsOf.[0]; fieldsOf.[1]; I32Const 1; ArrayGet T.Env; S 1 ])
              L 3 ]
        )

        def "String.slice" [ refNull T.Str; I32; I32; I32 ] (
            [ Seq(arg 2); Call strOf; S 1; L 1; Call cpCount; S 2
              Seq(arg 0); L 2; Call clampIndex; S 3
              Seq(arg 1); L 2; Call clampIndex; S 4
              L 4; L 3; I32LtS; If(NoResult, [ L 3; S 4 ], [])
              L 1; L 3; Call cpToByte; S 3; L 1; L 4; Call cpToByte; S 4
              L 1; L 3; L 4; L 3; I32Sub; Call substr ]
        )

        def "String.contains" [] ([ Seq(arg 1); Call strOf; Seq(arg 0); Call strOf; I32Const 0; Call find; I32Const 0; I32GeS; RefI31 ])

        def "String.startsWith" [ refNull T.Str; refNull T.Str ] (
            [ Seq(arg 1); Call strOf; S 1; Seq(arg 0); Call strOf; S 2
              L 2; ArrayLen; L 1; ArrayLen; I32GtS; If(NoResult, [ I32Const 0; RefI31; Return ], [])
              L 1; I32Const 0; L 2; ArrayLen; Call substr; L 2; Call strEq; RefI31 ]
        )

        def "String.endsWith" [ refNull T.Str; refNull T.Str ] (
            [ Seq(arg 1); Call strOf; S 1; Seq(arg 0); Call strOf; S 2
              L 2; ArrayLen; L 1; ArrayLen; I32GtS; If(NoResult, [ I32Const 0; RefI31; Return ], [])
              L 1; L 1; ArrayLen; L 2; ArrayLen; I32Sub; L 2; ArrayLen; Call substr; L 2; Call strEq; RefI31 ]
        )

        def "String.indexOf" [ refNull T.Str; I32 ] (
            [ Seq(arg 1); Call strOf; S 1
              L 1; Seq(arg 0); Call strOf; I32Const 0; Call find; S 2
              L 2; I32Const 0; I32LtS; If(NoResult, [ Call nothing; Return ], [])
              L 1; I32Const 0; L 2; Call substr; Call cpCount; I64ExtendI32U; Call mkInt; Call just ]
        )

        def "String.replace" [ refNull T.Str; refNull T.Str; refNull T.Str; I32; I32 ] (
            [ Seq(arg 2); Call strOf; S 1; Seq(arg 0); Call strOf; S 2
              L 2; ArrayLen; I32Eqz; If(NoResult, [ L 1; Return ], [])
              Seq(b.Str ""); S 3
              Block(
                  NoResult,
                  [ Loop(
                        NoResult,
                        [ L 1; L 2; L 4; Call find; Tee 5; I32Const 0; I32LtS; BrIf 1
                          L 3; L 1; L 4; L 5; L 4; I32Sub; Call substr; Call concat2; Seq(arg 1); Call strOf; Call concat2; S 3
                          L 5; L 2; ArrayLen; I32Add; S 4
                          Br 0 ]
                    ) ]
              )
              L 3; L 1; L 4; L 1; ArrayLen; L 4; I32Sub; Call substr; Call concat2 ]
        )

        def "String.repeat" [ refNull T.Str; I32; refNull T.Str; I32 ] (
            [ Seq(arg 1); Call strOf; S 1
              Seq(arg 0); Call intOf; I64Const 0L; I64LeS; If(NoResult, [ Seq(b.Str ""); Return ], [])
              Seq(arg 0); Call intOf; I32WrapI64; S 2
              L 1; ArrayLen; L 2; I32Mul; ArrayNewDefault T.Str; S 3
              whileLoop [ L 4; L 2; I32LtS ] [
                  L 3; L 4; L 1; ArrayLen; I32Mul; L 1; I32Const 0; L 1; ArrayLen; ArrayCopy(T.Str, T.Str)
                  L 4; I32Const 1; I32Add; S 4 ]
              L 3 ]
        )

        let at = [ L 1; L 2; ArrayGetU T.Str ]
        let more = [ L 2; L 1; ArrayLen; I32LtS ]
        let isDigitAt = Bignum.andThen more (at @ [ I32Const 48; I32Sub; I32Const 10; I32LtU ])
        let isByteAt (c: int) = Bignum.andThen more (at @ [ I32Const c; I32Eq ])
        let next = [ L 2; I32Const 1; I32Add; S 2 ]
        let digit = at @ [ I32Const 48; I32Sub ]

        def "String.toFloat" [ refNull T.Str; I32; I32; refNull T.Limbs; I32; I32; I32; I32 ] (
            [ Seq(arg 0); Call env1; Call(impls["String.trim"]); RefCast(Idx T.Str); S 1
              I32Const 0; ArrayNewDefault T.Limbs; S 4
              Seq(isByteAt 45); If(NoResult, [ I32Const 1; S 3; Seq next ], [ Seq(isByteAt 43); If(NoResult, next, []) ])
              whileLoop isDigitAt ([ L 4; I64Const 10L ] @ digit @ [ I64ExtendI32U; Call big.MulSmall; S 4; L 6; I32Const 1; I32Add; S 6 ] @ next)
              L 6; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
              Seq(isByteAt 46)
              If(
                  NoResult,
                  next
                  @ [ I32Const 0; S 6
                      whileLoop isDigitAt ([ L 4; I64Const 10L ] @ digit @ [ I64ExtendI32U; Call big.MulSmall; S 4; L 5; I32Const 1; I32Sub; S 5; L 6; I32Const 1; I32Add; S 6 ] @ next)
                      L 6; I32Eqz; If(NoResult, [ Call nothing; Return ], []) ],
                  []
              )
              Seq(isByteAt 101); Seq(isByteAt 69); I32Or
              If(
                  NoResult,
                  next
                  @ [ I32Const 1; S 7; I32Const 0; S 6
                      Seq(isByteAt 45); If(NoResult, [ I32Const -1; S 7; Seq next ], [ Seq(isByteAt 43); If(NoResult, next, []) ])
                      whileLoop
                          isDigitAt
                          ([ L 8; I32Const 10; I32Mul ]
                           @ digit
                           @ [ I32Add
                               S 8
                               L 8
                               I32Const 100000
                               I32GtS
                               If(NoResult, [ I32Const 100000; S 8 ], [])
                               L 6
                               I32Const 1
                               I32Add
                               S 6 ]
                           @ next)
                      L 6; I32Eqz; If(NoResult, [ Call nothing; Return ], [])
                      L 5; L 7; L 8; I32Mul; I32Add; S 5 ],
                  []
              )
              L 2; L 1; ArrayLen; I32Ne; If(NoResult, [ Call nothing; Return ], [])
              L 4; L 5; L 3; Call big.ParseFloat; Call mkFloat; Call just ]
        )

        let charClass name (test: Instr list) =
            def name [ anyref; I64 ] (
                [ Seq(arg 0); forceI; S 1
                  L 1; RefTest(Idx T.Int); I32Eqz; If(NoResult, [ I32Const 0; RefI31; Return ], [])
                  L 1; RefCast(Idx T.Int); StructGet(T.Int, 0); S 2 ]
                @ test
                @ [ RefI31 ]
            )

        let range lo hi = [ L 2; I64Const(int64 lo); I64GeS; L 2; I64Const(int64 hi); I64LeS; I32And ]
        charClass "Char.isDigit" (range 48 57)
        charClass "Char.isUpper" (range 65 90)
        charClass "Char.isLower" (range 97 122)
        charClass "Char.isAlpha" (range 65 90 @ range 97 122 @ [ I32Or ])
        charClass "Char.isAlphaNum" (range 65 90 @ range 97 122 @ [ I32Or ] @ range 48 57 @ [ I32Or ])
        charClass "Char.isSpace" ([ L 2; I64Const 32L; I64Eq ] @ range 9 13 @ [ I32Or ])

        def "compare" [] ([ Seq(arg 0); Seq(arg 1); Call compare; I64ExtendI32S; Call mkInt ])
