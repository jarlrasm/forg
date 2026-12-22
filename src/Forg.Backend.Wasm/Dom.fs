module Forg.Backend.Wasm.Dom

open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder

let StrBuf = 1024
let ValueBuf = 131072
let ValueBufSize = 65536
let private StrBufSize = 130048

let private L = LocalGet
let private S = LocalSet
let private Tee = LocalTee

let private externref = Ref(true, Extern)

let arity =
    [ "Dom.app", 3
      "Dom.render", 1
      "Dom.query", 3
      "Node.setAttribute", 4
      "Html.text", 1
      "Html.node", 3
      "Html.attr", 2
      "Html.id", 1
      "Html.class", 1
      "Html.onClick", 1
      "Html.onInput", 1 ]
    @ [ for e in Forg.Prelude.htmlElements -> "Html." + e, 2 ]
    |> Map.ofList

type DomImports(b: Builder) =
    let imp name ps rs = b.Import("dom", name, ps, rs)
    member val Query = imp "query" [ I32; I32 ] [ externref ]
    member val Create = imp "create" [ I32; I32 ] [ externref ]
    member val Text = imp "text" [ I32; I32 ] [ externref ]
    member val SetAttr = imp "setAttr" [ externref; I32; I32; I32; I32 ] []
    member val RemoveAttr = imp "removeAttr" [ externref; I32; I32 ] []
    member val SetText = imp "setText" [ externref; I32; I32 ] []
    member val Append = imp "append" [ externref; externref ] []
    member val Replace = imp "replace" [ externref; externref ] []
    member val Remove = imp "remove" [ externref ] []
    member val Listen = imp "listen" [ externref; I32; I32; externref ] []
    member val Unlisten = imp "unlisten" [ externref; I32; I32 ] []
    member val Mount = imp "mount" [ externref; externref ] []
    member val Start = imp "start" [ externref ] []
    member val Pending = imp "pending" [] []

type DomRuntime(b: Builder, rt: Runtime.Runtime, imp: DomImports) =
    let a = anyref
    let env = refNull T.Env
    let fn name ps rs = b.Declare(name, ps, rs)

    let stage = fn "dom.stage" [ refNull T.Str; I32 ] [ I32 ]
    let memToStr = fn "dom.memToStr" [ I32; I32 ] [ a ]
    let vCreate = fn "dom.create" [ a ] [ refOf T.Env ]
    let vPatch = fn "dom.patch" [ refOf T.Env; a ] [ refOf T.Env ]
    let setAttr = fn "dom.setAttr" [ a; a ] []
    let removeAttr = fn "dom.removeAttr" [ a; a ] []
    let findAttr = fn "dom.findAttr" [ a; a ] [ a ]
    let render = fn "dom.render" [ refOf T.Env; a ] []
    let eventT = b.DeclareWithType("dom.eventT", T.ThunkCode)
    let step = fn "step" [ externref ] []
    let dispatch = fn "dispatch" [ externref; externref; I32 ] []
    let unwind = fn "unwind" [] []
    let stepBase = b.Global(I32, [ I32Const 0 ])

    let impls = arity |> Map.map (fun name _ -> b.DeclareWithType("builtin:" + name, T.Impl))

    let force = Call rt.Force
    let panicWith (msg: string) = b.Str msg @ [ Call rt.Panic; Unreachable ]
    let data = [ RefCast(Idx T.Data) ]
    let tagOf = [ RefCast(Idx T.Data); StructGet(T.Data, 0) ]
    let fieldOf i = [ RefCast(Idx T.Data); StructGet(T.Data, 2); I32Const i; ArrayGet T.Env ]
    let slot i = [ I32Const i; ArrayGet T.Env ]
    let toHost = [ ExternConvertAny ]
    let isCons = [ Call rt.Force; RefCast(Idx T.Data); StructGet(T.Data, 0); I32Const 1; I32Eq ]
    let head = fieldOf 0
    let tail = fieldOf 1

    let whileLoop (cond: Instr list) (body: Instr list) =
        Block(NoResult, [ Loop(NoResult, cond @ [ I32Eqz; BrIf 1 ] @ body @ [ Br 0 ]) ])

    let staged (str: Instr list) (addr: Instr list) = str @ [ Call rt.StrOf ] @ addr @ [ Call stage ]

    member _.Impl(name: string) = impls[name]

    member _.Exports = [ "step", step; "dispatch", dispatch; "unwind", unwind ]

    member this.Define() =
        let def index locals body = b.Define(index, locals, body)

        def stage [] (
            [ L 0; ArrayLen; L 1; I32Add; I32Const(StrBuf + StrBufSize); I32GtU
              If(NoResult, panicWith "A string sent to the page is too long (more than 127 KiB).", [])
              L 0; L 1; Call rt.CopyToMem; L 0; ArrayLen ]
        )

        def memToStr [ refNull T.Str; I32 ] (
            [ L 1; ArrayNewDefault T.Str; S 2; I32Const 0; S 3
              whileLoop [ L 3; L 1; I32LtS ] [
                  L 2; L 3; L 0; L 3; I32Add; I32Load8U 0; ArraySet T.Str; L 3; I32Const 1; I32Add; S 3 ]
              L 2 ]
        )

        def setAttr [ a; I32 ] (
            [ L 1; force; S 2
              L 2; Seq tagOf; I32Eqz
              If(
                  NoResult,
                  staged (L 2 :: fieldOf 0) [ I32Const StrBuf ] @ [ S 3 ]
                  @ [ L 0; Seq toHost; I32Const StrBuf; L 3; I32Const StrBuf; L 3; I32Add ]
                  @ staged (L 2 :: fieldOf 1) [ I32Const StrBuf; L 3; I32Add ]
                  @ [ Call imp.SetAttr ],
                  [ L 0; Seq toHost; I32Const StrBuf ]
                  @ staged (L 2 :: fieldOf 0) [ I32Const StrBuf ]
                  @ [ L 2; ExternConvertAny; Call imp.Listen ]
              ) ]
        )

        def removeAttr [] (
            let args = [ L 0; Seq toHost; I32Const StrBuf ] @ staged (L 1 :: fieldOf 0) [ I32Const StrBuf ]
            [ L 1; force; S 1; L 1; Seq tagOf; I32Eqz; If(NoResult, args @ [ Call imp.RemoveAttr ], args @ [ Call imp.Unlisten ]) ]
        )

        def findAttr [ a; a ] (
            [ L 1; force; S 1; L 0; S 2
              whileLoop [ L 2; force; Tee 2; Seq tagOf; I32Const 1; I32Eq ] [
                  L 2; Seq head; force; S 3
                  L 3; Seq tagOf; I32Eqz; L 1; Seq tagOf; I32Eqz; I32Eq
                  L 3; Seq(fieldOf 0); Call rt.StrOf; L 1; Seq(fieldOf 0); Call rt.StrOf; Call rt.StrEq; I32And
                  If(NoResult, [ L 3; Return ], [])
                  L 2; Seq tail; S 2 ]
              RefNull Any ]
        )

        def vCreate [ a; a; a; I32; env; I32; env ] (
            [ L 0; force; S 1
              L 1; Seq tagOf; I32Const 1; I32Eq
              If(
                  NoResult,
                  [ I32Const StrBuf ] @ staged (L 1 :: fieldOf 0) [ I32Const StrBuf ]
                  @ [ Call imp.Text; AnyConvertExtern; S 2
                      L 1; L 2; RefNull(Idx T.Env); ArrayNewFixed(T.Env, 3); Return ],
                  []
              )
              I32Const StrBuf ]
            @ staged (L 1 :: fieldOf 0) [ I32Const StrBuf ]
            @ [ Call imp.Create; AnyConvertExtern; S 2
                L 1; Seq(fieldOf 1); S 3
                whileLoop [ L 3; Seq isCons ] [ L 2; L 3; force; Seq head; Call setAttr; L 3; force; Seq tail; S 3 ]
                I32Const 0; S 4; L 1; Seq(fieldOf 2); S 3
                whileLoop [ L 3; Seq isCons ] [ L 4; I32Const 1; I32Add; S 4; L 3; force; Seq tail; S 3 ]
                L 4; ArrayNewDefault T.Env; S 5; I32Const 0; S 6; L 1; Seq(fieldOf 2); S 3
                whileLoop [ L 3; Seq isCons ] [
                    L 3; force; Seq head; Call vCreate; S 7
                    L 2; Seq toHost; L 7; Seq(slot 1); Seq toHost; Call imp.Append
                    L 5; L 6; L 7; ArraySet T.Env
                    L 6; I32Const 1; I32Add; S 6; L 3; force; Seq tail; S 3 ]
                L 1; L 2; L 5; ArrayNewFixed(T.Env, 3) ]
        )

        let replace =
            [ L 1; Call vCreate; S 11; L 4; Seq toHost; L 11; Seq(slot 1); Seq toHost; Call imp.Replace; L 11; RefAsNonNull; Return ]

        def vPatch [ a; a; a; a; a; I32; env; env; I32; env ] (
            [ L 0; Seq(slot 0); S 2; L 1; force; S 3; L 0; Seq(slot 1); S 4
              L 2; Seq tagOf; L 3; Seq tagOf; I32Ne; If(NoResult, replace, [])
              L 3; Seq tagOf; I32Const 1; I32Eq
              If(
                  NoResult,
                  [ L 2; Seq(fieldOf 0); Call rt.StrOf; L 3; Seq(fieldOf 0); Call rt.StrOf; Call rt.StrEq; I32Eqz
                    If(NoResult, [ L 4; Seq toHost; I32Const StrBuf ] @ staged (L 3 :: fieldOf 0) [ I32Const StrBuf ] @ [ Call imp.SetText ], [])
                    L 3; L 4; RefNull(Idx T.Env); ArrayNewFixed(T.Env, 3); Return ],
                  []
              )
              L 2; Seq(fieldOf 0); Call rt.StrOf; L 3; Seq(fieldOf 0); Call rt.StrOf; Call rt.StrEq; I32Eqz
              If(NoResult, replace, [])
              L 2; Seq(fieldOf 1); S 5
              whileLoop [ L 5; Seq isCons ] [
                  L 3; Seq(fieldOf 1); L 5; force; Seq head; Call findAttr; RefIsNull
                  If(NoResult, [ L 4; L 5; force; Seq head; Call removeAttr ], [])
                  L 5; force; Seq tail; S 5 ]
              L 3; Seq(fieldOf 1); S 5
              whileLoop [ L 5; Seq isCons ] [
                  L 2; Seq(fieldOf 1); L 5; force; Seq head; Call findAttr; S 6
                  L 6; RefIsNull
                  L 5; force; Seq head; force; Seq tagOf; I32Const 0; I32Ne; I32Or
                  If(
                      Result I32,
                      [ I32Const 1 ],
                      [ L 6; Seq(fieldOf 1); Call rt.StrOf; L 5; force; Seq head; force; Seq(fieldOf 1); Call rt.StrOf; Call rt.StrEq; I32Eqz ]
                  )
                  If(NoResult, [ L 4; L 5; force; Seq head; Call setAttr ], [])
                  L 5; force; Seq tail; S 5 ]
              L 0; Seq(slot 2); RefCast(Idx T.Env); S 9
              I32Const 0; S 7; L 3; Seq(fieldOf 2); S 5
              whileLoop [ L 5; Seq isCons ] [ L 7; I32Const 1; I32Add; S 7; L 5; force; Seq tail; S 5 ]
              L 7; ArrayNewDefault T.Env; S 8; I32Const 0; S 10; L 3; Seq(fieldOf 2); S 5
              whileLoop [ L 5; Seq isCons ] [
                  L 10; L 9; ArrayLen; I32LtS
                  If(
                      NoResult,
                      [ L 9; L 10; ArrayGet T.Env; RefCast(Idx T.Env); L 5; force; Seq head; Call vPatch; S 11 ],
                      [ L 5; force; Seq head; Call vCreate; S 11
                        L 4; Seq toHost; L 11; Seq(slot 1); Seq toHost; Call imp.Append ]
                  )
                  L 8; L 10; L 11; ArraySet T.Env
                  L 10; I32Const 1; I32Add; S 10; L 5; force; Seq tail; S 5 ]
              whileLoop [ L 10; L 9; ArrayLen; I32LtS ] [
                  L 9; L 10; ArrayGet T.Env; RefCast(Idx T.Env); Seq(slot 1); Seq toHost; Call imp.Remove
                  L 10; I32Const 1; I32Add; S 10 ]
              L 3; L 4; L 8; ArrayNewFixed(T.Env, 3) ]
        )

        def render [ env ] (
            [ L 0; Seq(slot 1); RefIsNull
              If(
                  NoResult,
                  [ L 1; Call vCreate; S 2; L 0; Seq(slot 0); Seq toHost; L 2; Seq(slot 1); Seq toHost; Call imp.Mount ],
                  [ L 0; Seq(slot 1); RefCast(Idx T.Env); L 1; Call vPatch; S 2 ]
              )
              L 0; I32Const 1; L 2; ArraySet T.Env ]
        )

        def eventT [ env; I32; env ] (
            [ L 0; Seq(slot 0); RefCast(Idx T.Env); S 1; L 0; Seq(slot 1); RefCast I31; I31GetU; S 2
              L 2; L 1; Seq(slot 4); RefCast I31; I31GetU; I32GeU; If(NoResult, [ Call imp.Pending; Unreachable ], [])
              L 1; Seq(slot 3); RefCast(Idx T.Env); S 3
              L 3; L 2; ArrayGet T.Env
              L 3; L 2; RefNull Any; ArraySet T.Env
              b.RefFunc eventT; L 1; L 2; I32Const 1; I32Add; RefI31; ArrayNewFixed(T.Env, 2); Call rt.MkThunk
              Call rt.Cons ]
        )

        def step [ env; a ] (
            [ GlobalGet rt.EvalDepth; GlobalSet stepBase
              L 0; AnyConvertExtern; RefCast(Idx T.Env); S 1
              whileLoop [ L 1; Seq(slot 2); Seq isCons ] [
                  L 1; Seq(slot 2); force; S 2
                  L 1; I32Const 2; L 2; Seq tail; ArraySet T.Env
                  L 1; RefAsNonNull; L 2; Seq head; Call render ] ]
        )

        def dispatch [ env; a; a; I32; env; env ] (
            [ L 0; AnyConvertExtern; RefCast(Idx T.Env); S 3; L 1; AnyConvertExtern; S 4
              L 4; Seq tagOf; I32Const 1; I32Eq
              If(
                  Result a,
                  [ L 4; Seq(fieldOf 1) ],
                  [ L 4; Seq(fieldOf 1); I32Const ValueBuf; L 2; Call memToStr; Call rt.Apply ]
              )
              S 5
              L 3; Seq(slot 4); RefCast I31; I31GetU; S 6; L 3; Seq(slot 3); RefCast(Idx T.Env); S 7
              L 6; L 7; ArrayLen; I32Eq
              If(
                  NoResult,
                  [ L 7; ArrayLen; I32Const 2; I32Mul; ArrayNewDefault T.Env; S 8
                    L 8; I32Const 0; L 7; I32Const 0; L 6; ArrayCopy(T.Env, T.Env)
                    L 8; S 7; L 3; I32Const 3; L 7; ArraySet T.Env ],
                  []
              )
              L 7; L 6; L 5; ArraySet T.Env
              L 3; I32Const 4; L 6; I32Const 1; I32Add; RefI31; ArraySet T.Env ]
        )

        def unwind [] [ GlobalGet stepBase; Call rt.EvalReset ]

        this.DefineBuiltins()

    member private _.DefineBuiltins() =
        let def name locals body = b.Define(impls[name], locals, body)
        let arg i = [ L 0; I32Const i; ArrayGet T.Env ]

        let call name locals body =
            let action = b.DeclareWithType("action:" + name, T.Impl)
            b.Define(action, locals, body)
            [ I32Const Runtime.K.Call; b.RefFunc action; I32Const 0; L 0; StructNew T.Partial; Call rt.Env1 ]

        let doCall w name locals body = arg w @ call name locals body @ [ Call rt.DoEffect ]
        let withCall w k name locals body = arg w @ call name locals body @ arg k @ [ Call rt.WithResult ]
        let none = [ RefNull Any ]

        let mk tag (name: string) (fields: Instr list list) =
            [ I32Const tag ] @ b.Str name @ List.concat fields @ [ ArrayNewFixed(T.Env, fields.Length); Call rt.MkData ]

        def "Html.text" [] (mk 1 "Text" [ arg 0 ])
        def "Html.node" [] (mk 0 "Element" [ arg 0; arg 1; arg 2 ])

        for e in Forg.Prelude.htmlElements do
            def ("Html." + e) [] (mk 0 "Element" [ b.Str e; arg 0; arg 1 ])

        def "Html.attr" [] (mk 0 "Attr" [ arg 0; arg 1 ])
        def "Html.id" [] (mk 0 "Attr" [ b.Str "id"; arg 0 ])
        def "Html.class" [] (mk 0 "Attr" [ b.Str "class"; arg 0 ])
        def "Html.onClick" [] (mk 1 "On" [ b.Str "click"; arg 0 ])
        def "Html.onInput" [] (mk 2 "OnValue" [ b.Str "input"; arg 0 ])
        def "Dom.render" [] (mk 0 "App" [ arg 0 ])

        def "Dom.app" [] (
            doCall 2 "domApp" [ a; env; a ] (
                [ I32Const StrBuf ]
                @ staged (arg 0) [ I32Const StrBuf ]
                @ [ Call imp.Query; AnyConvertExtern; S 1
                    L 1; RefIsNull
                    If(NoResult, [ Seq(b.Str "Dom.app: nothing on the page matches "); Seq(arg 0); Call rt.StrOf; Call rt.Concat2; Call rt.Panic; Unreachable ], [])
                    L 1; RefNull Any; RefNull Any; I32Const 8; ArrayNewDefault T.Env; I32Const 0; RefI31; ArrayNewFixed(T.Env, 5); S 2
                    Seq(arg 1); b.RefFunc eventT; L 2; I32Const 0; RefI31; ArrayNewFixed(T.Env, 2); Call rt.MkThunk; Call rt.Apply
                    force; Seq(fieldOf 0); S 3
                    L 2; I32Const 2; L 3; ArraySet T.Env
                    L 2; Seq toHost; Call imp.Start ]
                @ none
            )
        )

        def "Dom.query" [] (
            withCall 2 1 "domQuery" [ a ] (
                [ I32Const StrBuf ]
                @ staged (arg 0) [ I32Const StrBuf ]
                @ [ Call imp.Query; AnyConvertExtern; S 1
                    L 1; RefIsNull; If(Result a, [ Call rt.Nothing ], [ L 1; Call rt.Just ]) ]
            )
        )

        def "Node.setAttribute" [] (
            doCall 3 "nodeSetAttribute" [ I32 ] (
                staged (arg 1) [ I32Const StrBuf ] @ [ S 1 ]
                @ arg 0 @ [ force; Seq toHost; I32Const StrBuf; L 1; I32Const StrBuf; L 1; I32Add ]
                @ staged (arg 2) [ I32Const StrBuf; L 1; I32Add ]
                @ [ Call imp.SetAttr ]
                @ none
            )
        )
