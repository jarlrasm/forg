/// Big integers for the wasm runtime, and the exact float formatting that needs them.
///
/// An Int is a `T.Int` (i64) whenever it fits, and a `T.Big` (sign and magnitude) otherwise; every
/// operation gives back the smallest form, so equal numbers always have the same representation.
/// Magnitudes are arrays of 32-bit limbs, least significant first, without leading zeros (zero is empty).
module Forg.Backend.Wasm.Bignum

open Forg.Backend.Wasm.Wasm
open Forg.Backend.Wasm.Builder

let private L = LocalGet
let private S = LocalSet
let private Tee = LocalTee

/// Limb i of the magnitude on the stack as an unsigned i64: [mag; index] -> i64
let private limbU = [ ArrayGet T.Limbs; I64ExtendI32U ]

/// `a && b` that only evaluates b when a is true (i32.and evaluates both).
let andThen (a: Instr list) (b: Instr list) = a @ [ If(Result I32, b, [ I32Const 0 ]) ]

let private whileLoop (cond: Instr list) (body: Instr list) =
    Block(NoResult, [ Loop(NoResult, cond @ [ I32Eqz; BrIf 1 ] @ body @ [ Br 0 ]) ])

/// `for local in from .. to-1`
let private forRange (local: int) (from: Instr list) (until: Instr list) (body: Instr list) =
    Seq(from @ [ S local; whileLoop ([ L local ] @ until @ [ I32LtS ]) (body @ [ L local; I32Const 1; I32Add; S local ]) ])

type Bignum(b: Builder, mkInt: int, concat2: int, showInt: int) =
    let mag = refNull T.Limbs
    let fn name ps rs = b.Declare(name, ps, rs)

    let norm = fn "mag.norm" [ mag ] [ refOf T.Limbs ]
    let fromU64 = fn "mag.fromU64" [ I64 ] [ refOf T.Limbs ]
    let cmp = fn "mag.cmp" [ mag; mag ] [ I32 ]
    let add = fn "mag.add" [ mag; mag ] [ refOf T.Limbs ]
    let sub = fn "mag.sub" [ mag; mag ] [ refOf T.Limbs ]
    let mul = fn "mag.mul" [ mag; mag ] [ refOf T.Limbs ]
    let mulSmall = fn "mag.mulSmall" [ mag; I64; I64 ] [ refOf T.Limbs ]
    let shl = fn "mag.shl" [ mag; I32 ] [ refOf T.Limbs ]
    let shr = fn "mag.shr" [ mag; I32 ] [ refOf T.Limbs ]
    let divSmall = fn "mag.divSmall" [ mag; I64 ] [ refOf T.Limbs ]
    let divMod = fn "mag.divMod" [ mag; mag ] [ refOf T.Limbs ]
    let one = fn "mag.one" [] [ refOf T.Limbs ]

    let toBig = fn "big.of" [ anyref ] [ refOf T.Big ]
    let normalize = fn "big.normalize" [ I32; refOf T.Limbs ] [ anyref ]
    let bigAdd = fn "big.add" [ anyref; anyref ] [ anyref ]
    let bigNeg = fn "big.neg" [ anyref ] [ refOf T.Big ]
    let bigSub = fn "big.sub" [ anyref; anyref ] [ anyref ]
    let bigMul = fn "big.mul" [ anyref; anyref ] [ anyref ]
    let bigDiv = fn "big.div" [ anyref; anyref ] [ anyref ]
    let bigMod = fn "big.mod" [ anyref; anyref ] [ anyref ]
    let bigCmp = fn "big.cmp" [ anyref; anyref ] [ I32 ]
    let bigShow = fn "big.show" [ anyref ] [ refOf T.Str ]
    let bigToFloat = fn "big.toFloat" [ anyref ] [ F64 ]
    let floatToInt = fn "big.ofFloat" [ F64 ] [ anyref ]
    let showFloat = fn "float.show" [ F64 ] [ refOf T.Str ]
    let bitLen = fn "mag.bitLen" [ mag ] [ I32 ]
    let parseFloat = fn "float.parse" [ mag; I32; I32 ] [ F64 ]

    /// The remainder of the last divSmall (i64) and divMod (magnitude).
    let remSmall = b.Global(I64, [ I64Const 0L ])
    let remMag = b.Global(mag, [ RefNull(Idx T.Limbs) ])

    member _.Add = bigAdd
    member _.Sub = bigSub
    member _.Mul = bigMul
    member _.Div = bigDiv
    member _.Mod = bigMod
    member _.Neg = bigNeg
    member _.Cmp = bigCmp
    member _.Show = bigShow
    member _.Normalize = normalize
    member _.ToFloat = bigToFloat
    member _.OfFloat = floatToInt
    member _.ShowFloat = showFloat
    member _.MulSmall = mulSmall
    member _.MagCmp = cmp
    member _.ParseFloat = parseFloat

    member this.Define() =
        let def index locals body = b.Define(index, locals, body)
        let len x = [ L x; ArrayLen ]

        // norm(a) locals: 1 n, 2 r
        def norm [ I32; mag ] [
            L 0; ArrayLen; S 1
            whileLoop (andThen [ L 1; I32Const 0; I32GtS ] [ L 0; L 1; I32Const 1; I32Sub; ArrayGet T.Limbs; I32Eqz ]) [ L 1; I32Const 1; I32Sub; S 1 ]
            L 1; L 0; ArrayLen; I32Eq; If(NoResult, [ L 0; RefAsNonNull; Return ], [])
            L 1; ArrayNewDefault T.Limbs; S 2
            L 2; I32Const 0; L 0; I32Const 0; L 1; ArrayCopy(T.Limbs, T.Limbs)
            L 2; RefAsNonNull ]

        // fromU64(v): v as an unsigned 64-bit number
        def fromU64 [ mag ] [
            I32Const 2; ArrayNewDefault T.Limbs; S 1
            L 1; I32Const 0; L 0; I32WrapI64; ArraySet T.Limbs
            L 1; I32Const 1; L 0; I64Const 32L; I64ShrU; I32WrapI64; ArraySet T.Limbs
            L 1; Call norm ]

        def one [] [ I32Const 1; ArrayNewFixed(T.Limbs, 1) ]

        // cmp(a, b) locals: 2 i, 3 x, 4 y
        def cmp [ I32; I64; I64 ] [
            L 0; ArrayLen; L 1; ArrayLen; I32LtS; If(NoResult, [ I32Const -1; Return ], [])
            L 0; ArrayLen; L 1; ArrayLen; I32GtS; If(NoResult, [ I32Const 1; Return ], [])
            L 0; ArrayLen; I32Const 1; I32Sub; S 2
            whileLoop [ L 2; I32Const 0; I32GeS ] [
                L 0; L 2; Seq limbU; S 3; L 1; L 2; Seq limbU; S 4
                L 3; L 4; I64LtU; If(NoResult, [ I32Const -1; Return ], [])
                L 3; L 4; I64GtU; If(NoResult, [ I32Const 1; Return ], [])
                L 2; I32Const 1; I32Sub; S 2 ]
            I32Const 0 ]

        let limbOrZero x i = If(Result I64, [ L x; L i; Seq limbU ], [ I64Const 0L ])

        // add(a, b) locals: 2 r, 3 i, 4 carry, 5 n, 6 t
        def add [ mag; I32; I64; I32; I64 ] [
            L 0; ArrayLen; L 1; ArrayLen; L 0; ArrayLen; L 1; ArrayLen; I32GtS; Select; I32Const 1; I32Add; S 5
            L 5; ArrayNewDefault T.Limbs; S 2; I64Const 0L; S 4
            forRange 3 [ I32Const 0 ] [ L 5 ] [
                L 4
                L 3; L 0; ArrayLen; I32LtS; limbOrZero 0 3; I64Add
                L 3; L 1; ArrayLen; I32LtS; limbOrZero 1 3; I64Add; S 6
                L 2; L 3; L 6; I32WrapI64; ArraySet T.Limbs
                L 6; I64Const 32L; I64ShrU; S 4 ]
            L 2; Call norm ]

        // sub(a, b), a >= b. locals: 2 r, 3 i, 4 borrow, 5 t
        def sub [ mag; I32; I64; I64 ] [
            L 0; ArrayLen; ArrayNewDefault T.Limbs; S 2; I64Const 0L; S 4
            forRange 3 [ I32Const 0 ] (len 0) [
                L 0; L 3; Seq limbU
                L 3; L 1; ArrayLen; I32LtS; limbOrZero 1 3; I64Sub; L 4; I64Sub; S 5
                L 5; I64Const 0L; I64LtS
                If(NoResult, [ L 5; I64Const 0x100000000L; I64Add; S 5; I64Const 1L; S 4 ], [ I64Const 0L; S 4 ])
                L 2; L 3; L 5; I32WrapI64; ArraySet T.Limbs ]
            L 2; Call norm ]

        // mul(a, b) locals: 2 r, 3 i, 4 j, 5 carry, 6 t, 7 ai
        def mul [ mag; I32; I32; I64; I64; I64 ] [
            L 0; ArrayLen; L 1; ArrayLen; I32Add; ArrayNewDefault T.Limbs; S 2
            forRange 3 [ I32Const 0 ] (len 0) [
                I64Const 0L; S 5; L 0; L 3; Seq limbU; S 7
                forRange 4 [ I32Const 0 ] (len 1) [
                    L 2; L 3; L 4; I32Add; Seq limbU; L 7; L 1; L 4; Seq limbU; I64Mul; I64Add; L 5; I64Add; S 6
                    L 2; L 3; L 4; I32Add; L 6; I32WrapI64; ArraySet T.Limbs
                    L 6; I64Const 32L; I64ShrU; S 5 ]
                L 2; L 3; L 1; ArrayLen; I32Add; L 5; I32WrapI64; ArraySet T.Limbs ]
            L 2; Call norm ]

        // mulSmall(a, m, add) = a * m + add, with m and add below 2^32. locals: 3 r, 4 i, 5 carry, 6 t
        def mulSmall [ mag; I32; I64; I64 ] [
            L 0; ArrayLen; I32Const 1; I32Add; ArrayNewDefault T.Limbs; S 3; L 2; S 5
            forRange 4 [ I32Const 0 ] (len 0) [
                L 0; L 4; Seq limbU; L 1; I64Mul; L 5; I64Add; S 6
                L 3; L 4; L 6; I32WrapI64; ArraySet T.Limbs
                L 6; I64Const 32L; I64ShrU; S 5 ]
            L 3; L 0; ArrayLen; L 5; I32WrapI64; ArraySet T.Limbs
            L 3; Call norm ]

        // shl(a, bits) locals: 2 limbs, 3 bitShift, 4 r, 5 i, 6 t
        def shl [ I32; I32; mag; I32; I64 ] [
            L 1; I32Const 32; I32DivU; S 2; L 1; I32Const 32; I32RemU; S 3
            L 0; ArrayLen; L 2; I32Add; I32Const 1; I32Add; ArrayNewDefault T.Limbs; S 4
            forRange 5 [ I32Const 0 ] (len 0) [
                L 0; L 5; Seq limbU; L 3; I64ExtendI32U; I64Shl; S 6
                L 4; L 5; L 2; I32Add; L 4; L 5; L 2; I32Add; ArrayGet T.Limbs; L 6; I32WrapI64; I32Or; ArraySet T.Limbs
                L 4; L 5; L 2; I32Add; I32Const 1; I32Add; L 6; I64Const 32L; I64ShrU; I32WrapI64; ArraySet T.Limbs ]
            L 4; Call norm ]

        // shr(a, bits) locals: 2 limbs, 3 bitShift, 4 r, 5 i, 6 t, 7 n
        def shr [ I32; I32; mag; I32; I64; I32 ] [
            L 1; I32Const 32; I32DivU; S 2; L 1; I32Const 32; I32RemU; S 3
            L 0; ArrayLen; L 2; I32Sub; S 7
            L 7; I32Const 0; I32LeS; If(NoResult, [ I32Const 0; ArrayNewDefault T.Limbs; Return ], [])
            L 7; ArrayNewDefault T.Limbs; S 4
            forRange 5 [ I32Const 0 ] [ L 7 ] [
                // 64 bits starting at limb i + limbs, shifted down.
                L 0; L 5; L 2; I32Add; Seq limbU
                L 5; L 2; I32Add; I32Const 1; I32Add; L 0; ArrayLen; I32LtS
                If(Result I64, [ L 0; L 5; L 2; I32Add; I32Const 1; I32Add; Seq limbU; I64Const 32L; I64Shl ], [ I64Const 0L ])
                I64Or; L 3; I64ExtendI32U; I64ShrU; S 6
                L 4; L 5; L 6; I32WrapI64; ArraySet T.Limbs ]
            L 4; Call norm ]

        // divSmall(a, d): quotient; remainder in remSmall. locals: 2 q, 3 i, 4 rem, 5 cur
        def divSmall [ mag; I32; I64; I64 ] [
            L 0; ArrayLen; ArrayNewDefault T.Limbs; S 2; I64Const 0L; S 4
            L 0; ArrayLen; I32Const 1; I32Sub; S 3
            whileLoop [ L 3; I32Const 0; I32GeS ] [
                L 4; I64Const 32L; I64Shl; L 0; L 3; Seq limbU; I64Or; S 5
                L 2; L 3; L 5; L 1; I64DivU; I32WrapI64; ArraySet T.Limbs
                L 5; L 1; I64RemU; S 4
                L 3; I32Const 1; I32Sub; S 3 ]
            L 4; GlobalSet remSmall
            L 2; Call norm ]

        // divMod(a, b), bit by bit: quotient; remainder in remMag. locals: 2 q, 3 r, 4 i
        def divMod [ mag; mag; I32 ] [
            L 0; ArrayLen; ArrayNewDefault T.Limbs; S 2
            I32Const 0; ArrayNewDefault T.Limbs; S 3
            L 0; ArrayLen; I32Const 32; I32Mul; I32Const 1; I32Sub; S 4
            whileLoop [ L 4; I32Const 0; I32GeS ] [
                L 3; I32Const 1; Call shl; S 3
                L 0; L 4; I32Const 32; I32DivU; ArrayGet T.Limbs; L 4; I32Const 32; I32RemU; I32ShrU; I32Const 1; I32And
                If(NoResult, [ L 3; Call one; Call add; S 3 ], [])
                L 3; L 1; Call cmp; I32Const 0; I32GeS
                If(
                    NoResult,
                    [ L 3; L 1; Call sub; S 3
                      L 2; L 4; I32Const 32; I32DivU
                      L 2; L 4; I32Const 32; I32DivU; ArrayGet T.Limbs; I32Const 1; L 4; I32Const 32; I32RemU; I32Shl; I32Or
                      ArraySet T.Limbs ],
                    []
                )
                L 4; I32Const 1; I32Sub; S 4 ]
            L 3; GlobalSet remMag
            L 2; Call norm ]

        // toBig(x): an Int (or Big) as a Big. locals: 1 v
        def toBig [ I64 ] [
            L 0; RefTest(Idx T.Big); If(NoResult, [ L 0; RefCast(Idx T.Big); Return ], [])
            L 0; RefCast(Idx T.Int); StructGet(T.Int, 0); S 1
            L 1; I64Const 0L; I64LtS
            L 1; I64Const 0L; I64LtS; If(Result I64, [ I64Const 0L; L 1; I64Sub ], [ L 1 ]); Call fromU64
            StructNew T.Big ]

        // normalize(sign, mag): an Int when it fits in 64 bits. locals: 2 v
        def normalize [ I64 ] [
            L 1; ArrayLen; I32Eqz; If(NoResult, [ I64Const 0L; Call mkInt; Return ], [])
            L 1; ArrayLen; I32Const 2; I32LeS
            If(
                NoResult,
                [ L 1; I32Const 0; Seq limbU
                  L 1; ArrayLen; I32Const 2; I32Eq; If(Result I64, [ L 1; I32Const 1; Seq limbU; I64Const 32L; I64Shl ], [ I64Const 0L ])
                  I64Or; S 2
                  L 0; I32Eqz; L 2; I64Const 0L; I64GeS; I32And; If(NoResult, [ L 2; Call mkInt; Return ], [])
                  L 0; L 2; I64Const System.Int64.MinValue; I64LeU; I32And; If(NoResult, [ I64Const 0L; L 2; I64Sub; Call mkInt; Return ], []) ],
                []
            )
            L 0; L 1; StructNew T.Big ]

        let sign x = [ L x; StructGet(T.Big, 0) ]
        let magOf x = [ L x; StructGet(T.Big, 1) ]

        // big.add(x, y) locals: 2 a, 3 b
        def bigAdd [ refNull T.Big; refNull T.Big ] (
            [ L 0; Call toBig; S 2; L 1; Call toBig; S 3 ]
            @ sign 2 @ sign 3 @ [ I32Eq; If(NoResult, sign 2 @ magOf 2 @ magOf 3 @ [ Call add; Call normalize; Return ], []) ]
            @ magOf 2 @ magOf 3 @ [ Call cmp; I32Const 0; I32GeS ]
            @ [ If(Result anyref, sign 2 @ magOf 2 @ magOf 3 @ [ Call sub; Call normalize ], sign 3 @ magOf 3 @ magOf 2 @ [ Call sub; Call normalize ]) ]
        )

        // big.neg(x) locals: 1 a
        def bigNeg [ refNull T.Big ] ([ L 0; Call toBig; S 1; I32Const 1 ] @ sign 1 @ [ I32Sub ] @ magOf 1 @ [ StructNew T.Big ])
        def bigSub [] [ L 0; L 1; Call bigNeg; Call bigAdd ]

        def bigMul [ refNull T.Big; refNull T.Big ] (
            [ L 0; Call toBig; S 2; L 1; Call toBig; S 3 ] @ sign 2 @ sign 3 @ [ I32Xor ] @ magOf 2 @ magOf 3 @ [ Call mul; Call normalize ]
        )

        // Truncating division, like .NET: the quotient rounds toward zero, the remainder has the sign of x.
        def bigDiv [ refNull T.Big; refNull T.Big ] (
            [ L 0; Call toBig; S 2; L 1; Call toBig; S 3 ] @ sign 2 @ sign 3 @ [ I32Xor ] @ magOf 2 @ magOf 3 @ [ Call divMod; Call normalize ]
        )

        def bigMod [ refNull T.Big; refNull T.Big ] (
            [ L 0; Call toBig; S 2; L 1; Call toBig; S 3 ] @ magOf 2 @ magOf 3 @ [ Call divMod; Drop ] @ sign 2 @ [ GlobalGet remMag; RefAsNonNull; Call normalize ]
        )

        // big.cmp(x, y) locals: 2 a, 3 b, 4 c
        def bigCmp [ refNull T.Big; refNull T.Big; I32 ] (
            [ L 0; Call toBig; S 2; L 1; Call toBig; S 3 ]
            @ magOf 2 @ [ ArrayLen ] @ magOf 3 @ [ ArrayLen; I32Add; I32Eqz; If(NoResult, [ I32Const 0; Return ], []) ]
            @ sign 2 @ sign 3 @ [ I32Ne; If(NoResult, sign 2 @ [ If(Result I32, [ I32Const -1 ], [ I32Const 1 ]); Return ], []) ]
            @ magOf 2 @ magOf 3 @ [ Call cmp; S 4 ]
            @ sign 2 @ [ If(Result I32, [ I32Const 0; L 4; I32Sub ], [ L 4 ]) ]
        )

        // big.show(x) locals: 1 a, 2 m, 3 out, 4 chunk
        def bigShow [ refNull T.Big; mag; refNull T.Str; refNull T.Str ] (
            [ L 0; Call toBig; S 1 ]
            @ magOf 1 @ [ S 2 ]
            @ b.Str "" @ [ S 3 ]
            @ [ Block(
                    NoResult,
                    [ Loop(
                          NoResult,
                          [ L 2; I64Const 1000000000L; Call divSmall; S 2
                            GlobalGet remSmall; Call showInt; S 4
                            L 2; ArrayLen; I32Eqz; BrIf 1
                            whileLoop [ L 4; ArrayLen; I32Const 9; I32LtS ] (b.Str "0" @ [ L 4; Call concat2; S 4 ])
                            L 4; L 3; Call concat2; S 3
                            Br 0 ]
                      ) ]
                )
                L 4; L 3; Call concat2; S 3 ]
            @ sign 1 @ [ If(NoResult, b.Str "-" @ [ L 3; Call concat2; S 3 ], []) ]
            @ [ L 3; RefAsNonNull ]
        )

        // big.toFloat(x), correctly rounded: the top 64 bits, with a sticky bit for anything below,
        // converted (which rounds once), then scaled by a power of two (exact).
        // locals: 1 a, 2 m, 3 bits, 4 shift, 5 top, 6 v
        def bigToFloat [ refNull T.Big; mag; I32; I32; mag; F64 ] (
            [ L 0; Call toBig; S 1 ]
            @ magOf 1 @ [ S 2 ]
            @ [ L 2; ArrayLen; I32Eqz; If(NoResult, [ F64Const 0.0; Return ], [])
                L 2; ArrayLen; I32Const 32; I32Mul; L 2; L 2; ArrayLen; I32Const 1; I32Sub; ArrayGet T.Limbs; I32Clz; I32Sub; S 3
                L 3; I32Const 64; I32Sub; S 4
                L 4; I32Const 0; I32LeS
                If(
                    NoResult,
                    [ L 2; I32Const 0; Seq limbU
                      L 2; ArrayLen; I32Const 1; I32GtS; If(Result I64, [ L 2; I32Const 1; Seq limbU; I64Const 32L; I64Shl ], [ I64Const 0L ])
                      I64Or; F64ConvertI64U; S 6 ],
                    [ L 2; L 4; Call shr; S 5
                      L 5; I32Const 0; Seq limbU; L 5; I32Const 1; Seq limbU; I64Const 32L; I64Shl; I64Or
                      // sticky bit: were any of the dropped bits set?
                      L 5; L 4; Call shl; L 2; Call cmp; I32Const 0; I32Ne; I64ExtendI32U; I64Or
                      F64ConvertI64U
                      L 4; I32Const 1023; I32GtS
                      If(Result F64, [ F64Const System.Double.PositiveInfinity ], [ L 4; I32Const 1023; I32Add; I64ExtendI32U; I64Const 52L; I64Shl; F64ReinterpretI64 ])
                      F64Mul; S 6 ]
                ) ]
            @ sign 1 @ [ If(Result F64, [ L 6; F64Neg ], [ L 6 ]) ]
        )

        // big.ofFloat(x): a whole number (already rounded) as an Int. locals: 1 bits, 2 exp, 3 mant
        def floatToInt [ I64; I32; I64 ] [
            L 0; F64Abs; F64Const 9.2e18; F64Lt; If(NoResult, [ L 0; I64TruncF64S; Call mkInt; Return ], [])
            L 0; I64ReinterpretF64; S 1
            L 1; I64Const 52L; I64ShrU; I32WrapI64; I32Const 0x7FF; I32And; I32Const 1075; I32Sub; S 2
            L 1; I64Const 0xFFFFFFFFFFFFFL; I64And; I64Const 0x10000000000000L; I64Or; S 3
            L 1; I64Const 63L; I64ShrU; I32WrapI64
            L 3; Call fromU64; L 2; Call shl
            Call normalize ]

        def bitLen [] [
            L 0; ArrayLen; I32Eqz; If(NoResult, [ I32Const 0; Return ], [])
            L 0; ArrayLen; I32Const 32; I32Mul; L 0; L 0; ArrayLen; I32Const 1; I32Sub; ArrayGet T.Limbs; I32Clz; I32Sub ]

        // float.parse(M, E, negative): M * 10^E, correctly rounded (exact bignum arithmetic, one rounding).
        // locals: 3 d, 4 k, 5 q, 6 v, 7 i
        let pow2 (k: Instr list) = k @ [ I32Const 1023; I32Add; I64ExtendI32U; I64Const 52L; I64Shl; F64ReinterpretI64 ]

        def parseFloat [ mag; I32; mag; F64; I32 ] [
            L 0; ArrayLen; I32Eqz
            If(NoResult, [ L 2; If(Result F64, [ F64Const -0.0 ], [ F64Const 0.0 ]); Return ], [])
            L 1; I32Const 0; I32GeS
            If(
                NoResult,
                [ L 1; I32Const 400; I32GtS
                  If(NoResult, [ L 2; If(Result F64, [ F64Const System.Double.NegativeInfinity ], [ F64Const System.Double.PositiveInfinity ]); Return ], [])
                  forRange 7 [ I32Const 0 ] [ L 1 ] [ L 0; I64Const 10L; I64Const 0L; Call mulSmall; S 0 ]
                  I32Const 0; L 0; RefAsNonNull; StructNew T.Big; Call bigToFloat; S 6 ],
                [ I32Const 0; L 1; I32Sub; I32Const 400; I32GtS
                  If(NoResult, [ L 2; If(Result F64, [ F64Const -0.0 ], [ F64Const 0.0 ]); Return ], [])
                  Call one; S 3
                  forRange 7 [ I32Const 0 ] [ I32Const 0; L 1; I32Sub ] [ L 3; I64Const 10L; I64Const 0L; Call mulSmall; S 3 ]
                  // Enough quotient bits (66) that rounding once at the end is exact.
                  I32Const 66; L 3; Call bitLen; I32Add; L 0; Call bitLen; I32Sub; S 4
                  L 4; I32Const 0; I32LtS; If(NoResult, [ I32Const 0; S 4 ], [])
                  L 0; L 4; Call shl; L 3; Call divMod; S 5
                  // A sticky bit for a remainder, so the conversion rounds the right way.
                  GlobalGet remMag; ArrayLen; I32Const 0; I32GtS
                  L 5; ArrayLen; I32Eqz
                  If(Result I32, [ I32Const 1 ], [ L 5; I32Const 0; ArrayGet T.Limbs; I32Const 1; I32And; I32Eqz ])
                  I32And
                  If(NoResult, [ L 5; Call one; Call add; S 5 ], [])
                  I32Const 0; L 5; RefAsNonNull; StructNew T.Big; Call bigToFloat; S 6
                  whileLoop [ L 4; I32Const 1000; I32GtS ] ([ L 6 ] @ pow2 [ I32Const -1000 ] @ [ F64Mul; S 6; L 4; I32Const 1000; I32Sub; S 4 ])
                  L 6 ] @ pow2 [ I32Const 0; L 4; I32Sub ] @ [ F64Mul; S 6 ]
            )
            L 2; If(Result F64, [ L 6; F64Neg ], [ L 6 ]) ]

        // ---- exact shortest float formatting (Burger & Dybvig), formatted like .NET's "R" ----
        // locals: 1 bits, 2 expBits, 3 mant, 4 f, 5 e, 6 even, 7 closer, 8 r, 9 s, 10 mp, 11 mm, 12 k,
        //         13 digits, 14 d, 15 tc1, 16 tc2, 17 c, 18 n, 19 out, 20 x
        def showFloat [ I64; I32; I64; I64; I32; I32; I32; mag; mag; mag; mag; I32; refNull T.Str; I32; I32; I32; I32; I32; refNull T.Str; refNull T.Str ] (
            [ L 0; L 0; F64Ne; If(NoResult, b.Str "NaN" @ [ Return ], [])
              L 0; F64Const System.Double.PositiveInfinity; F64Eq; If(NoResult, b.Str "Infinity" @ [ Return ], [])
              L 0; F64Const System.Double.NegativeInfinity; F64Eq; If(NoResult, b.Str "-Infinity" @ [ Return ], [])
              L 0; I64ReinterpretF64; S 1
              L 0; F64Const 0.0; F64Eq
              If(NoResult, [ L 1; I64Const 0L; I64LtS; If(Result(refOf T.Str), b.Str "-0.0", b.Str "0.0"); Return ], [])
              L 1; I64Const 52L; I64ShrU; I32WrapI64; I32Const 0x7FF; I32And; S 2
              L 1; I64Const 0xFFFFFFFFFFFFFL; I64And; S 3
              L 2; I32Eqz
              If(NoResult, [ L 3; S 4; I32Const -1074; S 5 ], [ L 3; I64Const 0x10000000000000L; I64Or; S 4; L 2; I32Const 1075; I32Sub; S 5 ])
              L 4; I64Const 1L; I64And; I64Eqz; S 6
              L 3; I64Eqz; L 2; I32Const 1; I32GtU; I32And; S 7
              L 5; I32Const 0; I32GeS
              If(
                  NoResult,
                  [ L 7
                    If(
                        NoResult,
                        [ L 4; Call fromU64; L 5; I32Const 2; I32Add; Call shl; S 8
                          I64Const 4L; Call fromU64; S 9
                          Call one; L 5; I32Const 1; I32Add; Call shl; S 10
                          Call one; L 5; Call shl; S 11 ],
                        [ L 4; Call fromU64; L 5; I32Const 1; I32Add; Call shl; S 8
                          I64Const 2L; Call fromU64; S 9
                          Call one; L 5; Call shl; S 10
                          L 10; S 11 ]
                    ) ],
                  [ L 7
                    If(
                        NoResult,
                        [ L 4; Call fromU64; I32Const 2; Call shl; S 8
                          Call one; I32Const 2; L 5; I32Sub; Call shl; S 9
                          I64Const 2L; Call fromU64; S 10
                          Call one; S 11 ],
                        [ L 4; Call fromU64; I32Const 1; Call shl; S 8
                          Call one; I32Const 1; L 5; I32Sub; Call shl; S 9
                          Call one; S 10
                          Call one; S 11 ]
                    ) ]
              )
              I32Const 0; S 12
              // Scale until the first digit is right: r + m+ < s (<= when the boundaries round to v) ...
              whileLoop [ L 8; L 10; Call add; L 9; Call cmp; S 17; L 6; If(Result I32, [ L 17; I32Const 0; I32GeS ], [ L 17; I32Const 0; I32GtS ]) ] [
                  L 9; I64Const 10L; I64Const 0L; Call mulSmall; S 9; L 12; I32Const 1; I32Add; S 12 ]
              // ... and (r + m+) * 10 >= s.
              whileLoop [ L 8; L 10; Call add; I64Const 10L; I64Const 0L; Call mulSmall; L 9; Call cmp; S 17; L 6; If(Result I32, [ L 17; I32Const 0; I32LtS ], [ L 17; I32Const 0; I32LeS ]) ] [
                  L 8; I64Const 10L; I64Const 0L; Call mulSmall; S 8
                  L 10; I64Const 10L; I64Const 0L; Call mulSmall; S 10
                  L 11; I64Const 10L; I64Const 0L; Call mulSmall; S 11
                  L 12; I32Const 1; I32Sub; S 12 ] ]
            @ b.Str "" @ [ S 13 ]
            @ [ Block(
                    NoResult,
                    [ Loop(
                          NoResult,
                          [ L 8; I64Const 10L; I64Const 0L; Call mulSmall; S 8
                            L 10; I64Const 10L; I64Const 0L; Call mulSmall; S 10
                            L 11; I64Const 10L; I64Const 0L; Call mulSmall; S 11
                            I32Const 0; S 14
                            whileLoop [ L 8; L 9; Call cmp; I32Const 0; I32GeS ] [ L 8; L 9; Call sub; S 8; L 14; I32Const 1; I32Add; S 14 ]
                            L 8; L 11; Call cmp; S 17; L 6; If(Result I32, [ L 17; I32Const 0; I32LeS ], [ L 17; I32Const 0; I32LtS ]); S 15
                            L 8; L 10; Call add; L 9; Call cmp; S 17; L 6; If(Result I32, [ L 17; I32Const 0; I32GeS ], [ L 17; I32Const 0; I32GtS ]); S 16
                            L 15; L 16; I32Or
                            If(
                                NoResult,
                                [ L 15; L 16; I32And
                                  If(
                                      NoResult,
                                      [ L 8; I32Const 1; Call shl; L 9; Call cmp; I32Const 0; I32GeS; If(NoResult, [ L 14; I32Const 1; I32Add; S 14 ], []) ],
                                      [ L 16; If(NoResult, [ L 14; I32Const 1; I32Add; S 14 ], []) ]
                                  )
                                  I32Const 1; ArrayNewDefault T.Str; S 20; L 20; I32Const 0; L 14; I32Const 48; I32Add; ArraySet T.Str
                                  L 13; L 20; Call concat2; S 13
                                  Br 2 ],
                                []
                            )
                            I32Const 1; ArrayNewDefault T.Str; S 20; L 20; I32Const 0; L 14; I32Const 48; I32Add; ArraySet T.Str
                            L 13; L 20; Call concat2; S 13
                            Br 0 ]
                      ) ]
                )
                // Format: digits d1 d2 ... dn, value 0.d1d2... * 10^k, exponent k - 1.
                L 13; ArrayLen; S 18
                L 12; I32Const 1; I32Sub; I32Const -4; I32GeS; L 12; I32Const 1; I32Sub; I32Const 17; I32LtS; I32And
                If(
                    NoResult,
                    [ L 12; I32Const 0; I32LeS
                      If(
                          NoResult,
                          b.Str "0." @ [ S 19
                                         whileLoop [ L 12; I32Const 0; I32LtS ] ([ L 19 ] @ b.Str "0" @ [ Call concat2; S 19; L 12; I32Const 1; I32Add; S 12 ])
                                         L 19; L 13; Call concat2; S 19 ],
                          [ L 12; L 18; I32GeS
                            If(
                                NoResult,
                                [ L 13; S 19
                                  whileLoop [ L 18; L 12; I32LtS ] ([ L 19 ] @ b.Str "0" @ [ Call concat2; S 19; L 18; I32Const 1; I32Add; S 18 ])
                                  L 19 ] @ b.Str ".0" @ [ Call concat2; S 19 ],
                                [ L 13; I32Const 0; L 12; Call this.SubstrFn; Seq(b.Str "."); Call concat2
                                  L 13; L 12; L 18; L 12; I32Sub; Call this.SubstrFn; Call concat2; S 19 ]
                            ) ]
                      ) ],
                    // Scientific: d.ddddE+XX
                    [ L 13; I32Const 0; I32Const 1; Call this.SubstrFn; S 19
                      L 18; I32Const 1; I32GtS
                      If(NoResult, [ L 19; Seq(b.Str "."); Call concat2; L 13; I32Const 1; L 18; I32Const 1; I32Sub; Call this.SubstrFn; Call concat2; S 19 ], [])
                      L 19; Seq(b.Str "E"); Call concat2; S 19
                      L 12; I32Const 1; I32Sub; S 12
                      L 12; I32Const 0; I32LtS
                      If(NoResult, [ L 19; Seq(b.Str "-"); Call concat2; S 19; I32Const 0; L 12; I32Sub; S 12 ], [ L 19; Seq(b.Str "+"); Call concat2; S 19 ])
                      L 12; I32Const 10; I32LtS; If(NoResult, [ L 19; Seq(b.Str "0"); Call concat2; S 19 ], [])
                      L 19; L 12; I64ExtendI32S; Call showInt; Call concat2; S 19 ]
                )
                L 1; I64Const 0L; I64LtS; If(NoResult, [ Seq(b.Str "-"); L 19; Call concat2; S 19 ], [])
                L 19; RefAsNonNull ]
        )

    /// Set by the runtime: its substr(s, start, length) function.
    member val SubstrFn = 0 with get, set
