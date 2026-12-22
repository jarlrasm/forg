module Forg.Backend.Wasm.Unicode

open System
open System.Text

let private scalars = seq { for cp in 0..0x10FFFF do if cp < 0xD800 || cp > 0xDFFF then yield cp }

let private utf8Length (cp: int) = if cp < 0x80 then 1 elif cp < 0x800 then 2 elif cp < 0x10000 then 3 else 4

let private mappings (change: string -> string) =
    scalars
    |> Seq.choose (fun cp ->
        let s = Char.ConvertFromUtf32 cp
        let m = change s

        if m = s || m.Length <> s.Length then
            None
        else
            let c = Char.ConvertToUtf32(m, 0)

            if utf8Length c > 2 * utf8Length cp then
                failwithf "U+%04X maps to U+%04X, which needs more than twice the bytes" cp c

            if c = cp then None else Some(cp, c - cp))
    |> Array.ofSeq

let private runs (mapped: (int * int)[]) =
    let result = Collections.Generic.List<int>()
    let mutable i = 0

    while i < mapped.Length do
        let start, delta = mapped[i]
        let next = i + 1
        let stride = if next < mapped.Length && snd mapped[next] = delta then fst mapped[next] - start else 0

        let mutable last = start
        let mutable j = next

        if stride = 1 || stride = 2 then
            while j < mapped.Length && snd mapped[j] = delta && fst mapped[j] = last + stride do
                last <- fst mapped[j]
                j <- j + 1

        result.AddRange [ start; last; delta; (if last = start then 1 else stride) ]
        i <- j

    List.ofSeq result

let caseRuns (change: string -> string) = runs (mappings change)

let upper = lazy (caseRuns (fun s -> s.ToUpperInvariant()))

let lower = lazy (caseRuns (fun s -> s.ToLowerInvariant()))

let whiteSpace =
    lazy
        ([ 0..0xFFFF ]
         |> List.filter (fun c -> Char.IsWhiteSpace(char c))
         |> List.fold
             (fun ranges c ->
                 match ranges with
                 | (lo, hi) :: rest when hi + 1 = c -> (lo, c) :: rest
                 | _ -> (c, c) :: ranges)
             []
         |> List.rev
         |> List.collect (fun (lo, hi) -> [ lo; hi ]))

let forgModule () =
    let list (xs: int list) = "[" + String.Join(", ", xs |> List.map (fun x -> x.ToString(Globalization.CultureInfo.InvariantCulture))) + "]"

    String.concat "\n" [
        "UnicodeTables = module where ["
        "  upper = " + list upper.Value + ";"
        ""
        "  lower = " + list lower.Value + ";"
        ""
        "  whiteSpace = " + list whiteSpace.Value
        "]"
        "" ]
