/// Structured compiler diagnostics and an Elm-style renderer.
module Forg.Diagnostics

open System
open System.Text

/// 1-based line and column.
[<Struct>]
type Pos = { Line: int; Col: int }

/// A region of a source file. `End` is exclusive.
type Span =
    { File: string
      Start: Pos
      End: Pos }

    static member Point(file, pos: Pos) =
        { File = file
          Start = pos
          End = { pos with Col = pos.Col + 1 } }

    static member Union(a: Span, b: Span) =
        let minPos (x: Pos) (y: Pos) = if (x.Line, x.Col) <= (y.Line, y.Col) then x else y
        let maxPos (x: Pos) (y: Pos) = if (x.Line, x.Col) >= (y.Line, y.Col) then x else y
        { File = a.File
          Start = minPos a.Start b.Start
          End = maxPos a.End b.End }

let noSpan =
    { File = "<builtin>"
      Start = { Line = 0; Col = 0 }
      End = { Line = 0; Col = 0 } }

/// A paragraph in a diagnostic: flowing text, or an indented block (types, code, suggestions).
type Para =
    | Text of string
    | Block of string

type Severity =
    | Error
    | Warning

type Diagnostic =
    { Severity: Severity
      /// Upper-case category, e.g. "TYPE MISMATCH".
      Title: string
      Span: Span
      /// What went wrong, shown above the source excerpt.
      Intro: string
      /// Explanation shown below the source excerpt.
      Details: Para list
      /// A concrete suggestion, if there is one.
      Hint: string option }

let error title span intro details hint =
    { Severity = Error
      Title = title
      Span = span
      Intro = intro
      Details = details
      Hint = hint }

/// Thrown to abort a phase with a set of diagnostics.
exception CompileErrors of Diagnostic list

// ---------------------------------------------------------------------------
// Rendering

let private width = 80

let private wrap (indent: string) (text: string) =
    let words = text.Split(' ', StringSplitOptions.RemoveEmptyEntries)
    let sb = StringBuilder()
    let mutable line = indent

    for w in words do
        if line.Length > indent.Length && line.Length + 1 + w.Length > width then
            sb.AppendLine(line.TrimEnd()) |> ignore
            line <- indent + w
        elif line.Length = indent.Length then
            line <- line + w
        else
            line <- line + " " + w

    if line.Trim().Length > 0 then sb.Append(line.TrimEnd()) |> ignore
    sb.ToString()

type private Colors =
    { Title: string -> string
      Mark: string -> string
      Hint: string -> string }

let private plain =
    { Title = id
      Mark = id
      Hint = id }

let private ansi =
    { Title = fun s -> "\u001b[36m" + s + "\u001b[0m"
      Mark = fun s -> "\u001b[31m" + s + "\u001b[0m"
      Hint = fun s -> "\u001b[4m" + s + "\u001b[0m" }

let private excerpt (colors: Colors) (lines: string[]) (span: Span) =
    let sb = StringBuilder()

    if span.Start.Line >= 1 && span.Start.Line <= lines.Length then
        let first = span.Start.Line
        let last = min lines.Length (max first span.End.Line)
        let last = if span.End.Line > first && span.End.Col = 1 then max first (last - 1) else last
        let shown = min last (first + 5)
        let gutter = string shown |> String.length

        if first = last then
            let text = lines[first - 1].TrimEnd()
            let startCol = span.Start.Col
            let endCol = if span.End.Line = first then max (startCol + 1) span.End.Col else text.Length + 1
            let endCol = min endCol (max (startCol + 1) (text.Length + 1))

            sb.AppendLine(sprintf "%*d│ %s" gutter first text) |> ignore
            let pad = String(' ', gutter + 2 + startCol - 1)
            sb.Append(pad + colors.Mark(String('^', endCol - startCol))) |> ignore
        else
            for l in first..shown do
                let text = lines[l - 1].TrimEnd()
                sb.AppendLine(sprintf "%*d│%s %s" gutter l (colors.Mark ">") text) |> ignore

            if shown < last then sb.Append(sprintf "%s│  ..." (String(' ', gutter))) |> ignore

    sb.ToString().TrimEnd()

let private renderOne (colors: Colors) (getLines: string -> string[]) (d: Diagnostic) =
    let sb = StringBuilder()
    let title = if d.Severity = Warning then d.Title + " (warning)" else d.Title
    let file = d.Span.File
    let dashes = max 3 (width - 4 - title.Length - file.Length)
    sb.AppendLine(colors.Title(sprintf "-- %s %s %s" title (String('-', dashes)) file)) |> ignore
    sb.AppendLine() |> ignore
    sb.AppendLine(wrap "" d.Intro) |> ignore
    sb.AppendLine() |> ignore

    let lines = getLines file
    let ex = excerpt colors lines d.Span

    if ex <> "" then
        sb.AppendLine(ex) |> ignore
        sb.AppendLine() |> ignore

    for p in d.Details do
        match p with
        | Text t -> sb.AppendLine(wrap "" t) |> ignore
        | Block b ->
            for line in b.Split('\n') do
                sb.AppendLine("    " + line) |> ignore

        sb.AppendLine() |> ignore

    match d.Hint with
    | Some h ->
        let text = wrap "" ("Hint: " + h)
        sb.AppendLine(colors.Hint "Hint" + text.Substring 4) |> ignore
        sb.AppendLine() |> ignore
    | None -> ()

    sb.ToString()

/// Render diagnostics as text. `getLines` returns the source lines of a file.
let render (useColor: bool) (getLines: string -> string[]) (ds: Diagnostic list) =
    let colors = if useColor then ansi else plain

    ds
    |> List.sortBy (fun d -> d.Span.File, d.Span.Start.Line, d.Span.Start.Col)
    |> List.map (renderOne colors getLines)
    |> String.concat ""

// ---------------------------------------------------------------------------
// Helpers for writing good messages

/// Levenshtein distance, used for "did you mean" suggestions.
let editDistance (a: string) (b: string) =
    let d = Array2D.zeroCreate (a.Length + 1) (b.Length + 1)

    for i in 0 .. a.Length do
        d[i, 0] <- i

    for j in 0 .. b.Length do
        d[0, j] <- j

    for i in 1 .. a.Length do
        for j in 1 .. b.Length do
            let cost = if Char.ToLowerInvariant a[i - 1] = Char.ToLowerInvariant b[j - 1] then 0 else 1
            d[i, j] <- min (min (d[i - 1, j] + 1) (d[i, j - 1] + 1)) (d[i - 1, j - 1] + cost)

    d[a.Length, b.Length]

/// The closest candidates to `name`, best first.
let suggestions (name: string) (candidates: string seq) =
    let limit = max 1 (name.Length / 3)

    // For `Module.member`, compare only the member names within the same module.
    let distance (c: string) =
        let dn = name.LastIndexOf '.'
        let dc = c.LastIndexOf '.'

        if dn > 0 && dc > 0 && name.Substring(0, dn) = c.Substring(0, dc) then
            let a = name.Substring(dn + 1)
            let b = c.Substring(dc + 1)
            let d = editDistance a b
            if d <= max 1 (a.Length / 3) then d else limit + 1
        else
            editDistance name c

    candidates
    |> Seq.distinct
    |> Seq.map (fun c -> c, distance c)
    |> Seq.filter (fun (c, d) -> d <= limit || (c.EndsWith("." + name)))
    |> Seq.sortBy snd
    |> Seq.truncate 4
    |> Seq.map fst
    |> List.ofSeq

let ordinal n =
    match n with
    | 1 -> "1st"
    | 2 -> "2nd"
    | 3 -> "3rd"
    | n -> sprintf "%dth" n
