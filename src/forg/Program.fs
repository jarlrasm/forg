module Forg.Program

open System
open System.IO
open Forg

let private usage =
    """forg - the forg compiler

Usage:
  forg check <file.forg>                  type check a file
  forg build <file.forg> [-o <dir>]       compile to <dir>/<Module>.dll (default: ./out)
  forg run <file.forg> [--dump-graph]     compile and run

Run a built program with: dotnet <dir>/<Module>.dll
"""

let private useColor () =
    not Console.IsErrorRedirected && isNull (Environment.GetEnvironmentVariable "NO_COLOR")

let private plural n word =
    if n = 1 then sprintf "1 %s" word else sprintf "%d %ss" n word

let private printDiagnostics file source (ds: Diagnostics.Diagnostic list) =
    if not ds.IsEmpty then
        eprintf "%s" (Driver.renderDiagnostics (useColor ()) file source ds)

let private report file source (ds: Diagnostics.Diagnostic list) =
    printDiagnostics file source ds
    let errors = ds |> List.filter (fun d -> d.Severity = Diagnostics.Error) |> List.length
    let warnings = ds.Length - errors
    let ws = if warnings > 0 then sprintf " and %s" (plural warnings "warning") else ""
    eprintfn "Found %s%s." (plural errors "error") ws
    1

let private readSource (file: string) =
    if File.Exists file then
        Some(File.ReadAllText file)
    else
        eprintfn "forg: I cannot find the file %s" file
        None

[<EntryPoint>]
let main argv =
    match List.ofArray argv with
    | [ "check"; file ] ->
        match readSource file with
        | None -> 1
        | Some source ->
            match Driver.compile file source with
            | Ok compiled ->
                printDiagnostics file source compiled.Warnings
                let tests = compiled.Program.Tests.Length
                let passed = if tests > 0 then sprintf " %s passed." (plural tests "test") else ""
                printfn "No errors in %s.%s" file passed
                0
            | Error ds -> report file source ds
    | "build" :: file :: rest ->
        let outDir =
            match rest with
            | [ "-o"; dir ] -> dir
            | _ -> "out"

        match readSource file with
        | None -> 1
        | Some source ->
            match Driver.build file source outDir with
            | Ok(dll, warnings) ->
                printDiagnostics file source warnings
                printfn "Built %s" dll
                0
            | Error ds -> report file source ds
    | "run" :: file :: rest ->
        match readSource file with
        | None -> 1
        | Some source ->
            let dumpGraph = List.contains "--dump-graph" rest
            let args = rest |> List.filter (fun a -> a <> "--dump-graph")
            let outDir = Path.Combine(Path.GetTempPath(), "forg-run", Path.GetFileNameWithoutExtension(file) + "-" + string (abs (hash (Path.GetFullPath file))))

            match Driver.build file source outDir with
            | Ok(dll, warnings) ->
                printDiagnostics file source warnings
                Driver.runDll dll dumpGraph args
            | Error ds -> report file source ds
    | _ ->
        printf "%s" usage
        if argv.Length = 0 || argv[0] = "--help" || argv[0] = "-h" then 0 else 1
