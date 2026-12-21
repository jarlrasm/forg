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

let private report file source ds =
    eprintf "%s" (Driver.renderDiagnostics (useColor ()) file source ds)
    let n = List.length ds
    eprintfn "%s" (if n = 1 then "Found 1 error." else sprintf "Found %d errors." n)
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
            match Driver.check file source with
            | Ok _ ->
                printfn "No errors in %s." file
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
            | Ok dll ->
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
            | Ok dll -> Driver.runDll dll dumpGraph args
            | Error ds -> report file source ds
    | _ ->
        printf "%s" usage
        if argv.Length = 0 || argv[0] = "--help" || argv[0] = "-h" then 0 else 1
