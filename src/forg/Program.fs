module Forg.Program

open System
open System.IO
open Forg

let private usage =
    """forg - the forg compiler

Usage:
  forg check <file.forg> [--target dotnet|wasm|browser] [--host wasmtime|node]
                                          type check a file for a target (default: dotnet)
  forg build <file.forg> [-o <dir>] [--target dotnet|wasm|browser] [--host wasmtime|node]
                                          compile to <dir>/<Module>.dll or .wasm (default: ./out);
                                          for the browser also <Module>.mjs and index.html
  forg build <file.forg> --target wasm --component [--with <Other.wasm>]...
                                          compile to a wasm component, with <Module>.wit for its exports;
                                          --with composes it with components that export what it imports
  forg parse <file.forg>                  print the syntax tree of a file and the files it imports
  forg resolve <file.forg> [--target dotnet|wasm|browser] [--host wasmtime|node]
                                          print the whole program after imports are resolved
  forg types <file.forg>                  print the type of every top-level definition
  forg core <file.forg> [--strict]        print the program in the core language, before optimisation
  forg run <file.forg> [--dump-graph[=<file.json>]] [--target dotnet|wasm|browser] [--host wasmtime|node] [--port <n>]
                                          compile and run; for the browser, serve the page on localhost

Options for all commands:
  -I <folder>                             also look for imported modules in <folder> (FORG_PATH works too)
  --host <host>                           the host a wasm program runs on; picks library files like wasi.node.forg

Run a built program with: dotnet <dir>/<Module>.dll
                      or: wasmtime run -W gc=y,function-references=y,tail-call=y,exceptions=y --dir . <dir>/<Module>.wasm
                      or: node <dir>/<Module>.mjs
                      or (browser): serve <dir> over http and open index.html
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

let private targetOption (rest: string list) : Result<Prelude.Target, string> =
    let rec find =
        function
        | "--target" :: v :: _ -> Some v
        | _ :: tl -> find tl
        | [] -> None

    match find rest with
    | None -> Ok Prelude.DotNet
    | Some name ->
        match Prelude.Target.Parse name with
        | Some t -> Ok t
        | None -> Error(sprintf "forg: I do not know the target %s. The targets are: dotnet, wasm (or wasi), browser and llvm." name)

let rec private hostOption (rest: string list) =
    match rest with
    | "--host" :: v :: _ -> Some v
    | _ :: tl -> hostOption tl
    | [] -> None

let private readSource (file: string) =
    if File.Exists file then
        Some(File.ReadAllText file)
    else
        eprintfn "forg: I cannot find the file %s" file
        None

let rec private libraryOptions (args: string list) =
    match args with
    | "--no-eval" :: rest ->
        Driver.partialEvaluation <- false
        libraryOptions rest
    | "-I" :: dir :: rest ->
        Driver.libraryDirs <- Driver.libraryDirs @ [ dir ]
        libraryOptions rest
    | a :: rest -> a :: libraryOptions rest
    | [] -> []

[<EntryPoint>]
let main argv =
    match libraryOptions (List.ofArray argv) with
    | "check" :: file :: rest ->
        match targetOption rest, readSource file with
        | Error message, _ ->
            eprintfn "%s" message
            1
        | _, None -> 1
        | Ok target, Some source ->
            match Driver.compileOn target (hostOption rest) file source with
            | Ok compiled ->
                printDiagnostics file source compiled.Warnings
                let tests = compiled.Program.Tests.Length
                let passed = if tests > 0 then sprintf " %s passed." (plural tests "test") else ""
                printfn "No errors in %s.%s" file passed
                0
            | Error ds -> report file source ds
    | "core" :: file :: flags ->
        match readSource file with
        | None -> 1
        | Some source ->
            match Driver.load Prelude.DotNet (hostOption flags) file source with
            | Ok loaded ->
                match Check.check Prelude.DotNet loaded.Program with
                | Ok c ->
                    let lowered = Core.lower c
                    let shown = if List.contains "--strict" flags then Strictness.annotate lowered else lowered
                    printf "%s" (CoreText.programText shown)
                    0
                | Error ds -> report file source ds
            | Error ds -> report file source ds
    | [ "types"; file ] ->
        match readSource file with
        | None -> 1
        | Some source ->
            match Driver.load Prelude.DotNet None file source with
            | Ok loaded ->
                match Check.check Prelude.DotNet loaded.Program with
                | Ok c ->
                    for KeyValue(n, s) in c.Globals do
                        printfn "%s :: %s" n (Types.show s.Type)

                    0
                | Error ds -> report file source ds
            | Error ds -> report file source ds
    | "resolve" :: file :: rest ->
        match targetOption rest, readSource file with
        | Error message, _ ->
            eprintfn "%s" message
            1
        | _, None -> 1
        | Ok target, Some source ->
            match Driver.load target (hostOption rest) file source with
            | Ok loaded ->
                printf "%s" (Sexp.moduleText file loaded.Program)
                0
            | Error ds -> report file source ds
    | [ "parse"; file ] ->
        match readSource file with
        | None -> 1
        | Some source ->
            match Driver.parseFiles file source with
            | Ok modules ->
                for path, m in modules do
                    printf "%s" (Sexp.moduleText path m)

                0
            | Error ds -> report file source ds
    | "build" :: file :: rest ->
        let rec option name =
            function
            | o :: v :: _ when o = name -> Some v
            | _ :: tl -> option name tl
            | [] -> None

        let outDir = option "-o" rest |> Option.defaultValue "out"
        match targetOption rest, readSource file with
        | Error message, _ ->
            eprintfn "%s" message
            1
        | _, None -> 1
        | Ok Prelude.Llvm, Some _ ->
            eprintfn "forg: the llvm target is only built by forgc."
            1
        | Ok target, Some source ->
            let build =
                match target with
                | Prelude.Wasi -> Driver.buildWasmOn (hostOption rest)
                | Prelude.Browser -> Driver.buildBrowser
                | Prelude.DotNet
                | Prelude.Llvm -> Driver.build

            let rec providers =
                function
                | "--with" :: v :: tl -> v :: providers tl
                | _ :: tl -> providers tl
                | [] -> []

            let build =
                if target = Prelude.Wasi && List.contains "--component" rest then
                    fun f s o -> Driver.buildComponent f s o (providers rest)
                else
                    build

            match build file source outDir with
            | Ok(output, warnings) ->
                printDiagnostics file source warnings
                printfn "Built %s" output
                0
            | Error ds -> report file source ds
    | "run" :: file :: rest ->
        let rec option name =
            function
            | o :: v :: _ when o = name -> Some v
            | _ :: tl -> option name tl
            | [] -> None

        let rec others =
            function
            | ("--target" | "--host" | "--port") :: _ :: tl -> others tl
            | "--dump-graph" :: tl -> others tl
            | a :: tl when a.StartsWith "--dump-graph=" -> others tl
            | a :: tl -> a :: others tl
            | [] -> []

        match targetOption rest, readSource file with
        | Error message, _ ->
            eprintfn "%s" message
            1
        | _, None -> 1
        | Ok Prelude.Browser, Some source ->
            let outDir = Path.Combine(Path.GetTempPath(), "forg-run", Path.GetFileNameWithoutExtension(file) + "-browser-" + string (abs (hash (Path.GetFullPath file))))

            match Driver.buildBrowser file source outDir with
            | Ok(_, warnings) ->
                printDiagnostics file source warnings

                let port =
                    option "--port" rest
                    |> Option.bind (fun p ->
                        match Int32.TryParse p with
                        | true, n -> Some n
                        | _ -> None)

                Driver.serve outDir (defaultArg port 8000)
            | Error ds -> report file source ds
        | Ok target, Some source ->
            let dumpGraph =
                if List.contains "--dump-graph" rest then Some "1"
                else rest |> List.tryFind (fun a -> a.StartsWith "--dump-graph=") |> Option.map (fun a -> Path.GetFullPath(a.Substring "--dump-graph=".Length))
            let wasm = target = Prelude.Wasi
            let outDir = Path.Combine(Path.GetTempPath(), "forg-run", Path.GetFileNameWithoutExtension(file) + "-" + string (abs (hash (Path.GetFullPath file))))

            if wasm then
                let host = option "--host" rest |> Option.defaultValue "wasmtime"

                match Driver.buildWasmOn (Some host) file source outDir with
                | Ok(output, warnings) ->
                    printDiagnostics file source warnings
                    Driver.runWasm host output
                | Error ds -> report file source ds
            else
                match Driver.build file source outDir with
                | Ok(dll, warnings) ->
                    printDiagnostics file source warnings
                    Driver.runDll dll dumpGraph (others rest)
                | Error ds -> report file source ds
    | _ ->
        printf "%s" usage
        if argv.Length = 0 || argv[0] = "--help" || argv[0] = "-h" then 0 else 1
