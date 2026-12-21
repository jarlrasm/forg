/// The compiler pipeline: parse, check, lower, evaluate at compile time, emit.
module Forg.Driver

open System.Diagnostics
open Forg.Diagnostics

type Compiled =
    { Program: Core.Program
      Warnings: Diagnostic list }

/// Parse, type check, lower, evaluate at compile time and run the tests.
/// On failure the diagnostics include errors and any warnings.
let compile (file: string) (source: string) : Result<Compiled, Diagnostic list> =
    match Parser.parseModule file source with
    | Result.Error d -> Result.Error [ d ]
    | Result.Ok m ->
        match Check.check m with
        | Result.Error ds -> Result.Error ds
        | Result.Ok checkedModule ->
            let program, warnings, errors = PartialEval.optimize (Core.lower checkedModule)

            if errors.IsEmpty then
                Result.Ok { Program = program; Warnings = warnings }
            else
                Result.Error(errors @ warnings)

/// Compile a source file to a .NET assembly in `outDir`. Returns the path of the dll and any warnings.
let build (file: string) (source: string) (outDir: string) : Result<string * Diagnostic list, Diagnostic list> =
    match compile file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok compiled ->
        if not (compiled.Program.Globals |> List.exists (fun (n, _) -> n = "main")) then
            Result.Error(
                error "NO MAIN" { File = file; Start = { Line = 1; Col = 1 }; End = { Line = 1; Col = 2 } }
                    "This module has no `main` definition, so there is nothing to run."
                    []
                    (Some "Add a definition like `main world = Console.print \"Hello\" world`.")
                :: compiled.Warnings
            )
        else
            Result.Ok(Backend.Cil.compile compiled.Program outDir, compiled.Warnings)

/// Render diagnostics for a source file.
let renderDiagnostics (useColor: bool) (file: string) (source: string) (ds: Diagnostic list) =
    let lines = source.Replace("\r\n", "\n").Split('\n')
    render useColor (fun f -> if f = file then lines else [||]) ds

/// Run a compiled program with `dotnet`, passing stdio through. Returns its exit code.
let runDll (dll: string) (dumpGraph: bool) (args: string list) =
    let psi = ProcessStartInfo("dotnet")
    psi.ArgumentList.Add dll

    for a in args do
        psi.ArgumentList.Add a

    psi.UseShellExecute <- false
    if dumpGraph then psi.Environment["FORG_DUMP_GRAPH"] <- "1"
    use p = Process.Start psi
    p.WaitForExit()
    p.ExitCode
