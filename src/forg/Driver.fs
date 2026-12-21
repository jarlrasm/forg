/// The compiler pipeline: parse, check, lower, emit.
module Forg.Driver

open System
open System.IO
open System.Diagnostics
open Forg.Diagnostics

type Failure = { Diagnostics: Diagnostic list; Source: string }

/// Parse and type check. Returns the checked module, or diagnostics.
let check (file: string) (source: string) =
    match Parser.parseModule file source with
    | Result.Error d -> Result.Error [ d ]
    | Result.Ok m -> Check.check m

/// Compile a source file to a .NET assembly in `outDir`. Returns the path of the dll.
let build (file: string) (source: string) (outDir: string) : Result<string, Diagnostic list> =
    match check file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok checkedModule ->
        if not (checkedModule.Globals.ContainsKey "main") then
            Result.Error
                [ error "NO MAIN" { File = file; Start = { Line = 1; Col = 1 }; End = { Line = 1; Col = 2 } }
                      "This module has no `main` definition, so there is nothing to run."
                      []
                      (Some "Add a definition like `main world = Console.print \"Hello\" world`.") ]
        else
            let program = Core.lower checkedModule
            Result.Ok(Backend.Cil.compile program outDir)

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
