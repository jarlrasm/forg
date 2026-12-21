/// The compiler pipeline: parse, check, lower, evaluate at compile time, emit.
module Forg.Driver

open System.Diagnostics
open Forg.Diagnostics

type Compiled =
    { Program: Core.Program
      Module: Ast.Module
      Warnings: Diagnostic list }

let mutable libraryDirs: string list =
    match System.Environment.GetEnvironmentVariable "FORG_PATH" with
    | null
    | "" -> []
    | path -> path.Split(System.IO.Path.PathSeparator, System.StringSplitOptions.RemoveEmptyEntries) |> List.ofArray

/// Parse, type check for `target`, lower, evaluate at compile time and run the tests.
/// On failure the diagnostics include errors and any warnings.
let compileFor (target: Prelude.Target) (file: string) (source: string) : Result<Compiled, Diagnostic list> =
    match Modules.load Prelude.modules libraryDirs file source Parser.parseModule with
    | Result.Error ds -> Result.Error ds
    | Result.Ok loaded ->
        let m = loaded.Program

        match Check.check target m with
        | Result.Error ds -> Result.Error ds
        | Result.Ok checkedModule ->
            let program, warnings, errors = PartialEval.optimize (Core.lower checkedModule)

            if errors.IsEmpty then
                Result.Ok
                    { Program = Strictness.annotate program
                      Module = checkedModule.Module
                      Warnings = warnings }
            else
                Result.Error(errors @ warnings)

/// Compile for .NET.
let compile (file: string) (source: string) = compileFor Prelude.DotNet file source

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

/// The first place a name is used in a module, for messages.
let private findUse (m: Ast.Module) (name: string) : Span option =
    let rec expr (e: Ast.Expr) : Span option =
        let first xs = xs |> List.tryPick id

        match e with
        | Ast.EVar n when n.Text = name -> Some n.Span
        | Ast.EVar _
        | Ast.ECon _
        | Ast.EInt _
        | Ast.EFloat _ -> None
        | Ast.EString(parts, _) ->
            parts
            |> List.tryPick (function
                | Ast.Interp x -> expr x
                | Ast.Lit _ -> None)
        | Ast.EApp(a, b, _)
        | Ast.EBinOp(_, a, b, _)
        | Ast.ETry(a, b, _) -> first [ expr a; expr b ]
        | Ast.ELam(_, b, _)
        | Ast.EBarrier(b, _)
        | Ast.ENeg(b, _)
        | Ast.EField(b, _, _)
        | Ast.EAnnot(b, _, _)
        | Ast.EQuestion(b, _)
        | Ast.EImplicitArg(b, _) -> expr b
        | Ast.EIf(a, b, c, _) -> first [ expr a; expr b; expr c ]
        | Ast.EMatch(s, arms, _) -> first (expr s :: (arms |> List.map (fun a -> expr a.Body)))
        | Ast.ELet(d, b, _) -> first [ value d; expr b ]
        | Ast.ERecord(fs, _) -> fs |> List.tryPick (snd >> expr)
        | Ast.EUpdate(r, fs, _) -> first (expr r :: (fs |> List.map (snd >> expr)))
        | Ast.EList(xs, _) -> xs |> List.tryPick expr
        | Ast.EModule(ds, _) -> decls ds

    and value (d: Ast.ValueDecl) = expr d.Body |> Option.orElse (decls d.Where)

    and decls (ds: Ast.Decl list) =
        ds
        |> List.tryPick (function
            | Ast.DValue v -> value v
            | _ -> None)

    decls m.Decls

/// Compile a source file to WebAssembly in `outDir`. Returns the path of the .wasm file and any warnings.
let buildWasm (file: string) (source: string) (outDir: string) : Result<string * Diagnostic list, Diagnostic list> =
    match compileFor Prelude.Wasi file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok compiled ->
        try
            Result.Ok(Backend.Wasm.Codegen.compile compiled.Program outDir, compiled.Warnings)
        with Backend.Wasm.Codegen.NotOnWasm(message, name) ->
            let span =
                match name with
                | Some "import" ->
                    compiled.Module.Decls
                    |> List.tryPick (function
                        | Ast.DImport i -> Some i.Span
                        | _ -> None)
                | Some n -> findUse compiled.Module n
                | None -> None
                |> Option.defaultValue { File = file; Start = { Line = 1; Col = 1 }; End = { Line = 1; Col = 2 } }

            Result.Error(
                error "NOT AVAILABLE ON WASM" span
                    "This program uses something the WebAssembly target does not support:"
                    [ Text message ]
                    (Some "Build it for .NET instead (without `--target wasm`).")
                :: compiled.Warnings
            )

/// The command that runs a compiled .wasm file on a host ("wasmtime" or "node").
let wasmCommand (host: string) (wasm: string) : string * string list =
    match host with
    | "node" -> "node", [ "--no-warnings"; System.IO.Path.ChangeExtension(wasm, ".mjs") ]
    | _ -> "wasmtime", [ "run"; "-W"; "gc=y,function-references=y,tail-call=y"; "--dir"; "."; wasm ]

/// Run a compiled .wasm file, passing stdio through. Returns its exit code.
let runWasm (host: string) (wasm: string) =
    let exe, args = wasmCommand host wasm
    let psi = ProcessStartInfo(exe)

    for a in args do
        psi.ArgumentList.Add a

    psi.UseShellExecute <- false
    use p = Process.Start psi
    p.WaitForExit()
    p.ExitCode

/// Render diagnostics for a source file.
let renderDiagnostics (useColor: bool) (file: string) (source: string) (ds: Diagnostic list) =
    let split (s: string) = s.Replace("\r\n", "\n").Split('\n')
    let lines = split source

    // Diagnostics in imported modules show lines from their files.
    render useColor (fun f ->
        if f = file then lines
        elif System.IO.File.Exists f then split (System.IO.File.ReadAllText f)
        else [||]) ds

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
