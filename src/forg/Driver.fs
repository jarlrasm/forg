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

let mutable partialEvaluation = true

let platform (target: Prelude.Target) (host: string option) : Modules.Platform = { Target = target.Name; Host = host }

let load (target: Prelude.Target) (host: string option) (file: string) (source: string) =
    Modules.load Prelude.modules libraryDirs (platform target host) file source Parser.parseModule

let compileOn (target: Prelude.Target) (host: string option) (file: string) (source: string) : Result<Compiled, Diagnostic list> =
    match load target host file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok loaded ->
        let m = loaded.Program

        match Check.check target m with
        | Result.Error ds -> Result.Error ds
        | Result.Ok checkedModule ->
            let program, warnings, errors =
                if partialEvaluation then PartialEval.optimize (Core.lower checkedModule) else Core.lower checkedModule, [], []

            if errors.IsEmpty then
                Result.Ok
                    { Program = Strictness.annotate program
                      Module = checkedModule.Module
                      Warnings = warnings }
            else
                Result.Error(errors @ warnings)

let compileFor (target: Prelude.Target) (file: string) (source: string) = compileOn target None file source

let compile (file: string) (source: string) = compileFor Prelude.DotNet file source

let build (file: string) (source: string) (outDir: string) : Result<string * Diagnostic list, Diagnostic list> =
    match compile file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok compiled ->
        if compiled.Program.Wit.Exports.IsEmpty && not (compiled.Program.Globals |> List.exists (fun (n, _) -> n = "main")) then
            Result.Error(
                error "NO MAIN" { File = file; Start = { Line = 1; Col = 1 }; End = { Line = 1; Col = 2 } }
                    "This module has no `main` definition, so there is nothing to run."
                    []
                    (Some "Add a definition like `main world = Console.print \"Hello\" world`.")
                :: compiled.Warnings
            )
        else
            Result.Ok(Backend.Cil.compile compiled.Program outDir, compiled.Warnings)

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
        | Ast.EForce(b, _)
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

let private buildWasmWith (target: Prelude.Target) (host: string option) (file: string) (source: string) (outDir: string) : Result<string * Diagnostic list, Diagnostic list> =
    match compileOn target host file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok compiled ->
        try
            let output =
                if target = Prelude.Browser then Backend.Wasm.Codegen.compileBrowser compiled.Program outDir
                else Backend.Wasm.Codegen.compileFor host compiled.Program outDir

            Result.Ok(output, compiled.Warnings)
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
                    (Some(
                        if message.Contains "--host node" then "Add `--host node` to the command, so the program runs on Node."
                        else "Build it for .NET instead (without `--target wasm`)."
                    ))
                :: compiled.Warnings
            )

let buildWasmOn (host: string option) (file: string) (source: string) (outDir: string) =
    buildWasmWith Prelude.Wasi host file source outDir

let buildWasm (file: string) (source: string) (outDir: string) = buildWasmOn None file source outDir

let buildComponent (file: string) (source: string) (outDir: string) (providers: string list) : Result<string * Diagnostic list, Diagnostic list> =
    let whole = { File = file; Start = { Line = 1; Col = 1 }; End = { Line = 1; Col = 2 } }

    match compileOn Prelude.Wasi None file source with
    | Result.Error ds -> Result.Error ds
    | Result.Ok compiled ->
        try
            match Backend.Wasm.Codegen.compileComponent compiled.Program outDir providers with
            | Result.Ok wasm -> Result.Ok(wasm, compiled.Warnings)
            | Result.Error message ->
                Result.Error(
                    error "CANNOT COMPOSE" whole "I cannot put the components together:" [ Text message ]
                        (Some "Build the component that exports the interface first, and pass its .wasm file with `--with`.")
                    :: compiled.Warnings
                )
        with Backend.Wasm.Codegen.NotOnWasm(message, _) ->
            Result.Error(
                error "NOT AVAILABLE IN A COMPONENT" whole "This program uses something a wasm component does not support yet:" [ Text message ] None
                :: compiled.Warnings
            )

let buildBrowser (file: string) (source: string) (outDir: string) = buildWasmWith Prelude.Browser None file source outDir

let serve (dir: string) (port: int) =
    let types =
        dict [ ".html", "text/html; charset=utf-8"; ".mjs", "text/javascript"; ".js", "text/javascript"; ".wasm", "application/wasm"; ".css", "text/css" ]

    let rec start p tries =
        let listener = new System.Net.HttpListener()
        listener.Prefixes.Add(sprintf "http://localhost:%d/" p)

        try
            listener.Start()
            Some(listener, p)
        with :? System.Net.HttpListenerException when tries > 0 ->
            listener.Close()
            start (p + 1) (tries - 1)

    match start port 20 with
    | None ->
        eprintfn "forg: I could not find a free port from %d." port
        1
    | Some(listener, p) ->
        let root = System.IO.Path.GetFullPath dir
        printfn "Serving %s at http://localhost:%d/ (stop with Ctrl+C)" root p

        while true do
            let ctx = listener.GetContext()
            let path = System.Uri.UnescapeDataString(ctx.Request.Url.AbsolutePath).TrimStart('/')
            let path = if path = "" then "index.html" else path
            let full = System.IO.Path.GetFullPath(System.IO.Path.Combine(root, path))

            try
                if full.StartsWith(root + string System.IO.Path.DirectorySeparatorChar) && System.IO.File.Exists full then
                    let bytes = System.IO.File.ReadAllBytes full

                    ctx.Response.ContentType <-
                        match types.TryGetValue(System.IO.Path.GetExtension full) with
                        | true, t -> t
                        | _ -> "application/octet-stream"

                    ctx.Response.Headers["Cache-Control"] <- "no-store"
                    ctx.Response.ContentLength64 <- int64 bytes.Length
                    ctx.Response.OutputStream.Write(bytes)
                else
                    ctx.Response.StatusCode <- 404

                ctx.Response.Close()
            with _ ->
                ()

        0

let wasmCommand (host: string) (wasm: string) : string * string list =
    match host with
    | "node" -> "node", [ "--no-warnings"; System.IO.Path.ChangeExtension(wasm, ".mjs") ]
    | _ -> "wasmtime", [ "run"; "-W"; "gc=y,function-references=y,tail-call=y,exceptions=y"; "--dir"; "."; wasm ]

let runWasm (host: string) (wasm: string) =
    let exe, args = wasmCommand host wasm
    let psi = ProcessStartInfo(exe)

    for a in args do
        psi.ArgumentList.Add a

    psi.UseShellExecute <- false
    use p = Process.Start psi
    p.WaitForExit()
    p.ExitCode

let parseFiles (file: string) (source: string) : Result<(string * Ast.Module) list, Diagnostic list> =
    let parsed = System.Collections.Generic.Dictionary<string, Ast.Module>()

    let resolve (from: string) (imp: Ast.ModuleImport) =
        match Modules.locate System.IO.File.Exists libraryDirs from imp with
        | Some(Modules.SingleFile f) -> [ f ]
        | Some(Modules.Folder d) -> System.IO.Path.Combine(d, "module.forg") :: (Modules.targetFiles d |> List.map (fun f -> System.IO.Path.Combine(d, f)))
        | None -> []

    let rec visit (path: string) (text: string) : Diagnostic list =
        match Parser.parseModule path text with
        | Result.Error d -> [ d ]
        | Result.Ok m ->
            parsed[path] <- m

            m.Decls
            |> List.collect (function
                | Ast.DModuleImport imp ->
                    resolve path imp
                    |> List.collect (fun p -> if parsed.ContainsKey p then [] else visit p (System.IO.File.ReadAllText p))
                | _ -> [])

    match visit file source with
    | [] -> Result.Ok(parsed |> Seq.map (fun kv -> kv.Key, kv.Value) |> Seq.sortBy fst |> List.ofSeq)
    | ds -> Result.Error ds

let renderDiagnostics (useColor: bool) (file: string) (source: string) (ds: Diagnostic list) =
    let split (s: string) = s.Replace("\r\n", "\n").Split('\n')
    let lines = split source

    render useColor (fun f ->
        if f = file then lines
        elif System.IO.File.Exists f then split (System.IO.File.ReadAllText f)
        else [||]) ds

let runDll (dll: string) (dumpGraph: string option) (args: string list) =
    let psi = ProcessStartInfo("dotnet")
    psi.ArgumentList.Add dll

    for a in args do
        psi.ArgumentList.Add a

    psi.UseShellExecute <- false
    match dumpGraph with
    | Some setting -> psi.Environment["FORG_DUMP_GRAPH"] <- setting
    | None -> ()
    use p = Process.Start psi
    p.WaitForExit()
    p.ExitCode
