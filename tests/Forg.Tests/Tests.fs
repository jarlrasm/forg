module Forg.Tests

open System
open System.IO
open System.Diagnostics
open Xunit
open Forg

/// Golden files are regenerated instead of compared when FORG_UPDATE_GOLDEN=1.
let private updateGolden = Environment.GetEnvironmentVariable "FORG_UPDATE_GOLDEN" = "1"

let private repoRoot =
    let rec up (dir: DirectoryInfo) =
        if File.Exists(Path.Combine(dir.FullName, "Forg.sln")) then dir.FullName
        elif isNull dir.Parent then failwith "Cannot find the repository root (Forg.sln)"
        else up dir.Parent

    up (DirectoryInfo AppContext.BaseDirectory)

// Source paths in messages are relative to the repository root, and imports are read relative to them.
do Directory.SetCurrentDirectory repoRoot

do Driver.libraryDirs <- [ "lib" ]

let private dir name = Path.Combine(repoRoot, "tests", name)

let private sources name =
    Directory.GetFiles(dir name, "*.forg")
    |> Array.sort
    |> Array.map (fun f -> [| box (Path.GetFileNameWithoutExtension f) |])

let private normalize (s: string) = s.Replace("\r\n", "\n").TrimEnd() + "\n"

let private golden (path: string) (actual: string) =
    let actual = normalize actual

    if updateGolden || not (File.Exists path) then
        File.WriteAllText(path, actual)

    Assert.Equal(normalize (File.ReadAllText path), actual)

/// A fresh directory for one test's build output and working files.
let private workDir (name: string) =
    let d = Path.Combine(Path.GetTempPath(), "forg-tests", name + "-" + string Environment.ProcessId)
    if Directory.Exists d then Directory.Delete(d, true)
    Directory.CreateDirectory d |> ignore
    d

let private relative (path: string) = Path.GetRelativePath(repoRoot, path).Replace('\\', '/')

let private build (name: string) =
    let file = Path.Combine(dir "programs", name + ".forg")
    let source = File.ReadAllText file
    let work = workDir name

    match Driver.build (relative file) source (Path.Combine(work, "bin")) with
    | Ok(dll, _) -> dll, work
    | Error ds -> failwithf "%s did not compile:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)

/// Run a compiled program; returns (stdout, stderr, exit code, elapsed time).
let private run (dll: string) (work: string) (stdin: string option) (dumpGraph: bool) =
    let psi = ProcessStartInfo("dotnet")
    psi.ArgumentList.Add dll
    psi.WorkingDirectory <- work
    psi.UseShellExecute <- false
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.RedirectStandardInput <- true
    if dumpGraph then psi.Environment["FORG_DUMP_GRAPH"] <- "1"
    let sw = Stopwatch.StartNew()
    use p = Process.Start psi

    match stdin with
    | Some text -> p.StandardInput.Write text
    | None -> ()

    p.StandardInput.Close()
    let out = p.StandardOutput.ReadToEndAsync()
    let err = p.StandardError.ReadToEndAsync()
    p.WaitForExit()
    sw.Stop()
    out.Result, err.Result, p.ExitCode, sw.Elapsed

type Programs() =
    static member Names = sources "programs"

    /// Compile and run every program in tests/programs, comparing stdout with <name>.out.
    [<Theory>]
    [<MemberData("Names")>]
    member _.``program output matches golden file``(name: string) =
        let dll, work = build name
        let input = Path.Combine(dir "programs", name + ".in")
        let stdin = if File.Exists input then Some(File.ReadAllText input) else None
        let out, err, code, _ = run dll work stdin false
        Assert.True((code = 0), sprintf "%s exited with %d:\n%s" name code err)
        golden (Path.Combine(dir "programs", name + ".out")) out

    [<Fact>]
    member _.``independent effects run in parallel``() =
        // Three 500 ms sleeps with no dependencies between them.
        let dll, work = build "parallel"
        let _, _, _, warmup = run dll work None false
        let _, _, code, elapsed = run dll work None false
        Assert.Equal(0, code)
        Assert.True(elapsed.TotalMilliseconds < 1400.0, sprintf "took %.0f ms (warm-up run %.0f ms), so the sleeps did not overlap" elapsed.TotalMilliseconds warmup.TotalMilliseconds)

    [<Fact>]
    member _.``continuations do not wait for each other``() =
        let dll, work = build "continuations"
        let _, graph, code, _ = run dll work None true
        Assert.Equal(0, code)

        let reads =
            graph.Split('\n')
            |> Array.filter (fun l -> l.Contains "File.readText")
            |> Array.map (fun l -> l.Substring(l.IndexOf "<-").Trim())

        // Both reads depend on the same barrier only, not on each other.
        Assert.Equal(2, reads.Length)
        Assert.Equal(reads[0], reads[1])

/// Find a program on PATH (or where the wasmtime installer and snap put it).
let private findExe (name: string) =
    let home = Environment.GetFolderPath Environment.SpecialFolder.UserProfile

    (Environment.GetEnvironmentVariable "PATH").Split(Path.PathSeparator)
    |> Array.append [| Path.Combine(home, ".wasmtime", "bin"); "/snap/bin" |]
    |> Array.map (fun d -> Path.Combine(d, name))
    |> Array.tryFind File.Exists

/// Run a compiled .wasm file on a host; None if the host is not installed.
let private runWasm (host: string) (wasm: string) (stdin: string option) =
    match findExe host with
    | None -> None
    | Some exe ->
        let _, args = Driver.wasmCommand host wasm
        let psi = ProcessStartInfo(exe)

        for a in args do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- Path.GetDirectoryName wasm
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        psi.RedirectStandardInput <- true
        use p = Process.Start psi

        match stdin with
        | Some text -> p.StandardInput.Write text
        | None -> ()

        p.StandardInput.Close()
        let out = p.StandardOutput.ReadToEndAsync()
        let err = p.StandardError.ReadToEndAsync()
        p.WaitForExit()
        Some(out.Result, err.Result, p.ExitCode)

type Wasm(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Names =
        sources "programs"
        |> Array.collect (fun n -> [| [| n[0]; box "wasmtime" |]; [| n[0]; box "node" |] |])

    /// Every program gives the same output on wasm as on .NET (the same golden files), on both hosts.
    [<Theory>]
    [<MemberData("Names")>]
    member _.``program output on wasm matches golden file``(name: string, host: string) =
        let file = Path.Combine(dir "programs", name + ".forg")
        let source = File.ReadAllText file
        let work = workDir (name + "-wasm-" + host)

        match Driver.buildWasm (relative file) source (Path.Combine(work, "bin")) with
        | Error ds when ds |> List.exists (fun d -> d.Title = "NOT AVAILABLE ON WASM" || d.Title = "NOT ON THIS TARGET") ->
            output.WriteLine(sprintf "%s uses things that are not available on wasm; skipped." name)
        | Error ds -> failwithf "%s did not compile for wasm:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)
        | Ok(wasm, _) ->
            let input = Path.Combine(dir "programs", name + ".in")
            let stdin = if File.Exists input then Some(File.ReadAllText input) else None

            let goldenFile = Path.Combine(dir "programs", name + ".out")

            // The expected output comes from .NET; make it if this test runs before the .NET one.
            if not (File.Exists goldenFile) then
                let dll, dotnetWork = build name
                let out, _, _, _ = run dll dotnetWork stdin false
                golden goldenFile out

            match runWasm host wasm stdin with
            | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
            | Some(out, err, code) ->
                Assert.True((code = 0), sprintf "%s on %s exited with %d:\n%s" name host code err)
                Assert.Equal(normalize (File.ReadAllText goldenFile), normalize out)

    static member ErrorNames = sources "errors-wasm"

    [<Theory>]
    [<MemberData("ErrorNames")>]
    member _.``wasm error message matches golden file``(name: string) =
        let file = Path.Combine(dir "errors-wasm", name + ".forg")
        let source = File.ReadAllText file
        let rel = relative file

        match Driver.buildWasm rel source (Path.Combine(workDir (name + "-wasm-error"), "bin")) with
        | Ok _ -> failwithf "%s was expected to fail on wasm" name
        | Error ds -> golden (Path.Combine(dir "errors-wasm", name + ".txt")) (Driver.renderDiagnostics false rel source ds)

type Servers() =
    [<Fact>]
    member _.``requests arrive as a lazy list and are answered``() =
        let file = Path.Combine(dir "servers", "counter.forg")
        let work = workDir "counter"

        let dll =
            match Driver.build (relative file) (File.ReadAllText file) (Path.Combine(work, "bin")) with
            | Ok(dll, _) -> dll
            | Error _ -> failwith "counter.forg did not compile"

        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        use server = Process.Start psi

        try
            use client = new System.Net.Http.HttpClient()
            let url (path: string) = "http://localhost:18765" + path

            // Wait for the server to start listening.
            let rec first attempts =
                try
                    client.GetStringAsync(url "/a").Result
                with _ when attempts > 0 ->
                    Threading.Thread.Sleep 200
                    first (attempts - 1)

            Assert.Equal("GET /a visitor 1", first 50)
            let post = client.PostAsync(url "/b", new System.Net.Http.StringContent("hi")).Result
            Assert.Equal("POST /b visitor 2", post.Content.ReadAsStringAsync().Result)
            Assert.Equal("GET /c visitor 3", client.GetStringAsync(url "/c").Result)
        finally
            server.Kill()

type CompileTime() =
    let compile name =
        let file = Path.Combine(dir "programs", name + ".forg")

        match Driver.compile (relative file) (File.ReadAllText file) with
        | Ok c -> c
        | Error _ -> failwithf "%s did not compile" name

    [<Fact>]
    member _.``values that do not depend on the World are computed while compiling``() =
        let globals = (compile "compiletime").Program.Globals |> Map.ofList
        Assert.Equal(Core.CString "ho ho ho", globals["banner"])

        match globals["squares"] with
        | Core.CCon(1, "Cons", _, [ Core.CInt one; _ ]) -> Assert.Equal(System.Numerics.BigInteger.One, one)
        | other -> failwithf "squares was not computed: %A" other

        // An infinite list stays lazy.
        match globals["naturals"] with
        | Core.CCon _ -> failwith "naturals should not be expanded"
        | _ -> ()

    [<Fact>]
    member _.``tests run at compile time``() =
        Assert.Equal(6, (compile "compiletime").Program.Tests.Length)

type Errors() =
    static member Names = sources "errors"

    /// Check every file in tests/errors and compare the rendered messages with <name>.txt.
    [<Theory>]
    [<MemberData("Names")>]
    member _.``error message matches golden file``(name: string) =
        let file = Path.Combine(dir "errors", name + ".forg")
        let source = File.ReadAllText file
        let rel = relative file

        // A first line `# target: <name>` checks the file for that target instead of .NET.
        let target =
            let first = (source.Split '\n').[0].Trim()

            if first.StartsWith "# target:" then
                match Prelude.Target.Parse(first.Substring("# target:".Length).Trim()) with
                | Some t -> t
                | None -> failwithf "%s names an unknown target" name
            else
                Prelude.DotNet

        let ds =
            match Driver.compileFor target rel source with
            | Ok compiled when not compiled.Warnings.IsEmpty -> compiled.Warnings
            | Ok _ -> failwithf "%s was expected to give errors or warnings" name
            | Error ds -> ds

        golden (Path.Combine(dir "errors", name + ".txt")) (Driver.renderDiagnostics false rel source ds)

type BuiltinLists() =
    /// Every runtime builtin is in exactly one Prelude list, and in the matching runtime table.
    [<Fact>]
    member _.``core and target-only builtins agree with the runtime``() =
        let core = Prelude.core |> List.map fst |> Set.ofList
        let targetOnly = Prelude.targetOnly |> List.map (fun (n, _, _) -> n) |> Set.ofList
        // `negate` is used by the compiler for unary minus, not by programs.
        let runtimeCore = Forg.Runtime.Builtins.CoreNames |> Set.ofSeq |> Set.remove "negate"
        let runtimeTargetOnly = Forg.Runtime.Builtins.TargetOnlyNames |> Set.ofSeq

        Assert.Empty(Set.intersect core targetOnly)
        Assert.Equal<Set<string>>(core, runtimeCore)
        Assert.Equal<Set<string>>(targetOnly, runtimeTargetOnly)
