module Forg.Tests

open System
open System.IO
open System.Text.RegularExpressions
open System.Diagnostics
open System.Runtime
open Xunit
open Forg

let private updateGolden = Environment.GetEnvironmentVariable "FORG_UPDATE_GOLDEN" = "1"

let private repoRoot =
    let rec up (dir: DirectoryInfo) =
        if File.Exists(Path.Combine(dir.FullName, "docs", "SPEC.md")) then dir.FullName
        elif isNull dir.Parent then failwith "Cannot find the repository root (docs/SPEC.md)"
        else up dir.Parent

    up (DirectoryInfo AppContext.BaseDirectory)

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

let private workRoot = Path.Combine(Path.GetTempPath(), "forg-tests")

let private isRunning (processId: int) =
    try
        use p = Process.GetProcessById processId
        not p.HasExited
    with
    | :? ArgumentException
    | :? InvalidOperationException -> false

let private ownerOf (folder: string) =
    let name = Path.GetFileName folder

    match Int32.TryParse(name.Substring(name.LastIndexOf '-' + 1)) with
    | true, processId -> Some processId
    | _ -> None

let private removeWorkOfFinishedRuns () =
    if Directory.Exists workRoot then
        for folder in Directory.GetDirectories workRoot do
            match ownerOf folder with
            | Some owner when not (isRunning owner) ->
                try
                    Directory.Delete(folder, true)
                with
                | :? IOException
                | :? UnauthorizedAccessException -> ()
            | _ -> ()

do removeWorkOfFinishedRuns ()

let private loadedAlone (path: string) =
    Runtime.Loader.AssemblyLoadContext(Path.GetFileName(Path.GetDirectoryName path), false).LoadFromAssemblyPath(Path.GetFullPath path)

let private workDir (name: string) =
    let d = Path.Combine(workRoot, name + "-" + string Environment.ProcessId)
    if Directory.Exists d then Directory.Delete(d, true)
    Directory.CreateDirectory d |> ignore
    d

let rec private copyFolder (source: string) (target: string) =
    Directory.CreateDirectory target |> ignore

    for file in Directory.GetFiles source do
        File.Copy(file, Path.Combine(target, Path.GetFileName file))

    for folder in Directory.GetDirectories source do
        copyFolder folder (Path.Combine(target, Path.GetFileName folder))

let private relative (path: string) = Path.GetRelativePath(repoRoot, path).Replace('\\', '/')

let private build (name: string) =
    let file = Path.Combine(dir "programs", name + ".forg")
    let source = File.ReadAllText file
    let work = workDir name

    match Driver.build (relative file) source (Path.Combine(work, "bin")) with
    | Ok(dll, _) -> dll, work
    | Error ds -> failwithf "%s did not compile:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)

/// Limits for every process the tests start. Many tests run at once, and several test runs may run side by side,
/// so a program that loops while allocating must fail its own test rather than fill the machine's memory.
module private Limits =
    /// The most heap one process may use: the .NET GC heap, the wasmtime GC heap, or the V8 heap on Node.
    let heapMegabytes = 4096L
    /// How long one process may run before it is killed.
    let timeout = TimeSpan.FromMinutes 10.0

/// Apply the limits to a process that is about to start.
let private testCache = lazy (workDir "forg-cache")

let private limit (psi: ProcessStartInfo) =
    psi.Environment["DOTNET_GCHeapHardLimit"] <- sprintf "0x%X" (Limits.heapMegabytes * 1024L * 1024L)

    if not (psi.Environment.ContainsKey "DOTNET_GCHeapCount") then
        psi.Environment["DOTNET_GCHeapCount"] <- "4"

    if not (psi.Environment.ContainsKey "DOTNET_TieredCompilation") then
        psi.Environment["DOTNET_TieredCompilation"] <- "1"

    if not (psi.Environment.ContainsKey "FORG_CACHE") then
        psi.Environment["FORG_CACHE"] <- testCache.Force()

    match Path.GetFileNameWithoutExtension psi.FileName with
    | "wasmtime" when psi.ArgumentList.Count > 0 && psi.ArgumentList[0] = "run" ->
        psi.ArgumentList.Insert(1, "-W")
        psi.ArgumentList.Insert(2, sprintf "max-memory-size=%d" (Limits.heapMegabytes * 1024L * 1024L))
    | "node" -> psi.ArgumentList.Insert(0, sprintf "--max-old-space-size=%d" Limits.heapMegabytes)
    | _ -> ()

    psi

/// Start a process with the limits, give it stdin, and wait for it; returns (stdout, stderr, exit code, elapsed time).
/// A process that runs past the timeout is killed with its children, and the test fails.
let private execute (psi: ProcessStartInfo) (stdin: string option) =
    let psi = limit psi
    psi.UseShellExecute <- false
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    psi.RedirectStandardInput <- true
    let sw = Stopwatch.StartNew()
    use p = Process.Start psi
    let out = p.StandardOutput.ReadToEndAsync()
    let err = p.StandardError.ReadToEndAsync()

    try
        match stdin with
        | Some text -> p.StandardInput.Write text
        | None -> ()

        p.StandardInput.Close()
    with :? IOException ->
        ()

    if not (p.WaitForExit Limits.timeout) then
        p.Kill true
        p.WaitForExit()
        failwithf "%s %s ran for more than %O and was killed." psi.FileName (String.Join(" ", psi.ArgumentList)) Limits.timeout

    p.WaitForExit()
    sw.Stop()
    out.Result, err.Result, p.ExitCode, sw.Elapsed

let private run (dll: string) (work: string) (stdin: string option) (dumpGraph: bool) =
    let psi = ProcessStartInfo("dotnet")
    psi.ArgumentList.Add dll
    psi.WorkingDirectory <- work
    if dumpGraph then psi.Environment["FORG_DUMP_GRAPH"] <- "1"
    execute psi stdin

let private checkGraphJson (output: string) (file: string) =
    Assert.Equal("done\n", output.Replace("\r\n", "\n"))
    let graph = Text.Json.JsonDocument.Parse(File.ReadAllText file).RootElement
    let calls = graph.GetProperty("calls").EnumerateArray() |> List.ofSeq
    Assert.Equal("main", calls.Head.GetProperty("label").GetString())
    let nodes = calls.Head.GetProperty("nodes").EnumerateArray() |> List.ofSeq
    let labelled (l: string) = nodes |> List.filter (fun n -> n.GetProperty("label").GetString() = l)
    let sleeps = labelled "Time.sleep"
    Assert.Equal(3, sleeps.Length)
    let starts = sleeps |> List.map (fun n -> n.GetProperty("start").GetDouble())
    let ends = sleeps |> List.map (fun n -> n.GetProperty("end").GetDouble())
    Assert.True(List.max starts < List.min ends, sprintf "the sleeps did not overlap: starts %A, ends %A" starts ends)
    Assert.All(sleeps, fun n -> Assert.True(n.GetProperty("end").GetDouble() - n.GetProperty("start").GetDouble() >= 400.0))
    let print = (labelled "Console.print").Head
    Assert.True(print.GetProperty("start").GetDouble() >= List.max ends)
    Assert.All(nodes, fun n -> Assert.True(n.GetProperty("start").GetDouble() <= n.GetProperty("end").GetDouble()))
    let ids = nodes |> List.map (fun n -> n.GetProperty("id").GetInt32()) |> Set.ofList
    Assert.All(nodes, fun n -> Assert.All(n.GetProperty("deps").EnumerateArray(), fun d -> Assert.Contains(d.GetInt32(), ids)))

type Programs() =
    static member Names = sources "programs"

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

        Assert.Equal(2, reads.Length)
        Assert.Equal(reads[0], reads[1])

    [<Fact>]
    member _.``the effect graph as JSON has the times of the nodes``() =
        // arrange
        let dll, work = build "parallel"
        let file = Path.Combine(work, "graph.json")
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        psi.WorkingDirectory <- work
        psi.Environment["FORG_DUMP_GRAPH"] <- file

        // act
        let output, _, code, _ = execute psi None

        // assert
        Assert.Equal(0, code)
        checkGraphJson output file

    [<Fact>]
    member _.``each callback from the host gets its own call in the effect graph``() =
        // arrange
        let dll, work = build "callbacks"

        // act
        let _, graph, code, _ = run dll work None true

        // assert
        Assert.Equal(0, code)
        let calls = graph.Split('\n') |> Array.filter (fun l -> l.StartsWith "-- call #") |> Array.map (fun l -> l.Trim())
        Assert.Equal(3, calls.Length)
        Assert.EndsWith(" main --", calls[0])
        Assert.All(calls[1..], fun c -> Assert.EndsWith(" Func`1 --", c))

    [<Fact>]
    member _.``a World kept from a call that has ended cannot be used``() =
        // arrange
        let work = workDir "kept-world"
        let file = Path.Combine(work, "KeptWorld.forg")

        let source =
            String.concat
                "\n"
                [ "KeptWorld = module where ["
                  "  import dotnet \"System.Threading.Tasks\" where [ Task.Run :: (World -> World) -> World ];"
                  "  main world::World ="
                  "    Ref.new (w::World -> w) (kept ->"
                  "      Task.Run (inner -> Ref.write kept (w::World -> Console.print \"from a finished call\" inner) inner)"
                  "        wait Ref.read kept (effect -> effect)) world"
                  "]" ]

        File.WriteAllText(file, source)

        let dll =
            match Driver.build file source (Path.Combine(work, "bin")) with
            | Ok(dll, _) -> dll
            | Error ds -> failwithf "KeptWorld did not compile:\n%s" (Driver.renderDiagnostics false file source ds)

        // act
        let out, err, code, _ = run dll work None false

        // assert
        Assert.Equal(1, code)
        Assert.Equal("", out)
        Assert.Contains("This World belongs to a call that has ended.", err)

let private findExe (name: string) =
    let home = Environment.GetFolderPath Environment.SpecialFolder.UserProfile

    (Environment.GetEnvironmentVariable "PATH").Split(Path.PathSeparator)
    |> Array.append [| Path.Combine(home, ".wasmtime", "bin"); "/snap/bin" |]
    |> Array.map (fun d -> Path.Combine(d, name))
    |> Array.tryFind File.Exists

let private runWasm (host: string) (wasm: string) (stdin: string option) =
    match findExe host with
    | None -> None
    | Some exe ->
        let _, args = Driver.wasmCommand host wasm
        let psi = ProcessStartInfo(exe)

        for a in args do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- Path.GetDirectoryName wasm
        let out, err, code, _ = execute psi stdin
        Some(out, err, code)

/// Every program gives the same output on wasm as on .NET (the same golden files).
let private wasmMatchesGolden (output: Xunit.Abstractions.ITestOutputHelper) (host: string) (name: string) =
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

        let wasiGolden = Path.Combine(dir "programs", name + ".wasi.out")
        let goldenFile = if File.Exists wasiGolden then wasiGolden else Path.Combine(dir "programs", name + ".out")

        if not (File.Exists goldenFile) then
            let dll, dotnetWork = build name
            let out, _, _, _ = run dll dotnetWork stdin false
            golden goldenFile out

        match runWasm host wasm stdin with
        | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
        | Some(out, err, code) ->
            Assert.True((code = 0), sprintf "%s on %s exited with %d:\n%s" name host code err)
            Assert.Equal(normalize (File.ReadAllText goldenFile), normalize out)

// One class per host, so xUnit runs the two hosts in parallel.
type WasmOnWasmtime(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Names = sources "programs"

    [<Theory>]
    [<MemberData("Names")>]
    member _.``program output on wasmtime matches golden file``(name: string) = wasmMatchesGolden output "wasmtime" name

type WasmOverlap(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Theory>]
    [<InlineData("node")>]
    [<InlineData("wasmtime")>]
    member _.``independent sleeps overlap on wasm``(host: string) =
        let compile name source =
            match Driver.buildWasm (name + ".forg") source (Path.Combine(workDir (name + "-" + host), "bin")) with
            | Ok(wasm, _) -> wasm
            | Error ds -> failwithf "%s did not compile:\n%s" name (Driver.renderDiagnostics false (name + ".forg") source ds)

        let program body =
            sprintf "Sleeps = module where [\n  main world::World =\n    %s\n      |> Console.print \"done\"\n]\n" body

        let timed wasm =
            let sw = Stopwatch.StartNew()
            let result = runWasm host wasm None
            sw.Stop()
            result |> Option.map (fun (out, err, code) -> out, err, code, sw.Elapsed.TotalMilliseconds)

        let sleeps = compile "sleeps" (program "((Time.sleep 200 world also Time.sleep 200 world) wait)")
        let baseline = compile "baseline" (program "world")

        match timed baseline with
        | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
        | Some _ ->
            let _, _, _, startup = (timed baseline).Value
            let out, err, code, elapsed = (timed sleeps).Value
            Assert.True((code = 0), err)
            Assert.Equal("done", out.Trim())
            Assert.True(elapsed - startup < 350.0, sprintf "took %.0f ms (%.0f ms without the sleeps), so the sleeps did not overlap" elapsed startup)

type WasmOnNode(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Names = sources "programs"

    [<Theory>]
    [<MemberData("Names")>]
    member _.``program output on node matches golden file``(name: string) = wasmMatchesGolden output "node" name

    static member NodeNames = sources "node"

    [<Theory>]
    [<MemberData("NodeNames")>]
    member _.``program output on Node with JavaScript imports matches golden file``(name: string) =
        // arrange
        let file = Path.Combine(dir "node", name + ".forg")
        let source = File.ReadAllText file

        let wasm =
            match Driver.buildWasmOn (Some "node") (relative file) source (Path.Combine(workDir (name + "-node"), "bin")) with
            | Ok(wasm, _) -> wasm
            | Error ds -> failwithf "%s did not compile for Node:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)

        // act
        match runWasm "node" wasm None with
        | None -> output.WriteLine "node is not installed; skipped."
        | Some(out, err, code) ->
            // assert
            Assert.True((code = 0), sprintf "%s exited with %d:\n%s" name code err)
            golden (Path.Combine(dir "node", name + ".out")) out

type WasmParity(output: Xunit.Abstractions.ITestOutputHelper) =
    let check (name: string) (definitions: string) (lines: string seq) =
        let input = String.Join("\n", lines) + "\n"
        let work = workDir (name + "-parity")
        let file = name + ".forg"

        let source =
            "Parity = module where [\n" + definitions + """;
  main world::World = Console.lines printAll world;
  printAll lines::List<String> = match lines [ [] -> (w -> w); [line, ...rest] -> Console.print (f line) wait printAll rest ]
]
"""

        let dll =
            match Driver.build file source (Path.Combine(work, "bin")) with
            | Ok(dll, _) -> dll
            | Error ds -> failwithf "%s did not compile:\n%s" name (Driver.renderDiagnostics false file source ds)

        let expected, err, code, _ = run dll work (Some input) false
        Assert.True((code = 0), sprintf "%s on .NET exited with %d:\n%s" name code err)

        let wasm =
            match Driver.buildWasm file source (Path.Combine(work, "wasm")) with
            | Ok(wasm, _) -> wasm
            | Error ds -> failwithf "%s did not compile for wasm:\n%s" name (Driver.renderDiagnostics false file source ds)

        for host in [ "wasmtime"; "node" ] do
            match runWasm host wasm (Some input) with
            | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
            | Some(actual, err, code) ->
                Assert.True((code = 0), sprintf "%s on %s exited with %d:\n%s" name host code err)
                let e = expected.Split('\n')
                let a = actual.Split('\n')

                match Seq.zip e a |> Seq.tryFindIndex (fun (x, y) -> x <> y) with
                | Some i -> failwithf "%s on %s differs from .NET at line %d:\n.NET: %s\nwasm: %s" name host (i + 1) e[i] a[i]
                | None -> Assert.Equal(e.Length, a.Length)

    [<Fact>]
    member _.``show of a Float on wasm matches .NET for random doubles``() =
        // arrange
        let definitions =
            """  f line::String = show (value line);
  value line::String = match String.split " " line [ [m, e] -> Int.toFloat (int m) * pow2 (int e); _ -> 0.0 ];
  int s::String = match String.toInt s [ Just n -> n; Nothing -> 0 ];
  half n::Int = match n / 2 [ Ok q -> q; Err _ -> 0 ];
  pow2 e::Int = if e < 0 then power 0.5 (0 - e) else power 2.0 e;
  power x::Float n::Int = if n == 0 then 1.0 else if half n * 2 == n then square (power x (half n)) else x * power x (n - 1);
  square y::Float = y * y"""

        let rnd = Random(20261221)

        let randomLine _ =
            let bits = rnd.Next(1, 54)
            let m = rnd.NextInt64(1L <<< (bits - 1), 1L <<< bits)
            sprintf "%d %d" (if rnd.Next 2 = 0 then m else -m) (rnd.Next(-1130, 1000))

        let special =
            [ "1 0"; "1 -1"; "3 -1"; "1 1023"; "1 1024"; "1 -1074"; "1 -1075"; "4503599627370496 -1074"; "4503599627370496 -1075"
              "9007199254740991 971"; "9007199254740991 -1126"; "1 -1022"; "1 -1023"; "0 0"; "-1 1100" ]

        // act, assert
        check "floats" definitions (Seq.append special (Seq.init 10000 randomLine))

    [<Fact>]
    member _.``Int arithmetic on wasm matches .NET for random big numbers``() =
        // arrange
        let definitions =
            """  f line::String = match String.split " " line [ [x, y] -> calc (int x) (int y); _ -> "?" ];
  int s::String = match String.toInt s [ Just n -> n; Nothing -> 0 ];
  calc a::Int b::Int = "{a + b} {a - b} {a * b} {a / b} {a % b} {a < b} {a == b} {a >= b} {-a} {Int.toFloat a} {String.fromInt b}""" + "\""

        let rnd = Random(4242)
        let pow2 (n: int) = Numerics.BigInteger.Pow(2I, n)

        let randomInt () =
            let bits = max 0 ([| 0; 1; 31; 32; 33; 62; 63; 64; 65; 96; 128; 200; 300 |][rnd.Next 13] + rnd.Next(-2, 3))
            let bytes = Array.zeroCreate<byte> (bits / 8 + 2)
            rnd.NextBytes bytes
            bytes[bytes.Length - 1] <- 0uy
            let n = Numerics.BigInteger(bytes) % pow2 bits
            if rnd.Next 2 = 0 then n else -n

        let divisorWithTopLimbsSet () =
            let k = rnd.Next(2, 6) * 32
            let b = pow2 k - 1I - (if rnd.Next 2 = 0 then 0I else pow2 (k - 33))
            randomInt () * b + abs (randomInt ()) % b, b

        let pairs =
            Seq.init 3000 (fun i ->
                let a, b = if i % 3 = 0 then divisorWithTopLimbsSet () else randomInt (), randomInt ()
                sprintf "%O %O" a b)

        let edges =
            [ "9223372036854775807 1"; "-9223372036854775808 -1"; "-9223372036854775808 1"; "9223372036854775808 -1"
              "18446744073709551616 18446744073709551615"; "0 5"; "5 0"; "-9223372036854775808 9223372036854775808" ]

        // act, assert
        check "bigints" definitions (Seq.append edges pairs)

    [<Fact>]
    member _.``String functions on wasm match .NET on every code point``() =
        // arrange
        let definitions =
            """  f line::String = "{String.toUpper line}|{String.toLower line}|{String.trim line}|{String.length line}""" + "\""

        let scalars = [| 0..0x10FFFF |] |> Array.filter (fun c -> (c < 0xD800 || c > 0xDFFF) && c <> 10 && c <> 13)
        let chunks = scalars |> Array.chunkBySize 128 |> Array.map (Array.map Char.ConvertFromUtf32 >> String.concat "")
        let spaces = [| 0..0xFFFF |] |> Array.filter (fun c -> Char.IsWhiteSpace(char c) && c <> 10 && c <> 13) |> Array.map (fun c -> string (char c))
        let rnd = Random(7)
        let padded = Array.init 500 (fun i -> spaces[rnd.Next spaces.Length] + chunks[i * 17 % chunks.Length] + spaces[rnd.Next spaces.Length])

        // act, assert
        check "unicode" definitions (Array.append chunks padded)

type WasmErrors() =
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

type CallbackRule() =
    let shout =
        Forg.Runtime.Fn.Of(
            Func<obj, obj, obj>(fun text k ->
                box (Forg.Runtime.Fn.Of(Func<obj, obj>(fun w -> Forg.Runtime.Fn.Call(Forg.Runtime.Fn.Call(k, box ((text :?> string) + "!")), w)))))
        )

    let silent = Forg.Runtime.Fn.Of(Func<obj, obj, obj>(fun _ _ -> box (Forg.Runtime.Fn.Of(Func<obj, obj>(fun w -> w)))))

    [<Fact>]
    member _.``an Eff<B> passed as Func<A, Task<B>> completes the task with the value given to the continuation``() =
        // arrange
        let callback = Forg.Runtime.Callbacks.Create(typeof<Func<string, Threading.Tasks.Task<string>>>, shout) :?> Func<string, Threading.Tasks.Task<string>>

        // act
        let result = callback.Invoke("hei").Result

        // assert
        Assert.Equal("hei!", result)

    [<Fact>]
    member _.``an Eff<B> that never calls its continuation fails the task``() =
        // arrange
        let callback = Forg.Runtime.Callbacks.Create(typeof<Func<string, Threading.Tasks.Task<string>>>, silent) :?> Func<string, Threading.Tasks.Task<string>>

        // act
        let task = callback.Invoke("hei")

        // assert
        Assert.ThrowsAny<exn>(fun () -> task.Wait()) |> ignore

let private selfSignedCertificate () =
    let dir = workDir "http-tls"
    use key = Security.Cryptography.RSA.Create 2048
    let request = Security.Cryptography.X509Certificates.CertificateRequest("CN=localhost", key, Security.Cryptography.HashAlgorithmName.SHA256, Security.Cryptography.RSASignaturePadding.Pkcs1)
    let names = Security.Cryptography.X509Certificates.SubjectAlternativeNameBuilder()
    names.AddDnsName "localhost"
    request.CertificateExtensions.Add(names.Build())
    use certificate = request.CreateSelfSigned(DateTimeOffset.Now.AddDays -1.0, DateTimeOffset.Now.AddDays 1.0)
    let certPath, keyPath = Path.Combine(dir, "cert.pem"), Path.Combine(dir, "key.pem")
    File.WriteAllText(certPath, certificate.ExportCertificatePem())
    File.WriteAllText(keyPath, key.ExportPkcs8PrivateKeyPem())
    certPath, keyPath

let private exerciseHttpServer (serverProcess: unit -> ProcessStartInfo) =
    // arrange
    let certPath, keyPath = selfSignedCertificate ()

    let startInfo () =
        let psi = limit (serverProcess ())
        psi.ArgumentList.Add certPath
        psi.ArgumentList.Add keyPath
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        psi

    use server = Process.Start(startInfo ())
    let clock = Stopwatch.StartNew()
    let printed = Collections.Generic.List<string * TimeSpan>()
    server.OutputDataReceived.Add(fun e -> if not (isNull e.Data) then lock printed (fun () -> printed.Add((e.Data.Trim(), clock.Elapsed))))
    server.BeginOutputReadLine()
    let errors = Collections.Generic.List<string>()
    server.ErrorDataReceived.Add(fun e -> if not (isNull e.Data) then lock errors (fun () -> errors.Add(e.Data.Trim())))
    server.BeginErrorReadLine()

    try
        use client = new System.Net.Http.HttpClient()
        let url (path: string) = "http://localhost:18766" + path

        let send (request: System.Net.Http.HttpRequestMessage) =
            let response = client.Send request
            int response.StatusCode, response.Content.ReadAsStringAsync().Result, response

        let get (path: string) = send (new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url path))

        let rec first attempts =
            try
                get "/"
            with _ when attempts > 0 ->
                Threading.Thread.Sleep 200
                first (attempts - 1)

        // act
        let root = first 50
        let visits = [ get "/visits"; get "/visits" ]
        let user = get "/users/42"
        let query = get "/query?a=1&b=x%20y"
        let decoded = [ "/users/a%2Fb"; "/users/a%252Fb"; "/users/a+b%20c"; "/query?q=a+b&r=%2B&s=x%2Fy" ] |> List.map get
        let sessions = [ get "/session"; get "/session" ]

        let header =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/header")
            r.Headers.Add("X-Name", "Ada")
            send r

        let echo =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Post, url "/echo")
            r.Content <- new System.Net.Http.StringContent("hæ 😀")
            send r

        let proxied = get "/proxy"
        let proxiedHeader = get "/proxy-header"
        let refused = get "/refused"

        let json (text: string) =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Post, url "/double")
            r.Content <- new System.Net.Http.StringContent(text)
            send r

        let tooLarge =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Post, url "/echo")
            r.Content <- new System.Net.Http.StringContent(String.replicate 2000 "x")
            send r

        let reversed =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Post, url "/reverse")
            r.Content <- new System.Net.Http.ByteArrayContent([| 0uy; 1uy; 128uy; 255uy; 0xC3uy |])
            let response = client.Send r
            int response.StatusCode, response.Content.ReadAsByteArrayAsync().Result, response.Content.Headers.ContentType.MediaType

        let file = get "/static/hello.txt"
        let _, _, fileResponse = file
        let notModified =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/static/hello.txt")
            r.Headers.TryAddWithoutValidation("If-None-Match", fileResponse.Headers.ETag.Tag) |> ignore
            send r
        let binaryFile = client.GetByteArrayAsync(url "/static/data.bin").Result
        let fileHead = send (new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Head, url "/static/hello.txt"))
        let outside = get "/static/..%2Fhttp.forg"

        let ranged (range: string) =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/static/hello.txt")
            r.Headers.TryAddWithoutValidation("Range", range) |> ignore
            r.Headers.Add("Accept-Encoding", "gzip, br")
            let response = client.Send r
            let contentRange = if isNull response.Content.Headers.ContentRange then "" else response.Content.Headers.ContentRange.ToString()
            int response.StatusCode, contentRange, String.concat "," response.Content.Headers.ContentEncoding, response.Content.ReadAsByteArrayAsync().Result

        let part = ranged "bytes=1-2"
        let unsatisfiable = ranged "bytes=100-"

        let secure (version: Version) (path: string) =
            use handler = new System.Net.Http.SocketsHttpHandler()
            handler.SslOptions.RemoteCertificateValidationCallback <- (fun _ _ _ _ -> true)
            use tlsClient = new System.Net.Http.HttpClient(handler)
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, "https://localhost:18767" + path)
            r.Version <- version
            r.VersionPolicy <- System.Net.Http.HttpVersionPolicy.RequestVersionExact
            let response = tlsClient.SendAsync(r).Result
            int response.StatusCode, response.Content.ReadAsStringAsync().Result, response.Version

        let overHttp2 = secure (Version(2, 0)) "/"
        let overHttp11 = secure (Version(1, 1)) "/static/hello.txt"

        let decompressed (response: System.Net.Http.HttpResponseMessage) =
            let raw = response.Content.ReadAsStream()
            use decoded =
                match Seq.tryHead response.Content.Headers.ContentEncoding with
                | Some "gzip" -> new IO.Compression.GZipStream(raw, IO.Compression.CompressionMode.Decompress) :> Stream
                | Some "br" -> new IO.Compression.BrotliStream(raw, IO.Compression.CompressionMode.Decompress) :> Stream
                | _ -> raw
            use copy = new MemoryStream()
            decoded.CopyTo copy
            String.concat "," response.Content.Headers.ContentEncoding, copy.ToArray()

        let compressed (encoding: string) (path: string) =
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url path)
            r.Headers.Add("Accept-Encoding", encoding)
            decompressed (client.Send r)

        let compressedOverTls =
            use handler = new System.Net.Http.SocketsHttpHandler()
            handler.SslOptions.RemoteCertificateValidationCallback <- (fun _ _ _ _ -> true)
            use tlsClient = new System.Net.Http.HttpClient(handler)
            let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, "https://localhost:18767/static/hello.txt")
            r.Headers.Add("Accept-Encoding", "br")
            decompressed (tlsClient.Send r)

        let gzipped = compressed "gzip" "/users/42"
        let brotli = compressed "gzip, br" "/static/hello.txt"
        let binaryUncompressed = compressed "gzip, br" "/static/data.bin"

        let events =
            let started = Stopwatch.StartNew()
            use ownConnection = new System.Net.Http.HttpClient()
            use request = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/events")
            use response = ownConnection.Send(request, System.Net.Http.HttpCompletionOption.ResponseHeadersRead)
            use reader = new StreamReader(response.Content.ReadAsStream())
            let first = reader.ReadLine()
            let firstAt = started.ElapsedMilliseconds
            let rest = reader.ReadToEnd()
            response.Content.Headers.ContentType.MediaType, first, firstAt, rest, started.ElapsedMilliseconds

        let counted = compressed "gzip" "/count"

        let webSocket =
            use socket = new System.Net.WebSockets.ClientWebSocket()
            socket.ConnectAsync(Uri "ws://localhost:18766/ws", Threading.CancellationToken.None).Wait()
            let buffer = Array.zeroCreate<byte> 4096

            let receive () =
                let result = socket.ReceiveAsync(ArraySegment buffer, Threading.CancellationToken.None).Result
                result.MessageType, Array.sub buffer 0 result.Count

            let sendText (text: string) =
                socket.SendAsync(ArraySegment(Text.Encoding.UTF8.GetBytes text), System.Net.WebSockets.WebSocketMessageType.Text, true, Threading.CancellationToken.None).Wait()

            sendText "hæ"
            let text = receive ()
            let long = String.replicate 300 "x"
            sendText long
            let longEcho = receive ()
            socket.SendAsync(ArraySegment [| 1uy; 2uy; 255uy |], System.Net.WebSockets.WebSocketMessageType.Binary, true, Threading.CancellationToken.None).Wait()
            let binary = receive ()
            sendText "bye"
            let closing, _ = receive ()
            let textType, textBytes = text
            let _, longBytes = longEcho
            textType, Text.Encoding.UTF8.GetString textBytes, Text.Encoding.UTF8.GetString longBytes = "echo: " + long, binary, closing

        let secureWebSocket =
            use socket = new System.Net.WebSockets.ClientWebSocket()
            socket.Options.RemoteCertificateValidationCallback <- (fun _ _ _ _ -> true)
            socket.ConnectAsync(Uri "wss://localhost:18767/ws", Threading.CancellationToken.None).Wait()
            let buffer = Array.zeroCreate<byte> 4096
            let send (data: byte[]) kind = socket.SendAsync(ArraySegment data, kind, true, Threading.CancellationToken.None).Wait()
            send (Text.Encoding.UTF8.GetBytes "tls") System.Net.WebSockets.WebSocketMessageType.Text
            send [| 7uy; 8uy |] System.Net.WebSockets.WebSocketMessageType.Binary
            send (Text.Encoding.UTF8.GetBytes "bye") System.Net.WebSockets.WebSocketMessageType.Text
            [ for _ in 1..3 ->
                let result = socket.ReceiveAsync(ArraySegment buffer, Threading.CancellationToken.None).Result
                result.MessageType, Array.sub buffer 0 result.Count ]

        let notUpgraded = get "/ws"

        let doubled = json "[1, 2, 3]"
        let notJson = json "[1, "
        let missing = get "/no/such/page"
        let silent = get "/silent"
        let crash = get "/crash"
        let afterCrash = get "/"
        let keep =
            use request = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/keep?a=1&b=2")
            request.Headers.Add("X-Name", "later")
            send request
        let kept = get "/kept"

        let second =
            use p = Process.Start(startInfo ())
            let err = p.StandardError.ReadToEndAsync()
            let exited = p.WaitForExit 20000
            if not exited then p.Kill()
            exited, (if exited then p.ExitCode else 0), err.Result

        let timedOut =
            let sw = Stopwatch.StartNew()
            let r = get "/slow"
            r, sw.Elapsed

        let abortedAt =
            let started = clock.Elapsed
            use cancel = new Threading.CancellationTokenSource(200)

            try
                client.GetAsync(url "/slow", cancel.Token).Wait()
            with _ ->
                ()

            Threading.Thread.Sleep 700
            started

        let pausing = client.GetAsync(url "/pause")
        Threading.Thread.Sleep 300
        Process.Start("kill", [ "-TERM"; string server.Id ]).WaitForExit()
        let paused = pausing.Result
        let pausedBody = paused.Content.ReadAsStringAsync().Result
        let stopped = server.WaitForExit 10000
        if stopped then server.WaitForExit()
        let lines = lock printed (fun () -> List.ofSeq printed)

        // assert
        let status (s, _, _) = s
        let body (_, b, _) = b
        Assert.Equal((200, "Hei fra forg"), (status root, body root))
        Assert.Equal<string list>([ "visitor 1"; "visitor 2" ], visits |> List.map body)
        Assert.Equal("user 42", body user)
        let _, _, userResponse = user
        Assert.Equal("application/json", userResponse.Content.Headers.ContentType.MediaType)
        Assert.Equal<string seq>([ "yes" ], userResponse.Headers.GetValues "X-Forg")
        Assert.Equal("a=1,b=x y", body query)
        Assert.Equal<string list>([ "user a/b"; "user a/b"; "user a+b c"; "q=a b,r=+,s=x/y" ], decoded |> List.map body)
        Assert.Equal("Ada", body header)
        Assert.Equal<string list>([ "session 1, id of 32"; "session 2, id of 32" ], sessions |> List.map body)
        let _, _, firstSession = sessions.Head
        Assert.Matches("^session=[0-9a-f]{32}; Path=/; HttpOnly; SameSite=Lax$", Seq.exactlyOne (firstSession.Headers.GetValues "Set-Cookie"))
        Assert.Equal((200, "echo: hæ 😀"), (status echo, body echo))
        Assert.Equal((200, "proxied 200: echo: via the client"), (status proxied, body proxied))
        Assert.Equal((200, "header client, type Just \"text/plain; charset=utf-8\""), (status proxiedHeader, body proxiedHeader))
        Assert.Equal((502, "connect error"), (status refused, body refused))
        Assert.Equal((413, "The body is larger than 1000 bytes."), (status tooLarge, body tooLarge))
        Assert.Equal((200, [| 0xC3uy; 255uy; 128uy; 1uy; 0uy |], "application/octet-stream"), reversed)
        Assert.Equal((200, "Hello from a file ✓\n"), (status file, body file))
        Assert.Equal("text/plain", fileResponse.Content.Headers.ContentType.MediaType)
        Assert.Equal(Nullable 22L, fileResponse.Content.Headers.ContentLength)
        Assert.Equal(304, status notModified)
        Assert.Equal<byte[]>([| 0uy; 255uy; 16uy; 128uy |], binaryFile)
        let _, _, headResponse = fileHead
        Assert.Equal((200, "", Nullable 22L), (status fileHead, body fileHead, headResponse.Content.Headers.ContentLength))
        Assert.Equal(404, status outside)
        Assert.True(fileResponse.Content.Headers.LastModified.HasValue, "a file should have Last-Modified")
        Assert.Equal<string seq>([ "bytes" ], fileResponse.Headers.GetValues "Accept-Ranges")
        Assert.Equal((206, "bytes 1-2/22", "", "el"B), part)
        let unsatisfiableStatus, unsatisfiableRange, _, _ = unsatisfiable
        Assert.Equal((416, "bytes */22"), (unsatisfiableStatus, unsatisfiableRange))
        Assert.Equal((200, "Hei fra forg", Version(2, 0)), overHttp2)
        Assert.Equal((200, "Hello from a file ✓\n", Version(1, 1)), overHttp11)
        Assert.Equal(("gzip", "user 42"), (fst gzipped, Text.Encoding.UTF8.GetString(snd gzipped)))
        Assert.Equal(("br", "Hello from a file ✓\n"), (fst brotli, Text.Encoding.UTF8.GetString(snd brotli)))
        Assert.Equal(("", [| 0uy; 255uy; 16uy; 128uy |]), binaryUncompressed)
        Assert.Equal(("br", "Hello from a file ✓\n"), (fst compressedOverTls, Text.Encoding.UTF8.GetString(snd compressedOverTls)))
        let eventType, firstEvent, firstAt, restOfEvents, eventsDone = events
        Assert.Equal(("text/event-stream", "data: one"), (eventType, firstEvent))
        Assert.Equal("\nevent: note\nid: 2\ndata: two\ndata: lines\n\n", restOfEvents.Replace("\r", ""))
        Assert.True(eventsDone - firstAt >= 300L, sprintf "the first event came at %d ms and the stream ended at %d ms" firstAt eventsDone)
        Assert.Equal(("gzip", "1 2 3"), (fst counted, Text.Encoding.UTF8.GetString(snd counted)))
        let textType, textEcho, longEchoed, binaryEcho, closing = webSocket
        Assert.Equal((System.Net.WebSockets.WebSocketMessageType.Text, "echo: hæ", true), (textType, textEcho, longEchoed))
        Assert.Equal((System.Net.WebSockets.WebSocketMessageType.Binary, [| 255uy; 2uy; 1uy |]), binaryEcho)
        Assert.Equal(System.Net.WebSockets.WebSocketMessageType.Close, closing)
        Assert.Equal<(System.Net.WebSockets.WebSocketMessageType * byte[]) list>(
            [ System.Net.WebSockets.WebSocketMessageType.Text, Text.Encoding.UTF8.GetBytes "echo: tls"
              System.Net.WebSockets.WebSocketMessageType.Binary, [| 8uy; 7uy |]
              System.Net.WebSockets.WebSocketMessageType.Close, [||] ],
            secureWebSocket)
        Assert.Equal((426, "Upgrade Required"), (status notUpgraded, body notUpgraded))
        Assert.Equal((200, "[2,4,6]"), (status doubled, body doubled))
        let _, _, doubledResponse = doubled
        Assert.Equal("application/json", doubledResponse.Content.Headers.ContentType.MediaType)
        Assert.Equal(400, status notJson)
        Assert.StartsWith("InvalidBody", body notJson)
        Assert.Equal(404, status missing)
        Assert.Equal((500, "The handler did not respond."), (status silent, body silent))
        Assert.Equal(500, status crash)
        Assert.Contains("forg: This value depends on itself (an infinite loop).", lock errors (fun () -> List.ofSeq errors))
        Assert.Equal(200, status afterCrash)
        Assert.Equal((200, "kept"), (status keep, body keep))
        Assert.Equal((200, "1,2 Just \"later\""), (status kept, body kept))
        let exited, code, err = second
        Assert.True(exited, "a second server on the same port should stop")
        Assert.NotEqual(0, code)
        Assert.Contains("address already in use", err)
        let (slowStatus, slowBody, _), slowTime = timedOut
        Assert.Equal((503, "The request was cancelled before it was answered."), (slowStatus, slowBody))
        Assert.True(slowTime.TotalMilliseconds < 2800.0, sprintf "the timeout answered after %.0f ms" slowTime.TotalMilliseconds)
        Assert.Equal((200, "paused"), (int paused.StatusCode, pausedBody))
        Assert.True(stopped, "the server should stop after SIGTERM")
        let cancels = lines |> List.filter (fun (l, _) -> l = "cancelled slow") |> List.map snd
        Assert.Equal(2, cancels.Length)
        let abortCancelled = (cancels |> List.last) - abortedAt
        Assert.True(abortCancelled.TotalMilliseconds < 1200.0, sprintf "the aborted request was cancelled after %.0f ms" abortCancelled.TotalMilliseconds)
        Assert.DoesNotContain("slow finished", lines |> List.map fst)
        Assert.Equal("stopped", fst (List.last lines))
    finally
        server.Kill()

let private httpServerSource = Path.Combine(dir "servers", "http.forg")

let private runPageWith (harnessArgs: string list) (wasm: string) (pageArg: string) =
    match findExe "node" with
    | None -> None
    | Some node ->
        let psi = ProcessStartInfo(node)

        for a in [ "--no-warnings"; Path.Combine(dir "browser", "harness.mjs") ] @ harnessArgs @ [ Path.ChangeExtension(wasm, ".mjs"); pageArg ] do
            psi.ArgumentList.Add a

        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        use p = Process.Start psi
        let out = p.StandardOutput.ReadToEndAsync()
        let err = p.StandardError.ReadToEndAsync()
        p.WaitForExit()
        Some(out.Result, err.Result, p.ExitCode)

let private runPage = runPageWith []

type Browser(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Names = sources "browser"
    static member ProgramNames = sources "programs"

    [<Theory>]
    [<MemberData("Names")>]
    member _.``page matches golden file``(name: string) =
        let file = Path.Combine(dir "browser", name + ".forg")
        let source = File.ReadAllText file

        match Driver.buildBrowser (relative file) source (Path.Combine(workDir (name + "-browser"), "bin")) with
        | Error ds -> failwithf "%s did not compile for the browser:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)
        | Ok(wasm, _) ->
            let events = Path.Combine(dir "browser", name + ".events")

            match runPage wasm (if File.Exists events then events else "") with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some(out, err, code) ->
                Assert.True((code = 0), sprintf "%s exited with %d:\n%s" name code err)
                let err = if err = "" then "" else "-- stderr --\n" + err
                golden (Path.Combine(dir "browser", name + ".out")) (out + err)

    [<Fact>]
    member _.``the effect graph viewer shows a pasted graph``() =
        // arrange
        let file = "tools/graph/Viewer.forg"
        let source = File.ReadAllText file

        // act
        match Driver.buildBrowser file source (Path.Combine(workDir "graph-viewer", "bin")) with
        | Error ds -> failwithf "the viewer did not compile for the browser:\n%s" (Driver.renderDiagnostics false file source ds)
        | Ok(wasm, _) ->
            match runPage wasm (Path.GetFullPath "tests/graph/viewer.events") with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some(out, err, code) ->

                // assert
                Assert.True((code = 0), err)
                golden (Path.GetFullPath "tests/graph/viewer.out") out

    [<Theory>]
    [<MemberData("ProgramNames")>]
    member _.``program output in a page matches golden file``(name: string) =
        let file = Path.Combine(dir "programs", name + ".forg")
        let source = File.ReadAllText file

        match Driver.buildBrowser (relative file) source (Path.Combine(workDir (name + "-page"), "bin")) with
        | Error ds when ds |> List.exists (fun d -> d.Title = "NOT AVAILABLE ON WASM" || d.Title = "NOT ON THIS TARGET") ->
            output.WriteLine(sprintf "%s uses things a page does not have; skipped." name)
        | Error ds -> failwithf "%s did not compile for the browser:\n%s" name (Driver.renderDiagnostics false (relative file) source ds)
        | Ok(wasm, _) ->
            match runPage wasm "--no-page" with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some(out, err, code) ->
                Assert.True((code = 0), sprintf "%s exited with %d:\n%s" name code err)
                Assert.Equal(normalize (File.ReadAllText(Path.Combine(dir "programs", name + ".out"))), normalize out)

[<Xunit.Collection("Http servers on port 18766")>]
type Servers() =
    [<Fact>]
    member _.``a nullable callback argument becomes a Maybe``() =
        // arrange
        let seen = ref null
        let remember = Forg.Runtime.Fn.Of(Func<obj, obj, obj>(fun v w -> seen.Value <- Forg.Runtime.Thunk.Force v; w))
        let callback = Forg.Runtime.Callbacks.Create(typeof<Func<Nullable<int>, Threading.Tasks.Task>>, remember) :?> Func<Nullable<int>, Threading.Tasks.Task>

        // act
        callback.Invoke(Nullable()).Wait()

        // assert
        Assert.Equal(box Forg.Runtime.Data.Nothing, seen.Value)

    [<Fact>]
    member _.``null for a callback argument that cannot be null fails the task with a clear message``() =
        // arrange
        let ignoreIt = Forg.Runtime.Fn.Of(Func<obj, obj, obj>(fun _ w -> w))
        let callback = Forg.Runtime.Callbacks.Create(typeof<Func<string, Threading.Tasks.Task>>, ignoreIt) :?> Func<string, Threading.Tasks.Task>

        // act
        let error = Assert.ThrowsAny<exn>(fun () -> callback.Invoke(null).Wait())

        // assert
        Assert.Contains("was null", error.InnerException.Message)

type Thunks() =
    static member Kinds() : seq<obj[]> =
        let code = Func<Forg.Runtime.Thunk, obj>(fun _ -> box 42L)
        seq {
            yield [| box (Forg.Runtime.Thunk code) |]
            yield [| box (Forg.Runtime.Thunk1(code, box 1L)) |]
            yield [| box (Forg.Runtime.Thunk2(code, box 1L, box 2L)) |]
            yield [| box (Forg.Runtime.Thunk3(code, box 1L, box 2L, box 3L)) |]
            yield [| box (Forg.Runtime.ThunkN(code, [| box 1L |])) |]
        }

    [<Theory; MemberData("Kinds")>]
    member _.``every kind of thunk is recognized and forced``(thunk: obj) =
        // act
        let before = Forg.Runtime.Prims.Evaluated thunk
        let value = Forg.Runtime.Thunk.Force thunk
        let after = Forg.Runtime.Prims.Evaluated thunk

        // assert
        Assert.Null before
        Assert.Equal(box 42L, value)
        Assert.Equal(box 42L, after)

    [<Fact>]
    member _.``no kind of thunk is missing from the tests``() =
        // arrange
        let tested = Thunks.Kinds() |> Seq.map (fun row -> row[0].GetType().Name) |> Set.ofSeq

        // act
        let existing =
            typeof<Forg.Runtime.Thunk>.Assembly.GetTypes()
            |> Seq.filter typeof<Forg.Runtime.Thunk>.IsAssignableFrom
            |> Seq.map (fun t -> t.Name)
            |> Set.ofSeq

        // assert
        Assert.Equal<Set<string>>(existing, tested)

type TestHost() =
    [<Fact>]
    member _.``the test host has a hard limit on its heap``() =
        // act
        let available = GC.GetGCMemoryInfo().TotalAvailableMemoryBytes

        // assert
        Assert.True(GCSettings.IsServerGC)
        Assert.Equal(8L * 1024L * 1024L * 1024L, available)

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

        match globals["naturals"] with
        | Core.CCon _ -> failwith "naturals should not be expanded"
        | _ -> ()

    [<Fact>]
    member _.``tests run at compile time``() =
        Assert.Equal(6, (compile "compiletime").Program.Tests.Length)

type Errors() =
    static member Names = sources "errors"

    [<Theory>]
    [<MemberData("Names")>]
    member _.``error message matches golden file``(name: string) =
        let file = Path.Combine(dir "errors", name + ".forg")
        let source = File.ReadAllText file
        let rel = relative file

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
    [<Fact>]
    member _.``core and target-only builtins agree with the runtime``() =
        let core = Prelude.core |> List.map fst |> Set.ofList
        let targetOnly = Prelude.targetOnly |> List.map (fun (n, _, _) -> n) |> Set.ofList
        let runtimeCore = Forg.Runtime.Builtins.CoreNames |> Set.ofSeq |> Set.remove "negate"
        let runtimeTargetOnly = Forg.Runtime.Builtins.TargetOnlyNames |> Set.ofSeq

        Assert.Empty(Set.intersect core targetOnly)
        Assert.Equal<Set<string>>(core, runtimeCore)
        Assert.Equal<Set<string>>(targetOnly, runtimeTargetOnly)

let private runIn (cwd: string) (exe: string) (args: string list) (stdin: string) =
    let psi = ProcessStartInfo(exe)

    for a in args do
        psi.ArgumentList.Add a

    psi.WorkingDirectory <- cwd
    // forgc keeps a large heap and recurses deeply, so a GC with a few parallel heaps makes it about a third faster.
    // Only a few heaps, since many of these processes run at the same time.
    psi.Environment["DOTNET_gcServer"] <- "1"
    psi.Environment["DOTNET_GCHeapCount"] <- "4"
    execute psi (Some stdin)

let private forgcSource = "compiler/Forgc.forg"

let private keptRoot = Path.Combine(workRoot, "kept")

let private keptFor = TimeSpan.FromDays 7.0

let private removeOldKept () =
    if Directory.Exists keptRoot then
        for folder in Directory.GetDirectories keptRoot do
            if DateTime.UtcNow - Directory.GetLastWriteTimeUtc folder > keptFor then
                try
                    Directory.Delete(folder, true)
                with
                | :? IOException
                | :? UnauthorizedAccessException -> ()

let private compilerFingerprint =
    lazy
        (let compilers =
            Directory.GetFiles(AppContext.BaseDirectory, "*.dll")
            |> Array.filter (fun f -> (Path.GetFileName f).StartsWith("forg", StringComparison.OrdinalIgnoreCase))

         let sources =
             [ "compiler"; "lib" ] |> List.collect (fun d -> Directory.GetFiles(d, "*", SearchOption.AllDirectories) |> List.ofArray)

         use hash = Security.Cryptography.IncrementalHash.CreateHash Security.Cryptography.HashAlgorithmName.SHA256

         for file in Seq.sort (Seq.append compilers sources) do
             hash.AppendData(Text.Encoding.UTF8.GetBytes(Path.GetFileName file))
             hash.AppendData(File.ReadAllBytes file)

         Convert.ToHexString(hash.GetHashAndReset()).Substring(0, 24))

let private keptBuild (name: string) (build: string -> unit) =
    removeOldKept ()
    let folder = Path.Combine(keptRoot, name + "-" + compilerFingerprint.Force())

    if not (Directory.Exists folder) then
        let fresh = workDir name
        build fresh
        Directory.CreateDirectory keptRoot |> ignore

        try
            Directory.Move(fresh, folder)
        with :? IOException ->
            ()

    Directory.SetLastWriteTimeUtc(folder, DateTime.UtcNow)
    folder

let private forgcDll =
    lazy
        (let folder =
            keptBuild "forgc-dotnet" (fun fresh ->
                let source = File.ReadAllText forgcSource

                match Driver.build forgcSource source (Path.Combine(fresh, "bin")) with
                | Ok _ -> ()
                | Error ds -> failwithf "forgc did not compile:\n%s" (Driver.renderDiagnostics false forgcSource source ds))

         Path.Combine(folder, "bin", "Forgc.dll"))

let private runtimeDll = typeof<Forg.Runtime.Thunk>.Assembly.Location

let private forgcWasm =
    lazy
        (let folder =
            keptBuild "forgc-wasm" (fun fresh ->
                let _, err, code, _ = runIn repoRoot "dotnet" [ forgcDll.Force(); "build"; forgcSource; "-I"; "lib"; "-o"; fresh; "--target"; "wasm" ] ""
                if code <> 0 then failwithf "forgc did not build itself for wasm:\n%s" err)

         Path.Combine(folder, "Forgc.wasm"))

let private forgcCommand (host: string) =
    match host with
    | "dotnet" -> Some("dotnet", [ forgcDll.Force() ])
    | _ ->
        findExe host
        |> Option.map (fun exe -> exe, snd (Driver.wasmCommand host (forgcWasm.Force())) |> List.map (fun a -> if a = "." then repoRoot else a))

let private runForgcWith (host: string) (forgcArgs: string list) =
    forgcCommand host
    |> Option.map (fun (exe, args) -> runIn repoRoot exe (args @ forgcArgs) "")

let private builds = Collections.Concurrent.ConcurrentDictionary<string, Lazy<string * string * int>>()

let private builtOnce (name: string) (forgcArgs: string -> string list) =
    builds
        .GetOrAdd(
            name,
            fun _ ->
                lazy
                    (let out = workDir name
                     let _, err, code, _ = (runForgcWith "dotnet" (forgcArgs out)).Value
                     out, err, code)
        )
        .Force()

let private copyOf (built: string) (name: string) =
    let copy = workDir name
    copyFolder built copy
    copy

let private runForgc (host: string) (file: string) =
    runForgcWith host [ "parse"; file; "-I"; "lib" ]
    |> Option.map (fun (out, err, code, elapsed) ->
        Assert.True((code = 0), sprintf "forgc on %s exited with %d:\n%s" host code err)
        normalize out, elapsed)

let private fsharpProcess (args: string list) =
    let forg = typeof<Driver.Compiled>.Assembly.Location
    runIn repoRoot "dotnet" (forg :: args) ""

type private ThreadOutput() =
    [<ThreadStatic; DefaultValue>]
    static val mutable private out: TextWriter

    [<ThreadStatic; DefaultValue>]
    static val mutable private err: TextWriter

    static member Out
        with get () = ThreadOutput.out
        and set (writer: TextWriter) = ThreadOutput.out <- writer

    static member Err
        with get () = ThreadOutput.err
        and set (writer: TextWriter) = ThreadOutput.err <- writer

type private WriterOfThread(shared: TextWriter, ofThread: unit -> TextWriter) =
    inherit TextWriter()

    member private _.Current =
        match ofThread () with
        | null -> shared
        | writer -> writer

    override _.Encoding = shared.Encoding
    override this.Write(c: char) = this.Current.Write c
    override this.Write(text: string) = this.Current.Write text

let private consolePerThread =
    lazy
        (Environment.SetEnvironmentVariable("NO_COLOR", "1")
         Console.SetOut(new WriterOfThread(Console.Out, (fun () -> ThreadOutput.Out)))
         Console.SetError(new WriterOfThread(Console.Error, (fun () -> ThreadOutput.Err))))

let private compilerStack = 256 * 1024 * 1024

let rec private withoutKnownLibraries (args: string list) =
    match args with
    | "-I" :: folder :: rest when List.contains folder Driver.libraryDirs -> withoutKnownLibraries rest
    | a :: rest -> a :: withoutKnownLibraries rest
    | [] -> []

let private fsharpCli (args: string list) =
    consolePerThread.Force()
    let args = withoutKnownLibraries args
    let out = new StringWriter()
    let err = new StringWriter()
    let mutable code = 0
    let mutable failure: exn = null
    let sw = Stopwatch.StartNew()

    let compile () =
        ThreadOutput.Out <- out
        ThreadOutput.Err <- err

        try
            code <- Program.main (Array.ofList args)
        with e ->
            failure <- e

    let thread = Threading.Thread(compile, compilerStack)
    thread.Start()
    thread.Join()
    if not (isNull failure) then raise (Exception("The F# compiler failed.", failure))
    out.ToString(), err.ToString(), code, sw.Elapsed

let private fsharpParse (file: string) =
    match Driver.parseFiles file (File.ReadAllText file) with
    | Ok modules -> modules |> List.map (fun (path, m) -> Sexp.moduleText path m) |> String.concat "" |> normalize
    | Error ds -> failwithf "%s does not parse:\n%s" file (Driver.renderDiagnostics false file (File.ReadAllText file) ds)

let private filesIn (dirs: string list) =
    dirs
    |> List.collect (fun d -> Directory.GetFiles(d, "*.forg") |> Array.sort |> List.ofArray)
    |> List.map (fun f -> f.Replace('\\', '/'))
    |> List.filter (fun f -> Path.GetFileName f <> "Project.forg")

let private usesCustomSyntax (file: string) = (File.ReadAllText file).Contains "import Syntax"

let private parseCases =
    filesIn [ "tests/programs"; "tests/servers"; "tests/node"; "compiler"; "lib" ]
    |> List.filter (fun f -> not (usesCustomSyntax f))

let private importsHostModules (file: string) =
    let text = File.ReadAllText file
    text.Contains "import dotnet" || text.Contains "import js" || text.Contains "import Http;"

let private isCompilerFile (f: string) = f.StartsWith "compiler/"

let private theoryData (files: string list) = files |> List.map (fun f -> [| box f |])

/// forgc and the F# compiler give the same output, errors and exit code for a command.
let private sameAsFSharp (args: string list) =
    // arrange
    let expectedOut, expectedErr, expectedCode, _ = fsharpCli args

    // act
    let out, err, code, _ = (runForgcWith "dotnet" args).Value

    // assert
    let withoutAssemblyVersions (text: string) = Regex.Replace(text, @", Version=[^,]*, Culture=[^,]*, PublicKeyToken=[0-9a-fnul]+", "")
    Assert.Equal(expectedErr, err)
    Assert.Equal(normalize (withoutAssemblyVersions expectedOut), normalize out)
    Assert.Equal(expectedCode, code)

let private resolveCases = filesIn [ "tests/programs"; "tests/servers"; "tests/errors"; "compiler" ]

// xUnit runs the cases of one class one after another, and each case starts forgc, which takes seconds on the
// larger files. So the self-hosted compiler's tests are spread over several classes, which xUnit runs in parallel,
// and the files in compiler/ (the slowest) have classes of their own.

type SelfHostedParser() =
    static member Files = parseCases |> List.filter (isCompilerFile >> not) |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc parses a file to the same tree as the F# parser``(file: string) =
        // arrange
        let expected = fsharpParse file

        // act
        let actual, _ = (runForgc "dotnet" file).Value

        // assert
        Assert.Equal(expected, actual)

    static member ParseErrors =
        Directory.GetFiles("tests/errors", "*.txt")
        |> Array.filter (fun f -> File.ReadAllText(f).Contains "PARSE ERROR" || File.ReadAllText(f).Contains "MISSING SEMICOLON")
        |> Array.map (fun f -> [| box (Path.ChangeExtension(f, ".forg").Replace('\\', '/')) |])

    [<Theory>]
    [<MemberData("ParseErrors")>]
    member _.``forgc reports a parse error like the F# compiler``(file: string) =
        // arrange
        let expectedOut, expectedErr, expectedCode, _ = fsharpCli [ "parse"; file ]

        // act
        let out, err, code, _ = (runForgcWith "dotnet" [ "parse"; file ]).Value

        // assert
        Assert.Equal(expectedErr, err)
        Assert.Equal(expectedOut, out)
        Assert.Equal(expectedCode, code)

type SelfHostedParserOnCompiler() =
    static member Files = parseCases |> List.filter isCompilerFile |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc parses a compiler file to the same tree as the F# parser``(file: string) =
        // arrange
        let expected = fsharpParse file

        // act
        let actual, _ = (runForgc "dotnet" file).Value

        // assert
        Assert.Equal(expected, actual)

type SelfHostedParserOnWasm() =
    [<Theory>]
    [<InlineData("wasmtime")>]
    [<InlineData("node")>]
    member _.``forgc on wasm parses itself to the same tree as the F# parser``(host: string) =
        // arrange
        let expected = fsharpParse forgcSource

        // act
        match runForgc host forgcSource with
        | None -> ()
        | Some(actual, _) ->
            // assert
            Assert.Equal(expected, actual)

type SelfHostedResolve() =
    static member Files = resolveCases |> List.filter (isCompilerFile >> not) |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc resolves imports and names like the F# compiler``(file: string) =
        sameAsFSharp [ "resolve"; file; "-I"; "lib" ]

type SelfHostedResolveOnCompiler() =
    static member Files = resolveCases |> List.filter isCompilerFile |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc resolves a compiler file like the F# compiler``(file: string) =
        sameAsFSharp [ "resolve"; file; "-I"; "lib" ]

type SelfHostedTypes() =
    static member Files = filesIn [ "tests/programs"; "tests/servers"; "tests/errors" ] |> List.filter (not << importsHostModules) |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc infers the same types and reports the same type errors as the F# compiler``(file: string) =
        sameAsFSharp [ "types"; file; "-I"; "lib" ]

type SelfHostedCore() =
    static member Files = (filesIn [ "tests/programs"; "tests/servers" ] |> List.filter (not << importsHostModules)) @ [ forgcSource ] |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc lowers to the same core program with the same strictness as the F# compiler``(file: string) =
        sameAsFSharp [ "core"; file; "-I"; "lib"; "--strict" ]

let private llvmRuntime = Path.Combine(repoRoot, "src", "Forg.Runtime.Llvm", "forg_runtime.c")

let private llvmProgram (out: string) =
    Directory.GetFiles(out, "*.ll")
    |> Array.tryExactlyOne
    |> Option.map (fun ll -> Path.ChangeExtension(ll, null))
    |> Option.filter File.Exists

type BootstrapOnWasm() =
    [<Fact>]
    member _.``forgc compiled by itself on wasm reaches a fixpoint``() =
        match findExe "wasmtime" with
        | None -> ()
        | Some wasmtime ->
            // arrange
            let stage1 = forgcWasm.Force()
            let inRepo name =
                let d = "bin/" + name
                if Directory.Exists d then Directory.Delete(d, true)
                Directory.CreateDirectory d |> ignore
                d

            let stage2 = inRepo "bootstrap-stage2"
            let stage3 = inRepo "bootstrap-stage3"
            let runOnWasm (compiler: string) (outDir: string) =
                let _, args = Driver.wasmCommand "wasmtime" compiler
                let wasmArgs = args |> List.map (fun a -> if a = "." then repoRoot else a)
                runIn repoRoot wasmtime (wasmArgs @ [ "build"; forgcSource; "-I"; "lib"; "-o"; outDir; "--target"; "wasm" ]) ""

            // act
            let _, err2, code2, _ = runOnWasm stage1 stage2
            let _, err3, code3, _ = runOnWasm (Path.GetFullPath(Path.Combine(stage2, "Forgc.wasm"))) stage3

            // assert
            Assert.True((code2 = 0), err2)
            Assert.True((code3 = 0), err3)
            let stage2Bytes = File.ReadAllBytes(Path.Combine(stage2, "Forgc.wasm"))
            let stage3Bytes = File.ReadAllBytes(Path.Combine(stage3, "Forgc.wasm"))
            Directory.Delete("bin", true)
            Assert.Equal<byte[]>(stage2Bytes, stage3Bytes)

type Bootstrap() =
    [<Fact>]
    member _.``forgc compiled by itself on .NET reaches a fixpoint``() =
        // arrange
        let stage2 = workDir "bootstrap-dotnet-stage2"
        let stage3 = workDir "bootstrap-dotnet-stage3"

        let buildWith (compiler: string) (outDir: string) =
            runIn repoRoot "dotnet" [ compiler; "build"; forgcSource; "-I"; "lib"; "-o"; outDir; "--runtime"; runtimeDll ] ""

        // act
        let _, err2, code2, _ = buildWith (forgcDll.Force()) stage2
        let _, err3, code3, _ = buildWith (Path.Combine(stage2, "Forgc.dll")) stage3

        // assert
        Assert.True((code2 = 0), err2)
        Assert.True((code3 = 0), err3)
        let stage2Bytes = File.ReadAllBytes(Path.Combine(stage2, "Forgc.dll"))
        let stage3Bytes = File.ReadAllBytes(Path.Combine(stage3, "Forgc.dll"))
        Assert.Equal<byte[]>(stage2Bytes, stage3Bytes)

type BootstrapNatively(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    member _.``forgc compiled by itself natively reaches a fixpoint``() =
        // arrange
        let stage2 = workDir "bootstrap-llvm-stage2"
        let stage3 = workDir "bootstrap-llvm-stage3"
        let _, err2, code2, _ =
            runIn repoRoot "dotnet" [ forgcDll.Force(); "build"; forgcSource; "-I"; "lib"; "-o"; stage2; "--target"; "llvm"; "--runtime"; llvmRuntime ] ""
        Assert.True((code2 = 0), err2)

        match llvmProgram stage2 with
        | None -> output.WriteLine "clang is not installed; skipped."
        | Some native ->
            // act
            let _, err3, code3, _ =
                runIn repoRoot native [ "build"; forgcSource; "-I"; "lib"; "-o"; stage3; "--target"; "llvm"; "--runtime"; llvmRuntime; "--emit-ll" ] ""

            // assert
            Assert.True((code3 = 0), err3)
            let stage2Text = File.ReadAllText(Path.Combine(stage2, "Forgc.ll"))
            let stage3Text = File.ReadAllText(Path.Combine(stage3, "Forgc.ll"))
            Assert.True((stage2Text = stage3Text), "The native forgc gives a different Forgc.ll than forgc on .NET.")

type ForgcErrors() =
    static member Files =
        Array.append (Directory.GetFiles("tests/errors", "*.forg")) (Directory.GetFiles("tests/wit/errors", "*.forg"))
        |> Array.sort
        |> Array.map (fun f -> [| box (f.Replace('\\', '/')) |])

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc check reports the golden diagnostics``(file: string) =
        // arrange
        let firstLine = File.ReadLines(file) |> Seq.head
        let target = if firstLine.StartsWith "# target:" then [ "--target"; firstLine.Substring(9).Trim() ] else []

        // act
        let _, err, code, _ = (runForgcWith "dotnet" ([ "check"; file; "-I"; "lib" ] @ target)).Value

        // assert
        let expected = normalize (File.ReadAllText(Path.ChangeExtension(file, ".txt")))
        let lines = (normalize err).Split('\n')
        let withoutSummary = lines |> Array.filter (fun l -> not (l.StartsWith "Found ")) |> String.concat "\n"
        Assert.Equal(expected, normalize withoutSummary)

let private programFiles () =
    Directory.GetFiles("tests/programs", "*.forg") |> Array.sort |> Array.map (fun f -> [| box (f.Replace('\\', '/')) |])

let private forgcProgramPrintsGolden (output: Xunit.Abstractions.ITestOutputHelper) (file: string) (host: string) =
    // arrange
    let name = Path.GetFileNameWithoutExtension file
    let target, kind =
        match host with
        | "dotnet" -> [ "--runtime"; runtimeDll ], host
        | "llvm" -> [ "--target"; "llvm"; "--runtime"; llvmRuntime ], host
        | _ -> [ "--target"; "wasm" ], "wasm"
    let built, err, code = builtOnce ("forgc-program-" + name + "-" + kind) (fun out -> [ "build"; file; "-I"; "lib"; "-o"; out ] @ target)
    let out = if kind = "wasm" then copyOf built ("forgc-program-" + name + "-" + host) else built
    let notAvailable =
        host <> "dotnet"
        && (err.Contains "NOT ON THIS TARGET" || err.Contains "NOT AVAILABLE ON WASM" || (host = "llvm" && err.Contains "NOT AVAILABLE ON LLVM"))
    Assert.True((code = 0 || notAvailable), err)
    let input = Path.ChangeExtension(file, ".in")
    let stdin = if File.Exists input then Some(File.ReadAllText input) else None

    let runBuilt () =
        match host with
        | "dotnet" ->
            let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
            let output, runErr, runCode, _ = runIn out "dotnet" [ dll ] (defaultArg stdin "")
            Some(output, runErr, runCode)
        | "llvm" ->
            match llvmProgram out with
            | Some program ->
                let output, runErr, runCode, _ = runIn out program [] (defaultArg stdin "")
                Some(output, runErr, runCode)
            | None ->
                output.WriteLine "clang is not installed; skipped."
                None
        | _ -> runWasm host (Directory.GetFiles(out, "*.wasm") |> Array.exactlyOne) stdin

    // act
    match (if notAvailable then None else runBuilt ()) with
    | None -> ()
    | Some(output, runErr, runCode) ->
        // assert
        Assert.True((runCode = 0), runErr)
        let specific = Path.ChangeExtension(file, (if host = "llvm" then ".llvm.out" else ".wasi.out"))
        let golden = if host <> "dotnet" && File.Exists specific then specific else Path.ChangeExtension(file, ".out")
        Assert.Equal(normalize (File.ReadAllText golden), normalize output)

type ForgcProgramsOnWasmtime(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Cases = programFiles ()

    [<Theory>]
    [<MemberData("Cases")>]
    member _.``a program built by forgc prints its golden output``(file: string) = forgcProgramPrintsGolden output file "wasmtime"

type ForgcProgramsOnNode(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Cases = programFiles ()

    [<Theory>]
    [<MemberData("Cases")>]
    member _.``a program built by forgc prints its golden output``(file: string) = forgcProgramPrintsGolden output file "node"

type ForgcProgramsNatively(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Cases = programFiles ()

    [<Theory>]
    [<MemberData("Cases")>]
    member _.``a program built by forgc prints its golden output``(file: string) = forgcProgramPrintsGolden output file "llvm"

type ForgcPrograms(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Cases = programFiles ()

    [<Theory>]
    [<MemberData("Cases")>]
    member _.``a program built by forgc prints its golden output``(file: string) = forgcProgramPrintsGolden output file "dotnet"

    [<Fact>]
    member _.``forgc leaves out definitions that main does not reach``() =
        // arrange
        let out = workDir "forgc-dead-code-dotnet"

        // act
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/programs/deadcode.forg"; "-I"; "lib"; "-o"; out; "--runtime"; runtimeDll ]).Value

        // assert
        Assert.True((code = 0), err)
        let names = Text.Encoding.ASCII.GetString(File.ReadAllBytes(Path.Combine(out, "DeadCode.dll")))
        Assert.Contains("G_main", names)
        Assert.DoesNotContain("homeFolder", names)

    [<Fact>]
    member _.``an unused definition that wasm cannot run does not stop a wasm build``() =
        // arrange
        let out = workDir "forgc-dead-code-wasm"

        // act
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/programs/deadcode.forg"; "-I"; "lib"; "-o"; out; "--target"; "wasm" ]).Value

        // assert
        Assert.True((code = 0), err)

let private forgcPage (file: string) (name: string) =
    let out, err, code = builtOnce ("forgc-page-" + name) (fun out -> [ "build"; file; "-I"; "lib"; "--target"; "browser"; "-o"; out ])
    if code = 0 then Ok(Directory.GetFiles(out, "*.wasm") |> Array.exactlyOne) else Error err

let private pageOutput (out: string, err: string, code: int) =
    let err = if err = "" then "" else "-- stderr --\n" + err
    out + err, code

let private withAndWithoutJspi (names: obj array seq) =
    names |> Seq.collect (fun n -> [ [| n[0]; box true |]; [| n[0]; box false |] ])

let private harnessFor (jspi: bool) = if jspi then [] else [ "--no-jspi" ]

let private pageSources () =
    [ for folder in [ "browser"; "pages" ] do
          for f in Directory.GetFiles(dir folder, "*.forg") |> Array.sort -> [| box (folder + "/" + Path.GetFileNameWithoutExtension f) |] ]

type ForgcBrowser(output: Xunit.Abstractions.ITestOutputHelper) =
    static member Names = withAndWithoutJspi (pageSources ())
    static member ErrorNames = sources "pages/errors"

    [<Theory>]
    [<MemberData("ErrorNames")>]
    member _.``forgc check reports the golden diagnostics of a page``(name: string) =
        // arrange
        let file = Path.Combine(dir "pages", "errors", name + ".forg")

        // act
        let _, err, _, _ = (runForgcWith "dotnet" [ "check"; relative file; "-I"; "lib"; "--target"; "browser" ]).Value

        // assert
        let withoutSummary = (normalize err).Split('\n') |> Array.filter (fun l -> not (l.StartsWith "Found ")) |> String.concat "\n"
        Assert.Equal(normalize (File.ReadAllText(Path.ChangeExtension(file, ".txt"))), normalize withoutSummary)

    [<Theory>]
    [<MemberData("Names")>]
    member _.``a page built by forgc matches golden file``(name: string, jspi: bool) =
        // arrange
        let file = Path.Combine(repoRoot, "tests", name + ".forg")
        let events = Path.ChangeExtension(file, ".events")

        // act
        match forgcPage file (name.Replace('/', '-')) with
        | Error err -> failwithf "forgc did not build %s for the browser:\n%s" name err
        | Ok wasm ->
            match runPageWith (harnessFor jspi) wasm (if File.Exists events then events else "") with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some result ->
                let text, code = pageOutput result

                // assert
                Assert.True((code = 0), text)
                golden (Path.ChangeExtension(file, ".out")) text

    [<Fact>]
    member _.``the effect graph viewer built by forgc shows a pasted graph``() =
        // act
        match forgcPage "tools/graph/Viewer.forg" "graph-viewer" with
        | Error err -> failwithf "forgc did not build the viewer:\n%s" err
        | Ok wasm ->
            match runPage wasm (Path.GetFullPath "tests/graph/viewer.events") with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some(out, err, code) ->

                // assert
                Assert.True((code = 0), err)
                golden (Path.GetFullPath "tests/graph/viewer.out") out

type ForgcBrowserPrograms(output: Xunit.Abstractions.ITestOutputHelper) =
    static member ProgramNames = withAndWithoutJspi (sources "programs")

    [<Theory>]
    [<MemberData("ProgramNames")>]
    member _.``program output in a page built by forgc matches golden file``(name: string, jspi: bool) =
        // arrange
        let file = Path.Combine(dir "programs", name + ".forg")

        // act
        match forgcPage file ("program-" + name) with
        | Error err when err.Contains "NOT AVAILABLE ON WASM" || err.Contains "NOT ON THIS TARGET" ->
            output.WriteLine(sprintf "%s uses things a page does not have; skipped." name)
        | Error err -> failwithf "forgc did not build %s for the browser:\n%s" name err
        | Ok wasm ->
            match runPageWith (harnessFor jspi) wasm "--no-page" with
            | None -> output.WriteLine "node is not installed; skipped."
            | Some(out, err, code) ->

                // assert
                Assert.True((code = 0), sprintf "%s exited with %d:\n%s" name code err)
                Assert.Equal(normalize (File.ReadAllText(Path.Combine(dir "programs", name + ".out"))), normalize out)

type ServedByWasmtime(output: Xunit.Abstractions.ITestOutputHelper) =
    let port = 18768

    let serving (wasm: string) (exe: string) =
        let psi = ProcessStartInfo(exe)

        for a in [ "serve"; "-S"; "p3,cli"; "-W"; "gc=y,function-references=y,tail-call=y,exceptions=y,component-model-async=y,component-model-async-stackful=y,component-model-more-async-builtins=y"; "--dir"; "."; "--addr"; sprintf "127.0.0.1:%d" port; wasm ] do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- Path.GetDirectoryName wasm
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        psi.RedirectStandardError <- true
        psi

    [<Fact>]
    member _.``lib/Http answers requests in a component under wasmtime serve``() =
        // arrange
        let out = workDir "forgc-http-wasmtime"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/servers/wasi.forg"; "-I"; "lib"; "--target"; "wasm"; "--component"; "--p3"; "-o"; out ]).Value
        Assert.True((code = 0), err)
        let wasm = Directory.GetFiles(out, "*.wasm") |> Array.exactlyOne |> Path.GetFullPath
        File.WriteAllText(Path.Combine(out, "hello.txt"), "hello from a file")
        Directory.CreateDirectory(Path.Combine(out, "public")) |> ignore

        for f in Directory.GetFiles(Path.Combine(dir "servers", "public")) do
            File.Copy(f, Path.Combine(out, "public", Path.GetFileName f), true)

        match findExe "wasmtime" with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some exe ->
            use server = Process.Start(serving wasm exe)
            let printed = Collections.Generic.List<string>()
            server.OutputDataReceived.Add(fun e -> if not (isNull e.Data) then lock printed (fun () -> printed.Add(e.Data.Trim())))
            server.BeginOutputReadLine()
            server.BeginErrorReadLine()

            try
                use client = new System.Net.Http.HttpClient()
                let url (path: string) = sprintf "http://127.0.0.1:%d%s" port path

                let send (request: System.Net.Http.HttpRequestMessage) =
                    let response = client.Send request
                    int response.StatusCode, response.Content.ReadAsStringAsync().Result, response

                let get (path: string) = send (new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url path))

                let post (path: string) (content: System.Net.Http.HttpContent) =
                    let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Post, url path)
                    r.Content <- content
                    send r

                let answer (status, body, _) = status, body

                let rec first attempts =
                    try
                        get "/"
                    with _ when attempts > 0 ->
                        Threading.Thread.Sleep 200
                        first (attempts - 1)

                // act
                let root = first 50
                let visits = [ get "/visits"; get "/visits" ]
                let _, userBody, user = get "/users/42"
                let decoded = [ "/query?a=1&b=x%20y"; "/users/a%2Fb"; "/users/a%252Fb"; "/users/a+b%20c" ] |> List.map (get >> answer)

                let header =
                    let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/header")
                    r.Headers.Add("X-Name", "Ada")
                    send r

                let echo = post "/echo" (new System.Net.Http.StringContent("hæ 😀"))
                let tooLarge = post "/echo" (new System.Net.Http.StringContent(String('a', 2000)))
                let _, _, reversed = post "/reverse" (new System.Net.Http.ByteArrayContent([| 0uy; 255uy; 7uy |]))
                let doubled = post "/double" (new System.Net.Http.StringContent("[1,2,3]"))
                let _, firstSession, sessionResponse = get "/session"

                let secondSession =
                    let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/session")
                    r.Headers.Add("Cookie", (sessionResponse.Headers.GetValues "Set-Cookie" |> Seq.head).Split(';').[0])
                    send r

                let events =
                    let started = Stopwatch.StartNew()
                    use ownConnection = new System.Net.Http.HttpClient()
                    use request = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/events")
                    use response = ownConnection.Send(request, System.Net.Http.HttpCompletionOption.ResponseHeadersRead)
                    use reader = new StreamReader(response.Content.ReadAsStream())
                    let first = reader.ReadLine()
                    let firstAt = started.ElapsedMilliseconds
                    let rest = reader.ReadToEnd()
                    response.Content.Headers.ContentType.MediaType, first, firstAt, rest, started.ElapsedMilliseconds

                let others = [ "/count"; "/file"; "/part"; "/ws"; "/nothing"; "/silent" ] |> List.map (get >> answer)
                let _, forbiddenBody, forbidden = get "/forbidden"
                let throughClient = [ "/proxy"; "/proxy-header"; "/refused" ] |> List.map (get >> answer)
                let _, staticBody, staticFile = get "/static/hello.txt"

                let withHeader (name: string) (value: string) =
                    let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url "/static/hello.txt")
                    r.Headers.TryAddWithoutValidation(name, value) |> ignore
                    send r

                let notModified, _, _ = withHeader "If-None-Match" staticFile.Headers.ETag.Tag
                let binaryFile = client.GetByteArrayAsync(url "/static/data.bin").Result
                let headStatus, headBody, headResponse = send (new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Head, url "/static/hello.txt"))
                let outside, _, _ = get "/static/..%2Fhello.txt"
                let partStatus, partBody, part = withHeader "Range" "bytes=1-2"
                let pastEndStatus, _, pastEnd = withHeader "Range" "bytes=100-"
                let clock = Stopwatch.StartNew()
                let slow = get "/slow"
                let slowTook = clock.Elapsed

                // assert
                Assert.Equal((200, "Hei fra forg"), answer root)
                Assert.Equal<(int * string) list>([ 200, "visitor 1"; 200, "visitor 2" ], List.map answer visits)
                Assert.Equal("user 42", userBody)
                Assert.Equal("application/json", user.Content.Headers.ContentType.MediaType)
                Assert.Equal("yes", user.Headers.GetValues "X-Forg" |> Seq.head)
                Assert.Equal<(int * string) list>([ 200, "a=1,b=x y"; 200, "user a/b"; 200, "user a/b"; 200, "user a+b c" ], decoded)
                Assert.Equal((200, "Ada"), answer header)
                Assert.Equal((200, "echo: hæ 😀"), answer echo)
                Assert.Equal((413, "The body is larger than 1000 bytes."), answer tooLarge)
                Assert.Equal<byte[]>([| 7uy; 255uy; 0uy |], reversed.Content.ReadAsByteArrayAsync().Result)
                Assert.Equal((200, "[2,4,6]"), answer doubled)
                Assert.Equal("session 1, id of 32", firstSession)
                Assert.Equal((200, "session 2, id of 32"), answer secondSession)

                Assert.Equal<(int * string) list>(
                    [ 200, "1 2 3"; 200, "hello from a file"; 206, "el"; 426, "Upgrade Required"; 404, "Not Found"; 500, "The handler did not respond." ],
                    others
                )

                Assert.Equal(("kept", "yes"), (forbiddenBody, forbidden.Headers.GetValues "X-Kept" |> Seq.head))

                Assert.Equal<(int * string) list>(
                    [ 200, "proxied 200: echo: via the client"
                      200, "header client, type Just \"text/plain; charset=utf-8\""
                      502, "The request failed: connection-refused" ],
                    throughClient
                )
                Assert.Equal("Hello from a file ✓\n", staticBody)
                Assert.Equal("text/plain", staticFile.Content.Headers.ContentType.MediaType)
                Assert.Equal(Nullable 22L, staticFile.Content.Headers.ContentLength)
                Assert.True(staticFile.Content.Headers.LastModified.HasValue, "a file should have Last-Modified")
                Assert.Equal<string seq>([ "bytes" ], staticFile.Headers.GetValues "Accept-Ranges")
                Assert.Equal(304, notModified)
                Assert.Equal<byte[]>([| 0uy; 255uy; 16uy; 128uy |], binaryFile)
                Assert.Equal((200, "", Nullable 22L), (headStatus, headBody, headResponse.Content.Headers.ContentLength))
                Assert.Equal(404, outside)
                Assert.Equal((206, "el", "bytes 1-2/22"), (partStatus, partBody, part.Content.Headers.ContentRange.ToString()))
                Assert.Equal((416, "bytes */22"), (pastEndStatus, pastEnd.Content.Headers.ContentRange.ToString()))

                let eventType, firstEvent, firstAt, restOfEvents, eventsDone = events
                Assert.Equal(("text/event-stream", "data: one"), (eventType, firstEvent))
                Assert.Equal("\nevent: note\nid: 2\ndata: two\ndata: lines\n\n", restOfEvents.Replace("\r", ""))
                Assert.True(eventsDone - firstAt >= 300L, sprintf "the first event came at %d ms and the stream ended at %d ms" firstAt eventsDone)
                Assert.Equal((503, "The request was cancelled before it was answered."), answer slow)
                Assert.True(slowTook.TotalMilliseconds < 2800.0, sprintf "the slow request was answered after %.0f ms" slowTook.TotalMilliseconds)
                Threading.Thread.Sleep 300
                Assert.Contains(printed, fun (l: string) -> l.EndsWith "cancelled slow")
                Assert.DoesNotContain(printed, fun (l: string) -> l.EndsWith "slow finished")
            finally
                server.Kill()

[<Xunit.Collection("Http servers on port 18766")>]
type ForgcServers() =
    let build (work: string) (args: string list) =
        let out = workDir work
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; relative httpServerSource; "-I"; "lib"; "-o"; out ] @ args)).Value
        Assert.True((code = 0), err)
        out

    [<Fact>]
    member _.``lib/Http built by forgc serves real requests on ASP.NET Core``() =
        let out = build "forgc-http-server" [ "--runtime"; runtimeDll ]
        let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne

        exerciseHttpServer (fun () ->
            let psi = ProcessStartInfo("dotnet")
            psi.ArgumentList.Add dll
            psi)

    [<Fact>]
    member _.``lib/Http built by forgc serves the same requests on Node``() =
        let out = build "forgc-http-server-node" [ "--target"; "wasm"; "--host"; "node" ]

        match findExe "node" with
        | None -> ()
        | Some node ->
            exerciseHttpServer (fun () ->
                let psi = ProcessStartInfo(node)
                psi.ArgumentList.Add "--no-warnings"
                psi.ArgumentList.Add(Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne)
                psi)

    [<Fact>]
    member _.``lib/Http on Node closes open TLS connections after shutdownTimeout``() =
        let out = build "forgc-http-server-node-h2" [ "--target"; "wasm"; "--host"; "node" ]

        match findExe "node" with
        | None -> ()
        | Some node ->
            // arrange
            let certPath, keyPath = selfSignedCertificate ()
            let psi = ProcessStartInfo(node)

            for a in [ "--no-warnings"; Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne; certPath; keyPath ] do
                psi.ArgumentList.Add a

            psi.UseShellExecute <- false
            psi.RedirectStandardOutput <- true
            psi.RedirectStandardError <- true
            use server = Process.Start(limit psi)
            let output = server.StandardOutput.ReadToEndAsync()
            let errors = server.StandardError.ReadToEndAsync()

            try
                use handler = new System.Net.Http.SocketsHttpHandler()
                handler.SslOptions.RemoteCertificateValidationCallback <- (fun _ _ _ _ -> true)
                use client = new System.Net.Http.HttpClient(handler)
                client.Timeout <- Threading.Timeout.InfiniteTimeSpan

                let overTls (version: Version) (path: string) =
                    let r = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, "https://localhost:18767" + path)
                    r.Version <- version
                    r.VersionPolicy <- System.Net.Http.HttpVersionPolicy.RequestVersionExact
                    client.SendAsync r

                let rec first attempts =
                    try
                        (overTls (Version(2, 0)) "/").Result.Version
                    with _ when attempts > 0 ->
                        Threading.Thread.Sleep 200
                        first (attempts - 1)

                let version = first 50
                let held = [ overTls (Version(2, 0)) "/hold"; overTls (Version(1, 1)) "/hold" ]
                Threading.Thread.Sleep 300

                // act
                let clock = Stopwatch.StartNew()
                Process.Start("kill", [ "-TERM"; string server.Id ]).WaitForExit()
                let stopped = server.WaitForExit 9000
                let stoppedAfter = clock.Elapsed
                let closed (request: Threading.Tasks.Task<System.Net.Http.HttpResponseMessage>) =
                    try
                        request.Wait 2000 |> ignore
                        request.IsFaulted
                    with _ ->
                        true

                // assert
                Assert.Equal(Version(2, 0), version)
                Assert.True(stopped, "the server should stop within 9 s of SIGTERM")
                Assert.Equal("", errors.Result)
                Assert.True(stoppedAfter.TotalMilliseconds >= 4500.0, sprintf "the server stopped after %.0f ms, before shutdownTimeout" stoppedAfter.TotalMilliseconds)
                Assert.Equal<bool list>([ true; true ], held |> List.map closed)
                Assert.Equal("stopped", output.Result.Trim())
            finally
                server.Kill()

    [<Fact>]
    member _.``JavaScript imports built by forgc print the golden output on Node``() =
        // arrange
        let out = workDir "forgc-jsimport"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/node/jsimport.forg"; "-I"; "lib"; "--target"; "wasm"; "--host"; "node"; "-o"; out ]).Value
        Assert.True((code = 0), err)

        match findExe "node" with
        | None -> ()
        | Some node ->
            // act
            let output, runErr, runCode, _ = runIn out node [ "--no-warnings"; Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne ] ""

            // assert
            Assert.True((runCode = 0), runErr)
            Assert.Equal(normalize (File.ReadAllText "tests/node/jsimport.out"), normalize output)

type ForgcProcessesOnNode(output: Xunit.Abstractions.ITestOutputHelper) =
    [<Fact>]
    member _.``lib/Command built by forgc runs programs on Node``() =
        // arrange
        let out = workDir "forgc-command-node"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/programs/command.forg"; "-I"; "lib"; "--target"; "wasm"; "--host"; "node"; "-o"; out ]).Value
        Assert.True((code = 0), err)

        match findExe "node" with
        | None -> output.WriteLine "node is not installed; skipped."
        | Some node ->
            // act
            let printed, runErr, runCode, _ = runIn out node [ "--no-warnings"; Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne ] ""

            // assert
            Assert.True((runCode = 0), runErr)
            Assert.Equal(normalize (File.ReadAllText "tests/programs/command.out"), normalize printed)

    [<Fact>]
    member _.``forgc on Node links a native program with clang``() =
        // arrange
        let compiler = workDir "forgc-on-node"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; forgcSource; "-I"; "lib"; "--target"; "wasm"; "--host"; "node"; "-o"; compiler ]).Value
        Assert.True((code = 0), err)
        let out = workDir "forgc-on-node-llvm"

        match findExe "node" with
        | None -> output.WriteLine "node is not installed; skipped."
        | Some node ->
            // act
            let root = Path.GetPathRoot repoRoot
            let fromRoot (path: string) = Path.GetRelativePath(root, path)

            let _, buildErr, buildCode, _ =
                runIn root node [ "--no-warnings"; Path.Combine(compiler, "Forgc.mjs"); "build"; fromRoot (Path.Combine(dir "programs", "barrier.forg"))
                                  "-I"; fromRoot (Path.Combine(repoRoot, "lib")); "-o"; fromRoot out; "--target"; "llvm"; "--runtime"; fromRoot llvmRuntime ] ""

            // assert
            Assert.True((buildCode = 0), buildErr)

            match llvmProgram out with
            | None -> output.WriteLine "clang is not installed; skipped."
            | Some native ->
                let printed, runErr, runCode, _ = runIn out native [] ""
                Assert.True((runCode = 0), runErr)
                Assert.Equal(normalize (File.ReadAllText "tests/programs/barrier.out"), normalize printed)

let private echoServer (port: int) =
    let listener = new Net.HttpListener()
    listener.Prefixes.Add(sprintf "http://127.0.0.1:%d/" port)
    listener.Start()

    let answer (ctx: Net.HttpListenerContext) =
        let req = ctx.Request
        use reader = new StreamReader(req.InputStream, Text.Encoding.UTF8)
        let body = reader.ReadToEnd()
        let shown (name: string) = match req.Headers[name] with null -> "-" | v -> v
        let path = req.Url.AbsolutePath

        let status, text =
            match path with
            | "/missing" -> 404, "not here"
            | "/double" -> 200, Text.Json.JsonSerializer.Serialize(Text.Json.JsonSerializer.Deserialize<int[]> body |> Array.map (fun n -> n * 2))
            | _ -> 200, sprintf "%s %s body=%s x-name=%s content-type=%s" req.HttpMethod path body (shown "X-Name") (shown "Content-Type")

        let bytes = Text.Encoding.UTF8.GetBytes text
        ctx.Response.StatusCode <- status
        ctx.Response.ContentLength64 <- int64 bytes.Length
        ctx.Response.OutputStream.Write(bytes, 0, bytes.Length)
        ctx.Response.Close()

    let serve () =
        try
            while listener.IsListening do
                answer (listener.GetContext())
        with _ -> ()

    Threading.Thread(serve, IsBackground = true).Start()

    { new IDisposable with
        member _.Dispose() = listener.Stop() }

type ForgcClients() =
    static member Hosts = [ [| box "dotnet" |]; [| box "node" |] ]

    [<Theory>]
    [<MemberData("Hosts")>]
    member _.``Http.Client built by forgc sends real requests``(host: string) =
        // arrange
        let out = workDir ("forgc-http-client-" + host)
        let target = if host = "dotnet" then [ "--runtime"; runtimeDll ] else [ "--target"; "wasm"; "--host"; "node" ]
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; "tests/clients/httpclient.forg"; "-I"; "lib"; "-o"; out ] @ target)).Value
        Assert.True((code = 0), err)
        let port = if host = "dotnet" then 18796 else 18797
        use _server = echoServer port
        let url = sprintf "http://127.0.0.1:%d" port

        let run =
            if host = "dotnet" then Some(runIn out "dotnet" [ Path.Combine(out, "Fetcher.dll"); url ] "")
            else findExe "node" |> Option.map (fun node -> runIn out node [ "--no-warnings"; Path.Combine(out, "Fetcher.mjs"); url ] "")

        match run with
        | None -> ()
        | Some(output, runErr, runCode, _) ->
            // assert
            Assert.True((runCode = 0), runErr)
            golden (Path.GetFullPath "tests/clients/httpclient.out") output

type ForgcInterop() =
    let onDotnet (name: string) =
        let out = workDir ("forgc-interop-" + name + "-dotnet")
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/interop/" + name + ".forg"; "-I"; "lib"; "--runtime"; runtimeDll; "-o"; out ]).Value
        Assert.True((code = 0), err)
        let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
        let output, runErr, runCode, _ = runIn out "dotnet" [ dll ] ""
        Assert.True((runCode = 0), runErr)
        output

    let onNode (name: string) =
        let out = workDir ("forgc-interop-" + name + "-node")
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/interop/" + name + ".forg"; "-I"; "lib"; "--target"; "wasm"; "--host"; "node"; "-o"; out ]).Value
        Assert.True((code = 0), err)

        findExe "node"
        |> Option.map (fun node ->
            let output, runErr, runCode, _ = runIn out node [ "--no-warnings"; Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne ] ""
            Assert.True((runCode = 0), runErr)
            output)

    [<Fact>]
    member _.``Jwt checks tokens, keys and claims on .NET``() =
        // act
        let output = onDotnet "jwt"

        // assert
        Assert.Equal(normalize (File.ReadAllText "tests/interop/jwt.out"), normalize output)

    [<Fact>]
    member _.``Jwt checks tokens, keys and claims on Node``() =
        // act
        match onNode "jwt" with
        | None -> ()
        | Some output ->
            // assert
            Assert.Equal(normalize (File.ReadAllText "tests/interop/jwt.out"), normalize output)

    [<Fact>]
    member _.``Crypto gives the same hashes, signature checks and password hashes on .NET``() =
        // act
        let output = onDotnet "crypto"

        // assert
        Assert.Equal(normalize (File.ReadAllText "tests/interop/crypto.out"), normalize output)

    [<Fact>]
    member _.``Crypto gives the same hashes, signature checks and password hashes on Node``() =
        // act
        match onNode "crypto" with
        | None -> ()
        | Some output ->
            // assert
            Assert.Equal(normalize (File.ReadAllText "tests/interop/crypto.out"), normalize output)

    [<Fact>]
    member _.``Bytes cross the .NET boundary as byte arrays``() =
        // arrange
        let out = workDir "forgc-interop-bytes-dotnet"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/interop/bytes.dotnet.forg"; "-I"; "lib"; "--runtime"; runtimeDll; "-o"; out ]).Value
        Assert.True((code = 0), err)
        let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne

        // act
        let output, runErr, runCode, _ = runIn out "dotnet" [ dll ] ""

        // assert
        Assert.True((runCode = 0), runErr)
        Assert.Equal(normalize (File.ReadAllText "tests/interop/bytes.dotnet.out"), normalize output)

    [<Fact>]
    member _.``Bytes cross the JavaScript boundary as Uint8Arrays``() =
        // arrange
        let out = workDir "forgc-interop-bytes-node"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/interop/bytes.node.forg"; "-I"; "lib"; "--target"; "wasm"; "--host"; "node"; "-o"; out ]).Value
        Assert.True((code = 0), err)

        match findExe "node" with
        | None -> ()
        | Some node ->
            // act
            let output, runErr, runCode, _ = runIn out node [ "--no-warnings"; Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne ] ""

            // assert
            Assert.True((runCode = 0), runErr)
            Assert.Equal(normalize (File.ReadAllText "tests/interop/bytes.node.out"), normalize output)

/// A small OpenID provider on port 18769 that signs ID tokens with a key of its own.
let private runProvider (stop: Threading.CancellationToken) =
    let rsa = Security.Cryptography.RSA.Create 2048
    let parameters = rsa.ExportParameters false
    let b64 (bytes: byte[]) = Convert.ToBase64String(bytes).TrimEnd('=').Replace('+', '-').Replace('/', '_')
    let issuer = "http://localhost:18769"
    let pending = Collections.Concurrent.ConcurrentDictionary<string, string * string * string>()
    let listener = new Net.HttpListener()
    listener.Prefixes.Add(issuer + "/")
    listener.Start()

    let sign (claims: string) =
        let input = b64 (Text.Encoding.UTF8.GetBytes """{"alg":"RS256","kid":"k1","typ":"JWT"}""") + "." + b64 (Text.Encoding.UTF8.GetBytes claims)
        let signature = rsa.SignData(Text.Encoding.UTF8.GetBytes input, Security.Cryptography.HashAlgorithmName.SHA256, Security.Cryptography.RSASignaturePadding.Pkcs1)
        input + "." + b64 signature

    let answer (ctx: Net.HttpListenerContext) (status: int) (body: string) =
        ctx.Response.StatusCode <- status
        ctx.Response.ContentType <- "application/json"
        let bytes = Text.Encoding.UTF8.GetBytes body
        ctx.Response.OutputStream.Write(bytes, 0, bytes.Length)
        ctx.Response.Close()

    let handle (ctx: Net.HttpListenerContext) =
        let q = ctx.Request.QueryString
        match ctx.Request.Url.AbsolutePath with
        | "/.well-known/openid-configuration" ->
            answer ctx 200 (sprintf """{"issuer":"%s","authorization_endpoint":"%s/authorize","token_endpoint":"%s/token","jwks_uri":"%s/jwks"}""" issuer issuer issuer issuer)
        | "/jwks" ->
            answer ctx 200 (sprintf """{"keys":[{"kty":"RSA","kid":"k1","use":"sig","n":"%s","e":"%s"}]}""" (b64 parameters.Modulus) (b64 parameters.Exponent))
        | "/authorize" ->
            let code = Guid.NewGuid().ToString "N"
            pending[code] <- (q["nonce"], q["code_challenge"], q["client_id"])
            ctx.Response.StatusCode <- 302
            ctx.Response.RedirectLocation <- sprintf "%s?code=%s&state=%s" q["redirect_uri"] code (Uri.EscapeDataString q["state"])
            ctx.Response.Close()
        | "/token" ->
            use reader = new IO.StreamReader(ctx.Request.InputStream)
            let form = Web.HttpUtility.ParseQueryString(reader.ReadToEnd())
            match pending.TryRemove form["code"] with
            | true, (nonce, challenge, clientId) when
                b64 (Security.Cryptography.SHA256.HashData(Text.Encoding.UTF8.GetBytes form["code_verifier"])) = challenge
                && form["client_secret"] = "app-secret" && clientId = "forg-app" ->
                let exp = DateTimeOffset.UtcNow.AddMinutes(5.0).ToUnixTimeSeconds()
                let claims = sprintf """{"iss":"%s","aud":"forg-app","sub":"ada","email":"ada@example.com","exp":%d,"nonce":"%s"}""" issuer exp nonce
                answer ctx 200 (sprintf """{"access_token":"x","token_type":"Bearer","id_token":"%s"}""" (sign claims))
            | _ -> answer ctx 400 """{"error":"invalid_grant"}"""
        | _ -> answer ctx 404 "{}"

    let loop =
        Threading.Tasks.Task.Run(fun () ->
            while not stop.IsCancellationRequested do
                try
                    handle (listener.GetContext())
                with _ ->
                    ())

    stop.Register(fun () -> listener.Stop()) |> ignore
    loop

let private exerciseOidc (serverProcess: unit -> ProcessStartInfo) =
    // arrange
    use stop = new Threading.CancellationTokenSource()
    let provider = runProvider stop.Token
    let psi = limit (serverProcess ())
    psi.ArgumentList.Add "http://localhost:18769"
    psi.UseShellExecute <- false
    psi.RedirectStandardOutput <- true
    psi.RedirectStandardError <- true
    use server = Process.Start psi
    let errors = server.StandardError.ReadToEndAsync()

    try
        use handler = new Net.Http.HttpClientHandler(CookieContainer = Net.CookieContainer(), AllowAutoRedirect = true)
        use client = new Net.Http.HttpClient(handler)

        let rec first attempts =
            try
                client.GetAsync("http://localhost:18768/me").Result
            with _ when attempts > 0 ->
                Threading.Thread.Sleep 200
                first (attempts - 1)

        // act
        let me = first 50
        let again = client.GetAsync("http://localhost:18768/me").Result
        let noRedirects = new Net.Http.HttpClient(new Net.Http.HttpClientHandler(AllowAutoRedirect = false))
        let stranger = noRedirects.GetAsync("http://localhost:18768/me").Result
        let forged = noRedirects.GetAsync("http://localhost:18768/callback?code=x&state=y").Result

        // assert
        Assert.False(server.HasExited, "the server stopped")
        Assert.Equal((200, "hello ada ada@example.com"), (int me.StatusCode, me.Content.ReadAsStringAsync().Result))
        Assert.Equal("http://localhost:18768/me", string me.RequestMessage.RequestUri)
        Assert.Equal((200, "hello ada ada@example.com"), (int again.StatusCode, again.Content.ReadAsStringAsync().Result))
        Assert.Equal(302, int stranger.StatusCode)
        Assert.StartsWith("http://localhost:18769/authorize?response_type=code&client_id=forg-app", string stranger.Headers.Location)
        Assert.Contains("code_challenge_method=S256", string stranger.Headers.Location)
        Assert.Equal(400, int forged.StatusCode)
    finally
        server.Kill()
        stop.Cancel()
        provider.Wait 2000 |> ignore
        errors.Wait 2000 |> ignore

[<Xunit.Collection("OpenID on ports 18768 and 18769")>]
type ForgcOidc() =
    let build (work: string) (args: string list) =
        let out = workDir work
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; "tests/servers/oidc.forg"; "-I"; "lib"; "-o"; out ] @ args)).Value
        Assert.True((code = 0), err)
        out

    [<Fact>]
    member _.``Http.Oidc logs in against a provider on ASP.NET Core``() =
        let out = build "forgc-oidc-dotnet" [ "--runtime"; runtimeDll ]
        let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne

        exerciseOidc (fun () ->
            let psi = ProcessStartInfo("dotnet")
            psi.ArgumentList.Add dll
            psi)

    [<Fact>]
    member _.``Http.Oidc logs in against a provider on Node``() =
        let out = build "forgc-oidc-node" [ "--target"; "wasm"; "--host"; "node" ]

        match findExe "node" with
        | None -> ()
        | Some node ->
            exerciseOidc (fun () ->
                let psi = ProcessStartInfo(node)
                psi.ArgumentList.Add "--no-warnings"
                psi.ArgumentList.Add(Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne)
                psi)

let private withHookServer (psi: ProcessStartInfo) (check: Net.Http.HttpClient -> unit) =
    let started = limit psi
    started.UseShellExecute <- false
    started.RedirectStandardOutput <- true
    started.RedirectStandardError <- true
    use server = Process.Start started
    let output = server.StandardOutput.ReadToEndAsync()

    try
        use client = new Net.Http.HttpClient()

        let rec ready attempts =
            try
                client.GetAsync("http://localhost:18771/").Result |> ignore
            with _ when attempts > 0 ->
                Threading.Thread.Sleep 200
                ready (attempts - 1)

        ready 50
        check client
    finally
        server.Kill()
        output.Wait 2000 |> ignore

    output.Result

[<Xunit.Collection("Layer 3 hooks on port 18771")>]
type ForgcHooks() =
    let build (file: string) (work: string) (args: string list) =
        let out = workDir work
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; file; "-I"; "lib"; "-o"; out ] @ args)).Value
        Assert.True((code = 0), err)
        out

    [<Fact>]
    member _.``Http.serveOnDotnet runs the builder and app hooks``() =
        // arrange
        let out = build "tests/servers/hooks.dotnet.forg" "forgc-hooks-dotnet" [ "--runtime"; runtimeDll ]
        let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        let mutable body = ""

        // act
        let output = withHookServer psi (fun client -> body <- client.GetStringAsync("http://localhost:18771/base/x/y").Result)

        // assert
        Assert.Equal("path x/y", body)
        Assert.Equal<string list>([ "builder hook"; "app hook" ], output.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> Array.map (fun l -> l.Trim()) |> List.ofArray)

    [<Fact>]
    member _.``Http.serveOnNode runs the server hook``() =
        // arrange
        let out = build "tests/servers/hooks.node.forg" "forgc-hooks-node" [ "--target"; "wasm"; "--host"; "node" ]

        match findExe "node" with
        | None -> ()
        | Some node ->
            let psi = ProcessStartInfo(node)
            psi.ArgumentList.Add "--no-warnings"
            psi.ArgumentList.Add(Directory.GetFiles(out, "*.mjs") |> Array.exactlyOne)
            let mutable plain = ""
            let mutable crowded = 0

            // act
            let output =
                withHookServer psi (fun client ->
                    plain <- client.GetStringAsync("http://localhost:18771/").Result
                    let r = new Net.Http.HttpRequestMessage(Net.Http.HttpMethod.Get, "http://localhost:18771/")
                    for i in 1..8 do
                        r.Headers.Add(sprintf "X-Extra-%d" i, "1")
                    crowded <- int (client.Send r).StatusCode)

            // assert
            Assert.Equal("headers 1", plain)
            Assert.Equal(431, crowded)
            Assert.Equal("server hook", output.Trim())

type ForgcRun() =
    [<Fact>]
    member _.``forgc run builds a program and passes its arguments and exit code``() =
        // arrange
        let file = Path.Combine(workDir "forgc-run-args", "ExitCode.forg")
        File.WriteAllText(file, "ExitCode = module where [\n  main world::World = Process.args (args -> Console.print (show args) wait Process.exit 3) world\n]\n")

        // act
        let out, err, code, _ = (runForgcWith "dotnet" [ "run"; file; "a"; "b"; "--runtime"; runtimeDll ]).Value

        // assert
        Assert.True((code = 3), err)
        Assert.Equal("[\"a\", \"b\"]\n", normalize out)

    [<Fact>]
    member _.``forgc run serves a page``() =
        // arrange
        let exe, args = (forgcCommand "dotnet").Value
        let psi = ProcessStartInfo(exe)

        for a in args @ [ "run"; "tests/browser/counter.forg"; "-I"; "lib"; "--target"; "browser"; "--port"; "18792" ] do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- repoRoot
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        use server = Process.Start psi

        try
            use client = new System.Net.Http.HttpClient()

            let rec get (path: string) attempts =
                try
                    client.GetAsync("http://localhost:18792" + path).Result
                with _ when attempts > 0 ->
                    Threading.Thread.Sleep 300
                    get path (attempts - 1)

            // act
            let page = get "/" 100
            let wasm = get "/Counter.wasm" 0
            let outside = get "/../Forg.sln" 0

            // assert
            Assert.Equal(Net.HttpStatusCode.OK, page.StatusCode)
            Assert.Contains("<div id=\"root\">", page.Content.ReadAsStringAsync().Result)
            Assert.Equal("application/wasm", wasm.Content.Headers.ContentType.MediaType)
            Assert.Equal(Net.HttpStatusCode.NotFound, outside.StatusCode)
        finally
            server.Kill true

let private syntaxFiles (folder: string) =
    Directory.GetFiles(folder, "*.forg")
    |> Array.sort
    |> Array.filter (fun f -> Char.IsLower((Path.GetFileName f).[0]))
    |> Array.map (fun f -> f.Replace('\\', '/'))

type PrintedSource() =
    static let withoutPositions (tree: string) = Regex.Replace(tree, @"@\d+:\d+-\d+:\d+", "")

    static let treeOf (file: string) =
        let trees, _ = (runForgc "dotnet" file).Value
        let start = trees.IndexOf("(file \"" + file + "\"")
        let next = trees.IndexOf("\n(file ", start)
        let tree = if next < 0 then trees.Substring start else trees.Substring(start, next - start)
        withoutPositions (tree.Substring(tree.IndexOf '\n').TrimEnd())

    static member Files =
        filesIn [ "tests/programs"; "tests/servers"; "tests/node"; "compiler"; "lib"; "tests/syntax" ]
        |> List.filter (fun f -> let text = File.ReadAllText f in not (text.Contains "  grammar" || text.Contains "import Family"))
        |> theoryData

    [<Theory>]
    [<MemberData("Files")>]
    member _.``code that forgc prints has the same syntax tree as the original``(file: string) =
        // arrange
        let output, err, code, _ = (runForgcWith "dotnet" [ "expand"; file; "-I"; "lib" ]).Value
        Assert.True((code = 0), err)
        let printed = Path.Combine(workDir ("printed-" + file.Replace('/', '-')), "printed.forg").Replace('\\', '/')
        File.WriteAllText(printed, output)

        // act
        let actual = treeOf printed

        // assert
        Assert.Equal(treeOf file, actual)

type Formatter() =
    static member Files = syntaxFiles "tests/format" |> Array.map (fun f -> [| box f |])

    static member Errors = syntaxFiles "tests/format/errors" |> Array.map (fun f -> [| box f |])

    static member private Format(args: string list) = (runForgcWith "dotnet" ("fmt" :: args @ [ "-I"; "lib"; "-I"; "tests/syntax" ])).Value

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc fmt prints the golden code``(file: string) =
        // act
        let output, err, code, _ = Formatter.Format [ "--stdout"; file ]

        // assert
        Assert.True((code = 0), err)
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".formatted"))) output

    [<Theory>]
    [<MemberData("Files")>]
    member _.``formatted code stays the same when it is formatted again``(file: string) =
        // arrange
        let formatted = Path.ChangeExtension(file, ".formatted")

        // act
        let output, err, code, _ = Formatter.Format [ "--stdout"; formatted ]

        // assert
        Assert.True((code = 0), err)
        Assert.Equal(normalize (File.ReadAllText formatted), normalize output)

    [<Theory>]
    [<MemberData("Errors")>]
    member _.``forgc fmt explains why it cannot format a file``(file: string) =
        // act
        let _, err, code, _ = Formatter.Format [ file ]

        // assert
        Assert.Equal(1, code)
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".txt"))) err

    [<Fact>]
    member _.``forgc fmt rewrites a file in place, and with --check only names it``() =
        // arrange
        let file = Path.Combine(workDir "format-in-place", "Messy.forg")
        File.WriteAllText(file, "Messy = module where [\n  x =    1+2\n]\n")

        // act
        let checkOutput, _, checkCode, _ = Formatter.Format [ "--check"; file ]
        let afterCheck = File.ReadAllText file
        let _, err, code, _ = Formatter.Format [ file ]
        let laterOutput, _, laterCode, _ = Formatter.Format [ "--check"; file ]

        // assert
        Assert.Equal(1, checkCode)
        Assert.Equal(file, checkOutput.Trim())
        Assert.Equal("Messy = module where [\n  x =    1+2\n]\n", afterCheck)
        Assert.True((code = 0), err)
        Assert.Equal("Messy = module where [\n  x = 1 + 2\n]\n", File.ReadAllText file)
        Assert.Equal(0, laterCode)
        Assert.Equal("", laterOutput.Trim())

    [<Fact>]
    member _.``forgc fmt without files formats every module of the project``() =
        // arrange
        let folder = workDir "format-project"
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder, "Project.forg"), "Project = module where [\n  name = \"test/tidy\";\n  version = \"0.1.0\";\n  kind = App;\n  targets = [DotNet];\n  main = \"src/Main.forg\"\n]\n")
        File.WriteAllText(Path.Combine(folder, "src", "Main.forg"), "Main = module where [\n  import Helper;\n  main world::World = Console.print (Helper.shown   3) world\n]\n")
        File.WriteAllText(Path.Combine(folder, "src", "Helper.forg"), "Helper = module where [\n  shown n::Int =    \"{n}\"\n]\n")
        let exe, args = (forgcCommand "dotnet").Value

        // act
        let checkOutput, _, checkCode, _ = runIn folder exe (args @ [ "fmt"; "--check" ]) ""
        let _, err, code, _ = runIn folder exe (args @ [ "fmt" ]) ""
        let laterOutput, _, laterCode, _ = runIn folder exe (args @ [ "fmt"; "--check" ]) ""

        // assert
        Assert.Equal(1, checkCode)
        Assert.Equal("src/Helper.forg\nsrc/Main.forg", (normalize checkOutput).Trim())
        Assert.True((code = 0), err)
        Assert.Equal("Helper = module where [\n  shown n::Int = \"{n}\"\n]\n", File.ReadAllText(Path.Combine(folder, "src", "Helper.forg")))
        Assert.Equal(0, laterCode)
        Assert.Equal("", laterOutput.Trim())

    [<Fact>]
    member _.``forgc fmt can format every file of the compiler and the libraries``() =
        // arrange
        let files =
            [ "compiler"; "lib" ]
            |> List.collect (fun d -> Directory.GetFiles(d, "*.forg", SearchOption.AllDirectories) |> Array.sort |> List.ofArray)
            |> List.map (fun f -> f.Replace('\\', '/'))
            |> List.filter (fun f -> Path.GetFileName f <> "Project.forg")

        // act
        let output, err, _, _ = Formatter.Format("--check" :: "-I" :: "lib" :: files)

        // assert
        Assert.Equal("", err)
        Assert.Equal("", output)

type ParserRecovery() =
    static member Files = syntaxFiles "tests/recovery" |> Array.map (fun f -> [| box f |])

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc check reports every broken definition once``(file: string) =
        // act
        let _, err, code, _ = (runForgcWith "dotnet" [ "check"; file; "-I"; "lib" ]).Value

        // assert
        Assert.Equal(1, code)
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".txt"))) err

type Queries() =
    static member Files =
        Directory.GetFiles("tests/query", "*.queries") |> Array.sort |> Array.map (fun f -> [| box (f.Replace('\\', '/')) |])

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc type and def answer the golden queries``(file: string) =
        // arrange
        let queries = File.ReadAllLines file |> Array.filter (fun l -> l.Trim() <> "")

        // act
        let answers =
            queries
            |> Array.map (fun q ->
                let output, err, _, _ = (runForgcWith "dotnet" (List.ofArray (q.Split ' '))).Value
                "$ forgc " + q + "\n" + output + err)
            |> String.concat ""

        // assert
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".out"))) answers

type LanguageServer() =
    static let frame (body: string) = sprintf "Content-Length: %d\r\n\r\n%s" (Text.Encoding.UTF8.GetByteCount body) body

    static let bodies (output: string) =
        let bytes = Text.Encoding.UTF8.GetBytes output
        let rec find at =
            if at + 4 > bytes.Length then -1
            elif bytes.[at] = 13uy && bytes.[at + 1] = 10uy && bytes.[at + 2] = 13uy && bytes.[at + 3] = 10uy then at
            else find (at + 1)
        let rec next at acc =
            let headerEnd = find at
            if headerEnd < 0 then List.rev acc
            else
                let header = Text.Encoding.UTF8.GetString(bytes, at, headerEnd - at)
                let length = int (header.Split(':').[1].Trim())
                next (headerEnd + 4 + length) (Text.Encoding.UTF8.GetString(bytes, headerEnd + 4, length) :: acc)
        next 0 []

    [<Theory>]
    [<InlineData("dotnet")>]
    [<InlineData("wasmtime")>]
    member _.``forgc lsp answers a scripted session``(host: string) =
      match forgcCommand host with
      | None -> ()
      | Some(exe, args) ->
        // arrange
        let file = Path.GetFullPath "tests/query/shapes.forg"
        let uri = Text.Json.JsonSerializer.Serialize("file://" + file)
        let text = File.ReadAllText file
        let quoted (t: string) = Text.Json.JsonSerializer.Serialize t
        let messages =
            [ """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"capabilities":{}}}"""
              """{"jsonrpc":"2.0","method":"initialized","params":{}}"""
              sprintf """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":%s,"languageId":"forg","version":1,"text":%s}}}""" uri (quoted (text.Replace("side * side", "side * \"x\"")))
              sprintf """{"jsonrpc":"2.0","id":2,"method":"textDocument/definition","params":{"textDocument":{"uri":%s},"position":{"line":9,"character":27}}}""" uri
              sprintf """{"jsonrpc":"2.0","method":"textDocument/didChange","params":{"textDocument":{"uri":%s,"version":2},"contentChanges":[{"text":%s}]}}""" uri (quoted (text.Replace("side * side", "side*side")))
              sprintf """{"jsonrpc":"2.0","id":3,"method":"textDocument/hover","params":{"textDocument":{"uri":%s},"position":{"line":13,"character":26}}}""" uri
              sprintf """{"jsonrpc":"2.0","id":4,"method":"textDocument/formatting","params":{"textDocument":{"uri":%s},"options":{"tabSize":2,"insertSpaces":true}}}""" uri
              sprintf """{"jsonrpc":"2.0","id":7,"method":"textDocument/documentSymbol","params":{"textDocument":{"uri":%s}}}""" uri
              """{"jsonrpc":"2.0","id":5,"method":"workspace/symbol","params":{"query":""}}"""
              """{"jsonrpc":"2.0","id":6,"method":"shutdown"}"""
              """{"jsonrpc":"2.0","method":"exit"}""" ]

        // act
        let output, err, code, _ = runIn repoRoot exe (args @ [ "lsp"; "-I"; "lib" ]) (messages |> List.map frame |> String.concat "")

        // assert
        Assert.True((code = 0), err)
        let answers = bodies output |> List.map (fun b -> b.Replace(repoRoot.TrimEnd('/'), "<root>")) |> String.concat "\n"
        golden (Path.GetFullPath "tests/lsp/session.out") answers

    [<Fact>]
    member _.``forgc lsp in a project folder uses the project's packages and grammar``() =
        // arrange
        let folder = Path.GetFullPath "tests/projects/shop"
        let file = Path.Combine(folder, "src/Main.forg")
        let uri = Text.Json.JsonSerializer.Serialize("file://" + file)
        let messages =
            [ sprintf """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":%s,"capabilities":{}}}""" (Text.Json.JsonSerializer.Serialize("file://" + folder))
              sprintf """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":%s,"languageId":"forg","version":1,"text":%s}}}""" uri (Text.Json.JsonSerializer.Serialize(File.ReadAllText file))
              sprintf """{"jsonrpc":"2.0","id":2,"method":"textDocument/hover","params":{"textDocument":{"uri":%s},"position":{"line":5,"character":46}}}""" uri
              sprintf """{"jsonrpc":"2.0","id":3,"method":"textDocument/definition","params":{"textDocument":{"uri":%s},"position":{"line":9,"character":30}}}""" uri
              """{"jsonrpc":"2.0","id":4,"method":"shutdown"}"""
              """{"jsonrpc":"2.0","method":"exit"}""" ]
        let exe, args = (forgcCommand "dotnet").Value

        // act
        let output, err, code, _ = runIn folder exe (args @ [ "lsp" ]) (messages |> List.map frame |> String.concat "")

        // assert
        Assert.True((code = 0), err)
        let answers = bodies output |> List.map (fun b -> b.Replace(repoRoot.TrimEnd('/'), "<root>")) |> String.concat "\n"
        golden (Path.GetFullPath "tests/lsp/project.out") answers

    [<Fact>]
    member _.``forgc lsp publishes the errors of an imported file under that file``() =
        // arrange
        let folder = workDir "lsp-imported"
        File.WriteAllText(Path.Combine(folder, "Helper.forg"), "Helper = module where [\n  twice n::Int = n * \"two\"\n]\n")
        let main = Path.Combine(folder, "Main.forg")
        let text = "Main = module where [\n  import Helper;\n  main world::World = Console.print \"{Helper.twice 2}\" world\n]\n"
        File.WriteAllText(main, text)
        let uri = Text.Json.JsonSerializer.Serialize("file://" + main)
        let messages =
            [ sprintf """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":%s,"capabilities":{}}}""" (Text.Json.JsonSerializer.Serialize("file://" + folder))
              sprintf """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":%s,"languageId":"forg","version":1,"text":%s}}}""" uri (Text.Json.JsonSerializer.Serialize text)
              """{"jsonrpc":"2.0","id":2,"method":"shutdown"}"""
              """{"jsonrpc":"2.0","method":"exit"}""" ]
        let exe, args = (forgcCommand "dotnet").Value

        // act
        let output, err, code, _ = runIn folder exe (args @ [ "lsp" ]) (messages |> List.map frame |> String.concat "")

        // assert
        Assert.True((code = 0), err)
        let published = bodies output |> List.filter (fun b -> b.Contains "publishDiagnostics")
        let helper = published |> List.filter (fun b -> b.Contains "Helper.forg")
        Assert.Single helper |> ignore
        Assert.Contains("TYPE MISMATCH", helper.Head)
        Assert.Contains("\"line\":1", helper.Head)

    [<Fact>]
    member _.``forgc lsp reports a compile-time test that fails``() =
        // arrange
        let folder = workDir "lsp-tests"
        let main = Path.Combine(folder, "Sums.forg")
        let text = "Sums = module where [\n  add a::Int b::Int = a - b;\n  test \"adding works\" = add 2 3 == 5;\n  main world::World = Console.print \"{add 1 2}\" world\n]\n"
        File.WriteAllText(main, text)
        let uri = Text.Json.JsonSerializer.Serialize("file://" + main)
        let messages =
            [ sprintf """{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"rootUri":%s,"capabilities":{}}}""" (Text.Json.JsonSerializer.Serialize("file://" + folder))
              sprintf """{"jsonrpc":"2.0","method":"textDocument/didOpen","params":{"textDocument":{"uri":%s,"languageId":"forg","version":1,"text":%s}}}""" uri (Text.Json.JsonSerializer.Serialize text)
              """{"jsonrpc":"2.0","id":2,"method":"shutdown"}"""
              """{"jsonrpc":"2.0","method":"exit"}""" ]
        let exe, args = (forgcCommand "dotnet").Value

        // act
        let output, err, code, _ = runIn folder exe (args @ [ "lsp" ]) (messages |> List.map frame |> String.concat "")

        // assert
        Assert.True((code = 0), err)
        let published = bodies output |> List.filter (fun b -> b.Contains "publishDiagnostics") |> String.concat "\n"
        Assert.Contains("TEST FAILED", published)
        Assert.Contains("\"line\":2", published)

type EditorSupport() =
    [<Fact>]
    member _.``the VS Code grammar highlights the keywords of the parser``() =
        // arrange
        let parse = File.ReadAllText "compiler/Parse.forg"
        let list = Regex.Match(parse, @"keywords =\s+Set\.fromList \[([^\]]*)\]").Groups.[1].Value
        let parserKeywords = Regex.Matches(list, "\"([a-z]+)\"") |> Seq.map (fun m -> m.Groups.[1].Value) |> Set.ofSeq
        let grammar = Text.Json.JsonDocument.Parse(File.ReadAllText "editors/vscode/syntaxes/forg.tmLanguage.json")

        // act
        let pattern = grammar.RootElement.GetProperty("repository").GetProperty("keyword").GetProperty("match").GetString()
        let grammarKeywords = Regex.Match(pattern, @"\(([a-z|]+)\)").Groups.[1].Value.Split('|') |> Set.ofArray

        // assert
        Assert.NotEmpty(parserKeywords)
        Assert.Equal<Set<string>>(parserKeywords, grammarKeywords)

    [<Fact>]
    member _.``the VS Code package has the files its manifest names``() =
        // arrange
        let folder = Path.Combine("editors", "vscode")
        use manifest = Text.Json.JsonDocument.Parse(File.ReadAllText(Path.Combine(folder, "package.json")))
        let root = manifest.RootElement
        let contributes = root.GetProperty "contributes"
        let ignored = File.ReadAllLines(Path.Combine(folder, ".vscodeignore")) |> Array.map (fun l -> l.Trim()) |> Set.ofArray

        // act
        let named =
            [ yield root.GetProperty("main").GetString()
              for l in contributes.GetProperty("languages").EnumerateArray() -> l.GetProperty("configuration").GetString()
              for g in contributes.GetProperty("grammars").EnumerateArray() -> g.GetProperty("path").GetString() ]
            |> List.map (fun path -> path.Substring 2)

        // assert
        Assert.Equal(3, named.Length)

        for path in named do
            Assert.True(File.Exists(Path.Combine(folder, path)), path)
            Assert.DoesNotContain(path, ignored)

        Assert.StartsWith("https://", root.GetProperty("repository").GetProperty("url").GetString())

type Evaluation() =
    static member Files =
        Directory.GetFiles("tests/eval", "*.cases") |> Array.sort |> Array.map (fun f -> [| box (f.Replace('\\', '/')) |])

    [<Theory>]
    [<MemberData("Files")>]
    member _.``forgc eval prints the golden values, types and events``(file: string) =
        // arrange
        let lines = File.ReadAllLines file |> Array.filter (fun l -> l.Trim() <> "")

        // act
        let answers =
            lines
            |> Array.fold (fun (options: string list, answered: string list) line ->
                if line.StartsWith "--" then options @ List.ofArray (line.Split ' '), answered
                else
                    let output, err, _, _ = (runForgcWith "dotnet" ([ "eval"; line ] @ options)).Value
                    options, answered @ [ sprintf "$ forgc eval '%s' %s\n%s%s" line (String.Join(" ", options)) output err ]) ([], [])
            |> snd
            |> String.concat ""

        // assert
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".out"))) answers

type ReadEvalLoop() =
    [<Theory>]
    [<InlineData("dotnet")>]
    [<InlineData("wasmtime")>]
    [<InlineData("node")>]
    member _.``forgc repl answers a session read from stdin``(host: string) =
        match forgcCommand host with
        | None -> ()
        | Some(exe, args) ->
            // arrange
            let input = File.ReadAllText "tests/repl/session.in"

            // act
            let output, err, code, _ = runIn repoRoot exe (args @ [ "repl" ]) input

            // assert
            Assert.True((code = 0), err)
            golden (Path.GetFullPath "tests/repl/session.out") output

type GraphParity(output: Xunit.Abstractions.ITestOutputHelper) =
    static let effectOrder (dump: string) =
        let lines =
            dump.Replace("\r\n", "\n").Split('\n')
            |> Array.skipWhile (fun l -> l.Trim() <> "-- effect graph --")
            |> Array.filter (fun l -> l.StartsWith "#")
        let nodes =
            lines
            |> Array.map (fun l ->
                let parts = l.Split(" <- ")
                let head = parts[0]
                let space = head.IndexOf ' '
                let deps = if parts.Length > 1 then parts[1].Split(", ") |> Array.map (fun d -> int (d.TrimStart '#')) else [||]
                int (head.Substring(1, space - 1)), (head.Substring(space + 1), deps))
            |> Map.ofArray
        let isEffect (label: string) = label.Contains "."
        let rec reach (pending: int list) (seen: Set<int>) (found: Set<int>) =
            match pending with
            | [] -> found
            | d :: rest when seen.Contains d -> reach rest seen found
            | d :: rest ->
                match nodes.TryFind d with
                | None -> reach rest (seen.Add d) found
                | Some(label, _) when label = "continuation" -> reach rest (seen.Add d) found
                | Some(label, deps) -> reach (List.ofArray deps @ rest) (seen.Add d) (if isEffect label then found.Add d else found)
        nodes
        |> Map.toList
        |> List.filter (fun (_, (label, _)) -> isEffect label)
        |> List.map (fun (_, (label, deps)) ->
            let below = reach (List.ofArray deps) Set.empty Set.empty |> Seq.map (fun d -> fst nodes[d]) |> Seq.sort
            label + " <- " + String.Join(", ", below))
        |> List.sort

    [<Fact>]
    member _.``forgc graph --json gives the nodes without times``() =
        // act
        let output, err, code, _ = (runForgcWith "dotnet" [ "graph"; Path.Combine(dir "programs", "parallel.forg"); "--json" ]).Value

        // assert
        Assert.True((code = 0), err)
        let call = Text.Json.JsonDocument.Parse(output).RootElement.GetProperty("calls").EnumerateArray() |> Seq.exactlyOne
        Assert.Equal("main", call.GetProperty("label").GetString())
        let nodes = call.GetProperty("nodes").EnumerateArray() |> List.ofSeq
        Assert.Equal(3, nodes |> List.filter (fun n -> n.GetProperty("label").GetString() = "Time.sleep") |> List.length)
        Assert.All(nodes, fun n -> Assert.Equal(Text.Json.JsonValueKind.Null, n.GetProperty("start").ValueKind))

    [<Fact>]
    member _.``forgc graph shows the graph so far when main cannot run at compile time``() =
        // act
        let output, err, code, _ = (runForgcWith "dotnet" [ "graph"; Path.Combine(dir "programs", "loops.forg"); "--input"; "1000000" ]).Value

        // assert
        Assert.Equal(0, code)
        Assert.Contains("#2 Console.readLine", output)
        Assert.Contains("the graph stops here, because I gave up", err)

    [<Theory>]
    [<InlineData("parallel")>]
    [<InlineData("barrier")>]
    [<InlineData("wait")>]
    [<InlineData("continuations")>]
    [<InlineData("events")>]
    [<InlineData("readbytes")>]
    [<InlineData("trycatch")>]
    [<InlineData("folders")>]
    [<InlineData("contention")>]
    member _.``the static effect graph orders the effects as on .NET``(name: string) =
        // arrange
        let work = workDir ("graph-static-" + name)
        let file = Path.Combine(dir "programs", name + ".forg")
        let inputFile = Path.Combine(dir "programs", name + ".in")
        let input = if File.Exists inputFile then Some(File.ReadAllText inputFile) else None
        let inputs = match input with Some text -> text.Replace("\r\n", "\n").TrimEnd('\n').Split('\n') |> List.ofArray |> List.collect (fun l -> [ "--input"; l ]) | None -> []
        let _, buildErr, buildCode, _ = (runForgcWith "dotnet" [ "build"; file; "-o"; Path.Combine(work, "net"); "--runtime"; runtimeDll ]).Value
        Assert.True((buildCode = 0), buildErr)
        let dll = Directory.GetFiles(Path.Combine(work, "net"), "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        psi.WorkingDirectory <- work
        psi.Environment["FORG_DUMP_GRAPH"] <- "1"

        // act
        let _, netGraph, netCode, _ = execute psi input
        let staticGraph, staticErr, staticCode, _ = (runForgcWith "dotnet" ([ "graph"; file ] @ inputs)).Value

        // assert
        Assert.Equal(0, netCode)
        Assert.True((staticCode = 0), staticErr)
        Assert.Equal("", staticErr)
        let expected = effectOrder netGraph
        Assert.NotEmpty(expected)
        Assert.Equal<string list>(expected, effectOrder staticGraph)

    [<Theory>]
    [<InlineData("parallel")>]
    [<InlineData("barrier")>]
    [<InlineData("wait")>]
    [<InlineData("continuations")>]
    member _.``the effect graph on wasm orders the effects as on .NET``(name: string) =
        // arrange
        let work = workDir ("graph-parity-" + name)
        let file = Path.Combine(dir "programs", name + ".forg")
        let _, buildErr, buildCode, _ = (runForgcWith "dotnet" [ "build"; file; "-o"; Path.Combine(work, "net"); "--runtime"; runtimeDll ]).Value
        Assert.True((buildCode = 0), buildErr)
        let _, wasmErr, wasmCode, _ = (runForgcWith "dotnet" [ "build"; file; "-o"; Path.Combine(work, "wasm"); "--target"; "wasm"; "--dump-graph" ]).Value
        Assert.True((wasmCode = 0), wasmErr)
        let dll = Directory.GetFiles(Path.Combine(work, "net"), "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
        let wasm = Directory.GetFiles(Path.Combine(work, "wasm"), "*.wasm") |> Array.exactlyOne
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        psi.WorkingDirectory <- work
        psi.Environment["FORG_DUMP_GRAPH"] <- "1"

        // act
        let _, netGraph, netCode, _ = execute psi None
        let onHost host =
            findExe host
            |> Option.map (fun exe ->
                let _, args = Driver.wasmCommand host wasm
                let _, graph, code, _ = runIn work exe args ""
                Assert.Equal(0, code)
                effectOrder graph)

        // assert
        Assert.Equal(0, netCode)
        let expected = effectOrder netGraph
        Assert.NotEmpty(expected)
        for host in [ "wasmtime"; "node" ] do
            match onHost host with
            | Some order -> Assert.Equal<string list>(expected, order)
            | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)

    [<Theory>]
    [<InlineData("wasmtime")>]
    [<InlineData("node")>]
    member _.``the effect graph as JSON on wasm has the times of the nodes``(host: string) =
        match findExe host with
        | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
        | Some exe ->
            // arrange
            let work = workDir ("graph-json-" + host)
            let file = Path.Combine(work, "graph.json")
            let _, buildErr, buildCode, _ = (runForgcWith "dotnet" [ "build"; Path.GetFullPath "tests/programs/parallel.forg"; "-o"; Path.Combine(work, "wasm"); "--target"; "wasm"; "--dump-graph=graph.json" ]).Value
            Assert.True((buildCode = 0), buildErr)
            let wasm = Directory.GetFiles(Path.Combine(work, "wasm"), "*.wasm") |> Array.exactlyOne
            let _, args = Driver.wasmCommand host wasm

            // act
            let printed, err, code, _ = runIn work exe args ""

            // assert
            Assert.True((code = 0), err)
            checkGraphJson printed file

    [<Theory>]
    [<InlineData("parallel")>]
    [<InlineData("barrier")>]
    [<InlineData("wait")>]
    [<InlineData("continuations")>]
    member _.``the effect graph on llvm orders the effects as on .NET``(name: string) =
        // arrange
        let work = workDir ("graph-parity-llvm-" + name)
        let file = Path.Combine(dir "programs", name + ".forg")
        let _, buildErr, buildCode, _ = (runForgcWith "dotnet" [ "build"; file; "-o"; Path.Combine(work, "net"); "--runtime"; runtimeDll ]).Value
        Assert.True((buildCode = 0), buildErr)
        let native = Path.Combine(work, "native")
        let _, nativeErr, nativeCode, _ =
            (runForgcWith "dotnet" [ "build"; file; "-o"; native; "--target"; "llvm"; "--runtime"; llvmRuntime; "--dump-graph" ]).Value
        Assert.True((nativeCode = 0), nativeErr)
        let dll = Directory.GetFiles(Path.Combine(work, "net"), "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add dll
        psi.WorkingDirectory <- work
        psi.Environment["FORG_DUMP_GRAPH"] <- "1"

        // act
        let _, netGraph, netCode, _ = execute psi None
        let nativeGraph = llvmProgram native |> Option.map (fun program -> runIn work program [] "")

        // assert
        Assert.Equal(0, netCode)
        match nativeGraph with
        | Some(_, graph, code, _) ->
            Assert.Equal(0, code)
            Assert.Equal<string list>(effectOrder netGraph, effectOrder graph)
        | None -> output.WriteLine "clang is not installed; skipped."

    [<Theory>]
    [<InlineData("shared", "1")>]
    [<InlineData("shared", "16")>]
    [<InlineData("contention", "16")>]
    [<InlineData("timeouts", "16")>]
    member _.``a native program prints the same on any number of threads``(name: string, threads: string) =
        // arrange
        let work = workDir ("llvm-threads-" + name + "-" + threads)
        let file = Path.Combine(dir "programs", name + ".forg")
        let _, buildErr, buildCode, _ =
            (runForgcWith "dotnet" [ "build"; file; "-I"; "lib"; "-o"; work; "--target"; "llvm"; "--runtime"; llvmRuntime ]).Value
        Assert.True((buildCode = 0), buildErr)
        match llvmProgram work with
        | None -> output.WriteLine "clang is not installed; skipped."
        | Some program ->
            let expected = File.ReadAllText(Path.ChangeExtension(file, ".out"))
            for _ in 1 .. 10 do
                let psi = ProcessStartInfo(program)
                psi.WorkingDirectory <- work
                psi.Environment["FORG_THREADS"] <- threads

                // act
                let printed, err, code, _ = execute psi None

                // assert
                Assert.True((code = 0), err)
                Assert.Equal(expected, printed)

[<Xunit.Collection("Http servers on port 18766")>]
type CustomSyntaxServers() =
    [<Fact>]
    member _.``the server written with do Eff answers the same requests``() =
        let out = workDir "syntax-http-server-do"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; "tests/syntax/server/http.forg"; "-I"; "lib"; "-o"; out; "--runtime"; runtimeDll ]).Value
        Assert.True((code = 0), err)

        exerciseHttpServer (fun () ->
            let psi = ProcessStartInfo("dotnet")
            psi.ArgumentList.Add(Path.Combine(out, "HttpServerDo.dll"))
            psi)

let private grammarProgramPrintsGolden (file: string) (host: string) =
    // arrange
    let name = Path.GetFileNameWithoutExtension file
    let target, kind = if host = "dotnet" then [ "--runtime"; runtimeDll ], host else [ "--target"; "wasm" ], "wasm"
    let built, err, code = builtOnce ("syntax-" + name + "-" + kind) (fun out -> [ "build"; file; "-I"; "lib"; "-o"; out ] @ target)
    Assert.True((code = 0), err)
    let out = if kind = "wasm" then copyOf built ("syntax-" + name + "-" + host) else built

    // act
    let result =
        if host = "dotnet" then
            let dll = Directory.GetFiles(out, "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne
            let output, runErr, runCode, _ = runIn out "dotnet" [ dll ] ""
            Some(output, runErr, runCode)
        else
            runWasm host (Directory.GetFiles(out, "*.wasm") |> Array.exactlyOne) None

    // assert
    match result with
    | None -> ()
    | Some(output, runErr, runCode) ->
        Assert.True((runCode = 0), runErr)
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".out"))) output

let private grammarPrograms () = syntaxFiles "tests/syntax" |> Array.map (fun f -> [| box f |])

type CustomSyntaxOnWasmtime() =
    static member Programs = grammarPrograms ()

    [<Theory>]
    [<MemberData("Programs")>]
    member _.``a program with a grammar prints its golden output``(file: string) = grammarProgramPrintsGolden file "wasmtime"

type CustomSyntaxOnNode() =
    static member Programs = grammarPrograms ()

    [<Theory>]
    [<MemberData("Programs")>]
    member _.``a program with a grammar prints its golden output``(file: string) = grammarProgramPrintsGolden file "node"

type CustomSyntax() =
    static member Programs = grammarPrograms ()

    static member Errors = syntaxFiles "tests/syntax/errors" |> Array.map (fun f -> [| box f |])

    [<Theory>]
    [<MemberData("Programs")>]
    member _.``a program with a grammar prints its golden output``(file: string) = grammarProgramPrintsGolden file "dotnet"

    [<Fact>]
    member _.``a module read from the grammar cache gives the same result``() =
        // arrange
        let work = workDir "grammar-cache"
        let cache = Path.Combine(work, "cache")
        let file = Path.Combine(work, "Generated.forg")
        File.Copy("tests/syntax/generated.forg", file)
        let check () =
            let psi = ProcessStartInfo("dotnet")
            psi.ArgumentList.Add(forgcDll.Force())

            for a in [ "check"; file; "-I"; Path.GetFullPath "lib"; "-I"; Path.GetFullPath "tests/syntax" ] do
                psi.ArgumentList.Add a

            psi.Environment["FORG_CACHE"] <- cache
            let output, err, code, _ = execute psi None
            Assert.True((code = 0), err)
            output
        let entries () = Directory.GetFiles(Path.Combine(cache, "grammars"))

        // act
        let cold = check ()
        let written = entries ()
        let warm = check ()
        File.WriteAllText(written[0], "t0,1;")
        let damaged = check ()
        File.AppendAllText(file, "\n")
        let changed = check ()

        // assert
        Assert.Contains("9 tests passed", cold)
        Assert.Single(written) |> ignore
        Assert.Equal(cold, warm)
        Assert.Equal(cold, damaged)
        Assert.Equal(cold, changed)
        Assert.Equal(2, entries().Length)

    [<Fact>]
    member _.``a compiled language is kept on disk and used again when only the body changes``() =
        // arrange
        let work = workDir "language-cache"
        let cache = Path.Combine(work, "cache")
        let family = Path.Combine(work, "Family.forg")
        let logic = Path.Combine(work, "logic.forg")
        File.Copy("tests/syntax/Family.forg", family)
        File.Copy("tests/syntax/logic.forg", logic)
        let check () =
            let psi = ProcessStartInfo("dotnet")
            psi.ArgumentList.Add(forgcDll.Force())

            for a in [ "check"; logic; "-I"; Path.GetFullPath "lib" ] do
                psi.ArgumentList.Add a

            psi.Environment["FORG_CACHE"] <- cache
            let output, err, code, _ = execute psi None
            Assert.True((code = 0), err)
            output
        let assemblies () = Directory.GetFiles(Path.Combine(cache, "languages"), "*.dll")
        let edit (before: string) (after: string) = File.WriteAllText(family, File.ReadAllText(family).Replace(before, after))

        // act
        let cold = check ()
        let written = assemblies ()
        let size = FileInfo(written[0]).Length
        edit "% who is whose parent" "% who is whose parent, again"
        let bodyChanged = check ()
        File.WriteAllBytes(written[0], [| 77uy; 90uy |])
        edit ", again" ", once more"
        let damaged = check ()
        let rewritten = FileInfo(written[0]).Length
        edit "grammar _ = Logic.language;" "grammar _  =  Logic.language;"
        let headChanged = check ()

        // assert
        Assert.Contains("1 test passed", cold)
        Assert.Single(written) |> ignore
        Assert.Contains("1 test passed", bodyChanged)
        Assert.Contains("1 test passed", damaged)
        Assert.Equal(size, rewritten)
        Assert.Contains("1 test passed", headChanged)
        Assert.Equal(2, assemblies().Length)

    [<Fact>]
    member _.``forgc on wasm reads a language in the evaluator``() =
        match findExe "wasmtime" with
        | None -> ()
        | Some _ ->
            // act
            let output, err, code, _ = (runForgcWith "wasmtime" [ "check"; "tests/syntax/logic.forg"; "-I"; "lib" ]).Value

            // assert
            Assert.True((code = 0), err)
            Assert.Contains("1 test passed", output)

    static member private Expand(file: string) =
        let output, err, code, _ = (runForgcWith "dotnet" [ "expand"; file; "-I"; "lib"; "-I"; "tests/syntax" ]).Value
        Assert.True((code = 0), err)
        output

    static member Expanded =
        Array.append (syntaxFiles "tests/syntax") [| "tests/syntax/Family.forg" |]
        |> Array.filter (fun f -> (File.ReadAllText f).Contains "  grammar")
        |> Array.map (fun f -> [| box f |])

    [<Theory>]
    [<MemberData("Expanded")>]
    member _.``forgc expand prints the golden code``(file: string) =
        // act
        let output = CustomSyntax.Expand file

        // assert
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".expanded"))) output

    [<Theory>]
    [<InlineData("blocks")>]
    [<InlineData("records")>]
    [<InlineData("replaced")>]
    [<InlineData("effects")>]
    member _.``an expanded program does the same as the original``(name: string) =
        // arrange
        let out = workDir ("expanded-" + name)
        let expanded = Path.Combine(out, name + ".forg")
        Directory.CreateDirectory(Path.Combine(out, "bin")) |> ignore
        File.WriteAllText(expanded, CustomSyntax.Expand("tests/syntax/" + name + ".forg"))
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; expanded; "-I"; "lib"; "-I"; "tests/syntax"; "-o"; Path.Combine(out, "bin"); "--runtime"; runtimeDll ]).Value
        Assert.True((code = 0), err)
        let dll = Directory.GetFiles(Path.Combine(out, "bin"), "*.dll") |> Array.filter (fun f -> Path.GetFileName f <> "Forg.Runtime.dll") |> Array.exactlyOne

        // act
        let output, runErr, runCode, _ = runIn out "dotnet" [ dll ] ""

        // assert
        Assert.True((runCode = 0), runErr)
        golden (Path.GetFullPath("tests/syntax/" + name + ".out")) output

    [<Fact>]
    member _.``forgc expand with a project grammar prints a module of the project``() =
        // act
        let output, err, code, _ = (runForgcWith "dotnet" ([ "expand"; CustomSyntax.Project + "/main.forg" ] @ CustomSyntax.WithGrammar "Grammar.forg")).Value

        // assert
        Assert.True((code = 0), err)
        golden (Path.GetFullPath(CustomSyntax.Project + "/main.expanded")) output

    static member private Project = "tests/syntax/project"

    static member private WithGrammar (grammar: string) =
        [ "--grammar"; CustomSyntax.Project + "/" + grammar; "-I"; "lib"; "-I"; "tests/syntax"; "-I"; CustomSyntax.Project + "/library" ]

    [<Fact>]
    member _.``a project grammar reaches the modules of the project but not its libraries``() =
        // arrange
        let out = workDir "syntax-project"
        let main = CustomSyntax.Project + "/main.forg"
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; main; "-o"; out; "--runtime"; runtimeDll ] @ CustomSyntax.WithGrammar "Grammar.forg")).Value
        Assert.True((code = 0), err)

        // act
        let output, runErr, runCode, _ = runIn out "dotnet" [ Path.Combine(out, "Main.dll") ] ""

        // assert
        Assert.True((runCode = 0), runErr)
        golden (Path.GetFullPath(Path.ChangeExtension(main, ".out"))) output

    [<Theory>]
    [<InlineData("main", "NoGrammar")>]
    [<InlineData("repeated", "Grammar")>]
    [<InlineData("keyword", "Grammar")>]
    member _.``a problem with a project grammar gives the golden message``(file: string, grammar: string) =
        // arrange
        let source = CustomSyntax.Project + "/" + file + ".forg"

        // act
        let _, err, code, _ = (runForgcWith "dotnet" ([ "check"; source ] @ CustomSyntax.WithGrammar(grammar + ".forg"))).Value

        // assert
        Assert.NotEqual(0, code)
        golden (Path.GetFullPath(CustomSyntax.Project + "/" + file + "-" + grammar + ".txt")) err

    [<Theory>]
    [<MemberData("Errors")>]
    member _.``a problem with a grammar gives the golden message``(file: string) =
        // act
        let _, err, code, _ = (runForgcWith "dotnet" [ "check"; file; "-I"; "lib"; "-I"; "tests/syntax" ]).Value

        // assert
        Assert.NotEqual(0, code)
        golden (Path.GetFullPath(Path.ChangeExtension(file, ".txt"))) err

type Projects() =
    static let folder = Path.GetFullPath "tests/projects"

    static let forgcIn (host: string) (cwd: string) (args: string list) =
        match host with
        | "dotnet" -> Some(runIn cwd "dotnet" (forgcDll.Force() :: args) "")
        | _ -> findExe host |> Option.map (fun exe -> runIn cwd exe (snd (Driver.wasmCommand host (forgcWasm.Force())) @ args) "")

    static let onDotnet (cwd: string) (args: string list) = (forgcIn "dotnet" cwd args).Value

    static let succeeds (cwd: string) (args: string list) =
        let output, err, code, _ = onDotnet cwd args
        Assert.True((code = 0), err)
        output

    static let forgLib = [ "--lib"; Path.Combine(repoRoot, "lib") ]

    static member Errors =
        Directory.GetDirectories(Path.Combine(folder, "errors")) |> Array.sort |> Array.map (fun d -> [| box (Path.GetFileName d) |])

    [<Fact>]
    member _.``check without a file checks every target of the project``() =
        // act
        let output = succeeds (Path.Combine(folder, "shop")) [ "check" ]

        // assert
        Assert.Equal("No errors in src/Main.forg for dotnet. 3 tests passed.\nNo errors in src/Main.forg for wasi. 3 tests passed.\n", normalize output)

    [<Fact>]
    member _.``check with mains checks each program for its own target``() =
        // act
        let output = succeeds (Path.Combine(folder, "mains")) [ "check" ]

        // assert
        Assert.Contains("No errors in src/Server.forg for dotnet.", output)
        Assert.Contains("No errors in src/Page.forg for browser. 1 test passed.", output)

    [<Fact>]
    member _.``build with mains writes each program to the folder of its target``() =
        // arrange
        let out = workDir "project-mains"

        // act
        succeeds (Path.Combine(folder, "mains")) [ "build"; "-o"; out; "--runtime"; runtimeDll ] |> ignore

        // assert
        Assert.True(File.Exists(Path.Combine(out, "dotnet", "Server.dll")))
        Assert.True(File.Exists(Path.Combine(out, "browser", "Page.wasm")))
        Assert.True(File.Exists(Path.Combine(out, "browser", "index.html")))

    [<Fact>]
    member _.``a file in the project is read with the project file``() =
        // act
        let output = succeeds (Path.Combine(folder, "shop")) [ "check"; "src/Main.forg"; "--target"; "wasm" ]

        // assert
        Assert.Contains("No errors in src/Main.forg. 2 tests passed.", output)

    [<Fact>]
    member _.``forgc why says which packages are effectful and why``() =
        // act
        let output = succeeds (Path.Combine(folder, "shop")) [ "why" ]

        // assert
        golden (Path.Combine(folder, "shop", "why.out")) output

    [<Fact>]
    member _.``check of a library checks its modules``() =
        // act
        let output = succeeds (Path.Combine(folder, "shapes")) [ "check"; "--target"; "dotnet" ]

        // assert
        Assert.Contains("No errors in test/shapes. 3 tests passed.", output)

    [<Fact>]
    member _.``the test folders run only when the whole project is checked``() =
        // act
        let whole = succeeds (Path.Combine(folder, "shop")) [ "check"; "--target"; "dotnet" ]
        let one = succeeds (Path.Combine(folder, "shop")) [ "check"; "src/Main.forg"; "--target"; "dotnet" ]

        // assert
        Assert.Contains("3 tests passed.", whole)
        Assert.Contains("2 tests passed.", one)

    [<Fact>]
    member _.``a build leaves out the code of the test folders``() =
        // arrange
        let out = workDir "project-shop-without-tests"

        // act
        succeeds (Path.Combine(folder, "shop")) [ "build"; "-o"; out; "--runtime"; runtimeDll ] |> ignore

        // assert
        let built = [ Path.Combine(out, "dotnet", "Main.dll"); Path.Combine(out, "wasi", "Main.wasm") ]
        for file in built do
            let text = Text.Encoding.Latin1.GetString(File.ReadAllBytes file)
            Assert.DoesNotContain("receipt", text)
            Assert.DoesNotContain("MainTests", text)

    [<Fact>]
    member _.``each package is read with its own grammar on every target``() =
        // arrange
        let out = workDir "project-shop"
        succeeds (Path.Combine(folder, "shop")) [ "build"; "-o"; out; "--runtime"; runtimeDll ] |> ignore

        // act
        let onDotnet, err, code, _ = runIn out "dotnet" [ Path.Combine(out, "dotnet", "Main.dll") ] ""
        let onWasm = runWasm "wasmtime" (Path.Combine(out, "wasi", "Main.wasm")) None

        // assert
        Assert.True((code = 0), err)
        golden (Path.Combine(folder, "shop", "shop.out")) onDotnet

        match onWasm with
        | Some(output, _, _) -> golden (Path.Combine(folder, "shop", "shop.out")) output
        | None -> ()

    [<Theory>]
    [<InlineData("dotnet", "console", "No errors in src/Main.forg for dotnet. 1 test passed.")>]
    [<InlineData("wasmtime", "console", "No errors in src/Main.forg for wasi. 1 test passed.")>]
    [<InlineData("dotnet", "server", "No errors in src/Main.forg.")>]
    [<InlineData("dotnet", "browser", "No errors in src/Main.forg. 2 tests passed.")>]
    [<InlineData("wasmtime", "browser", "No errors in src/Main.forg. 2 tests passed.")>]
    [<InlineData("dotnet", "library", "No errors in me/hello for dotnet. 1 test passed.")>]
    [<InlineData("wasmtime", "library", "No errors in me/hello for browser. 1 test passed.")>]
    [<InlineData("dotnet", "web", "No errors in src/Page.forg for browser.")>]
    member _.``a new project from a skeleton checks without errors``(host: string, skeleton: string, expected: string) =
        // arrange
        let out = workDir ("project-new-" + skeleton + "-" + host)

        match forgcIn host out [ "new"; skeleton; "me/hello" ] with
        | None -> ()
        | Some(_, newErr, newCode, _) ->
            Assert.True((newCode = 0), newErr)

            // act
            let output, err, code, _ = (forgcIn host (Path.Combine(out, "hello")) ("check" :: forgLib)).Value

            // assert
            Assert.True((code = 0), err)
            Assert.Contains(expected, normalize output)
            Assert.NotEmpty(Directory.GetFiles(Path.Combine(out, "hello", "tests"), "*.forg"))

    [<Fact>]
    member _.``new without a skeleton makes a console program that runs``() =
        // arrange
        let out = workDir "project-new-default"
        succeeds out [ "new"; "me/hello" ] |> ignore
        let project = Path.Combine(out, "hello")
        succeeds project [ "build"; "--target"; "dotnet"; "--runtime"; runtimeDll ] |> ignore

        // act
        let output, err, code, _ = runIn project "dotnet" [ Path.Combine(project, "out", "dotnet", "Main.dll") ] ""

        // assert
        Assert.True((code = 0), err)
        Assert.Equal("Hello, world!\n", normalize output)

    [<Fact>]
    member _.``the server skeleton builds with the libraries next to the runtime``() =
        // arrange
        let out = workDir "project-new-server-build"
        let runtime = Path.Combine(out, "forgc", "Forg.Runtime.dll")
        Directory.CreateDirectory(Path.GetDirectoryName runtime) |> ignore
        File.Copy(runtimeDll, runtime)
        copyFolder (Path.Combine(repoRoot, "lib")) (Path.Combine(out, "forgc", "lib"))
        succeeds out [ "new"; "server"; "me/web" ] |> ignore

        // act
        let _, err, code, _ = onDotnet (Path.Combine(out, "web")) [ "build"; "--runtime"; runtime ]

        // assert
        Assert.True((code = 0), err)
        Assert.True(File.Exists(Path.Combine(out, "web", "out", "dotnet", "Main.dll")))

    [<Fact>]
    member _.``the web skeleton serves its page and its api``() =
        // arrange
        let out = workDir "project-new-web-serve"
        let runtime = Path.Combine(out, "forgc", "Forg.Runtime.dll")
        Directory.CreateDirectory(Path.GetDirectoryName runtime) |> ignore
        File.Copy(runtimeDll, runtime)
        copyFolder (Path.Combine(repoRoot, "lib")) (Path.Combine(out, "forgc", "lib"))
        succeeds out [ "new"; "web"; "me/web" ] |> ignore
        let project = Path.Combine(out, "web")
        let serverFile = Path.Combine(project, "src", "Server.forg")
        File.WriteAllText(serverFile, File.ReadAllText(serverFile).Replace("8080", "18799"))
        succeeds project [ "build"; "--runtime"; runtime ] |> ignore
        let psi = limit (ProcessStartInfo("dotnet"))
        psi.ArgumentList.Add(Path.Combine(project, "out", "dotnet", "Server.dll"))
        psi.WorkingDirectory <- project
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- true
        use server = Process.Start psi

        try
            use client = new System.Net.Http.HttpClient()
            let url (path: string) = "http://localhost:18799" + path

            let rec first attempts =
                try
                    client.GetAsync(url "/").Result
                with _ when attempts > 0 ->
                    Threading.Thread.Sleep 200
                    first (attempts - 1)

            // act
            let page = first 50
            let wasm = client.GetAsync(url "/Page.wasm").Result
            let posted = client.PostAsync(url "/api/count", new System.Net.Http.StringContent("2")).Result.Content.ReadAsStringAsync().Result
            let count = client.GetStringAsync(url "/api/count").Result

            // assert
            Assert.Equal(200, int page.StatusCode)
            Assert.Contains("Page.mjs", page.Content.ReadAsStringAsync().Result)
            Assert.Equal("application/wasm", string wasm.Content.Headers.ContentType)
            Assert.Equal("2", posted)
            Assert.Equal("2", count)
        finally
            server.Kill true

    [<Fact>]
    member _.``forgLib without the libraries names the folder it looked in``() =
        // arrange
        let out = workDir "project-new-server-nolib"
        succeeds out [ "new"; "server"; "me/web" ] |> ignore

        // act
        let _, err, code, _ = onDotnet (Path.Combine(out, "web")) [ "check"; "--lib"; "/nowhere/lib" ]

        // assert
        Assert.Equal(1, code)
        Assert.Contains("PACKAGE NOT FOUND", err)
        Assert.Contains("/nowhere/lib", err)

    [<Fact>]
    member _.``new with an unknown skeleton lists the skeletons and writes nothing``() =
        // arrange
        let out = workDir "project-new-unknown"

        // act
        let _, err, code, _ = onDotnet out [ "new"; "game"; "me/hello" ]

        // assert
        Assert.Equal(1, code)
        Assert.Contains("I do not know the skeleton game", err)
        Assert.Contains("library", err)
        Assert.False(Directory.Exists(Path.Combine(out, "hello")))

    [<Theory>]
    [<InlineData("me/hello")>]
    [<InlineData("../hello")>]
    [<InlineData("a b")>]
    member _.``new refuses a folder that has a project and a name that is not one``(name: string) =
        // arrange
        let out = workDir ("project-refused-" + string (name.Length) + string name.[0])
        Directory.CreateDirectory(Path.Combine(out, "hello")) |> ignore
        File.WriteAllText(Path.Combine(out, "hello", "Project.forg"), "mine")

        // act
        let _, _, code, _ = onDotnet out [ "new"; name ]

        // assert
        Assert.Equal(1, code)
        Assert.Equal("mine", File.ReadAllText(Path.Combine(out, "hello", "Project.forg")))

    [<Theory>]
    [<MemberData("Errors")>]
    member _.``a problem with a project gives the golden message``(name: string) =
        // arrange
        let project = Path.Combine(folder, "errors", name)

        // act
        let _, err, code, _ = onDotnet project [ "check" ]

        // assert
        Assert.NotEqual(0, code)
        golden (Path.Combine(project, "expected.txt")) err

[<CollectionDefinition("Performance", DisableParallelization = true)>]
type PerformanceCollection() = class end

module private Budget =
    let parseSlowdown = 4.5
    let parseSlowdownWasm = 7.0
    let fsharpCompileOfForgc = TimeSpan.FromSeconds 10.0

let private fastest (runs: int) (measure: unit -> TimeSpan) =
    List.init runs (fun _ -> measure ()) |> List.min

let private time (f: unit -> 'a) =
    let sw = Stopwatch.StartNew()
    f () |> ignore
    sw.Elapsed

let private ms (t: TimeSpan) = sprintf "%7.0f ms" t.TotalMilliseconds

[<Collection("Performance")>]
type SelfHostedPerformance(output: Xunit.Abstractions.ITestOutputHelper) =
    let fsharpCli () =
        let _, _, code, elapsed = fsharpProcess [ "parse"; forgcSource; "-I"; "lib" ]
        Assert.Equal(0, code)
        elapsed

    [<Theory>]
    [<InlineData("dotnet")>]
    [<InlineData("wasmtime")>]
    [<InlineData("node")>]
    member _.``forgc parses itself within budget of the F# parser``(host: string) =
        match forgcCommand host with
        | None -> output.WriteLine(sprintf "%s is not installed; skipped." host)
        | Some _ ->
            // arrange
            runForgc host forgcSource |> ignore
            fsharpCli () |> ignore
            let tiny = "tests/programs/helloworld.forg"

            // act
            let forgc = fastest 3 (fun () -> snd (runForgc host forgcSource).Value)
            let forgcStartup = fastest 3 (fun () -> snd (runForgc host tiny).Value)
            let fsharp = fastest 3 fsharpCli
            let fsharpInProcess = fastest 5 (fun () -> time (fun () -> fsharpParse forgcSource))
            let ratio = forgc.TotalMilliseconds / fsharp.TotalMilliseconds

            output.WriteLine(sprintf "Parsing compiler/ and lib/Combinators.forg (%d bytes)" (parseCases |> List.filter (fun f -> f.StartsWith "compiler/" || f = "lib/Combinators.forg") |> List.sumBy (fun f -> FileInfo(f).Length)))
            output.WriteLine(sprintf "  forgc on %-8s  %s  (of which startup, measured on helloworld: %s)" host (ms forgc) (ms forgcStartup))
            output.WriteLine(sprintf "  F# forg parse      %s  (in process, warm: %s)" (ms fsharp) (ms fsharpInProcess))
            output.WriteLine(sprintf "  forgc / F#         %7.1fx (budget %.0fx)" ratio (if host = "dotnet" then Budget.parseSlowdown else Budget.parseSlowdownWasm))

            // assert
            Assert.True(ratio < (if host = "dotnet" then Budget.parseSlowdown else Budget.parseSlowdownWasm), sprintf "forgc on %s took %.1fx the time of the F# parser" host ratio)

    [<Fact>]
    member _.``the F# compiler compiles forgc within budget``() =
        // arrange
        let source = File.ReadAllText forgcSource
        let out = Path.Combine(workDir "forgc-timing", "bin")
        Driver.build forgcSource source out |> ignore

        let phases () =
            let loaded = ref Unchecked.defaultof<Modules.Loaded>
            let checkedModule = ref Unchecked.defaultof<Env.Checked>
            let lowered = ref Unchecked.defaultof<Core.Program>
            let optimized = ref Unchecked.defaultof<Core.Program>

            let parse = time (fun () -> loaded.Value <- (Driver.load Prelude.DotNet None forgcSource source |> Result.toOption).Value)
            let check = time (fun () -> checkedModule.Value <- (Check.check Prelude.DotNet loaded.Value.Program |> Result.toOption).Value)
            let lower = time (fun () -> lowered.Value <- Core.lower checkedModule.Value)
            let optimize = time (fun () -> let p, _, _ = PartialEval.optimize lowered.Value in optimized.Value <- Strictness.annotate p)
            let cil = time (fun () -> Backend.Cil.compile optimized.Value out)
            [ "parse (with imports and prelude)", parse; "type check", check; "lower to core", lower; "partial evaluation and strictness", optimize; "CIL code generation", cil ]

        // act
        let runs = List.init 3 (fun _ -> phases ())
        let best = runs |> List.minBy (List.sumBy (fun (_, t: TimeSpan) -> t.TotalMilliseconds))
        let total = best |> List.fold (fun acc (_, t) -> acc + t) TimeSpan.Zero

        output.WriteLine "The F# compiler compiling compiler/Forgc.forg (best of 3, warm):"

        for name, t in best do
            output.WriteLine(sprintf "  %-36s %s" name (ms t))

        output.WriteLine(sprintf "  %-36s %s" "total" (ms total))

        // assert
        Assert.True(total < Budget.fsharpCompileOfForgc, sprintf "compiling forgc took %s" (ms total))

let private forgString (s: string) =
    "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("{", "\\{").Replace("\n", "\\n") + "\""

let private forgList (items: string list) =
    match items with
    | [] -> "[]"
    | _ -> "[\n    " + String.concat ",\n    " items + "\n  ]"

let preludeForg () =
    let builtin (name: string) (signature: string) (targets: Prelude.Target list) =
        sprintf "({ name = %s, signature = %s, targets = [%s] } :: Builtin)" (forgString name) (forgString signature)
            (targets |> List.map (fun t -> forgString t.Name) |> String.concat ", ")

    let builtins =
        (Prelude.core |> List.map (fun (n, s) -> builtin n s []))
        @ (Prelude.targetOnly |> List.map (fun (n, s, ts) -> builtin n s ts))

    let types =
        Prelude.builtinTypes |> List.map (fun (n, a) -> sprintf "({ typeName = %s, arity = %d } :: BuiltinType)" (forgString n) a)

    let modules =
        Prelude.modules |> List.map (fun (n, s) -> sprintf "({ moduleName = %s, text = %s } :: ModuleSource)" (forgString n) (forgString s))

    let operators =
        Prelude.operatorMembers
        |> Map.toList
        |> List.map (fun (op, (sigName, memberName)) ->
            sprintf "({ operator = %s, signature = %s, member = %s } :: OperatorMember)" (forgString op) (forgString sigName) (forgString memberName))

    String.concat "\n" [
        "Prelude = module where ["
        "  Builtin = type name::String, signature::String, targets::List<String>;"
        ""
        "  BuiltinType = type typeName::String, arity::Int;"
        ""
        "  ModuleSource = type moduleName::String, text::String;"
        ""
        "  OperatorMember = type operator::String, signature::String, member::String;"
        ""
        "  builtins = " + forgList builtins + ";"
        ""
        "  builtinTypes = " + forgList types + ";"
        ""
        "  operatorMembers = " + forgList operators + ";"
        ""
        "  source = " + forgString Prelude.source + ";"
        ""
        "  modules = " + forgList modules
        "]"
        "" ]

let private numbersIn (text: string) (name: string) =
    let m = Text.RegularExpressions.Regex.Match(text, name + @" = \[([^\]]*)\]")
    m.Groups[1].Value.Split(',') |> Array.map int |> List.ofArray

let private caseTable (runs: int list) =
    Map [ for run in List.chunkBySize 4 runs do
              match run with
              | [ first; last; delta; stride ] -> for c in first..stride..last -> c, c + delta
              | _ -> failwith "a run has four numbers" ]

let private caseProblems (name: string) (table: Map<int, int>) (here: Map<int, int>) (opposite: Map<int, int>) (oppositeHere: Map<int, int>) =
    let known = Set [ yield! Map.keys here; yield! Map.keys oppositeHere ]

    [ for KeyValue(c, mapped) in here do
          if Map.tryFind c table <> Some mapped then
              sprintf "%s: U+%04X should be U+%04X" name c mapped
      for KeyValue(c, mapped) in table do
          if not (here.ContainsKey c) && (Map.tryFind mapped opposite <> Some c || known.Contains c || known.Contains mapped) then
              sprintf "%s: U+%04X is not half of a new pair" name c ]

type GeneratedForg() =
    static member private Formatted (name: string) (generated: string) =
        let file = Path.Combine(workDir ("generated-" + name), name + ".forg")
        File.WriteAllText(file, generated)
        let output, err, code, _ = (runForgcWith "dotnet" [ "fmt"; "--stdout"; file ]).Value
        Assert.True((code = 0), err)
        output

    [<Fact>]
    member _.``compiler/Prelude.forg matches the F# prelude``() =
        // arrange
        let path = "compiler/Prelude.forg"

        // act
        let expected = GeneratedForg.Formatted "Prelude" (preludeForg ())

        // assert
        if updateGolden || not (File.Exists path) then File.WriteAllText(path, expected)
        Assert.Equal(expected, File.ReadAllText path)

    [<Fact>]
    member _.``compiler/UnicodeTables.forg agrees with the tables from .NET``() =
        // arrange
        let path = "compiler/UnicodeTables.forg"
        let text = File.ReadAllText path
        let upper, lower = caseTable (numbersIn text "upper"), caseTable (numbersIn text "lower")
        let upperHere, lowerHere = caseTable Forg.Backend.Wasm.Unicode.upper.Value, caseTable Forg.Backend.Wasm.Unicode.lower.Value

        // act
        let problems =
            caseProblems "upper" upper upperHere lower lowerHere @ caseProblems "lower" lower lowerHere upper upperHere

        // assert
        if updateGolden && problems.IsEmpty && upperHere.Count >= upper.Count && lowerHere.Count >= lower.Count then
            File.WriteAllText(path, GeneratedForg.Formatted "UnicodeTables" (Forg.Backend.Wasm.Unicode.forgModule ()))

        Assert.Equal<string list>([], problems)
        Assert.Equal<int list>(Forg.Backend.Wasm.Unicode.whiteSpace.Value, numbersIn text "whiteSpace")

    [<Fact>]
    member _.``a newer Unicode version may only add pairs of letters``() =
        // arrange
        let here = Map [ 97, 65 ]
        let lowerHere = Map [ 65, 97 ]
        let problems upper lower = caseProblems "upper" (Map upper) here (Map lower) lowerHere

        // act
        let same = problems [ 97, 65 ] [ 65, 97 ]
        let withNewPair = problems [ 97, 65; 411, 42972 ] [ 65, 97; 42972, 411 ]
        let missing = problems [] [ 65, 97 ]
        let changed = problems [ 97, 66 ] [ 65, 97 ]
        let oneWay = problems [ 97, 65; 411, 42972 ] [ 65, 97 ]
        let takesKnownLetter = problems [ 97, 65; 411, 65 ] [ 65, 411 ]

        // assert
        Assert.Equal<string list>([], same)
        Assert.Equal<string list>([], withNewPair)
        Assert.Equal<int list>([ 1; 1; 1; 1 ], List.map List.length [ missing; changed; oneWay; takesKnownLetter ])

let private witFile name = Path.Combine("tests", "wit", name)

let private buildComponent (name: string) (outDir: string) (providers: string list) =
    let file = witFile (name + ".forg")
    let source = File.ReadAllText file

    match Driver.buildComponent file source outDir providers with
    | Ok(wasm, _) -> wasm
    | Error ds -> failwithf "%s did not build as a component:\n%s" name (Driver.renderDiagnostics false file source ds)

let private wasmtimeInvoke (wasm: string) (call: string) =
    findExe "wasmtime"
    |> Option.map (fun exe ->
        let psi = ProcessStartInfo(exe)

        for a in [ "run"; "-W"; "gc=y,function-references=y,tail-call=y,exceptions=y"; "--invoke"; call; wasm ] do
            psi.ArgumentList.Add a

        let out, err, code, _ = execute psi None
        Assert.True((code = 0), sprintf "wasmtime --invoke %s exited with %d:\n%s" call code err)
        out.Trim())

let private validate (output: Xunit.Abstractions.ITestOutputHelper) (wasm: string) =
    match findExe "wasm-tools" with
    | None -> output.WriteLine "wasm-tools is not installed; validation skipped."
    | Some exe ->
        let psi = ProcessStartInfo(exe)

        for a in [ "validate"; "--features"; "all"; wasm ] do
            psi.ArgumentList.Add a

        let _, err, code, _ = execute psi None
        Assert.True((code = 0), sprintf "wasm-tools validate %s failed:\n%s" wasm err)

type Signing() =
    static let forgcWith (cwd: string) (home: string) (args: string list) =
        let psi = ProcessStartInfo("dotnet")
        psi.ArgumentList.Add(forgcDll.Force())

        for a in args do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- cwd
        psi.Environment["HOME"] <- home
        psi.Environment["FORG_CACHE"] <- Path.Combine(home, "cache")
        execute psi None

    static let git (cwd: string) (args: string list) =
        let psi = ProcessStartInfo("git")

        for a in [ "-c"; "user.email=test@example.com"; "-c"; "user.name=test" ] @ args do
            psi.ArgumentList.Add a

        psi.WorkingDirectory <- cwd
        let _, err, code, _ = execute psi None
        Assert.True((code = 0), err)

    static let package (folder: string) (name: string) (moduleText: string) =
        Directory.CreateDirectory folder |> ignore
        File.WriteAllText(Path.Combine(folder, "Project.forg"), sprintf "Project = module where [\n  name = \"%s\";\n  kind = Library;\n  targets = [DotNet];\n  modules = [\"Greet\"]\n]\n" name)
        File.WriteAllText(Path.Combine(folder, "Greet.forg"), moduleText)

    static let app (folder: string) (dependency: string) =
        Directory.CreateDirectory(Path.Combine(folder, "src")) |> ignore
        File.WriteAllText(Path.Combine(folder, "Project.forg"), sprintf "Project = module where [\n  name = \"me/app\";\n  kind = App;\n  targets = [DotNet];\n  main = \"src/Main.forg\";\n  deps = [git \"file://%s\" \"v1\"]\n]\n" dependency)
        File.WriteAllText(Path.Combine(folder, "src", "Main.forg"), "Main = module where [\n  import Greet;\n  main world::World = Console.print (Greet.text \"Ada\") world wait Greet.hello \"Ada\"\n]\n")

    static let effectful = "Greet = module where [\n  text name::String = \"Hello, {name}\";\n  hello name::String = Console.print (text name)\n]\n"

    [<Fact>]
    member _.``forgc key public gives the public key of RFC 8032's first test``() =
        // arrange
        let home = workDir "signing-rfc"
        let key = Path.Combine(home, "rfc.key")
        File.WriteAllText(key, "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60\n")

        // act
        let output, err, code, _ = forgcWith home home [ "key"; "public"; key ]

        // assert
        Assert.True((code = 0), err)
        Assert.Equal("d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a", output.Trim())

    [<Fact>]
    member _.``an effectful package from git is checked against its signature and the trusted keys``() =
        // arrange
        let home = workDir "signing-flow"
        let greet = Path.Combine(home, "greet")
        let project = Path.Combine(home, "app")
        package greet "me/greet" effectful
        let key = Path.Combine(home, "me.key")
        let newKey, keyErr, keyCode, _ = forgcWith home home [ "key"; "new"; key ]
        Assert.True((keyCode = 0), keyErr)
        let publicKey = newKey.Split('\n') |> Array.map (fun l -> l.Trim()) |> Array.filter (fun l -> l <> "") |> Array.last
        let _, publishErr, publishCode, _ = forgcWith greet home [ "publish"; "--key"; key ]
        Assert.True((publishCode = 0), publishErr)
        git greet [ "init"; "-q" ]
        git greet [ "add"; "-A" ]
        git greet [ "commit"; "-qm"; "v1" ]
        git greet [ "tag"; "v1" ]
        app project greet

        // act
        let beforeFetch, _, beforeFetchCode, _ = forgcWith project home [ "check" ]
        let _, fetchErr, fetchCode, _ = forgcWith project home [ "fetch" ]
        let untrusted, untrustedErr, untrustedCode, _ = forgcWith project home [ "check" ]
        let _, trustErr, trustCode, _ = forgcWith project home [ "trust"; publicKey ]
        let trusted, trustedErr, trustedCode, _ = forgcWith project home [ "check" ]
        let cached = Directory.GetDirectories(Path.Combine(home, "cache", "git")) |> Array.exactlyOne
        let signature = Path.Combine(cached, "v1", "forg.sig")
        File.WriteAllText(signature, File.ReadAllText(signature).Replace("effectful yes", "effectful no"))
        let _, tamperedErr, tamperedCode, _ = forgcWith project home [ "check" ]

        // assert
        Assert.Equal(1, beforeFetchCode)
        Assert.True((fetchCode = 0), fetchErr)
        Assert.Equal(1, untrustedCode)
        Assert.Contains("signed with a key you have not approved", untrusted + untrustedErr)
        Assert.True((trustCode = 0), trustErr)
        Assert.True((trustedCode = 0), trustedErr)
        Assert.Contains("No errors", trusted)
        Assert.Equal(1, tamperedCode)
        Assert.Contains("The signature of me/greet is not valid", tamperedErr)

    [<Fact>]
    member _.``a pure package from git needs no signature, but its files are locked``() =
        // arrange
        let home = workDir "signing-pure"
        let greet = Path.Combine(home, "greet")
        let project = Path.Combine(home, "app")
        package greet "me/greet" "Greet = module where [\n  text name::String = \"Hello, {name}\";\n  hello name::String = text name\n]\n"
        git greet [ "init"; "-q" ]
        git greet [ "add"; "-A" ]
        git greet [ "commit"; "-qm"; "v1" ]
        git greet [ "tag"; "v1" ]
        app project greet
        File.WriteAllText(Path.Combine(project, "src", "Main.forg"), "Main = module where [\n  import Greet;\n  main world::World = Console.print (Greet.hello \"Ada\") world\n]\n")

        // act
        let _, fetchErr, fetchCode, _ = forgcWith project home [ "fetch" ]
        let checkedOut, checkErr, checkCode, _ = forgcWith project home [ "check" ]
        let cached = Directory.GetDirectories(Path.Combine(home, "cache", "git")) |> Array.exactlyOne
        File.AppendAllText(Path.Combine(cached, "v1", "Greet.forg"), "\n")
        let _, changedErr, changedCode, _ = forgcWith project home [ "check" ]

        // assert
        Assert.True((fetchCode = 0), fetchErr)
        Assert.True((checkCode = 0), checkErr)
        Assert.Contains("No errors", checkedOut)
        Assert.Contains("sha256", File.ReadAllText(Path.Combine(project, "forg.lock")))
        Assert.Equal(1, changedCode)
        Assert.Contains("have changed since forg.lock was written", changedErr)

    [<Fact>]
    member _.``the signed release list warns about yanked versions and stops compromised or lost ones``() =
        // arrange
        let home = workDir "signing-releases"
        let greet = Path.Combine(home, "greet")
        let project = Path.Combine(home, "app")
        package greet "me/greet" effectful
        let key = Path.Combine(home, "me.key")
        let newKey = Path.Combine(home, "new.key")
        let created, keyErr, keyCode, _ = forgcWith home home [ "key"; "new"; key ]
        Assert.True((keyCode = 0), keyErr)
        let _, newKeyErr, newKeyCode, _ = forgcWith home home [ "key"; "new"; newKey ]
        Assert.True((newKeyCode = 0), newKeyErr)
        let publicKey = created.Split('\n') |> Array.map (fun l -> l.Trim()) |> Array.filter (fun l -> l <> "") |> Array.last
        let _, publishErr, publishCode, _ = forgcWith greet home [ "publish"; "--key"; key; "--version"; "v1" ]
        Assert.True((publishCode = 0), publishErr)
        git greet [ "init"; "-q" ]
        git greet [ "add"; "-A" ]
        git greet [ "commit"; "-qm"; "v1" ]
        git greet [ "tag"; "v1" ]
        app project greet
        let _, trustErr, trustCode, _ = forgcWith project home [ "trust"; publicKey ]
        Assert.True((trustCode = 0), trustErr)
        let releases = Path.Combine(greet, "releases.forg")

        // act
        let _, fetchErr, fetchCode, _ = forgcWith project home [ "fetch" ]
        let _, yankErr, yankCode, _ = forgcWith greet home [ "withdraw"; "v1"; "yanked"; "breaks"; "on"; "Node"; "--key"; key ]
        git greet [ "commit"; "-qam"; "yank" ]
        let yanked, yankedErr, yankedCode, _ = forgcWith project home [ "fetch" ]
        let _, handoverErr, handoverCode, _ = forgcWith greet home [ "handover"; "--key"; key; "--new-key"; newKey ]
        git greet [ "commit"; "-qam"; "handover" ]
        let handedOver, handedOverErr, handedOverCode, _ = forgcWith project home [ "fetch" ]
        let _, compromiseErr, compromiseCode, _ = forgcWith greet home [ "withdraw"; "v1"; "compromised"; "key"; "leaked"; "--key"; newKey ]
        git greet [ "commit"; "-qam"; "compromised" ]
        let _, compromisedErr, compromisedCode, _ = forgcWith project home [ "fetch" ]
        let kept = File.ReadAllLines releases |> Array.filter (fun l -> not (l.StartsWith "release "))
        File.WriteAllLines(releases, kept)
        git greet [ "commit"; "-qam"; "lose v1" ]
        let _, lostErr, lostCode, _ = forgcWith project home [ "fetch" ]

        // assert
        Assert.True((fetchCode = 0), fetchErr)
        Assert.True((yankCode = 0), yankErr)
        Assert.True((yankedCode = 0), yankedErr)
        Assert.Contains("is yanked: breaks on Node", yanked)
        Assert.True((handoverCode = 0), handoverErr)
        Assert.True((handedOverCode = 0), handedOverErr)
        Assert.Contains("is yanked", handedOver)
        Assert.True((compromiseCode = 0), compromiseErr)
        Assert.Equal(1, compromisedCode)
        Assert.Contains("is marked compromised: key leaked", compromisedErr)
        Assert.Equal(1, lostCode)
        Assert.Contains("is not signed by its key", lostErr)

type CompiledTests() =
    [<Fact>]
    member _.``forgc runs a test that calls .NET as compiled code``() =
        // act
        let output, err, code, _ = (runForgcWith "dotnet" [ "check"; Path.Combine(dir "programs", "dotnet.forg") ]).Value

        // assert
        Assert.True((code = 0), err)
        Assert.Contains("2 tests passed.", output)
        Assert.DoesNotContain("not run", output + err)

    [<Fact>]
    member _.``a failing test that calls .NET shows both sides``() =
        // arrange
        let work = workDir "compiled-test-failed"
        let file = Path.Combine(work, "Failing.forg")
        File.WriteAllText(file, "Failing = module where [\n  import dotnet \"System\" where [ pure Math.Max :: Int -> Int -> Int ];\n  test \"bigger\" = Math.Max 3 7 == 3\n]\n")

        // act
        let _, err, code, _ = (runForgcWith "dotnet" [ "check"; file ]).Value

        // assert
        Assert.Equal(1, code)
        Assert.Contains("TEST FAILED", err)
        Assert.Contains("The left side is:\n\n    7\n\nAnd the right side is:\n\n    3", normalize err)

    [<Fact>]
    member _.``forgc on wasm still says that a test calling .NET was not run``() =
        match forgcCommand "wasmtime" with
        | None -> ()
        | Some(exe, args) ->
            // arrange
            let dotnetRoot = Path.GetFullPath(Path.Combine(Path.GetDirectoryName(typeof<obj>.Assembly.Location), "..", "..", ".."))
            let withDotnet = List.take (args.Length - 1) args @ [ "--dir"; dotnetRoot; List.last args ]

            // act
            let output, err, code, _ = runIn repoRoot exe (withDotnet @ [ "check"; "tests/programs/dotnet.forg" ]) ""

            // assert
            Assert.True((code = 0), err)
            Assert.Contains("2 tests not run.", output)

type Wit(output: Xunit.Abstractions.ITestOutputHelper) =
    static member ComponentPrograms =
        [ "barrier"; "bigint"; "calculator"; "collections"; "events"; "floats"; "json"; "multimodule"; "parallel"; "readline"; "strings"; "timeouts"; "unicode"; "wait" ]
        |> List.map (fun n -> [| box n |])

    static member P3Programs =
        [ "barrier"; "calculator"; "compiletime"; "continuations"; "events"; "folders"; "parallel"; "process"; "readline"; "timeouts"; "trycatch"; "wait" ]
        |> List.map (fun n -> [| box n |])

    static member private BuildComponent(file: string, out: string, flags: string list) =
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; file; "-I"; "lib"; "-I"; dir "programs"; "--target"; "wasm"; "--component"; "-o"; out ] @ flags)).Value
        Assert.True((code = 0), err)
        Directory.GetFiles(out, "*.wasm") |> Array.exactlyOne

    static member private RunP3(wasm: string, stdin: string option) = Wit.RunP3With(wasm, [], stdin)

    static member private RunP3With(wasm: string, extra: string list, stdin: string option) =
        findExe "wasmtime"
        |> Option.map (fun exe ->
            let psi = ProcessStartInfo(exe)

            for a in [ "run"; "-S"; "p3"; "-W"; "gc=y,function-references=y,tail-call=y,component-model-async=y,component-model-async-stackful=y,component-model-more-async-builtins=y"; "--dir"; "." ] @ extra @ [ wasm ] do
                psi.ArgumentList.Add a

            psi.WorkingDirectory <- Path.GetDirectoryName wasm
            execute psi stdin)

    static member private Expected(name: string) =
        let wasiGolden = Path.Combine(dir "programs", name + ".wasi.out")
        normalize (File.ReadAllText(if File.Exists wasiGolden then wasiGolden else Path.Combine(dir "programs", name + ".out")))

    static member private Input(name: string) =
        let input = Path.Combine(dir "programs", name + ".in")
        if File.Exists input then Some(File.ReadAllText input) else None

    [<Theory>]
    [<MemberData("ComponentPrograms")>]
    member _.``a program built as a component by forgc prints its golden output on wasmtime``(name: string) =
        // arrange
        let wasm = Wit.BuildComponent(Path.Combine(dir "programs", name + ".forg"), workDir ("forgc-component-" + name), [])
        validate output wasm

        // act
        let result = runWasm "wasmtime" wasm (Wit.Input name)

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, runErr, runCode) ->
            Assert.True((runCode = 0), runErr)
            Assert.Equal(Wit.Expected name, normalize stdout)

    static member private ForgcComponent(name: string, out: string, providers: string list) = Wit.ForgcComponentWith(name, out, providers, [])

    static member private ForgcComponentWith(name: string, out: string, providers: string list, flags: string list) =
        let withs = providers |> List.collect (fun p -> [ "--with"; p ])
        let _, err, code, _ = (runForgcWith "dotnet" ([ "build"; witFile (name + ".forg"); "-I"; "lib"; "--target"; "wasm"; "--component"; "-o"; out ] @ withs @ flags)).Value
        Assert.True((code = 0), err)
        Path.Combine(out, name + ".wasm")

    [<Fact>]
    member _.``forgc makes a component with a WIT file from an exported module``() =
        // arrange
        let out = workDir "forgc-wit-geometry"

        // act
        let wasm = Wit.ForgcComponent("Geometry", out, [])

        // assert
        Assert.Equal(File.ReadAllText(witFile "Geometry.wit"), File.ReadAllText(Path.Combine(out, "Geometry.wit")))
        validate output wasm

        match wasmtimeInvoke wasm "describe(\"a square\", 4)" with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some result ->
            Assert.Equal("\"a square has 4 sides\"", result)
            Assert.Equal(Some "9", wasmtimeInvoke wasm "area(circle({x: 2.0, y: 1.5}))")
            Assert.Equal(Some "[small, large]", wasmtimeInvoke wasm "sizes([1.0, 20.0])")
            Assert.Equal(Some "err(\"not a number: x\")", wasmtimeInvoke wasm "parse(\"x\")")
            Assert.Equal(Some "some(1)", wasmtimeInvoke wasm "find([\"a\", \"b\"], \"b\")")
            Assert.Equal(Some "measuring 2.5\n5", wasmtimeInvoke wasm "measure(2.5)")

    [<Fact>]
    member _.``forgc composes a component with the one it imports through WIT``() =
        // arrange
        let out = workDir "forgc-wit-app"
        let geometry = Wit.ForgcComponent("Geometry", Path.Combine(out, "geometry"), [])

        // act
        let app = Wit.ForgcComponent("App", out, [ geometry ])

        // assert
        validate output app

        match runWasm "wasmtime" app None with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code) ->
            Assert.True((code = 0), sprintf "App exited with %d:\n%s" code err)
            Assert.Equal(normalize (File.ReadAllText(witFile "App.out")), normalize stdout)

    [<Fact>]
    member _.``forgc imports a WASI interface from the host through WIT``() =
        // arrange
        let out = workDir "forgc-wit-arguments"

        // act
        let wasm = Wit.ForgcComponent("Arguments", out, [])

        // assert
        match runWasm "wasmtime" wasm None with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code) ->
            Assert.True((code = 0), sprintf "Arguments exited with %d:\n%s" code err)
            Assert.Equal("1 argument: [\"Arguments.wasm\"]\n", normalize stdout)

    [<Fact>]
    member _.``an exported module works as a component on WASI 0.3``() =
        // arrange
        let wasm = Wit.ForgcComponentWith("Geometry", workDir "forgc-p3-geometry", [], [ "--p3" ])
        let invoke call =
            Wit.RunP3With(wasm, [ "--invoke"; call ], None)
            |> Option.map (fun (out, err, code, _) ->
                Assert.True((code = 0), sprintf "wasmtime --invoke %s exited with %d:\n%s" call code err)
                out.Trim())

        // act
        let described = invoke "describe(\"a square\", 4)"

        // assert
        match described with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some result ->
            Assert.Equal("\"a square has 4 sides\"", result)
            Assert.Equal(Some "9", invoke "area(circle({x: 2.0, y: 1.5}))")
            Assert.Equal(Some "err(\"not a number: x\")", invoke "parse(\"x\")")
            Assert.Equal(Some "measuring 2.5\n5", invoke "measure(2.5)")

    [<Theory>]
    [<InlineData("p3")>]
    [<InlineData("p2")>]
    member _.``a component on WASI 0.3 is composed with the one it imports through WIT``(provider: string) =
        // arrange
        let out = workDir ("forgc-p3-app-" + provider)
        let geometry = Wit.ForgcComponentWith("Geometry", Path.Combine(out, "geometry"), [], (if provider = "p3" then [ "--p3" ] else []))

        // act
        let app = Wit.ForgcComponentWith("App", out, [ geometry ], [ "--p3" ])

        // assert
        match Wit.RunP3(app, None) with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), sprintf "App exited with %d:\n%s" code err)
            Assert.Equal(normalize (File.ReadAllText(witFile "App.out")), normalize stdout)

    [<Fact>]
    member _.``a component on WASI 0.3 imports a WASI interface from the host through WIT``() =
        // arrange
        let wasm = Wit.ForgcComponentWith("Arguments", workDir "forgc-p3-arguments", [], [ "--p3" ])

        // act
        let result = Wit.RunP3(wasm, None)

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), sprintf "Arguments exited with %d:\n%s" code err)
            Assert.Equal("1 argument: [\"Arguments.wasm\"]\n", normalize stdout)

    [<Theory>]
    [<MemberData("P3Programs")>]
    member _.``a program built for WASI 0.3 prints its golden output on wasmtime``(name: string) =
        // arrange
        let wasm = Wit.BuildComponent(Path.Combine(dir "programs", name + ".forg"), workDir ("forgc-p3-" + name), [ "--p3" ])

        // act
        let result = Wit.RunP3(wasm, Wit.Input name)

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, runErr, runCode, _) ->
            Assert.True((runCode = 0), runErr)
            Assert.Equal(Wit.Expected name, normalize stdout)

    [<Fact>]
    member _.``on WASI 0.3 a sleep ends while a line from stdin is still awaited``() =
        // arrange
        let work = workDir "forgc-p3-overlap"
        let file = Path.Combine(work, "overlap.forg")
        File.WriteAllText(file, "Overlap = module where [\n  main world::World = world |> (Console.readLine (line -> Console.print \"got {line}\") also (Time.sleep 200 wait Console.print \"tick\"))\n]\n")
        let wasm = Wit.BuildComponent(file, Path.Combine(work, "bin"), [ "--p3" ])

        match findExe "wasmtime" with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some exe ->
            let psi = ProcessStartInfo(exe)

            for a in [ "run"; "-S"; "p3"; "-W"; "gc=y,function-references=y,tail-call=y,component-model-async=y,component-model-async-stackful=y,component-model-more-async-builtins=y"; wasm ] do
                psi.ArgumentList.Add a

            psi.RedirectStandardInput <- true
            psi.RedirectStandardOutput <- true
            psi.UseShellExecute <- false

            // act
            use p = Process.Start psi
            let first = p.StandardOutput.ReadLine()
            p.StandardInput.WriteLine "hi"
            p.StandardInput.Close()
            let second = p.StandardOutput.ReadLine()
            p.WaitForExit()

            // assert
            Assert.Equal("tick", first)
            Assert.Equal("got hi", second)

    static member private RunWithFiles(name: string, body: string, files: (string * string) list) =
        let work = workDir ("forgc-p3-" + name)
        let file = Path.Combine(work, "reads.forg")
        File.WriteAllText(file, "Reads = module where [\n" + body + "\n]\n")
        let wasm = Wit.BuildComponent(file, Path.Combine(work, "bin"), [ "--p3" ])

        for path, text in files do
            File.WriteAllText(Path.Combine(Path.GetDirectoryName wasm, path), text)

        Wit.RunP3(wasm, None)

    static member private Shown = "  shown r::Result<String, String> = match r [ Ok text -> \"got {String.length text}\"; Err e -> \"failed {e}\" ];\n"

    [<Fact>]
    member _.``on WASI 0.3 a sleep ends while a file is still being read``() =
        // arrange
        let body = Wit.Shown + "  main world::World = world |> (File.readText \"big.txt\" (r -> Console.print (shown r)) also (Time.sleep 1 wait Console.print \"tick\"))"

        // act
        let result = Wit.RunWithFiles("read-overlap", body, [ "big.txt", String('a', 8000000) ])

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), err)
            Assert.Equal("tick\ngot 8000000\n", normalize stdout)

    [<Fact>]
    member _.``on WASI 0.3 a small file is read before a large one that was opened first``() =
        // arrange
        let body = "  shown name::String r::Result<String, String> = match r [ Ok text -> \"{name} {String.length text}\"; Err e -> \"failed {e}\" ];\n  main world::World = world |> (File.readText \"big.txt\" (r -> Console.print (shown \"big\" r)) also File.readText \"small.txt\" (r -> Console.print (shown \"small\" r)))"

        // act
        let result = Wit.RunWithFiles("read-two", body, [ "big.txt", String('a', 8000000); "small.txt", "x" ])

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), err)
            Assert.Equal("small 1\nbig 8000000\n", normalize stdout)

    [<Fact>]
    member _.``on WASI 0.3 more files are read at once than may be open``() =
        // arrange
        let body = "  one n::Int world::World = world |> File.readText \"f{n}.txt\" (r -> Console.print (match r [ Ok text -> text; Err e -> \"failed {e}\" ]));\n  main world::World = List.foldl (n w -> w also one n world) world (List.range 1 40)"
        let files = [ for n in 1..40 -> sprintf "f%d.txt" n, sprintf "file %02d" n ]

        // act
        let result = Wit.RunWithFiles("read-many", body, files)

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), err)
            Assert.Equal<string list>(List.map snd files, (normalize stdout).Trim().Split('\n') |> Array.sort |> List.ofArray)

    [<Fact>]
    member _.``on WASI 0.3 a cancelled call stops reading its file``() =
        // arrange
        let body = Wit.Shown + "  main world::World =\n    world\n      |> Call.onCancel (Console.print \"cancelled\")\n      |> (Call.timeout 1 also File.readText \"big.txt\" (r -> Console.print (shown r)))"

        // act
        let result = Wit.RunWithFiles("read-cancel", body, [ "big.txt", String('a', 8000000) ])

        // assert
        match result with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code, _) ->
            Assert.True((code = 0), err)
            Assert.Equal("cancelled\n", normalize stdout)

    [<Fact>]
    member _.``an exported module becomes a component with a WIT file``() =
        // arrange
        let out = workDir "wit-geometry"

        // act
        let wasm = buildComponent "Geometry" out []

        // assert
        golden (witFile "Geometry.wit") (File.ReadAllText(Path.Combine(out, "Geometry.wit")))
        validate output wasm

        match wasmtimeInvoke wasm "describe(\"a square\", 4)" with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some result ->
            Assert.Equal("\"a square has 4 sides\"", result)
            Assert.Equal(Some "9", wasmtimeInvoke wasm "area(circle({x: 2.0, y: 1.5}))")
            Assert.Equal(Some "[small, large]", wasmtimeInvoke wasm "sizes([1.0, 20.0])")
            Assert.Equal(Some "err(\"not a number: x\")", wasmtimeInvoke wasm "parse(\"x\")")
            Assert.Equal(Some "some(1)", wasmtimeInvoke wasm "find([\"a\", \"b\"], \"b\")")
            Assert.Equal(Some "measuring 2.5\n5", wasmtimeInvoke wasm "measure(2.5)")

    [<Fact>]
    member _.``a component imports another one through WIT``() =
        // arrange
        let out = workDir "wit-app"
        let geometry = buildComponent "Geometry" (Path.Combine(out, "geometry")) []

        // act
        let app = buildComponent "App" out [ geometry ]

        // assert
        validate output app

        match runWasm "wasmtime" app None with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code) ->
            Assert.True((code = 0), sprintf "App exited with %d:\n%s" code err)
            golden (witFile "App.out") stdout

    [<Fact>]
    member _.``a component imports a WASI interface from the host through WIT``() =
        // arrange
        let out = workDir "wit-arguments"

        // act
        let wasm = buildComponent "Arguments" out []

        // assert
        validate output wasm

        match runWasm "wasmtime" wasm None with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some(stdout, err, code) ->
            Assert.True((code = 0), sprintf "Arguments exited with %d:\n%s" code err)
            Assert.Equal("1 argument: [\"Arguments.wasm\"]\n", normalize stdout)

    [<Fact>]
    member _.``an exported module is a static class for .NET code``() =
        // arrange
        let file = witFile "Geometry.forg"
        let out = workDir "wit-dotnet"

        let dll =
            match Driver.build file (File.ReadAllText file) out with
            | Ok(dll, _) -> dll
            | Error ds -> failwithf "Geometry did not build for .NET:\n%s" (Driver.renderDiagnostics false file (File.ReadAllText file) ds)

        // act
        let geometry = loadedAlone(dll).GetType("Forg.Exports.Geometry")
        let call name (args: obj[]) = geometry.GetMethod(name: string).Invoke(null, args)

        // assert
        Assert.Equal(box "a square has 4 sides", call "Describe" [| "a square"; Numerics.BigInteger 4 |])
        Assert.Equal(box 5.0, call "Measure" [| 2.5 |])
        Assert.Equal("Ok 42", Forg.Runtime.Prims.Show(call "Parse" [| "42" |]))

    [<Fact>]
    member _.``forgc makes an exported module a static class for .NET code``() =
        // arrange
        let out = workDir "forgc-wit-dotnet"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; witFile "Geometry.forg"; "-o"; out; "--runtime"; runtimeDll ]).Value
        Assert.True((code = 0), err)

        // act
        let geometry = loadedAlone(Path.Combine(out, "Geometry.dll")).GetType("Forg.Exports.Geometry")
        let describe = geometry.GetMethod "Describe"
        let call name (args: obj[]) = geometry.GetMethod(name: string).Invoke(null, args)

        // assert
        Assert.Equal<string[]>([| "name"; "count" |], describe.GetParameters() |> Array.map (fun p -> p.Name))
        Assert.Equal(typeof<Numerics.BigInteger>, (describe.GetParameters()).[1].ParameterType)
        Assert.Equal(box "a square has 4 sides", call "Describe" [| "a square"; Numerics.BigInteger 4 |])
        Assert.Equal(box 5.0, call "Measure" [| 2.5 |])
        Assert.Equal("Ok 42", Forg.Runtime.Prims.Show(call "Parse" [| "42" |]))

    [<Fact>]
    member _.``an exported function called from .NET writes its effect graph``() =
        // arrange
        let out = workDir "forgc-wit-dotnet-graph"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; witFile "Geometry.forg"; "-o"; out; "--runtime"; runtimeDll ]).Value
        Assert.True((code = 0), err)
        let geometry = loadedAlone(Path.Combine(out, "Geometry.dll")).GetType("Forg.Exports.Geometry")
        let file = Path.Combine(out, "graph.json")

        // act
        Forg.Runtime.Graph.Configure file

        try
            geometry.GetMethod("Report").Invoke(null, [| box "hello" |]) |> ignore
        finally
            Forg.Runtime.Graph.Configure null

        // assert
        use json = Text.Json.JsonDocument.Parse(File.ReadAllText file)

        let report =
            json.RootElement.GetProperty("calls").EnumerateArray()
            |> Seq.filter (fun c -> c.GetProperty("label").GetString() = "Report")
            |> Seq.exactlyOne

        Assert.Equal<string list>(
            [ "Console.print" ],
            [ for n in report.GetProperty("nodes").EnumerateArray() -> n.GetProperty("label").GetString() ]
        )

    [<Fact>]
    member _.``an export of a component writes its effect graph``() =
        // arrange
        let out = workDir "forgc-wit-component-graph"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; witFile "Geometry.forg"; "--target"; "wasm"; "--component"; "--dump-graph"; "-o"; out ]).Value
        Assert.True((code = 0), err)

        match findExe "wasmtime" with
        | None -> output.WriteLine "wasmtime is not installed; skipped."
        | Some exe ->
            let psi = ProcessStartInfo(exe)

            for a in [ "run"; "-W"; "gc=y,function-references=y,tail-call=y,exceptions=y"; "--invoke"; "measure(2.5)"; Path.Combine(out, "Geometry.wasm") ] do
                psi.ArgumentList.Add a

            // act
            let stdout, graph, runCode, _ = execute psi None

            // assert
            Assert.True((runCode = 0), graph)
            Assert.Equal("measuring 2.5\n5\n", normalize stdout)
            Assert.Equal("-- effect graph --\n-- call #1 measure --\n#2 Console.print\n#3 barrier <- #2\n", normalize graph)

    [<Fact>]
    member _.``an exported module is called from JavaScript on Node``() =
        // arrange
        let out = workDir "forgc-wit-node"
        let _, err, code, _ = (runForgcWith "dotnet" [ "build"; witFile "Geometry.forg"; "--target"; "wasm"; "--host"; "node"; "--dump-graph"; "-o"; out ]).Value
        Assert.True((code = 0), err)
        golden (Path.GetFullPath(witFile "Geometry.d.ts")) (File.ReadAllText(Path.Combine(out, "Geometry.d.ts")))

        match findExe "node" with
        | None -> output.WriteLine "node is not installed; skipped."
        | Some node ->
            // act
            let stdout, graph, runCode, _ = runIn out node [ "--no-warnings"; Path.GetFullPath(witFile "geometry.mjs"); Path.GetFullPath(Path.Combine(out, "Geometry.mjs")) ] ""

            // assert
            Assert.True((runCode = 0), graph)
            golden (Path.GetFullPath(witFile "geometry.node.out")) stdout
            Assert.StartsWith("-- effect graph --\n-- call #1 report --\n#2 Console.print\n#3 barrier <- #2\n-- call #2 measure --\n", normalize graph)

    static member Errors =
        Directory.GetFiles(Path.Combine("tests", "wit", "errors"), "*.forg")
        |> Array.sort
        |> Array.map (fun f -> [| box (f.Replace('\\', '/')) |])

    [<Theory>]
    [<MemberData("Errors")>]
    member _.``a WIT error matches its golden file``(file: string) =
        // arrange
        let source = File.ReadAllText file
        let target = if file.Contains "dotnet" then Prelude.DotNet else Prelude.Wasi

        // act
        let result = Driver.compileFor target file source

        // assert
        match result with
        | Ok _ -> failwithf "%s was expected to fail" file
        | Error ds -> golden (Path.ChangeExtension(file, ".txt")) (Driver.renderDiagnostics false file source ds)
