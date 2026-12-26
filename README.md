# forg

Forg is a lazy, pure functional language. A program does not *do* things. It builds a graph of effects
inside a value of type `World`. When an entrypoint returns that `World`, the runtime runs the graph, with as
much parallelism as the dependencies allow. Forg has three backends, .NET, WebAssembly and LLVM, and four targets:
`dotnet`, `wasi`, `browser` and `llvm`.

```
Hello = module where [
  main world::World =
    File.readText "a.txt" (a ->
    File.readText "b.txt" (b ->
    try Console.print "{a?}{b?}"
    catch (e -> Console.print "Error: {e}"))) world      # a and b are read in parallel
]
```

- **Lazy and pure.** Functions have no side effects. Only the `World` returned from `main` does anything.
  Postfix `!` evaluates a value at once where laziness would keep too much memory alive.
- **Parallel by default.** Effects run in parallel unless data or an explicit barrier (`wait`) orders them.
- **Evaluated at compile time.** Everything that does not depend on the `World` is computed by the compiler,
  and tests run while compiling.
- **Elm-style error messages.** They are part of the language.
- **Three backends.** CIL for .NET, WasmGC for WASI on wasmtime and Node, and LLVM for native programs.

> **Status:** The bootstrap compiler is written in F# (`src/`). The compiler written in forg (`compiler/`,
> called `forgc`) parses, type checks and builds both .NET and wasm, and it can build itself. Libraries such as
> `Combinators`, `Json` and `Http` are in [lib/](lib/README.md). Projects, packages and calling forg from C# and
> JavaScript are designed but not built yet. The full design is in [docs/SPEC.md](docs/SPEC.md), and what works
> today is in its [implementation status](docs/SPEC.md#15-implementation-status).

## Contents
1. [Quick start](#quick-start)
2. [A tour in code](#a-tour-in-code)
3. [Targets](#targets)
4. [Libraries with target files](#libraries-with-target-files)
5. [Projects and packages (partly planned)](#projects-and-packages-partly-planned)
6. [Calling forg from C# and JavaScript (planned)](#calling-forg-from-c-and-javascript-planned)
7. [Repository layout](#repository-layout)

---

## Quick start

You need the .NET 10 SDK. Node 24 or wasmtime is only needed to run wasm.

```bash
dotnet build src/forg
```

```bash
dotnet run --project src/forg -- run tests/programs/helloworld.forg
```

The main commands:

```
forg check <file.forg> [--target dotnet|wasm|browser] [--host wasmtime|node]   type check, run compile-time tests
forg build <file.forg> [-o <dir>] [--target dotnet|wasm] [--host wasmtime|node]
forg run   <file.forg> [--target dotnet|wasm] [--host wasmtime|node] [--dump-graph]

-I <folder>     also look for imported modules in <folder> (FORG_PATH works too), for example -I lib
```

There are also `forg parse`, `resolve`, `types` and `core`, which print each stage of the compiler.

A built program runs on its own:

```bash
dotnet out/HelloWorld.dll
```

```bash
node out/HelloWorld.mjs
```

### Installing `forgc`

`forgc`, the compiler written in forg, is needed for [projects](#projects-and-packages-partly-planned) and custom
syntax. Build it with the F# compiler, and again whenever `compiler/` or `src/Forg.Runtime` changes:

```bash
dotnet run --project src/forg -- build compiler/Forgc.forg -I lib -o out/forgc && cp -r lib out/forgc/
```

The libraries go next to `Forg.Runtime.dll`, because that is where `forgLib` in a project file points (pass
`--lib <folder>` to use another folder).

`compiler/` also has a `Project.forg`, so once `forgc` is installed, `cd compiler && forgc check` checks the compiler
with itself.

To run it as `forgc` from any folder, save this as `~/.local/bin/forgc`, with the path to your copy of this
repository, and make it executable with `chmod +x ~/.local/bin/forgc`:

```sh
#!/bin/sh
forgc="$HOME/Development/forg/out/forgc"
exec dotnet "$forgc/Forgc.dll" --runtime "$forgc/Forg.Runtime.dll" "$@"
```

Then make a project, and check, build and run it:

```bash
forgc new me/hello
cd hello
forgc check
forgc build
dotnet out/dotnet/Main.dll
```

```bash
wasmtime run -W gc=y,function-references=y,tail-call=y,exceptions=y --dir . out/wasi/Main.wasm
```

`forgc new` makes a console program, with its tests in `tests/MainTests.forg`. Give a skeleton first for another kind
of project:

```
forgc new server me/web       # an HTTP server on .NET with lib/Http, and tests through Http.simulate
forgc new browser me/page     # a web page with Dom.app; forgc run serves it on localhost
forgc new web me/shop         # a server and its page in one project, sharing an Api module
forgc new library me/shapes   # a library with one module, for `path` in the deps of other projects
```

### Tools

```bash
forgc run --watch                       # build and start again on every save; pages reload by themselves
forgc check --watch                     # check and run the tests on every save
forgc fmt src/Main.forg                 # format in place; --check lists files that would change
forgc type src/Main.forg:12:8           # the type at line 12, column 8; --json for scripts
forgc def src/Main.forg:12:8            # where the name there is defined
forgc symbols src/Main.forg             # the definitions of a file
forgc lsp -I lib                        # a language server on stdin and stdout
```

The VS Code extension in [editors/vscode](editors/vscode/README.md) runs `forgc lsp`. `forg run --dump-graph=graph.json`
writes the effect graph of a run, and [tools/graph](tools/graph/README.md) is a viewer for it in the browser.

---

## A tour in code

Each example is a complete program. Save it as a `.forg` file and run it with `forg run`. They are trimmed
versions of the golden tests in [tests/programs](tests/programs).

### Hello world

A file holds one module, with the same name as the file. `main` takes the `World` and returns a new one with an
effect on it. `World` is always the last parameter.

```forg
HelloWorld = module where [
  main world::World =
    Console.print greeting world
    where [
      greeting = "Hello world!"
    ]
]
```

### Records, sum types and pattern matching

Blocks use `[ ]`, and items in a block are separated by `;`. Indentation does not matter.

```forg
Shapes = module where [
  Person = type name::String, age::Int;
  Shape = type | Circle radius::Float | Rect w::Float h::Float;

  older p::Person = { p | age = p.age + 1 };

  area s::Shape =
    match s [
      Circle r -> 3.0 * r * r;
      Rect w h -> w * h
    ];

  main world::World =
    Console.print "{ada.name} is {(older ada).age}" world
      wait Console.print "areas: {area (Circle 2.0)} and {area (Rect 2.0 3.5)}"
    where [
      ada = { name = "Ada", age = 36 }
    ]
]
```

`match` must cover every case. If it doesn't, the compiler lists the missing patterns.

### Parallel effects, `also` and `wait`

Effects on the same `World` with no data between them run at the same time. `also` joins branches, and `wait` is a
barrier: everything before it finishes before anything after it starts. On .NET, the three sleeps take 0.5 seconds in
all, not 1.5.

```forg
Parallel = module where [
  main world::World =
    (Time.sleep 500 world also Time.sleep 500 world also Time.sleep 500 world)
      wait Console.print "done"
      wait countdown 3;

  countdown n::Int =
    if n == 0 then Console.print "liftoff" else Console.print "{n}" wait countdown (n - 1)
]
```

`forg run --dump-graph` prints the effect graph the program built.

`wait` can also come last. Then whatever the caller puts on the `World` next waits for the whole function:

```forg
save doc::Doc =
  writeText doc also writeIndex doc
    wait Console.print "saved"
    wait;
```

Postfix `!` means "evaluate this now" and never orders effects. forg is lazy, so `Done (f x) rest` stores a pending
`f x` that holds on to `f` and `x` until someone needs the result. `Done (f x)! rest` builds the value at once.
`lib/Combinators.forg` does this, so a parse gives a tree of finished nodes.

### Continuations and errors

An effect that gives a value passes it to a continuation. The continuation is called *while the graph is
built*, with a lazy promise, so nesting shows scope, not order. Below, the two reads run in parallel.

Effects that can fail give a `Result`. `x?` takes the value out of an `Ok`, and any `Err` makes the whole
`try` take the `catch` branch.

```forg
Files = module where [
  parsePort text::String =
    match String.toInt text [ Just n -> Ok n; Nothing -> Err "not a number: {text}" ];

  main world::World =
    (File.writeText "a.tmp" "80" world also File.writeText "b.tmp" "80" world)
      wait File.readText "a.tmp" (a ->
         File.readText "b.tmp" (b ->
         Console.print (try "port {(parsePort (a? ++ b?))?}" catch (e -> "failed: {e}"))
           wait File.readText "missing.tmp" (m ->
             Console.print (try m? catch (e -> "no file, as expected")))))
]
```

### Modules, signatures and implicits

A module is a value, and a signature describes one. There are no traits: a trait is a signature, and an
implementation is a module marked `implicit`, which the compiler passes for you.

```forg
Describing = module where [
  Person = type name::String, age::Int;

  Describe<a> = sig where [ describe :: a -> String ];

  implicit DescribePerson = module where [
    describe p = "{p.name} ({p.age})"
  ] :: Describe<Person>;

  Shouting = module where [
    describe p = String.toUpper p.name ++ "!"
  ] :: Describe<Person>;

  listAll {D::Describe<a>} xs::List<a> = String.join ", " (List.map D.describe xs);

  people = [{ name = "Ada", age = 36 }, { name = "Alan", age = 41 }];

  main world::World =
    Console.print (listAll people) world
      wait Console.print (listAll {Shouting} people)
]
```

`{D::Describe<a>}` is an implicit parameter. The first call gets `DescribePerson` filled in, and the second
passes `Shouting` explicitly. Signatures can also hide types (`T :: type`), and functors are functions from
module to module; see [tests/programs/functors.forg](tests/programs/functors.forg).

### Programs over several files

`import` reads another file, relative to the importing file. Names are used with the module name in front, and
`exposing` lets some of them be used without it.

```
import Shapes;                                   # Shapes.forg
import Geometry.Vec2 exposing [ Vector; add ];   # Geometry/Vec2.forg, the module is called Vec2
```

See [tests/programs/multimodule.forg](tests/programs/multimodule.forg) and the files under
[tests/programs/Lib](tests/programs/Lib).

### Compile time: evaluation and tests

Values that do not depend on the `World` are computed by the compiler and baked into the output. `test`
declarations run while compiling, and a failing test is a compile error. `simulate` runs an effect against a fake
`World` and returns what it did, so effects can be tested too.

```forg
CompileTime = module where [
  banner = List.repeat 3 "ho" |> String.join " ";
  fib n::Int = if n < 2 then n else fib (n - 1) + fib (n - 2);

  askAndGreet world::World =
    Console.print "Name?" world wait Console.readLine (name -> Console.print "Hello, {name}!");

  test "fib" = fib 20 == 6765;
  test "greets" =
    simulate ["Ada"] askAndGreet == [Print "Name?", Barrier, ReadLine, Print "Hello, Ada!"];

  main world::World = Console.print "{banner} {fib 25}" world
]
```

### Long-running programs: events and `Ref`

Events are infinite lazy lists, and matching on the list waits for the next event. `Ref` holds shared state with
atomic updates.

```forg
Events = module where [
  main world::World =
    counter world wait Console.lines (lines -> numbered 1 lines);

  numbered n::Int lines::List<String> =
    match lines [
      [] -> Console.print "end of input";
      [line, ...rest] -> Console.print "{n}: {line}" wait numbered (n + 1) rest
    ];

  counter world::World =
    Ref.new 0 (r ->
      Ref.modify r (n -> n + 1) ignore
        also Ref.modify r (n -> n + 10) ignore
        wait Ref.read r (n -> Console.print "count: {n}")) world
    where [ ignore x w = w ]
]
```

### An HTTP service

HTTP is not built in. It is the library [lib/Http](lib/Http/README.md), written in forg on top of ASP.NET Core.
Routing is pattern matching, and every request is its own call with its own `World`, so requests run in parallel.
A request can be given a timeout, and the server stops cleanly on SIGTERM.
Build with `-I lib`.

```forg
Service = module where [
  import Http;

  handle visits req::Http.Request respond =
    match List.cons req.method req.path [
      ["GET"] -> respond (Http.text 200 "Hello from forg");
      ["GET", "visits"] -> Ref.modify visits (n -> n + 1) (n -> respond (Http.text 200 "visitor {n}"));
      ["GET", "users", id] -> respond (Http.text 200 "user {id}");
      _ -> respond Http.notFound
    ];

  withVisits req respond = Ref.new 0 (visits -> handle visits req respond);

  test "root answers" = (Http.simulate [] withVisits (Http.get "/")).status == 200;

  main world::World = Ref.new 0 (visits -> Http.serve 8080 (handle visits)) world
]
```

[lib/Json](lib/Json/README.md) reads and writes JSON in pure forg, and `lib/HttpJson.forg` joins the two. `Http.Client`
sends requests from pages, .NET and Node, and `Http.ClientJson` joins it with Json.

### Calling .NET

`import dotnet` imports the listed members, typed from metadata. Members are effects unless they are marked
`pure`. A `pure` member is a normal function that may run at compile time, so it must be deterministic on every
machine.

```forg
DotNet = module where [
  import dotnet "System" where [
    pure Math.Sqrt;
    pure Int32.Parse :: String -> Result<Int, String>;
    Environment.GetEnvironmentVariable :: String -> Maybe<String>
  ];

  hypotenuse = Math.Sqrt (3.0 * 3.0 + 4.0 * 4.0);
  test "parse" = Int32.Parse "42" == Ok 42;

  main world::World =
    Console.print "{hypotenuse}" world
      wait Environment.GetEnvironmentVariable "HOME" (v -> Console.print "home: {v}")
]
```

Exceptions become `Err`, `null` becomes `Maybe`, and `Task<T>` is waited for. Where .NET expects a callback
that returns a `Task`, forg passes an effect.

---

## Targets

| Target | Output | Runs on | Status |
|---|---|---|---|
| `dotnet` | `<Module>.dll` | .NET 10 | works |
| `wasi` (alias `wasm`) | `<Module>.wasm` (WasmGC, WASI preview 1) and `<Module>.mjs` | wasmtime, Node 24 (`--host`) | works |
| `browser` | — | wasm in a web page | type checking only |
| `llvm` | `<Module>.ll`, `forg_runtime.c` and the native program `<Module>` | Linux with clang, libgc and libgmp | works, `forgc` only |

```bash
dotnet run --project src/forg -- run tests/programs/records.forg --target wasm --host node
```

The built-in functions come in two groups (`core` and `targetOnly` in
[src/Forg.Types/Prelude.fs](src/Forg.Types/Prelude.fs)):

- **The core exists on every target.** It holds all pure functions (`show`, `String.*`, `Int.*`, `Float.*`,
  `List.*`, `simulate`, `simulateValue`), plus `Ref.*`, `Time.sleep`, `Console.print` and `Console.printError`. A
  program that only uses the core runs everywhere.
- **The rest exists on some targets:**

  | Built-in | dotnet | wasi | browser | llvm |
  |---|---|---|---|---|
  | `Console.readLine`, `Console.lines` | ✓ | ✓ | – | ✓ |
  | `File.readText`, `File.readBytes`, `File.writeText`, `File.writeBytes`, `File.list` | ✓ | ✓ | – | ✓ |
  | `Process.args`, `Process.exit` | ✓ | ✓ | – | ✓ |
  | `Process.run` | ✓ | – | – | ✓ |
  | `Compiled.call` | ✓ | – | – | – |
  | `import dotnet` | ✓ | – | – | – |

Using one of these on a target that lacks it is a compile error, `NOT ON THIS TARGET`, that points at the use.

The wasm backend is written without external tools: the compiler writes the binary format itself. All golden
programs except the .NET ones print the same output on .NET, wasmtime and Node. The differences for now:

- `Int` is 64-bit, and overflow is a runtime error. On .NET, `Int` has arbitrary size.
- `show` on a `Float` gives up to 15 significant digits.
- Effects run one at a time, in a valid order, and do not overlap yet.

A native program is built with forgc, which calls clang itself:

```bash
forgc build tests/programs/records.forg -I lib --target llvm --runtime src/Forg.Runtime.Llvm/forg_runtime.c -o out
./out/Records
```

It needs clang, libgc and libgmp (`sudo apt install clang-21 libgc-dev libgmp-dev` on Ubuntu). See SPEC §15, "LLVM
backend".

---

## Libraries with target files

A library that is the same on every target is one file, like `lib/Combinators.forg`. A library that needs something
from the host is a folder with one file per target:

```
lib/Http/
  module.forg        shared: types, the signature HttpSig, pure functions
  dotnet.forg        the dotnet implementation (ASP.NET Core, through import dotnet)
  wasi.node.forg     the wasi implementation, only on Node (node:http, through import js)
```

- **`import Http`** reads `Http/module.forg` and the target file for the target being built.
- **Target files are named `<target>.forg` or `<target>.<host>.forg`.** The most specific one wins.
- **One API everywhere.** Every target file is checked against the signature `<Module>Sig` in `module.forg`.
  A missing member is `MISSING MEMBERS`, and a wrong type is `TYPE MISMATCH`, in the target file.
- **The targets come from the files.** There is no manifest that can get out of sync with the code. A library
  supports the targets it has files for, intersected with the targets of the libraries it imports. A program that
  imports a library on a target it lacks gets `NOT ON THIS TARGET` on the `import` line:

  ```
  -- NOT ON THIS TARGET ------------------------------------------- src/Main.forg

  The library `Http` has no implementation for wasi on wasmtime.

   1│ import Http;
      ^^^^^^^^^^^^
  It supports: dotnet, and wasi on node.
  ```

This is also how NuGet and npm libraries are wrapped: the target files hold the `import dotnet` and `import js`
code, and users only see the forg signature. More in [lib/README.md](lib/README.md).

---

## Projects and packages (partly planned)

> `forgc` can use a `Project.forg` with packages from other folders: `forgc new`, `forgc check` and `forgc build`. Packages
> from git, wrappers, signing and versions are **not implemented yet**. This is the design in SPEC
> [§13](docs/SPEC.md#13-projects-and-packages), which says what works today.

### A project: `Project.forg`

A project is described in `Project.forg`. It is an ordinary forg module that the compiler evaluates at compile
time. It gets no `World`, so it cannot do I/O, and it is type checked like any other code.

```forg
Project = module where [
  name    = "jarl/webshop";
  version = "0.3.0";
  kind    = App;
  targets = [DotNet, Wasi];
  main    = "src/Main.forg";
  tests   = ["tests"];
  deps = [
    git  "github.com/jarl/forg-json" "v1.2.0",
    path "../forg-util",
    git  "github.com/jarl/forg-postgres" "v0.1.0"
  ];
]
```

`kind` is `App`, `Library` or `Wrapper`. A library has `modules = ["Json"]` instead of `main`, the modules that others can
import. `grammar = "src/Grammar.forg"` gives the whole project a custom syntax. `tests = ["tests"]` names folders of
test modules: their compile-time tests run with `forgc check` and `forgc build`, but they are not part of the built
program. Every skeleton of `forgc new` keeps its tests in `tests/`. Without a project file,
`forg build file.forg` works as before.

### Using packages

Each dependency becomes a library folder, just like `-I`, so its modules are imported like any other file. The
source code does not say where a package comes from or which version it is. Only the project file does.

```
import Json exposing [ Value ];
import Postgres;
```

### Wrapping NuGet and npm packages

NuGet packages, npm packages and wasm components are only allowed in a **wrapper project**, and so are
`import dotnet`, `import js` and `import wit`. A wrapper gives a forg API with a signature, and users never see
the .NET or JavaScript types.

```forg
Project = module where [
  name    = "jarl/forg-postgres";
  version = "0.1.0";
  kind    = Wrapper;
  native  = [ nuget "Npgsql" "9.0.1", npm "pg" "8.13.0" ];
  targets = [DotNet, Wasi];
]
```

A wrapper is laid out like any library with target files. The signature goes in `module.forg`, and each target
file wraps the native package for its host:

```
forg-postgres/
  Project.forg
  Postgres/
    module.forg        Row, PostgresError and PostgresSig: connect, query, execute
    dotnet.forg        import dotnet "Npgsql" where [ … ]
    wasi.node.forg     import js "pg" as Pg;
```

```forg
Postgres = module where [
  import dotnet "Npgsql" where [
    NpgsqlDataSource.Create :: String -> NpgsqlDataSource;
    NpgsqlDataSource.CreateCommand :: NpgsqlDataSource -> String -> NpgsqlCommand;
    NpgsqlCommand.ExecuteNonQueryAsync :: NpgsqlCommand -> Int
  ];
  …
]
```

- **NuGet:** `import dotnet` works on the package's assemblies exactly as it does on the base library today.
  Types come from metadata, `Task<T>` is waited for, and exceptions become `Err`.
- **npm:** `import js "pg" as Pg;` imports a JS module when the host is Node or the browser. A `Promise` is
  waited for, like a `Task<T>`.
- **Targets** follow from the target files and from `native`. This wrapper has no `browser` file, so using it in
  a browser program is `NOT ON THIS TARGET`.
- `native`, `import dotnet`, `import js` or `import wit` outside a wrapper is a compile error, with a hint about
  `forg new --wrapper`.

### Signing and versions

- **Effectful packages must be signed.** A package is effectful when a public value has `World` in its type, when
  it uses a built-in effect, or when it is a wrapper. The compiler works this out again on the user's machine, so
  a package cannot lie about it. Pure packages need no signature.
- `forg publish` signs the package with an ed25519 key. `forg add` shows the key of an effectful package and asks
  the user to approve it, and the key is saved in `forg.lock`.
- Every package has a signed list of its releases (`releases.forg`). A version can never get new content, even if
  the git tag moves, and old lists cannot be replayed.
- **Versions follow the public signature,** as in Elm. A removed or changed member is a new major version, a new
  member is a new minor version, and anything else is a patch. Becoming effectful is a major change.

### Commands

```
forg new <name> [--wrapper]       make a new project
forg add <source>@<version>       add a dependency and update forg.lock
forg fetch | update | vendor
forg build | run | check          with no file argument: the whole project
forg diff | publish               signature-based versioning and signing
forg why <package>                why the package is included, and whether it is effectful
```

A central registry is postponed. For now the sources are `git` (a tag or commit), `path`, and `url` with a
required sha256.

---

## Calling forg from C# and JavaScript (planned)

> **Not implemented yet.** This is the design in SPEC [§9.7](docs/SPEC.md#97-calling-forg-from-c-and-javascript).

A module marked `export` gets a typed layer generated from its signature. The caller sees ordinary C# classes or
JavaScript functions and never sees thunks, closures or the `World`.

```forg
Geometry = export module where [
  Point = type x::Float y::Float;
  Shape = type | Circle center::Point r::Float | Rect a::Point b::Point;

  area :: Shape -> Float;
  area s = match s [ Circle _ r -> 3.14159 * r * r; Rect a b -> (b.x - a.x) * (b.y - a.y) ];

  saveReport :: String -> Shape -> World -> World;
] :: GeometryApi;
```

`forg build --lib` gives a `.dll` for C#:

```csharp
using Forg.Exports;

var s = new Shape.Circle(new Point(0, 0), 2.0);
double a = Geometry.Area(s);
await Geometry.SaveReport("report.txt", s);       // runs the World graph, in parallel
```

`forg build --target node|browser --lib` gives `.wasm`, `.mjs` and `.d.ts` for JavaScript:

```js
import { Geometry } from "./Geometry.mjs";
const g = await Geometry.load();

g.area({ tag: "Circle", center: { x: 0, y: 0 }, r: 2 });
await g.saveReport("report.txt", shape);
```

A `World -> World` becomes a `Task` or a `Promise`, `List` becomes a lazy `IEnumerable<T>` or iterable, and an
`Err` becomes an exception.

---

## Repository layout

```
src/                  the bootstrap compiler in F# and the runtime in C#
  Forg.Syntax           AST, parser and module loader
  Forg.Types            HM type checker, exhaustiveness, prelude, .NET import
  Forg.Core             core IR, lowering, partial evaluator, strictness
  Forg.Backend.Cil      CIL backend
  Forg.Backend.Wasm     WasmGC backend and its runtime
  Forg.Runtime          (C#) thunks, closures, World graph, scheduler, built-ins
  forg                  the CLI
compiler/             forgc, the compiler written in forg
editors/vscode/       VS Code extension: highlighting and the forgc language server
tools/graph/          a browser app that shows the effect graph of a run
lib/                  libraries: Combinators, Json, Http (with Http.Client), HttpJson, Crypto, Jwt
tests/                golden tests: programs/, errors/, errors-wasm/, servers/
docs/SPEC.md          the language design and the implementation status
```

Run the tests with `dotnet test tests/Forg.Tests`. Update the golden files with `FORG_UPDATE_GOLDEN=1 dotnet test tests/Forg.Tests`.

The tests run in parallel (up to six at a time, set in `tests/Forg.Tests/xunit.runner.json`) and have memory limits,
so that a program that loops while allocating fails its own test instead of filling the machine's memory:

- the test host uses server GC with 8 heaps and a hard limit of 8 GB (`tests/Forg.Tests/Forg.Tests.fsproj`);
- every process a test starts gets a 4 GB heap (`DOTNET_GCHeapHardLimit` on .NET, `-W max-memory-size` on wasmtime,
  `--max-old-space-size` on Node) and is killed with its children after 10 minutes (`Limits` in
  `tests/Forg.Tests/Tests.fs`).

A full test run can still use several GB, so avoid running more than one or two full runs on the same machine at once.

## License

forg is released under the MIT license; see [LICENSE](LICENSE).
