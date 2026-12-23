# Libraries (`lib/`)

> Status: `Combinators`, `Command`, `Json`, `HttpJson`, `Http`, `HttpClient`, `HttpClientJson`, `Crypto`, `Jwt`,
> `Syntax`, `Do`, `JsonRecord` and `Logic` work. `Http`, `HttpJson`, `Crypto` and `Jwt` work on .NET and Node,
> `HttpClient` and `HttpClientJson` in the browser, on .NET and on Node. `Syntax`, `Do`, `JsonRecord` and `Logic` are
> for custom syntax ([SPEC §8.3](../docs/SPEC.md#83-custom-syntax)). See
> [SPEC §9.6](../docs/SPEC.md#96-libraries-and-targets) and the deviations in SPEC §15.

`lib/` holds forg libraries that are not part of the core. The core is the built-in functions: `Console`,
`File`, `String`, `List` and so on. The libraries are written in forg, on top of `import dotnet`, JS imports and WIT
(§9.2). They are imported like other files (§4.1b), and the compiler finds them through the library folders (`-I lib`,
`FORG_PATH`):

```
import Combinators;   # lib/Combinators.forg
import Http;          # lib/Http/module.forg + the target file
import Http.Auth;     # lib/Http/Auth/module.forg, the module is named Auth
```

## Targets and hosts

| Target | Host |
|---|---|
| `dotnet` | .NET exe |
| `wasi` (alias `wasm`) | WASI command on wasmtime or Node (`--host wasmtime\|node`) |
| `browser` | wasm in a web page |
| `llvm` | native program built with clang |

## Simple libraries and libraries with target files

A library that is the same on all targets is one file: `lib/Combinators.forg`.

A library that needs something from the host is a folder:

```
lib/
  Http/
    README.md          # design and usage
    module.forg        # shared by all targets: types, signature, pure functions
    dotnet.forg        # implementation for dotnet
    wasi.node.forg     # implementation for wasi, only when the host is Node
    tests.forg         # tests that run against every target and host the library supports
```

- **`import Http`** reads `Http.forg`, or `Http/module.forg` if `Http` is a folder.
- **Target files are named `<target>.forg` or `<target>.<host>.forg`.** `wasi.forg` applies to all wasi hosts, and
  `wasi.node.forg` applies only to Node. The most specific file wins.
- **The API is the signature `<Module>Sig` in `module.forg`** (`HttpSig`). `module.forg` and the target file become
  one module.
- **The targets come from the files.** A library supports the targets and hosts it has a file for. There is no
  manifest file that can get out of sync with the code. A folder without target files supports all targets.
- **Same API on all targets.** `module.forg` declares the signature. Each target file gives a module that
  satisfies it, and the type checker verifies this.
- **The host must be known when the program is built**, if the program uses a host-specific file:
  `forg build --target wasi --host node`.
- **Dependencies.** A library supports the intersection of its own targets and the targets of the libraries it
  imports. The compiler works this out.
- **The wrong target** gives the same error as for built-in functions:

  ```
  -- NOT ON THIS TARGET ------------------------------------------- src/Main.forg

  The library `Http` has no implementation for wasi on wasmtime.

   1│ import Http;
      ^^^^^^^^^^^^
  It supports: dotnet, and wasi on node.
  ```

- **Escape hatches.** A target file can have an extra submodule (such as `Http.serveOnDotnet`) with things only that host
  has. A program that uses it is locked to that target.
- **Submodules** live in their own folders (`lib/Http/Auth/`) and follow the same convention. The module name is the
  last segment (`Auth`), as in §4.1b.

## The libraries

| Library | dotnet | wasi (wasmtime) | wasi (node) | browser | llvm | Status |
|---|---|---|---|---|---|---|
| `Combinators` | ✓ | ✓ | ✓ | ✓ | ✓ | works |
| [`Command`](Command/README.md) | ✓ | – | ✓ `node:child_process` | – | ✓ | works |
| [`Http`](Http/README.md) | ✓ ASP.NET Core | – | ✓ `node:http` | – | – | works |
| [`Json`](Json/README.md) | ✓ | ✓ | ✓ | ✓ | ✓ | works (pure forg) |
| [`Crypto`](Crypto/README.md) | ✓ | – | ✓ | – | – | works |
| `Jwt` | ✓ | – | ✓ | – | – | works (intersection of Crypto and Json) |
| `HttpJson` | ✓ | – | ✓ | – | – | works (intersection of Http and Json) |
| [`HttpClient`](HttpClient/README.md) | ✓ `HttpClient` | – | ✓ `fetch` | ✓ `fetch` | – | works |
| `HttpClientJson` | ✓ | – | ✓ | ✓ | – | works (intersection of HttpClient and Json) |

The compiler will eventually generate this table from the files and the dependencies.
