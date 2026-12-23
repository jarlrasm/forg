---
name: add-builtin
description: Checklist for adding, changing or removing a forg built-in function (Console.*, File.*, String.*, List.*, Http.*, Ref.*, Dom.* …). Use whenever a task touches the standard library, so the type, the .NET runtime, the wasm runtime, the target lists, the spec and the tests all stay in agreement.
---

# Adding a forg builtin

A builtin lives in several places that must agree. Only the first two are checked by a test
(`BuiltinLists` in `tests/Forg.Tests/Tests.fs`); the rest you have to remember.

## 1. Decide: core or target-only

Targets are `dotnet`, `wasi` (also called `wasm` on the command line) and `browser` (wasm in a web page).

- **Core** = makes sense on *every* target. Pure functions always do. An effect is core only if every
  host can do it (a browser page has no stdin, no filesystem and cannot listen on a port).
- **Target-only** = needs something some platform lacks. List exactly the targets it exists on.

Decide by what the platform *can* do, not by what a backend has implemented yet. A core builtin the
wasm backend has not done yet is a backend gap (step 4), not a reason to make it target-only.

## 2. Type: `src/Forg.Types/Prelude.fs`

- Core: add `"Name", "signature"` to `core`, in the right group (effects every host can do, or pure).
- Target-only: add `"Name", "signature", targets` to `targetOnly`, reusing a named target list
  (`stdin`, `files`, `server`) or adding one with a comment saying why the other targets lack it.
- Effects take the World last and return it: `… -> World -> World`; a result comes through a
  continuation: `(a -> World -> World) -> World -> World`. Failures are `Result<a, String>`.
- A new built-in type goes in `builtinTypes`.

The checker (`src/Forg.Types/Check.fs`, `Run`) reads both lists; target-only names used on the
wrong target give `NOT ON THIS TARGET`. Nothing to change there.

## 3. .NET runtime: `src/Forg.Runtime/Builtins.cs`

- Add the implementation to the `Core` or `TargetOnly` table to match step 2, in the matching section.
- An effect needs a real action **and** a simulated one (`Effects.Do` / `Effects.WithResult`), so
  `simulate` and compile-time tests work. A new kind of effect needs a new `Event` constructor: add it
  to `Simulation` in `src/Forg.Runtime/Simulation.cs` **and** to the `events` list in `Check.fs`
  (`declareTypes`), with the same tag order.
- Effects on one mutable object pass it as the last argument so they run one at a time (see `Ref.*`).
- Use invariant culture for anything that formats or parses (`ToUpperInvariant`, `CultureInfo.InvariantCulture`).

## 4. Wasm runtime: `src/Forg.Backend.Wasm/Runtime.fs`

Only for builtins that exist on `wasi`:
- Add `"Name", arity` to `builtinArity` (arity counts the World and continuations too).
- Add a `def "Name" …` implementation in `Runtime`, following a similar builtin.
- If you cannot do it now, leave it out: the backend then reports `NOT AVAILABLE ON WASM`. Add it to
  the line in `docs/SPEC.md` that lists builtins not available on wasm.

Browser-only builtins (`Dom.*`, `Html.*`) go in `src/Forg.Backend.Wasm/Dom.fs` instead: `"Name", arity` in
`arity` and a `def` in `DefineBuiltins`. A new DOM operation is a JS function in the page glue
(`browserGlue` in `Codegen.fs`) and in the fake DOM of `tests/browser/harness.mjs`.

## 4b. forgc: `compiler/Eval.forg`, `compiler/WasmRuntime.forg`, `compiler/WasmDom.forg`

The F# compiler is being replaced by the self-hosted `forgc`, so new builtins must work there:
- The evaluator (`compiler/Eval.forg`, `unary`, `binaryBuiltin`, `ternary`, `builtin`) runs compile-time tests and
  `forgc eval`, with the same simulated events as `Builtins.cs`.
- Wasm: `"Name", arity` in `builtinArity` in `compiler/WasmRuntime.forg` and a `def (impl "Name") …` in its
  `definitions`. Browser-only builtins go in `pageArity` there and in the `builtins` of `compiler/WasmDom.forg`; a
  new DOM operation is a `pageDecl` in `WasmRuntime.declarations`, a JS function in `WasmDom.pageRunner` and in the
  fake DOM of `tests/browser/harness.mjs`.
- A builtin that only `forgc` has still needs its name and type in `Prelude.fs` (and a name in `Builtins.cs` for
  `BuiltinLists`), because `compiler/Prelude.forg` is generated from it. Its page tests go in `tests/pages`, which
  only `ForgcBrowser` runs.

`compiler/Prelude.forg` is generated from `Prelude.fs`: run `FORG_UPDATE_GOLDEN=1 dotnet test tests/Forg.Tests --filter GeneratedForg`
after changing either list, and add new `Event` constructors to `eventCtors` in `compiler/Check.forg` too.

## 5. Spec: `docs/SPEC.md`

- §9.1: target-only builtins go in the target table (✓/–) — and say why a target lacks it if not obvious.
- The milestone section that lists the built-in functions, if the builtin is part of one.
- The spec is written in English.

## 6. Tests

- A program in `tests/programs/<name>.forg` with expected stdout in `<name>.out` (and `<name>.in`
  for stdin). It runs on .NET and, unless it is not available there, on wasmtime and Node, against
  the same `.out`.
- Pure builtins: a compile-time `test "…" = …` is often enough.
- Target-only: an error test in `tests/errors/<name>.forg` whose first line is `# target: <target>`
  for a target that lacks it, with the expected message in `<name>.txt`.
- New golden files are written on the first run if missing; `FORG_UPDATE_GOLDEN=1 dotnet test tests/Forg.Tests`
  rewrites all of them, so read the diff afterwards.

## 7. Verify

```bash
dotnet test tests/Forg.Tests
```

Then try `forg check <file> --target browser` (and `wasm`) on a program that uses the builtin.
