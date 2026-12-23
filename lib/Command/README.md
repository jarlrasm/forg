# Command

`Command.run program args k` starts a program found on the `PATH`, with the same stdout and stderr as the forg
program, waits for it and gives `k` the result: `Ok` with the exit code, or `Err` when the program cannot start.
`Command.succeeded r` is `True` for `Ok 0`.

```
import Command;

main world::World =
  Command.run "git" ["status", "--short"] (r -> if Command.succeeded r then Console.print "done" else Console.print "{r}") world;
```

| Target | Status |
|---|---|
| `dotnet` | works (`Process.run`) |
| `llvm` | works (`Process.run`, `posix_spawnp`) |
| `wasi` on Node | planned: `node:child_process` through `import js`, once `forgc` can import JavaScript |
| `wasi` on wasmtime, `browser` | not possible: WASI and web pages cannot start processes |

In `simulate`, `run` gives the event `RunProcess program args` and `Ok 0`.
