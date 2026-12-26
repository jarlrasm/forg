# Record and replay for forg programs

Status: design, 2026-12-25. Nothing is built. It needs `import c` and the table `simulations` in `forg_runtime.c`, which are
not in commit 8b65083.

It was written without access to the repo. The facts come from parts of `SPEC.md`, code and output shown in earlier
session transcripts. What those did not show is listed under [Check first](#check-first).

## What you get

```
$ forgc run --record run.jsonl          record while developing
$ FORG_RECORD=run.jsonl ./Server        record a program that is already built
$ forgc replay run.jsonl                run it again with exactly the same answers
```

A recording holds every answer the program got from outside: files, time, input, random bytes, HTTP. A replay gives the
same answers in the same order, so a crash on someone else's machine can be repeated on yours.

- **Recording is off** unless asked for.
- **A replay does nothing outside itself.** It does not read or write files, use the network, start programs or sleep.
  It only prints. An effect that is not in the recording stops the replay; it is never carried out for real.
- **You can change the program and replay again**, to add a `Console.print` or to see whether a fix works.

## Why it fits forg

All effects go through `World`, and pure code gives the same answer every time. So a run is decided by two things:

1. the answers its effects got
2. the order in which its effects finished

The native runtime also has a place to put this already. In a simulation, every effect looks up what it does by its name
(`simulations` in `forg_runtime.c`). Recording and replaying are two more ways to answer that question.

## Main decision: record the order in which effects finish

Effects run in parallel, so answers alone are not enough. Two branches that use the same `Ref`, two requests that arrive
together, or a timeout that nearly fired can all go differently the next time.

**Recording** gives each effect a line when it finishes, in one shared order. The program still runs on all its threads.

**Replaying** runs on one worker and finishes the effects in exactly that order. The recorded order follows the
dependencies, so the next effect is always ready if the program behaves as it did. If it is not, the replay has gone
another way and says so.

- **`Ref`:** effects on one `Ref` already run one at a time. The line must be written before the next one is let in.
- **Timeouts and cancelled calls:** the moment of cancelling gets a line, and effects that were skipped are marked, so the
  same ones are skipped again.
- **Alternative:** record only the answers. The file is smaller, but this misses exactly the bugs that are hardest to
  repeat: the ones that depend on timing.

## How it works

### 1. Recognizing an effect

Node numbers cannot be used. In a native program a continuation starts when its result is there, so the numbers depend on
timing.

An effect is instead named by where it was made: the call, the chain of continuations that led to it, its name, and its
number among the effects with that name there. For example, `main/File.readText#0/File.readText#0` is the first read
made in the continuation of the first read in `main`. In the runtime this is a hash, extended at each continuation.

Counting per name is what makes changed programs work: a new `Console.print` does not move the number of any
`File.readText`.

### 2. The file

One JSON object per line. It can be read with ordinary tools, and is still usable if the program is killed while
writing: a last, half-written line is ignored.

```json
{"forg":"0.1.0","program":"Server","code":"9f2c…","target":"llvm","args":["--port","8080"]}
{"at":"a41f…","do":"File.readText","in":"c7e0…","ok":"port = 8080\n"}
{"at":"77b2…","do":"Time.now","value":1798200712560}
{"at":"0d9a…","do":"Ref.modify"}
{"call":"e310…","from":"77c4…","args":[1,"GET","/users/42",["Accept: */*"]]}
{"at":"51cc…","do":"File.writeText","in":"08bb…","ok":"log.txt"}
{"cancel":"e310…"}
{"crash":"…"}
```

- `at` is the effect and `in` a hash of its arguments. The hash shows when a replay asks for something else, such as
  another file name, without storing what was written or sent.
- Bytes are stored as base64.
- Lines are given to the system as they are written, not kept in the program, so they survive a crash.

### 3. What is recorded

| Kind | Recorded | In a replay |
|---|---|---|
| Reads: files, input, time, random bytes, environment, arguments | The answer | Gives the answer |
| Writes: files, starting programs | The result, a hash of the arguments | Gives the result, does nothing |
| `Console.print` | Its place in the order | Prints |
| `Time.sleep` | Its place in the order | Does not wait |
| `Ref.*` | Its place in the order | Really done, in that order |
| `import c` effects, also `Later` | The answer | Gives the answer |
| Calls from the host (a request to `Http`) | The arguments and what started them | Starts the call at the same place |
| Pure functions, also `pure` ones in `import c` | Nothing | Run as usual |

`Http` needs no code of its own. Its server and client are C functions used through `import c`, and requests are plain
numbers and text, so recording at that level covers both.

### 4. When the replay goes another way

```
-- REPLAY DIFFERS ------------------------------------------------ run.jsonl:214
The recording has this next:
    File.readText   (in the continuation of Time.now, call GET /users/42)
but the program did not ask for it.

The program has changed since the recording was made.
```

- **Same program** (`code` matches): any difference is an error, since it means a bug in the runtime or an effect that
  is not recorded.
- **Changed program:** say so at the start and keep going as long as each recorded effect can be found. New prints and
  new `Ref` effects run when they are ready. A new read has no answer, so the replay stops there.
- **End of the recording:** pure code runs until nothing more can happen. The replay then says that the recording ends
  here and how many effects were still waiting.

### 5. Private data

A recording can hold file contents, passwords in environment variables, session cookies and the random bytes behind
keys and tokens. HTTPS does not help, since the answers are recorded after decryption.

- The file is made readable only by its owner (`0600`), and an existing file is not overwritten.
- `forgc` and the program say on stderr when recording starts: `Recording to run.jsonl. It can hold passwords and
  private data.`
- `Process.env` records only the names the program asks for. `Process.envAll` records everything.
- `forgc replay run.jsonl --list` shows what a recording holds, without running it, so you can look before sharing it.
- Hashes do not hide short or guessable values. They are there to find differences, not to protect anything.

Nothing is removed automatically in the first version. A promise to do that would be easy to trust too much.

### 6. Starting it

- `FORG_RECORD` and `FORG_REPLAY` are read by the runtime, like `FORG_DUMP_GRAPH`. Every native program can then
  record without a special build, which matters when it is someone else's machine that crashes.
- `forgc run --record <file>` sets the first one.
- `forgc replay <file>` builds the current program and runs it with the second one. It uses the arguments in the
  recording. `FORG_REPLAY=run.jsonl ./Server` does the same for a program that is already built.
- When neither is set, the cost should be one check per effect.

## Steps (one commit each)

1. **Names for effects:** the hash for each node, shown in `--dump-graph`. Check that parallel programs get the same
   names in every run. The rest depends on this, so stop here and rethink if it fails.
2. **Record:** the file, the built-in effects, `Ref`, and the crash line. `forgc run --record`.
3. **Replay for one call:** built-in effects in recorded order on one worker, and the error when it differs.
   `forgc replay`.
4. **`import c` and calls from the host:** `Later` answers, callbacks, timeouts and cancelling. `Http` servers and
   clients now work.
5. **Changed programs and `--list`.**
6. **Docs:** SPEC, the README and the help text in `Forgc.forg`.

Native programs first. .NET, Node and wasmtime later, each in its own plan. .NET is harder: a program there can hold
.NET objects, which cannot be written to a file, and it builds continuations before their results are there.

## Limits

- **Bugs in C code are not repeated.** A replay does not run the C functions, so a crash inside one gives only its place
  in the recording. The same goes for bugs in the runtime's own threading, since a replay uses one thread.
- **Recordings can be large.** Everything the program reads is in them. A server under load should not record for long.
- **Recording changes the timing** a little, so a rare bug can become more or less common while recording.
- **C pointers:** a member of `import c` that gives a pointer or similar cannot be recorded. Recording such a program
  stops at the start and names the member.

## Not included

- Stepping backwards, or stopping at a chosen line
- Turning a recording into a test. It is a natural next step, since `test` and `simulate` exist
- Keeping only the last few minutes of a long run
- Encrypted recordings

## Check first

1. Whether an effect is always made in the same order inside one continuation. Continuations inside each other do not wait
   for one another (seen while building watch mode), and laziness could change the order if two branches force the same
   value and that value makes effects.
2. Which types `import c` allows, and whether any of them is a pointer.
3. Whether every native effect goes through one place in `forg_runtime.c`, or whether each has its own code for giving
   its result.
4. How a crash ends a native program, and whether a last line can be written there.
5. How `Console.lines` gives its lines. Each line needs its own place in the order.
6. What recording costs. Measure `Ref`-heavy programs and an `Http` server with recording off and on. Eight connections
   got about 50 000 small answers per second before, and turning recording off should give the same.

## Checking the result

By hand, one build at a time, with no `dotnet test` unless asked:

- `parallel`, `continuations`, `events`, `contention`, `timeouts` and `branches` from `tests/programs`: record once,
  replay 20 times, and get identical output each time.
- A program where two branches race for a `Ref`: record until both results have been seen, then replay each.
- A program that crashes on a certain input file: delete the file, then replay the crash.
- An `Http` server with overlapping requests and one that times out, replayed with the network off.
- A replay of a program that writes and deletes files leaves the disk unchanged.
- The same recording after adding a `Console.print`, and after adding a new file read.
- A program stopped with SIGKILL leaves a recording that can be replayed.

## Working rules

In `forgc` and `forg_runtime.c` only, not the F# compiler. In its own worktree, with local commits and no push. Start
after the Android work is merged, since that branch also changes `forg_runtime.c`, and after watch mode.
