# Machine integers in loops

Status, 2027-01-02: steps 1, 3 and 4 are built, and step 5 on wasm.

## What you get

A loop that counts or sums runs on plain 64-bit numbers instead of objects. Nothing changes in the language, and numbers
can still grow without limit.

```
sumTo n::Int acc::Int = if n == 0 then acc else sumTo (n - 1) (acc + n);
```

| One round on .NET | Time |
|---|---|
| Today | 23.1 ns |
| Written by hand in C# as proposed here, with overflow checks | 0.9 ns |

Real programs get less, since most of their time goes to other things. Doubling every arithmetic operation and comparison
made `forgc` check itself in 25 s instead of 21 s, so numbers are at most about a fifth of its time. Much of that is on
numbers that live in lists and records, which this plan does not change.

## What the counting showed

`forgc` checking itself on .NET (December 2026):

- 125 million arithmetic operations and 157 million comparisons, nearly all on `Int`.
- Only 8 million new number objects, 1.4 % of the memory. Small numbers are shared objects.
- So the cost is not memory. It is calls to `Prims`, type tests, table lookups and reading the number out of its object.

In `loops.forg` new number objects are 37 % of the memory, in `cheap.forg` 15 %.

## Main decision: run the round again when a number gets too large

`Int` has no upper limit, so each operation can have a result that does not fit in 64 bits. A function gets two versions:

- **The fast version** takes its integer parameters as 64-bit numbers.
- **The ordinary version** is the one that exists today.

When an operation in the fast version overflows, it gives up and calls the ordinary version with the parameters it got for
this round. Code without `World` is pure, so computing part of a round twice gives the same answer.

- **The rule that keeps this cheap:** the fast version may only give up before its first call that is not a tail call.
  After such a call, arithmetic uses the ordinary operations. Otherwise a function that calls itself twice could redo
  both calls at every level, and take exponential time.
- **Alternative:** continue with objects from the operation that overflowed. Nothing is computed twice, but every
  operation needs its own way out, with all live variables, which makes the code several times larger.

## Steps

Each step is built, tested and committed on its own.

### 1. Find the integers (done)

`compiler/Integers.forg` finds the variables, parameters and results that are integers. Nothing uses it yet.

- **It is about types, not about what is evaluated**, so it is a pass of its own and not a new state in `Ready.forg`. It
  can also say that a value that is still pending will be an integer.
- **Evidence:** a literal is an integer, and so is everything that must have the same type: the other side of `+`, `-`,
  `*` or a comparison, the branches of an `if` or `match`, and what a `let` or a pattern names. Forg never converts
  numbers, so one piece of evidence is enough.
- **Between functions:** a parameter or result that is an integer inside its function is one at every call. It goes on
  until nothing changes. The signatures of the built-in functions are used too.
- **Not found:** what is inside constructors and records, results that depend on the type of an argument, and local
  functions.

**Counted** (January 2027), the share of arithmetic and comparisons with operands that are known to be integers:

| | Known integers | Known and already evaluated | On an integer parameter of a loop |
|---|---|---|---|
| `forgc` checking itself, 282 million | 97 % | 83 % | 16 % |
| `loops.forg` | 100 % | 100 % | 87 % |
| `cheap.forg` | 74 % | 74 % | 9 % |
| `chains.forg` | 71 % | 71 % | 18 % |

- The shares are of all operations. A loop is a function that calls itself in tail position.
- The runtime checked every operand that was said to be an integer in these programs, and all of them were.
- The pass takes about 0.8 s of the 35 s it takes to build `forgc`.
- **So:** loops (step 3) help programs that count a lot, but reach only a sixth of the operations in `forgc`. Most of its
  numbers come from constructors and go back into them.

**Done after the counting:** .NET now puts the check for two 64-bit numbers and the operation itself in place, with a
call only for the rest. This needs no analysis. `forgc` checks itself in 20.8 s instead of 21.9 s. Step 2 must be measured
against that.

### 2. Compute without objects inside an expression (.NET)

`(a + b) * 2 > c` reads `a`, `b` and `c` once, computes on the stack and makes no object for what is in between.
On overflow it starts the expression again with the ordinary operations. No function changes its signature.

**Counted, and not worth building for `forgc`** (January 2027):

| | Operations | Results used directly in another operation | Operations with a literal on one side |
|---|---|---|---|
| `forgc` checking itself | 282 million | 44 million | 179 million |
| `cheap.forg` | 6.9 million | 2.1 million | 3.2 million |
| `chains.forg` | 5.0 million | 0.6 million | 3.0 million |
| `loops.forg` | 8.2 million | 41 | 7.2 million |

- Most of those in `forgc` are in `Cells.find`, `Map.balance`, `Cells.put` and `Eval.tick`.
- **One result without an object saves 4 to 9 ns**, measured in C# with the code this step would make. For `forgc` that is
  0.2 to 0.4 s of 21 s, so 1 to 2 %, for a second copy of the code of each such expression.
- **Literals as plain numbers** (`n + 1` without reading the `1` from an object) were built as a trial. The time `forgc`
  takes to check itself did not change more than the measurements vary.
- Step 3 does not need this step, but it needs the same code for computing on the stack.

### 3. Loops (.NET, done)

The way it was built is in `docs/SPEC.md`, under "Loops on plain numbers on .NET". It differs from the design below in one
way: callers still give objects, and the fast version is a method that checks them, so no call changes.

- A function gets a fast version when it calls itself in tail position and has at least one parameter that is always an
  integer.
- A tail call to itself jumps to the start of the fast version instead of calling.
- Other calls make the numbers and call the fast version if the arguments are 64-bit, otherwise the ordinary one. A
  function that is passed on as a value uses the ordinary version.
- A number that is stored, returned or passed to another function becomes an object there.

**Measured, and worth building** (January 2027). Each forg program was compared with the same loops written in C#, in the
form this step would make: parameters as 64-bit numbers with overflow checks, results as objects. The times include about
0.05 to 0.1 s to start.

| | forg today | With numbers | Allocated today |
|---|---|---|---|
| Sum, 50 million rounds | 0.81 s | 0.06 s | 2.4 GB |
| Counting down, 50 million rounds | 0.44 s | 0.05 s | 1.2 GB |
| Longest Collatz sequence, to 150,000 | 1.19 s | 0.07 s | 1.6 GB |
| Primes by division, to 150,000 | 0.34 s | 0.05 s | 0.4 GB |
| Two loops inside each other, 5000 x 5000 | 0.60 s | 0.05 s | 1.2 GB |
| Going through a list of 10 million | 0.97 s | 0.82 s | 1.4 GB |

- **`/` and `%` must be included.** They give a `Result`, and in Collatz and primes it is opened at once. The loop has to
  compute `match n / 2 [ Ok h -> h; … ]` and `n % d == Ok 0` without making the `Ok`.
- **Two functions that call each other** (`isEven` and `isOdd`) are not reached by a loop that only jumps to itself. They
  need fast versions that call each other. 50 million rounds take 0.45 s today.
- **Programs that keep numbers in lists and records gain little.** Of the new number objects, loops like these make about
  two thirds in `loops.forg`, but less than a fifth in `cheap.forg` and `chains.forg`. The rest come from `List.range` and
  from functions given to `List.foldl`, and are stored. In `forgc`, number objects are only 4 % of the memory.

### 4. Wasm (done)

The same on wasm, where numbers are objects as well.

**Measured, and worth building** (January 2027). Each forg program was compared with the same loops written in wasm by
hand, with overflow checks. The times include the start, about 0.01 s on wasmtime and 0.04 s on Node.

| | wasmtime today | With numbers | Node today | With numbers |
|---|---|---|---|---|
| Sum, 10 million rounds | 0.87 s | 0.03 s | 0.31 s | 0.07 s |
| Counting down, 10 million rounds | 0.51 s | 0.02 s | 0.24 s | 0.05 s |
| Longest Collatz sequence, to 50,000 | 1.05 s | 0.03 s | 0.50 s | 0.05 s |
| Primes by division, to 100,000 | 0.52 s | 0.02 s | 0.23 s | 0.04 s |
| Two loops inside each other, 2000 x 2000 | 0.43 s | 0.03 s | 0.25 s | 0.06 s |

- The plan of a loop from `compiler/Rounds.forg` says nothing about .NET, so `compiler/WasmCodegen.forg` can use it.
- Wasm has structured blocks and no jumps to any label. Giving up has to leave a block around the whole round.
- Wasm has no 128-bit result of `*`. Two factors that fit in 32 bits always have a product that fits. Others need a
  slower check.

**LLVM needs nothing:** small integers have no object there, and additions are already done in place.

### 5. Results as numbers (done on wasm)

A function that calls itself outside tail position, such as `fib`, still makes an object for each large argument and
result. It could take `i64` parameters and give two results: a number, and an object that is only set when the number does
not fit. Nothing is computed twice then, also when a function calls itself several times.

Measured in January 2027 against the same functions written by hand in C# and wasm, with overflow checks and two results.
The times include the start: 0.11 s on .NET for forg and 0.03 s for C#, 0.01 s on wasmtime, and about 0.05 s on Node.

| | .NET today | By hand | wasmtime today | By hand | Node today | By hand |
|---|---|---|---|---|---|---|
| `fib 36` | 0.48 s | 0.20 s | 1.91 s | 0.13 s | 1.00 s | 0.17 s |
| `choose 28 11` | 0.57 s | 0.19 s | 2.65 s | 0.13 s | 1.36 s | 0.15 s |
| Sum without an accumulator, 20 million calls | 0.77 s | 0.28 s | 1.30 s | 0.25 s | 0.62 s | 0.13 s |

- The wasm version by hand stops when a number does not fit, instead of continuing with an object.
- **Few functions are like this in `forgc`:** 79 of its 3,003 functions with parameters give an integer, and 49 of those
  also take one. Most of them are small helpers or searches that are loops already.

## Traps

- **Lazy arguments:** a parameter can only be a 64-bit number when it is strict. A loop that carries a value it may not
  need keeps that one as an object.
- **`Budget.Step`** must still count each round, so that an endless loop at compile time is stopped.
- **Endless loops** without a call must still be possible to cancel, as today.
- **Larger code:** two versions of each loop. Measure the size of `forgc`, and only make a fast version when the loop has
  arithmetic or comparisons on the integers.
- **Floats** could be done the same way, without the overflow. Not part of this plan.

## Testing

- `tests/programs/integers.forg`: sums that pass 2^63 in the first, a middle and the last round, in both directions, and
  with `*`; the smallest 64-bit number; a parameter that is an integer at one call and pending at another; a value that
  loops forever and is never needed; a function used both as a loop and as a value.
- A function that calls itself twice and overflows at every level, to check that the time does not explode.
- The same output on .NET, wasmtime, Node and LLVM, and `forgc` must build itself to the same bytes.
- Time: `loops`, `cheap`, `chains` and `forgc` checking and building itself.

## Check first

- **A jump instead of a tail call to itself: checked, no gain** (January 2027). It was built as a trial, and `forgc` built
  itself to the same bytes with it. .NET most likely makes the jump itself.

  | One round of a loop | Tail call | Jump |
  |---|---|---|
  | Sum of numbers | 19.3 ns | 20.2 ns |
  | Counting down, with four more parameters | 10.9 ns | 10.9 ns |
  | Going through a list | 14.2 ns | 14.1 ns |
  | Two functions that call each other (no jump) | 11.0 ns | 10.4 ns |

  `forgc` checking itself and the test programs did not get faster either. So all of the gain in step 3 has to come from
  the numbers.
- How cancelling a running computation works on .NET, and whether it relies on calls.
