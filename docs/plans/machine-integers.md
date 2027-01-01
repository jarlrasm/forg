# Machine integers in loops

Status: design, 2027-01-01. Nothing is built.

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

### 1. Find the integers

`compiler/Ready.forg` already follows which variables are evaluated numbers, strings or booleans, through the whole
program. It gets one more state, *integer*, above *scalar*.

- A literal is an integer. So is the other side of `+`, `-`, `*` and comparisons with one, because forg never converts
  numbers: `x + 1` only type checks when `x` is an `Int`.
- The result of arithmetic on an integer is an integer.
- Parameters, results and constructor fields follow as today. So the type checker does not have to change.
- Variables need a third kind of negative number, next to `Core.scalarVar` and `Core.evaluatedVar`.

Then count how many of the 282 million operations work only on such variables. **Stop here if it is under a tenth**, since
then only small test programs would get faster.

### 2. Compute without objects inside an expression (.NET)

`(a + b) * 2 > c` reads `a`, `b` and `c` once, computes on the stack and makes no object for what is in between.
On overflow it starts the expression again with the ordinary operations. No function changes its signature.

### 3. Loops (.NET)

- A function gets a fast version when it calls itself in tail position and has at least one parameter that is always an
  integer.
- A tail call to itself jumps to the start of the fast version instead of calling.
- Other calls make the numbers and call the fast version if the arguments are 64-bit, otherwise the ordinary one. A
  function that is passed on as a value uses the ordinary version.
- A number that is stored, returned or passed to another function becomes an object there.

### 4. Wasm

The same on wasm, where numbers are objects as well. Measure first, on both wasmtime and Node.

**LLVM needs nothing:** small integers have no object there, and additions are already done in place.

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

- What a tail call to itself costs on .NET today. Part of the gain in step 3 may come from the jump alone, which would be
  worth having for every loop, not only those with integers.
- How cancelling a running computation works on .NET, and whether it relies on calls.
