# Forg – language design

> Status: draft. This document describes the language as decided, not what the compiler can do today.
> See "Implementation status" at the end.

Forg is a lazy, purely functional language where all side effects are described as a graph built up in a
value of type `World`. When an entrypoint returns a `World`, the graph runs with as much parallelism as the
dependencies allow. The language has three backends, .NET, WebAssembly and LLVM, and the targets `dotnet`, `wasi`,
`browser` and `llvm` (§9.1).

## Contents
1. [Core principles](#1-core-principles)
2. [Syntax](#2-syntax)
3. [Types](#3-types)
4. [Modules, signatures and implicits](#4-modules-signatures-and-implicits)
5. [World and effects](#5-world-and-effects)
6. [Errors](#6-errors)
7. [State in long-running programs](#7-state-in-long-running-programs)
8. [Compile time: partial evaluation and tests](#8-compile-time-partial-evaluation-and-tests)
9. [Interop with .NET, wasm and DOM](#9-interop-with-net-wasm-and-dom)
10. [Runtime](#10-runtime)
11. [Error messages](#11-error-messages)
12. [Tooling](#12-tooling)
13. [Projects and packages](#13-projects-and-packages)
14. [Deferred and open questions](#14-deferred-and-open-questions)
15. [Implementation status](#15-implementation-status)

---

## 1. Core principles

- **Lazy.** Everything is evaluated lazily. Strictness is mostly the compiler's job (strictness analysis and partial
  evaluation). Where it matters, postfix `!` says that a value is evaluated at once (§2.8).
- **Pure.** Functions have no side effects. The only thing that "does something" is a `World` returned from an
  entrypoint.
- **Partial evaluation at compile time.** The compiler tries to evaluate everything that does not depend on World
  or runtime input. The evaluation has a budget, in steps or time. If the compiler does not finish, the expression
  becomes ordinary runtime code, and the compiler gives a warning.
- **Parallelism from dependencies.** Effects run in parallel unless data or an explicit barrier (`wait`)
  says otherwise.
- **Good error messages.** The compiler's error messages are part of the language. Elm is the model.
- **Self-hosting.** The bootstrap compiler is written in F#, but forg will in time compile itself.

---

## 2. Syntax

### 2.1 Declarations
Each declaration binds a name to **one expression**. Local helpers go in a `where` block.
Blocks are written in explicit `[ ]`, and elements are separated by `;`. Indentation and line breaks mean nothing.

```
area w::Float h::Float = w * h;

greeting name::String =
  "{salute}, {name}!"
  where [
    salute = "Hello"
  ];
```

A separate type signature can come before the declaration:

```
area :: Float -> Float -> Float;
area w h = w * h;
```

`let … in` is used for bindings in the middle of an expression, for example inside a lambda:

```
File.readText "a.txt" (r -> let n = String.length r in Console.print "{n} characters") world
```

### 2.2 Calls, currying and lambdas
- Calls are written by juxtaposition: `f x y`.
- All parameters are curried. `f x` is a function waiting for `y`.
- Lambdas: `x -> e`, `x y -> e` and `x::String -> e`.

```
add a::Int b::Int = a + b;
inc = add 1;
twice f x = f (f x);
four = twice inc 2;
```

### 2.3 Comments
```
# a comment runs to the end of the line
```

### 2.4 Conditionals and pattern matching
```
sign n::Int =
  match n [
    0 -> "zero";
    x -> if x > 0 then "plus" else "minus"
  ];

describe xs::List<Int> =
  match xs [
    []             -> "empty";
    [x]            -> "one: {x}";
    [x, ...rest]   -> "starts with {x}, and {List.length rest} more"
  ];
```

Patterns can be:
- literals
- variables and `_`
- constructors: `Circle r`, `Just x`
- records: `{ name, age }` and `{ name = n }`
- lists: `[]`, `[a, b]` and `[x, ...rest]`

`match` must cover all cases. The compiler lists the missing patterns.

### 2.5 Strings and interpolation
Strings are UTF-8. `{expression}` inside a string is interpolated via `Show`:

```
"Port {cfg.port}, {List.length users} users"
```

`\{` gives a literal `{`.

### 2.6 Operators
The set is fixed in standard forg. A custom syntax can add operators (§8.3). The operators are overloaded
via implicit modules (see §4).

| Operator | Meaning | Via |
|---|---|---|
| `+ - * / %` | arithmetic | `Num<a>` |
| `== !=` | equality | `Eq<a>` |
| `< <= > >=` | ordering | `Ord<a>` |
| `&& \|\|` | logic (lazy) | – |
| `++` | concatenation | `Append<a>` |
| `\|>` | pipeline: `x \|> f` = `f x` | – |
| `>>` | composition: `f >> g` = `x -> g (f x)` | – |
| `also` | merge World values or effects | – |
| `wait` | order: `a wait b` = "a done, then b"; last in an expression, `a wait` = "a done, then whatever comes next" (§5.4) | – |
| `!` | postfix: evaluate now (§2.8) | – |

`::` is a type annotation. So there is no cons operator; the list pattern `[x, ...rest]` and `List.cons` are used
instead.

### 2.7 Generics and type arguments
Type parameters are written with angle brackets: `Maybe<a>`, `List<Maybe<Int>>` and `Map<String, Int>`.

Type arguments in expressions are given in one of two ways:

```
port   = (parse "8080" :: Int);          # annotation: always works
port   = parse::<Int> "8080";            # turbofish: type argument directly on the function
person = Json.deserialize::<Person> text;
```

`::<` is unambiguous, so `a < b` always works as a comparison.

### 2.8 Evaluating now: `!`
Postfix `x!` evaluates `x` as soon as the expression around it is evaluated, instead of when `x` is first needed.
It evaluates as far as the outermost constructor, so `(f x)!` builds the node that `f x` gives, but not the parts
inside it. The value is the same as `x`; only the time it is computed changes.

```
map f p = Parser (s -> match run p s [
  Done x rest consumed e -> Done (f x)! rest consumed e;      # build the value now, not when it is printed
  failed -> failed
]);
```

This is useful when a lazy value would otherwise keep a lot of memory alive: a pending `f x` holds on to `f`, `x`
and everything they refer to until someone asks for the result. If computing `x` fails, the failure then shows
up earlier.

`!` never orders effects; `wait` does that (§5.4). `!` directly on a `World` or an effect is a compile error. A value
whose type is still open, as in `id x = x!`, is evaluated.

`!` is seldom needed against the stack. A long chain of pending values, such as a counter in a record that is updated
lazily a million times, is computed without running out of stack on every target (§15, "Collapsing lazy chains"). `!`
is still the way to keep such a chain from holding memory.

---

## 3. Types

The type system is Hindley-Milner with inference. Annotations are optional, except at first-class module
boundaries (§4).

### 3.1 Records
```
Person = type name::String, age::Int;

ola   = { name = "Ola", age = 40 } :: Person;
older p::Person = { p | age = p.age + 1 };
name  = ola.name;
```

### 3.2 Sum types
Constructors start with a capital letter. Their fields can be named or positional.

```
Shape    = type | Circle radius::Float | Rect w::Float h::Float;
Maybe<a> = type | Just a | Nothing;
Result<a, e> = type | Ok a | Err e;

area s::Shape =
  match s [
    Circle r -> 3.14159 * r * r;
    Rect w h -> w * h
  ];
```

A constructor can be `private`: `Code = type | private Part Int String | Text String`. Then only its own module can make
or match values with it, and `exposing` the type does not expose it. The type itself and its other constructors stay
public. The F# compiler reads `private` here and ignores it.

### 3.3 Built-in types
- **Integers:** `Int` is arbitrarily large, with a fast path for small numbers. `Int32` and `Int64` exist for interop
  and performance. Arithmetic gives exactly the same answer at compile time, on .NET and on wasm.
- **Others:** `Float`, `Bool` and `String` (UTF-8 on both targets, converted at the .NET boundary).
- **Collections:** `List<a>` is lazy and can be infinite; it is the main tool for streams. `Vector<a>`, `Map<k, v>`
  and `Set<a>` are persistent and are used for data (see "Preparing for self-hosting: collections" in §15).

### 3.4 Total functions
The standard library has no functions that can crash:

```
List.head :: List<a> -> Maybe<a>;
(/)       :: Int -> Int -> Result<Int, DivideByZero>;
```

Non-termination is still possible.

---

## 4. Modules, signatures and implicits

### 4.1 Modules
A module is a first-class value. It can contain values and types, and it can be passed around.

```
Shapes = module where [
  Shape = type | Circle radius::Float | Rect w::Float h::Float;
  area s::Shape = …;
  private helper x = …          # not visible outside the module
];
```

Everything is public unless marked `private`.

### 4.1b Multi-file programs
Each file contains one module. `import` reads another file relative to the importing file:

```
import Shapes;                                  # Shapes.forg
import Compiler.Lexer;                          # Compiler/Lexer.forg, the module is named Lexer
import Geometry.Vector exposing [ Vector; add ];
```

- **Qualified names:** Top-level names are used with the module name in front: `Shapes.area`, `Shapes.Shape` and
  `Shapes.Circle r`, in patterns too.
- **`exposing`:** The names listed there can also be used without the module name. A type brings its constructors
  with it.
- **File and module names:** The module in a file must have the same name as the file. Two files in the same
  program cannot have modules with the same name.
- **`private`:** Names marked `private` can only be used in their own module.
- **The whole program is compiled together.** Compile-time tests in imported modules run too.
- **No cycles:** Modules cannot import each other in a circle.
- **Directories:** If `Http` is a directory, `import Http` reads the file `Http/module.forg` and the target file for
  the target being built (§9.6).

### 4.2 Signatures and abstract types
A signature (module type) describes what a module has. Types in a signature can be abstract.

```
Set<a> = sig where [
  T :: type;
  empty  :: T;
  add    :: a -> T -> T;
  member :: a -> T -> Bool
];
```

A functor is a function from module to module:

```
MakeSet {O::Ord<a>} = module where [
  T = Tree<a>;             # hidden: outside the module, T is abstract
  empty = Leaf;
  add x s = …;
  member x s = …
] :: Set<a>;

IntSet = MakeSet::<Int>;
s = IntSet.add 3 IntSet.empty;   # s :: IntSet.T
```

Signatures must be annotated where modules are used as values, as in OCaml. The core is still HM.
When the argument to a functor is known at compile time, the partial evaluator applies the functor there,
and the abstract types become concrete in the generated code.

### 4.3 Traits are signatures, and implementations are implicit modules
There is no separate trait mechanism. A trait is a signature, and an implementation is a module:

```
Show<a> = sig where [ show :: a -> String ];

implicit ShowPerson = module where [
  show p = "{p.name} ({p.age})"
] :: Show<Person>;

describe {S::Show<a>} x::a = "This is {S.show x}";   # {…} is an implicit parameter

describe ola                       # ShowPerson is filled in by the compiler
sort {OrdByName} people            # explicit override
```

- There can be several implementations for the same type. Only those marked `implicit` and in scope are used
  automatically, and an ambiguity is a compile error.
- The partial evaluator removes implicit parameters where possible.
- The model is "modular implicits", as in the OCaml proposal and Scala's `given`/`using`.

---

## 5. World and effects

### 5.1 World
`World` is an immutable value that describes a **graph of effects**. Functions that return World also take
World in, and World is always the **last parameter**. It is written explicitly in signatures and calls.

```
main :: World -> World;
main world = Console.print "Hello world!" world;
```

When the entrypoint returns World, the runtime runs the graph.

### 5.2 Two forms of effects
```
Effect  = World -> World;                          # does something
Eff<a>  = (a -> World -> World) -> World -> World;   # does something and gives an a to a continuation

Console.print    :: String -> World -> World;
Console.readLine :: (String -> World -> World) -> World -> World;
File.readText    :: Path -> (Result<String, IoError> -> World -> World) -> World -> World;
File.writeText   :: Path -> String -> World -> World;
```

Effects return **only** World. A value from an effect comes in to a continuation. Because World is last and
everything is curried, the continuation can often be written without mentioning World:

```
greet world::World =
  Console.readLine (name -> Console.print "Hello {name}") world;
```

### 5.3 Continuations are called at once
The continuation is called **while the graph is built**, not when the effect is done. The value it gets is a lazy
promise. Graph building only stops where control flow forces the value, for example in `match`, `if` or `?`.
So nesting shows scope, not order:

```
copyBoth world::World =
  File.readText "a.txt" (a ->
  File.readText "b.txt" (b ->
  try File.writeText "ab.txt" (a? ++ b?)
  catch (e -> Console.print "Error: {e}"))) world;
```

(`try`/`?` is described in §6.3. It forces `a` and `b`, but only inside the innermost continuation, after both
reads are already in the graph.)

The graph:

```
readText a.txt ─┐
readText b.txt ─┴─► writeText ab.txt
```

Both reads start at the same time. The write waits for both because it uses both values.

Where control flow depends on a result, the graph becomes **dynamic** and grows while the program runs:

```
echoAll world::World =
  Console.readLine (line ->
    if line == "" then (w -> w) else Console.print line wait echoAll) world;
```

### 5.4 Order and barriers
- Order is decided **only** by data dependencies and `wait`.
- Two effects without a dependency can run in any order, even if they use the same resource
  (two `Console.print`). The exception is mutable foreign objects (§9.3).
- `wait` is a **full barrier**: Everything put on World up to and including the effect to its left must
  be done before effects on derived World values start.

```
Console.print "a" wait Console.print "b"      # "a done, then b" (an effect)
Console.print "a" world wait                  # last, on a World
Console.print "a" wait                        # last, on an effect: an effect with a barrier after it
```

A function that ends in `wait` makes the effects its caller puts on World next wait for it:

```
save doc = writeText doc also writeIndex doc wait Console.print "saved" wait;

main world::World = save doc world |> Console.print "next";    # "next" comes after "saved"
```

`wait` binds loosest of all operators, so it covers everything to its left. It is last when no operand follows. To go
on with another operator, use parentheses: `(a wait) |> f`.

### 5.5 Branching and `also`
The same World can be passed to several effects. The branches are merged with `also`, which works both on World
values and on effects:

```
main world::World =
  Console.print "a" world also Log.write "b" world;

both = Console.print "a" also Log.write "b";    # an effect
```

### 5.6 All effects run
An effect put on World always runs, even when its result is not used.

### 5.7 Custom effects that give values
```
askName :: (String -> World -> World) -> World -> World;
askName k world =
  Console.print "Name?" world wait Console.readLine (raw -> k (String.trim raw));

main world::World =
  askName (name -> Console.print "Hello {name}") world;
```

### 5.8 Calls
Programs cannot make a World. Only the host gives one, and each time it does, a **call** starts:

- `main` is a call.
- Each time the host calls forg code is a call: a callback from .NET or JS (§9.2), such as one request to an HTTP
  server, or an exported function (§9.7).

A call has its own World and its own graph of effects:

- **Separate:** Nothing in one call's graph waits for another call's effects, and `wait` never reaches across calls.
  Calls share state only through values they are given, such as a `Ref` or a foreign object, and effects on one such
  object run one at a time (§9.3).
- **Ends:** A call ends when every effect in its graph is done. The host's `Task` or `Promise` completes then.
- **Can be cancelled:** The effects of a cancelled call that have not started are skipped, and their continuations
  are never called. Effects that are running finish, except `Time.sleep`, which stops at once. A `Ref` is updated
  atomically, so a cancellation never leaves it half written.

The built-in module `Call`:

```
Call.current  :: (Call -> World -> World) -> World -> World;   # the call this World belongs to
Call.cancel   :: Call -> World -> World;                        # cancel a call, this one or another
Call.timeout  :: Int -> World -> World;                         # cancel this call after n ms, unless it has ended
Call.onCancel :: (World -> World) -> World -> World;            # an effect to run if this call is cancelled
Call.label    :: String -> World -> World;                      # a name for the call in the effect graph
```

- **Cleanup:** An effect given to `Call.onCancel` runs in a new World that is not cancelled. The call does not end
  until the cleanup is done too. A cleanup added after the call was cancelled runs at once.
- **Taking effect at once:** `Call.onCancel` and `Call.label` take effect when the graph is built. `Call.timeout` and
  `Call.cancel` are effects like any other, so `a wait Call.timeout 100` starts the timeout after `a`.
- **`simulate`:** `Call.cancel` gives the event `Cancel` and skips the rest of the call. A timeout never fires,
  since simulated time does not pass.

```
main world::World =
  Call.onCancel (Console.print "cancelled") world
    |> (Call.timeout 100 also (Time.sleep 2000 wait Console.print "late"));   # prints "cancelled"
```

**A World cannot leave its call.** Since only the host makes Worlds, a World could only reach another call through
shared state:

- **Type check:** The value in a `Ref` may only contain `World` inside an effect, such as `World -> World` or an
  `Eff<a>`. `Ref<World>`, a list or record that holds a World, or `Int -> World` give the error `WORLD IN A REF`.
- **Run time:** An effect that ignores its own World and uses a captured one passes the type check. If it adds an
  effect to a call that has ended, that effect fails with "This World belongs to a call that has ended". Merging
  Worlds from two different calls fails in the same way.

---

## 6. Errors

### 6.1 Effects give `Result`
Effects that can fail give the continuation a `Result`:

```
printFile path::Path world::World =
  File.readText path (r ->
    match r [
      Ok text -> Console.print text;
      Err e   -> Console.print "Error: {e}"
    ]) world;
```

### 6.2 Library: `either`, `andThen`, `mapErr`
```
either  :: (e -> c) -> (a -> c) -> Result<a, e> -> c;
andThen :: (a -> Result<b, e>) -> Result<a, e> -> Result<b, e>;
mapErr  :: (e -> f) -> Result<a, e> -> Result<a, f>;
```

### 6.3 Sugar: `try … catch` with `?`
`x?` unwraps an `Ok`. If the value is an `Err`, the whole `try` expression becomes the `catch` branch instead:

```
main world::World =
  File.readText "config.json" (r ->
    try start (parseConfig r?)?
    catch (e -> Console.print "Error: {e}")) world;
```

- `try … catch` is an ordinary expression and also works in pure code. It is translated to `either` and `andThen`.
- All error types in the same `try` must meet a common constraint (`Show<e>`), and `catch` gets a value with only
  that.
- `try` must force all its `?` values to choose a branch. The graph becomes dynamic at that point.

---

## 7. State in long-running programs

### 7.1 Events are lazy lists
The main model is that events come as an infinite lazy list that is folded. When the code matches on the list, it
waits for the next event:

```
main world::World = Console.lines (lines -> echo 1 lines) world;

echo n::Int lines::List<String> =
  match lines [
    []              -> (w -> w);
    [line, ...rest] -> Console.print "{n}: {line}" wait echo (n + 1) rest
  ];
```

Several sources can be merged with `List.merge`.

### 7.2 References for shared state
For state shared between parallel handlers there is `Ref`, with atomic updates:

```
import Http;

main world::World =
  Ref.new 0 (counter ->
    Http.serve 8080 (req respond ->
      Ref.modify counter (n -> n + 1) (n ->
        respond (Http.text 200 "Visit no. {n}")))) world;
```

### 7.3 HTTP services
HTTP is not in the core. The library [`lib/Http`](../lib/Http/README.md) (§9.6) is written in forg and has the same
API on ASP.NET Core (`dotnet`) and Node (`wasi` on Node):

```
import Http;

handle req::Http.Request respond =
  match List.cons req.method req.path [
    ["GET"]              -> respond (Http.text 200 "Hello");
    ["GET", "users", id] -> respond (Http.text 200 "User {id}");
    _                    -> respond Http.notFound
  ];

test "root responds" = (Http.simulate [] handle (Http.get "/")).status == 200;

main world::World = Http.serve 8080 handle world;
```

- A handler is an `Eff<Response>`: `Request -> (Response -> World -> World) -> World -> World`.
- Routing is pattern matching. There is no routing DSL.
- Each request is its own call (§5.8), with its own World, so requests run in parallel. The request is done when its
  graph is done.
- `Http.serveWith` takes `timeout` (milliseconds, 0 for none). A request that is still running then is cancelled, and
  answered with 503 if the handler has not answered yet. A client that disconnects before the answer also cancels
  its request.
- On SIGTERM or SIGINT the server stops taking new requests and waits for the ones that are running.
  After `shutdownTimeout` (30 s by default) the remaining connections are closed, which cancels their requests. Then
  `Http.serve` is done, so `Http.serve 8080 handle wait Console.print "stopped"` prints when the server has stopped.
- Middleware is `Handler -> Handler`. Values such as the logged-in user are passed on as typed arguments.
  The roadmap towards production (auth, TLS, limits, streaming, WebSockets …) is in the library's README. Middleware
  for CORS, security headers, logging, cookies, Bearer and Basic auth, rate limiting and optional routing with
  parameters, 405 and HEAD (`Http.Route`), urlencoded and multipart forms (`Http.Form`), sessions in a `Ref` (`Http.Sessions`), binary bodies
  (`Http.readBytes`, `Body | Bytes`), static files (`Http.Static`), TLS with HTTP/2 (`Config.tls`), compression
  (`Config.compression`), streaming and server-sent events (`Http.stream`, `Http.sse`),
  WebSockets (`Http.webSocket`, `Http.WebSocket`), and `Config.maxBodyBytes`,
  are done (README, "Middleware and limits").

---

## 8. Compile time: partial evaluation and tests

### 8.1 Partial evaluation
The compiler evaluates everything it can:
- pure expressions
- functors with known arguments
- implicits
- the static part of the effect graph

```
banner = List.repeat 3 "ho" |> String.join " ";   # becomes "ho ho ho" at compile time
```

If the graph is fully static, the schedule can be computed at compile time. The evaluation has a budget, and if it
is exceeded, the code becomes runtime code with a warning.

### 8.2 Tests run at compile time
```
test "counts visits" =
  (record { total = 0, byPath = Map.empty } "/a").total == 1;

test "greets by name" =
  simulate ["Ola"] askAndGreet
    == [Print "Name?", Barrier, ReadLine, Print "Hello Ola"];
```

- A failing test is a compile error. If the test is a comparison (`a == b`), the error message shows both sides.
- Tests can be next to the code or in test modules in the folders that `tests` in the project file names (§13.1).
- `simulate :: List<String> -> (World -> World) -> List<Event>` runs an effect against a fake World and returns
  the effects as `Event` values: `Print`, `ReadLine`, `ReadFile`, `WriteFile`, `Sleep`, `Barrier`, `DotNet`,
  `PrintError`, `WriteBytes` (path and number of bytes), `Exit`, `ListFiles` and `CreateFolder`. In a simulation, `Process.args` is
  an empty list.
  - The list is input to `Console.readLine`. The file system is empty and simulated in memory.
  - The effects run one at a time, in the order they are put on World, so the result is deterministic.
  - This is possible because World is only a description.
- `simulateValue :: List<String> -> ((a -> World -> World) -> World -> World) -> Maybe<a>` runs an `Eff<a>` the
  same way and gives the value the continuation was first called with, or `Nothing`. `Http.simulate` builds on it.
- There is no real World at compile time, only simulated ones. So it is safe for the compiler to evaluate
  anything.

### 8.3 Custom syntax

> Partly implemented, only in `forgc`: a `grammar` for a module or a project, forms and quotes. What is missing is listed at the end of
> this section.

New syntax, from small sugar to a whole language, is treated like effects. A program describes a change to the
syntax as a value of type `Syntax`, and only the compiler uses it:

| World | Syntax |
|---|---|
| `main :: World -> World` | `grammar :: Syntax -> Syntax` |
| The runtime gives `main` a `World` | The compiler gives `grammar` a `Syntax` |
| The runtime runs the result | The compiler reads the code with the result |
| `simulate` tests an effect | `expand` tests a syntax |

Code that uses a custom syntax has no marking of its own. The `grammar` declaration says what applies.

**For a project or for a module.** A developer can set the syntax for the whole project, for single modules, or both.
The project file names a grammar module (§13.1), and `--grammar <file>` does without a project file:

```
Grammar = module where [
  import Sql;
  grammar syntax::Syntax = syntax |> Sql.query;
]
```

A module can have its own `grammar`. It gets the syntax of the project as its argument, or standard forg if the
project has none:

| In the module | The module is read with |
|---|---|
| no `grammar` | the syntax of the project |
| `grammar syntax = syntax \|> Do.notation;` | the syntax of the project, and `Do` |
| `grammar _ = Syntax.standard;` | standard forg |
| `grammar _ = Lua.language;` | another language |

- **The module head is always standard forg:** the name, the imports and `grammar`, in that order. So the compiler
  finds the imports and the grammar without running any custom syntax. Another language replaces the rest of the body.
- **The grammar module of a project,** and everything it imports, is read with standard forg.
- **The reach is limited.** An import never changes the syntax of the module that imports it. The grammar of a project
  does not apply to its dependencies, and theirs does not apply to the project. A module belongs to the project if it is
  found relative to another module of the project, and not if it is found through a library folder (`-I`).
- **Collisions are compile errors.** A new form has a fixed first word, or is an operator with a precedence. Two forms
  that start the same way are an error. Changing an existing form requires `Syntax.replace`.
- **New first words are keywords** wherever the grammar applies. The compiler lists the names already in use that
  collide with them, in one error.

**Forms and quotes.** A form has a first word and a list of pieces. The function gets the code the user wrote for each
piece that is not a `Word`, and gives new code or an error message. The library `lib/Syntax.forg` has the types:

```
unless syntax::Syntax =
  syntax |> Syntax.form "unless" [Syntax.Expr, Syntax.Word "then", Syntax.Expr, Syntax.Word "else", Syntax.Expr] (parts ->
    match parts [
      [condition, body, other] -> Ok (quote [ if $condition then $other else $body ]);
      _ -> Err "I need a condition and two branches."
    ]);
```

| Piece | Reads |
|---|---|
| `Expr` | an expression |
| `Name` | a name, which can be put in a quote as an expression and as a pattern |
| `Pattern` | a pattern |
| `Type`, `TypeName` | a type, and a name with a capital letter |
| `Word "then"`, `Word "<-"` | that word or symbol. A symbol cannot come right after an `Expr` |
| `Block [option "bind" [ … ], …]` | `[ item; item ]`, where each item is one of the options. They are tried in order |
| `Commas [ … ]` | one or more items with commas between them |
| `Optional [Word "where", … ]` | the pieces, if the first word is there |

`Syntax.items` gives the items of a `Block`, `Commas` or `Optional`, each with the name of its option and its parts. An
option is chosen when everything through its first `Word` fits, so an error after that is reported where it is. Two
pieces where the first has no clear end, such as `[Expr, Expr]`, are the error `UNCLEAR SYNTAX`.

`lib/Do.forg` is written this way. It has a block for any function that takes a continuation and a value:

```
total a b = do ifOk [
  x <- number a;
  y <- number b;
  sum = x + y;
  Ok (sum * 2)
];
```

With `Eff` as the function, the block is for effects (§5.3): `x <- e;` gives the rest to `e` as its continuation,
a step without `<-` is followed by `wait`, and the block ends with an effect or with `give value`. With `give` the
block is itself an `Eff<a>`, so another block can bind its value:

```
counted start = do Eff [
  counter <- Ref.new start;
  Console.print "counting from {start}";
  after <- Ref.modify counter (n -> n + 1);
  give (after * 2)
];

main = do Eff [
  n <- counted 4;
  Console.print "{n}"
];
```

- A grammar does not see types, so it cannot tell a value from an effect at the end of a block. That is why `give`
  is written out. `give` is a word of the form, so it cannot be a name in a module that uses `Do.notation`.
- Two binds after each other already overlap: `a <- e1; b <- e2;` starts `e2` at once, because a continuation is
  called before the result is there (§5.3). Only `;` after a step without `<-` orders effects. So there is no
  separate form for binding in parallel.

A form is used like `if` and `match`: as an operand it needs parentheses, as in `a wait (do f [ … ])`.

- `Syntax.Code` is opaque where it matters: `Part`, `Template` and `Group`, which point to the parts of a form and to
  quotes, are `private` constructors (`tests/syntax/errors/hand-made-code`). A grammar gets them only from the parts of
  a form and from quotes, and builds the rest with `Named`, `Text`, `Fresh`, `Field`, `Record`, `Typed`, `TypeNamed`,
  `At` and `Number`.
- `quote [ … ]` is an expression of type `Syntax.Code`. `$x` and `$(f x)` put other code into it, and in a
  `match` branch also a pattern: `match $value [ $pattern -> $body ]`.
- `quote` directly before `[` always starts a quote. To call a function named `quote` with a list, write `quote ([1, 2])`.
- A quote sees its own names, top-level names (`private` ones too) and built-in functions. Any other name is an error in
  the quote. It cannot contain a module or another quote.
- `$name` can also be a parameter of a lambda or the name in a `let` in a quote, when `name` holds a name from the
  user (a `Syntax.Name` part). The user's name is used as it is, so the code the user wrote can refer to it:
  `quote [ List.map ($item -> $body) $list ]` (`tests/syntax/Loops.forg`).

**Operators.** `Syntax.operator` adds an infix operator. `Left` and `Right` say how it groups, with a precedence from 0 to 9
on the same scale as the built-in ones: `also` 1, `|>` 2, `>>` 3, `||` 4, `&&` 5, comparison 6, `++` 7, `+ -` 8 and
`* / %` 9. `wait` binds looser than all of them, also those with precedence 0.

```
orElse syntax::Syntax =
  syntax |> Syntax.operator "<|>" (Syntax.Right 4) (left right ->
    Ok (quote [ match $left [ Just x -> Just x; Nothing -> $right ] ]));
```

An operator is read as the longest run of symbols, so `a <|> -b` needs the space. It cannot start with `!`, `?` or `.`.

**Definitions.** `Syntax.declaration` adds a form for definitions: at the top level of a module, in a `where` block and in a
`module where [ … ]` (`tests/syntax/generated.forg`). It gives a list of definitions: `Value`,
`RecordType`, `SumType` or `Implicit`. They are added to the module and can never replace a definition, so two with the
same name are the usual error. The number of fields varies, so this code is built with functions and not in a quote:

| Code | Gives |
|---|---|
| `Syntax.text part` | the text of a name, for example to make a new name |
| `Text "a"` | a string literal |
| `Named "userToJson"` | a name that the user's code can see and use |
| `Fresh "value"` | a name that no other code can use |
| `Field code name`, `Record entries`, `Typed code type` | `code.name`, `{ name = … }` and `(code :: type)` |
| `TypeNamed "Json.ToJson" [type]` | a type, looked up as in a quote |
| `Import "Json" ["decode"]` | `import Json exposing [ decode ];`, so generated code can use a module the user did not import |
| `GenericRecord name [Named "a"] entries`, `GenericSum name [Named "a"] constructors` | a record or sum type with type parameters; `Named "a"` is also the type variable `a` in a field |

`lib/JsonRecord.forg` uses this to define a record type together with its `Json.ToJson` and `Json.FromJson`:

```
json record User [ name::String; age::Int ];
```

**Replacing syntax.** `syntax |> Syntax.replace Mine.loudIf` is the only way to change what something means. It can replace a
form that the grammar already has, `if`, `match`, `let`, `try` and the operators except `also` and `wait`. If there is
nothing to replace, it is the error `NOTHING TO REPLACE`. Libraries and the grammar itself are read without it.

**Guarantees.** A syntax produces ordinary forg code, which then goes through every check: names, types, exhaustive
`match`, World and targets. A hosted language gets these guarantees, but forg does not check that language's own
rules.

- A syntax builds code with the opaque type `Code`, for example through quotes. It cannot produce Core, which has no
  types.
- Names in generated code are looked up where the syntax was defined. Local names it makes never capture the user's.
- Generated code cannot contain `import dotnet`, `import js` or `import wit`, because `pure` members can run at compile
  time.
- A syntax gets no World, so it cannot read files. It does not see the types of the code it is given.
- A syntax that does not finish within its limit is a compile error. There is no runtime code to fall back to.
- An error points at the user's text and names the syntax that read it. If the generated code is wrong in itself, the
  error says that the syntax has a bug. `forgc expand` prints the result as standard forg.

**Seeing what a syntax makes.** `forgc expand <file>` prints a module as standard forg, the way the type checker sees it.
It does not type-check the module first, so it also works when the generated code is what is wrong.

- A name that the syntax made up is printed with a `'` after it, as many as it takes to be unused in the module. A local
  name in the module that hides a built-in function the generated code calls gets one too.
- A name from the module that defines the syntax is printed with the name of that module, like `Symbols.raise`. Such a name can
  be `private`, or in a module that this one does not import. Then the output is for reading only, and does not compile.
- Comments and the layout of the original are not kept, and `grammar` is left out.

In a test, `Syntax.expand` gives the same code as text on one line, so its layout does not matter:

```
test "unless swaps the branches" =
  Syntax.expand Control.unless "unless ready then stay else go" == Ok "if ready then go else stay";
```

- The first argument is a function like `grammar`. The text is an expression or definitions, or the source of a language:
  `Syntax.expand (_ -> Logic.language) "…"`.
- `Err` has the message if the text cannot be read, or if the syntax refuses it.
- It only exists while compiling. If the program still needs it when it runs, it is the error `ONLY WHILE COMPILING`.

**What it requires in the compiler:**
- Every node needs a unique id, because generated nodes can share a position. Done: `compiler/Number.forg` numbers the
  expressions of the whole program just before type checking, and the tables of the type checker use the number.
- Modules that define syntax must be compiled before the modules that use it are read. Imports have no cycles, so
  there is always a valid order.
- The grammar must be part of the cache key of every module it applies to.

**How `forgc` does it:** `Modules.readModule` reads the head of a module. If it has a `grammar`, the head is compiled as a
program of its own and `compiler/Extend.forg` computes the grammar in the evaluator. The pieces of each form reach the
parser as `compiler/Shape.forg`. The compiled parser reads the pieces, and only the function that makes the new code
runs in the evaluator. A quote is a template that the compiler keeps, and the `Code` value only says which template to
use and what to put in it. `compiler/Template.forg` fills it in. The F# parser does not know quotes, so libraries that
use them only work with `forgc`.
`compiler/Source.forg` prints a syntax tree as forg, and `Extend.compileTime` gives `Syntax.expand` its meaning in the evaluator.
`tests/syntax/` has the tests. Every forg file in the repository without a grammar is also printed and parsed again, and has
to give the same syntax tree.

The grammar of a project is loaded and computed once, before the program. Its modules become part of the program, since
generated code can use them. The `grammar` of a module is called with the result of the one for the project.

**Grammar cache on disk.** `forgc` on .NET keeps the result of reading a module with a grammar in
`$FORG_CACHE/grammars/` (or `$HOME/.cache/forg/grammars/`), one file per module:
- **What is kept:** the expanded module as `compiler/AstCodec.forg` writes it, with every span, so errors still point into
  the module's own text; the words of its forms (for `forgc fmt`), or that it is written in a language; and where its
  forms were used, for the paragraph that blames the syntax.
- **Key:** the sha256 of the path of `forgc`'s own assembly and the time it was written, the grammar's key, the module's
  path and text, and the path and text of every file of the grammar's program. A change in any of them gives another file. The grammar's
  program is still parsed to get those texts, but it is not type-checked or run.
- **Safety:** a file that cannot be read back, or that does not give the same text when it is written again, counts as
  missing and is computed and written again. Only a module that was read without problems is kept.
- **Not on wasm or llvm:** `forgc` there has no sha256 and no own path, so it computes the grammar every time.
- **Measured** with `forgc` on .NET, the first run and the next one: `tests/syntax/logic.forg` 2.43 s and 1.35 s,
  `tests/syntax/generated.forg` 1.96 s and 1.55 s, `tests/syntax/server/http.forg` 10.4 s and 6.6 s.
- **Tests:** `CustomSyntax` checks that the result is the same from the cache, after the cache file is damaged, and after
  the module changes. The other tests write their cache to a folder of their own.

**Languages.** `Syntax.language` makes a syntax that reads the text of the module itself. It gives the same definitions as a
declaration, or a `Problem` with an offset in the text and a message:

```
language = Syntax.language (source -> …);      # String -> Result<List<Declaration>, Problem>
```

- The text is what is between the module head and the last `]` in the file.
- `At from to code` says which part of the text some code comes from, so type errors point there.
- `lib/Logic.forg` is a small logic language, written with `Combinators`. Each relation becomes a list of rows that other forg
  modules can use, and forg checks that a column has one type:

```
Family = module where [
  import Logic;
  grammar _ = Logic.language;

  parent "Ada" "Bo".
  parent "Bo" "Cato".
  ancestor X Y if parent X Y.
  ancestor X Z if ancestor X Y and parent Y Z.
]
```

**A language runs as compiled code.** The compile-time evaluator is too slow for whole modules, and it never frees its heap.
`forgc` on .NET compiles the grammar in memory and runs it with the built-in effect `Compiled.call`. The result comes
back as text and goes through the same checks as the result of a form.

- **Limit:** the compiled grammar counts every function call, and stops after 100 000 000. The count does not depend on
  the machine. Recursion that is too deep is stopped too, and both are the error `LANGUAGE CRASHED`.
- **No effects:** the grammar gets no World. If it or its imports use `import dotnet` or `import js`, it runs in the
  evaluator, which cannot call them.
- **On wasm** `forgc` cannot load code, so a language runs in the evaluator. The result is the same, but a large module can
  reach the limits of the evaluator (`compiler/Loader/`).
- **The compiled language is kept on disk** in `$FORG_CACHE/languages/` (or `$HOME/.cache/forg/languages/`), as
  `<key>.dll` with the sha256 of its bytes in `<key>.sha256` (`Extend.cachedAssembly`). The key is the sha256 of
  `forgc`'s stamp (as for the grammar cache), the name of the reader, and the path and text of every file of the
  grammar's program, with the body taken out of the module's own text. So a module whose body changed, which misses
  the grammar cache, still finds its language compiled; a change in its head or in the language gives another file.
  A file whose bytes do not match the `.sha256` file is compiled and written again. The grammar's program is still
  checked, since the evaluator needs it for the forms and for the result. Measured with `tests/syntax/logic.forg`:
  2.9 s with an empty cache, 1.7 s when only the language is in the cache, 1.3 s when the module is too.
  `CustomSyntax` tests that a changed body uses the same file, a damaged file is written again, and a changed head
  gives a second file.

Measured in December 2026 with `forgc` on .NET:

| | Time | Peak memory |
|---|---|---|
| forg's own parser on `compiler/Parse.forg` (27 kB), in the evaluator | about 30 s | 5.4 GB |
| the same as a compiled program, with startup | 0.27 s | 67 MB |
| `forgc check` of a `Logic` module of 41 kB | 5.0 s | 327 MB |
| `forgc check` of a `Logic` module with one fact | 2.5 s | 208 MB |
| `forgc check` of a module that only imports `Logic` | 1.0 s | 94 MB |

So a grammar costs about 1.5 s for each module that has its own. The grammar of a project is compiled once.

**One grammar per run:** Modules whose imports and `grammar` are the same (in the same project, and with the same project
grammar) share one computed grammar within a run (`Modules.grammarKey`, the module head printed without spans). Six
modules with `grammar syntax = syntax |> Do.notation` check in 1.2 s and 120 MB instead of 2.2 s and 220 MB.

---

## 9. Interop with .NET, wasm and DOM

### 9.1 Standard library
A shared standard library (`Console`, `File`, `Time`, `Random` …) with an implementation per target. Http is a
library written in forg (§7.3, §9.6).
The targets are `dotnet`, `wasi` (WASI command), `browser` (wasm in a web page) and `llvm` (a native program, §15 "LLVM backend").

The built-in functions are split into two clear groups (`Prelude.core` and `Prelude.targetOnly`):

- **The core exists on all targets:** all pure functions (`show`, `String.*`, `Int.*`, `Float.*`, `List.*`,
  `simulate`, `simulateValue`),
  `Ref.*`, `Call.*` (§5.8), `Time.sleep` (`setTimeout` in the browser), `Time.now` and `Time.monotonic`, `Console.print` (`console.log` in the browser) and
  `Console.printError` (stderr, `console.error` in the browser). `Float.toBytes` gives the eight bytes of a floating-point number, least significant
  first. A program that only uses the core runs everywhere.
- **Clocks:** `Time.now :: (Int -> World -> World) -> World -> World` gives the wall clock in milliseconds since
  1970-01-01 UTC, and `Time.monotonic` a clock in milliseconds that never goes back, for durations. On wasm they are
  WASI `clock_time_get` with the realtime and the monotonic clock (`Date.now()` for the realtime clock in a page). In
  a simulation both clocks start at 0 and move forward with each `Time.sleep`, so `simulate` and compile-time tests do
  not depend on the time. The F# backend for wasm does not have them.
- **Some targets:** Using one of these on a target that lacks it gives the error `NOT ON THIS TARGET`.

| Built-in | dotnet | wasi | browser | llvm |
|---|---|---|---|---|
| `Console.readLine`, `Console.lines` | ✓ | ✓ | – | ✓ |
| `Console.readBytes`, `Console.write` | ✓ | ✓ | – | – |
| `File.readText`, `File.readBytes`, `File.writeText`, `File.writeBytes`, `File.write`, `File.list`, `File.createFolder` | ✓ | ✓ | – | ✓ |
| `Process.args`, `Process.exit` | ✓ | ✓ | – | ✓ |
| `Process.run` | ✓ | – | – | ✓ |
| `Compiled.call` (runs code that `forgc` has compiled, §8.3) | ✓ | – | – | – |
| `Serve.requests`, `Serve.body`, `Serve.start`, `Serve.write`, `Serve.finish`, `Serve.token`, `Serve.stat`, `Serve.send` (requests from and to the host, for `lib/Http`) | – | ✓ | – | – |
| `Dom.app`, `Dom.render`, `Dom.query`, `Node.setAttribute`, `Html.*` | – | – | ✓ | – |

A web page has no stdin, file system, command line or exit code, and cannot listen on a port.
`Serve.*` is what `lib/Http` is built on where the host owns the listener (§15, "Requests from the host on WASI
0.3"); programs use `Http`, not these. `Serve.requests handler` registers the function that answers a request. It
gets an id, the method, the path with its query, and the headers as a list of names and values in turn.
`Serve.body id` gives the request's body. `Serve.start id status headers` begins the answer, `Serve.write id bytes`
sends a piece of its body, and `Serve.finish id` ends it. `Serve.token` gives 32 hex digits of random numbers from
the host. Those six only do something
in a component on WASI 0.3; on other wasm hosts `Serve.requests` says on stderr that the host cannot serve.
`Serve.stat path` gives `Just [size, modified]` for a file, the time in Unix milliseconds, and `Nothing` for a
folder or a missing file; it works on every wasm host with files, and is a list because there is no built-in
record. `Serve.send [method, scheme, authority, path, name, value, …] body` sends a request and gives the answer as
`Ok [body, status, name, value, …]`, all `Bytes`, or `Err` with the name of the host's error (`connection-refused`);
it needs a component on WASI 0.3 and gives an `Err` everywhere else. The F#
wasm backend gives `NOT AVAILABLE ON WASM`, and the compile-time evaluator cannot run them.
`Console.readBytes n` gives the next `n` bytes of stdin, fewer at the end of the input and none after it. It reads
from the same input as `Console.readLine`, so the two can be mixed: a line read after some bytes starts where the bytes
stopped. `Console.write` writes text to stdout without a newline. In a simulation `readBytes` takes the input lines
with a newline after each, and `write` gives a `Print` event. On wasm only `forgc` has the two; the F# wasm backend
gives `NOT AVAILABLE ON WASM`.
`File.write path bytes` writes a `Bytes` value to a file in one step, where `File.writeBytes` takes a list with one
number per byte. In a simulation both give a `WriteBytes` event. On wasm only `forgc` has `File.write`; the F# wasm
backend gives `NOT AVAILABLE ON WASM`.
`File.list dir` gives the names of the files in a directory (not subdirectories), in no particular order.
`Process.args` gives the arguments without the program name. `Process.exit` exits at once, so it should come after
a `wait`. `Process.run program args` starts a program, found on the `PATH`, with the same stdout and stderr, waits for
it and gives `Ok` with its exit code, or `Err` when it cannot start. WASI preview 1 cannot start processes. In
`simulate` it gives the event `RunProcess program args` and `Ok 0`. `Dom.*` and `Html.*` only exist in the browser (§9.4).

`forg check --target <target>` checks for a target (the default is `dotnet`). `wasm` is the same target as `wasi`,
and `forg build/run --target wasm` checks against it. `forg build --target browser` gives a page (§9.4).

### 9.2 Import from .NET and WIT
.NET assemblies and wasm components (WIT) are imported automatically from metadata.

**Everything imported goes through World, unless it is declared `pure`:**

```
import dotnet "System" where [
  pure Math.Sqrt;
  pure Math.Max
];
import dotnet "System.Net.Http";      # everything from here becomes effects

Math.Sqrt :: Float -> Float;          # pure: can be evaluated at compile time

HttpClient.GetStringAsync :: HttpClient -> String
  -> (Result<String, DotNetError> -> World -> World) -> World -> World;
```

- `pure` means pure **and deterministic across machines**, because the call can run at compile time.
  Culture-dependent methods (`ToUpper`, `ToString`) are therefore not pure.
- The compiler has a built-in list of known pure methods. The `[Pure]` attribute in .NET can suggest purity,
  but never decides it alone.
- `Task<T>` becomes a promise in the graph.
- Exceptions become `Result<…, DotNetError>`, also for pure functions that can throw.
- `null` becomes `Maybe`.
- `byte[]` becomes `Bytes` as a parameter and as a result. The array is copied both ways, because .NET may change
  an array and a forg value never changes. A member can still be declared with `List<Int>` instead (the form from
  before `Bytes`), and then the bytes cross as a list. Inside a list (`byte[][]`) and in the parameters of a callback,
  `byte[]` stays `List<Int>`. Only `forgc` has this; the F# compiler maps `byte[]` to `List<Int>`.
- .NET interfaces and WIT interfaces become signatures. WIT `resource`s and .NET classes become modules with abstract
  types.
- Forg modules can be exported with `export`.
- JS modules are imported with `import js "node:http" as NodeHttp where [ … ];` when the host is Node or the browser.
  A `Promise` becomes a promise, like `Task<T>`.
- In a project, `import dotnet`, `import js` and `import wit` are only allowed in wrapper projects (§13.3).

**JS import.** JavaScript has no types to read, so every member needs a type. The form is the same as for .NET:

```
import js "node:http" as NodeHttp where [
  NodeHttp.createServer :: (IncomingMessage -> ServerResponse -> World -> World) -> Server;
  Server.listen :: Server -> Int -> String -> World;
  pure IncomingMessage.get_url :: IncomingMessage -> String;
  ServerResponse.set_statusCode :: ServerResponse -> Int -> World
];
```

- `<Alias>.name` is something in the module itself. `Type.name` is a method on an object of that type, and the object
  is the first parameter. `get_x` and `set_x` read and set the property `x`, and `Type.new` calls `new Type(…)` from
  the module.
- Capitalized names in the types that are not forg types (`Server`, `IncomingMessage`) become opaque JS types.
- The type is read as for .NET: `… -> World` is an effect without a value, `… -> R` is an effect that gives
  `Result<R, String>` to a continuation, and `pure` is a pure function. If JS throws, or a `Promise` is rejected, the
  effect gives `Err` with the message. An effect without a value that fails makes the branch fail.
- At the boundary, `String`, `Int`, `Float` and `Bool` become `string`, `number`, `number` and `boolean`. `List`
  becomes an array, `Maybe` becomes the value or `undefined`, `Bytes` becomes a `Uint8Array` (a copy; any
  `ArrayBuffer` or typed array, such as a `Buffer`, comes back as `Bytes`), and a JS type is passed as it is. (`Int` is `number`
  here, not `bigint` as in §9.7, because JS APIs expect numbers.)
- `"globalThis"` is the global object, for `setTimeout`, `Math` and the like.

**Callbacks** are the mirror image of `Task<T>` becoming a promise. Where .NET or JS expects a function, a forg
effect is passed:

| .NET or JS expects | forg passes |
|---|---|
| `Func<A, Task>`, `RequestDelegate`, `(a) => Promise<void>` | `A -> World -> World` |
| `Func<A, Task<B>>`, `(a) => Promise<B>` | `A -> (B -> World -> World) -> World -> World` (an `Eff<B>`) |
| `Action<A>`, `Action` | `A -> World -> World`, `World -> World` |

Each call from the host starts a new call with its own World (§5.8). The `Task`/`Promise` completes when the call
has ended, or with `B` when the continuation is called. The rule is general and lets libraries such as `Http` be
written in forg.

- The rule applies to all delegate types that return `Task`, `Task<B>` or nothing, including custom ones such as
  `RequestDelegate`.
- A delegate that returns nothing, like the one `CancellationToken.Register` takes, starts a call that the host
  does not wait for. If it fails, the message is printed on stderr as `forg: …`. When an overload takes a delegate
  that returns `Task` and another one takes one that returns nothing, the one with `Task` is chosen.
- If an effect in the branch fails, or the forg code throws while the branch is built, the `Task` fails.
- If the continuation in an `Eff<B>` is never called, the `Task<B>` fails when the branch is done.

### 9.3 Mutable foreign objects
Effects on the **same** mutable foreign object (for example a `StringBuilder`, an `HttpClient` or a DOM node)
run one at a time. Different objects still run in parallel. This is a deliberate exception to §5.4,
because foreign objects are not thread-safe.

- Effects that are ready at the same time (their barriers are done) run in the order they were put on World.
- An effect never waits for an effect that was put on World earlier but is not ready yet. Otherwise an
  effect after a `wait` could wait for an effect that the `wait` itself waits for.

### 9.4 DOM and UI
The standard library follows the Elm architecture:

```
Msg   = type | Inc;
State = type clicks::Int;

view state::State =
  Html.div [] [
    Html.text "Clicks: {state.clicks}",
    Html.button [Html.onClick Inc] [Html.text "+"]
  ];

update msg::Msg state::State =
  match msg [ Inc -> { state | clicks = state.clicks + 1 } ];

main world::World =
  Dom.app "#root" (msgs -> Dom.render (List.scan update { clicks = 0 } msgs |> List.map view)) world;
```

- `view` and `update` are pure and can be tested at compile time.
- Events are a lazy list: `msgs` gets a new element each time the user does something a handler listens for.
- `Dom.render` turns the lazy list of views into an `App<msg>`. `Dom.app` is the effect: it finds the root
  element, shows each view as soon as it can be computed, and changes the page from one view to the next with as
  few DOM operations as it can.
- Direct DOM effects (`Dom.query`, `Node.setAttribute` …) exist for special cases. They are serialized as
  mutable foreign objects.

| Built-in | Type |
|---|---|
| `Dom.app` | `String -> (List<msg> -> App<msg>) -> World -> World` |
| `Dom.appWith` | `String -> (List<msg> -> App<msg>) -> (msg -> (msg -> World -> World) -> World -> World) -> World -> World` |
| `Dom.render` | `List<Html<msg>> -> App<msg>` |
| `Dom.query` | `String -> (Maybe<Node> -> World -> World) -> World -> World` |
| `Node.setAttribute` | `Node -> String -> String -> World -> World` |
| `Html.div`, `Html.span`, `Html.p`, `Html.h1`–`h3`, `Html.button`, `Html.input`, `Html.label`, `Html.ul`, `Html.ol`, `Html.li`, `Html.a`, `Html.section`, `Html.header`, `Html.footer`, `Html.form`, `Html.strong`, `Html.em` | `List<Attr<msg>> -> List<Html<msg>> -> Html<msg>` |
| `Html.node` | `String -> List<Attr<msg>> -> List<Html<msg>> -> Html<msg>` (any other element) |
| `Html.text` | `String -> Html<msg>` |
| `Html.attr` | `String -> String -> Attr<msg>`; `Html.id` and `Html.class` are short forms |
| `Html.onClick` | `msg -> Attr<msg>` |
| `Html.onInput` | `(String -> msg) -> Attr<msg>`, given the input's value |
| `Html.onChange` | `(String -> msg) -> Attr<msg>`, given the value when it is committed (`change`) |
| `Html.onKeyDown` | `(String -> msg) -> Attr<msg>`, given the key (`KeyboardEvent.key`, like `Enter`) |
| `Html.onSubmit` | `msg -> Attr<msg>`; the page does not submit the form itself |
| `Html.onFocus`, `Html.onBlur` | `msg -> Attr<msg>` |
| `Html.onCheck` | `(Bool -> msg) -> Attr<msg>`, given whether a checkbox is checked (`change`) |
| `Html.key` | `String -> Attr<msg>`: the element keeps its DOM node when its place among its siblings changes |

**Effects from messages.** `Dom.appWith "#root" app effects` is `Dom.app` with an effect for every message:
`effects msg send` runs as a call of its own each time a message comes, and `send m` puts a new message `m` on the
page's message list, which runs `effects` for it too. So a click can load data and show it when it comes:

```
effects client msg send = match msg [
  Load -> Client.getText client "/data" (r -> send (Loaded r));
  _ -> (w -> w)
];

main world::World = Client.start Client.defaults (client -> Dom.appWith "#root" app (effects client)) world;
```

`view` and `update` stay pure. In `simulate` the effects run in the simulated World, so their events are in the
list, and a message they send comes before the next scripted action.

The handlers after `Html.onInput`, `Html.key` and `Dom.appWith` only exist in `forgc` (see "The browser target in forgc" in §15).

`List.scan f start xs` (core) is `start` followed by each step of `List.foldl`, lazily, so it works on endless lists.

**Testing pages at compile time.** `simulate` takes user actions as its input lines: `click <selector>`,
`input <selector> <text>`, `change <selector> <text>`, `keydown <selector> <key>`, `submit <selector>`,
`focus <selector>`, `blur <selector>`, `check <selector>` and `uncheck <selector>`. The selector is a tag name, `#id` or `.class`, and the action goes to the first element in
document order that matches and listens for the event. Each view becomes a `Render` event with its HTML (without
handlers), and direct DOM effects become `Dom` events (`Dom.query` gives `Nothing` in a simulation):

```
test "clicks" =
  simulate ["click button"] (Dom.app "#root" app)
    == [Render "<div>Clicks: 0<button>+</button></div>", Render "<div>Clicks: 1<button>+</button></div>"];
```

### 9.5 Entrypoints
- `main :: World -> World` is the entrypoint for executable programs, both as a .NET exe and as a WASI command.
- `export` is used for libraries and wasm components (§9.7).

### 9.6 Libraries and targets
Libraries outside the core live in [`lib/`](../lib/README.md), are written in forg and are imported like other files
(§4.1b) through the library directories. A library that is the same on all targets is one file (`lib/Combinators.forg`).
A library that needs something from the host is a directory:

```
lib/Http/
  module.forg        # shared: types, signature, pure functions
  dotnet.forg        # target file for dotnet
  wasi.node.forg     # target file for wasi, only on Node
  tests.forg         # runs against each target and each host the library supports
```

- **Target files are named `<target>.forg` or `<target>.<host>.forg`.** The most specific one wins. If the program
  uses a host-specific file, the host must be given when building (`forg build --target wasi --host node`).
- **The targets come from the files.** A library supports the targets and hosts it has a file for. A directory
  without target files supports all targets.
- **Same API everywhere:** Each target file is checked against the signature in `module.forg`.
  - The signature is the one named `<Module>Sig` (`HttpSig`). Each of its members must be defined, either in
    `module.forg` or in the target file, otherwise the compiler gives `MISSING MEMBERS` in the target file.
  - `module.forg` and the target file become one module. The target file sees everything in `module.forg` without
    qualification, and the other way round.
  - The members get the type from the signature as an annotation, so a target file with the wrong type gives
    `TYPE MISMATCH` where the definition is.
- **Dependencies:** A library supports the intersection of its own targets and the targets of the libraries it
  imports.
- **Wrong target** gives `NOT ON THIS TARGET`, as for built-in functions, with a list of the targets the library
  supports. The error is on the `import` line in the file that uses the library, also when it is a dependency that
  lacks the target.
- **Without `--host`** only `<target>.forg` is used. A host-specific file (`wasi.node.forg`) requires `--host`.
- **Escape hatches:** A target file can have an extra submodule (such as `Http.serveOnDotnet`) with things only that host
  has. A program that uses it is locked to that target.

### 9.7 Calling forg from C# and JavaScript
A module marked `export` gets a typed layer around it, generated from the signature. The caller sees ordinary
C# classes or JavaScript functions and does not notice thunks, closures or World.

```
Geometry = export module where [
  Point = type x::Float y::Float;
  Shape = type | Circle center::Point r::Float | Rect a::Point b::Point;

  area :: Shape -> Float;
  area s = match s [ Circle _ r -> 3.14159 * r * r; Rect a b -> (b.x - a.x) * (b.y - a.y) ];

  primes :: List<Int>;                                    # infinite and lazy
  saveReport :: String -> Shape -> World -> World;        # effect
  loadShape :: String -> (Result<Shape, String> -> World -> World) -> World -> World
] :: GeometryApi;
```

- Only the members in the signature are exported.
- All types at the boundary must be mappable. If not, the compiler gives the error `UNEXPORTABLE TYPE`.
- Polymorphic members cannot be exported. They must be given a concrete type in the signature.

**Type mapping at the boundary:**

| forg | C# | JavaScript/TypeScript |
|---|---|---|
| `Int` | `BigInteger` (`long` for `Int64`) | `bigint` |
| `Float`, `Bool`, `String` | `double`, `bool`, `string` | `number`, `boolean`, `string` |
| record (`Point`) | `sealed record Point(double X, double Y)` | `{ x: number, y: number }` |
| sum type (`Shape`) | `abstract record Shape` with `Shape.Circle` and `Shape.Rect` | `{ tag: "Circle", center, r } \| { tag: "Rect", a, b }` |
| `Maybe<a>` | `T?` | `T \| undefined` |
| `Result<a, e>` | gives `a`, throws `ForgException<E>` on `Err` (and `TryX` that gives `Result<T, E>`) | gives `a`, throws on `Err` |
| `List<a>` | `IEnumerable<T>`, lazy | `Iterable<T>` (generator), lazy |
| `a -> b` | `Func<A, B>` | `(a: A) => B` |
| `World -> World` | `Task` | `Promise<void>` |
| `Eff<a>` (continuation) | `Task<T>` | `Promise<T>` |
| abstract type | opaque class | opaque object |

- **Arguments** are evaluated before they are passed in.
- **Results** are fully evaluated before they are returned, except `List`, which is forced element by element as
  the caller iterates.
- **Curried functions** become methods and functions with several parameters.
- **Effects:** A call builds a new World, runs the graph with the scheduler and gives a `Task` or `Promise` that
  completes when all nodes are done.

**From C#:** `forg build --lib` gives a `.dll` that references `Forg.Runtime`. Each exported module becomes a static
class in the namespace `Forg.Exports`:

```csharp
using Forg.Exports;

var s = new Shape.Circle(new Point(0, 0), 2.0);
double a = Geometry.Area(s);

foreach (var p in Geometry.Primes.Take(10)) Console.WriteLine(p);

await Geometry.SaveReport("report.txt", s);           // runs the World graph in parallel
Shape loaded = await Geometry.LoadShape("s.json");    // Err gives ForgException<string>
```

**From JavaScript:** `forgc build Geometry.forg --target wasm --host node` gives `Geometry.wasm`, `Geometry.mjs` and
`Geometry.d.ts` when the module has exports and no `main` (there is no `--lib` flag for it: `--lib` says where
`forgLib` points). The wasm module exports raw `anyref` functions and small helpers (strings, data, forcing), and
the `.mjs` file does the conversion:

```js
import { Geometry } from "./Geometry.mjs";
const g = await Geometry.load();

g.area({ tag: "Circle", center: { x: 0, y: 0 }, r: 2 });   // 12.566…
for (const p of g.primes()) { if (p > 50n) break; console.log(p); }
await g.saveReport("report.txt", shape);
const shape = await g.loadShape("s.json");                  // rejects on Err
```

- Without JSPI the effects run synchronously, and the promise completes at once.
- What is built today differs from the table above ("Exports for JavaScript" in §15): a constructor's one field is
  `value`, as in `{ tag: "Circle", value: … }`, an `Int` has to fit in 64 bits, and functions, `Bytes` and abstract
  types cannot cross.
- The same signature also becomes a WIT interface: `forg build --target wasm --component` gives a component that
  wasmtime, Rust or `jco` can use without `.mjs` glue (see "WIT import, `export` and components").

---

## 10. Runtime

- **Graph:** A World points to a "frontier" of nodes. An effect becomes a node with dependencies. `wait`
  makes a barrier node, and `also` merges the frontier sets. Each World and each effect node also points to its
  call (§5.8), which says whether the call has been cancelled.
- **`--dump-graph`** prints the graph one call at a time: `-- call #3 GET /visits --` and then that call's nodes.
- **Scheduler:** Starts a node as soon as its dependencies are done. The program exits when all nodes and all
  deferred graph extensions are done.
- **.NET:** Runs on the thread pool.
- **Wasm:** Async first (asynchronous WASI and JS calls via JSPI and WASI 0.3), and wasm threads for CPU parallelism
  when the host supports it.
- **LLVM:** A native program with a C runtime, Boehm GC and GMP. The graph runs on one thread per core, and a
  thread without work waits for timers and stdin with `poll`.
- **Lazy values:** Thunks are memoized and thread-safe.

---

## 11. Error messages

Elm is the model. Each error message has:
- a category in capitals (`TYPE MISMATCH`, `UNKNOWN NAME`, `MISSING PATTERNS`, `PARSE ERROR` …)
- file and position
- a source excerpt with line numbers and underlining
- an explanation in full sentences, written in the compiler's own voice
- a concrete hint, and a "did you mean" suggestion where it fits

Example:

```
-- TYPE MISMATCH ------------------------------------------------ src/Main.forg

The 2nd argument to `add` is not what I expect:

 7│   total = add 1 "2";
                    ^^^
This argument is a string of type:

    String

But `add` needs the 2nd argument to be:

    Int

Hint: Use `parse::<Int>` to turn a String into an Int. It gives a Result, since
the text might not be a number.
```

The compiler:
- remembers *why* two types must be equal (which argument, which branch, which annotation), and shows only
  the parts of the types that differ
- has its own messages for forg-specific errors: World that is not passed on, `wait` on something that is not World,
  and a continuation that does not return World
- reports several independent errors, but never follow-on errors
- writes the messages in English

The error messages have their own golden tests (`tests/errors/`) and only change on purpose.

---

## 12. Tooling
Prioritized early:
- **LSP:** types on hover and error messages in the editor. The queries behind it are shell commands first:
  `forgc type <file>:<line>:<column>` prints the type of the innermost expression, parameter or pattern variable at
  that place, like `area :: Shape -> Float`, and `forgc def <file>:<line>:<column>` prints where the name there is
  defined, like `tests/query/shapes.forg:8:3: value area`, or that it is built in. Both take `--json`. Lines and
  columns start at 1.

  `forgc lsp [-I <folder>]` is the language server: JSON-RPC 2.0 on stdin and stdout with `Content-Length` headers.
  It keeps the open documents in memory (full sync) and answers `initialize`, `shutdown` and `exit`; it publishes
  diagnostics after `didOpen` and `didChange`, with the title of the error as `code` and the explanation and hint
  as `message`; and it answers `textDocument/hover` with the type at the place, `textDocument/definition` and
  `textDocument/formatting` (§12, formatter), and `textDocument/documentSymbol`. Other requests get the error
  `-32601`.

  `forgc symbols <file> [--json]` lists the definitions of a file: values, functions, types with their constructors
  or fields, signatures with their members, and tests, each with its line and column. It only parses the file, with
  error recovery, so it also works on a file with errors.
  `editors/vscode/` is a VS Code extension that starts it.
- **Visualization of the effect graph:** both static and at run time, with parallelism and barriers. On .NET,
  `FORG_DUMP_GRAPH=1` prints the graph as text on stderr when the program ends, one block per call, and
  `FORG_DUMP_GRAPH=<file>.json` writes it to that file as JSON: `{"calls": [{"id", "label", "nodes": [{"id", "label",
  "deps", "start", "end"}]}]}`, with the times in milliseconds since the program started. A node starts when its
  dependencies are done and ends when its effect is. `forg run --dump-graph[=<file>.json]` sets it.
  `tools/graph/Viewer.forg` is a forg app for the browser that shows such a file: the calls in a list, and for the
  call you pick a timeline or the layers of the graph.
- **REPL:** with a simulated World. The shell command comes first: `forgc eval '<expression>' [--load <file>] [--json]`
  prints the value and the type, like `[2, 4, 6] :: List<Int>`. An expression of type `World -> World` runs in a
  simulated World, as with `simulate`, and prints its events one per line (`Print "hi"`, `Barrier`). With `--load`
  the expression sees everything in that file, also what is private.

  `forgc repl [--load <file>]` is a loop over the same evaluation. A line that is an expression prints its value
  and type; a line that is a definition (`double x = x * 2`) is checked and kept for the lines after it, and a new
  definition of the same name replaces the old one. `:type <expression>` prints the type only, `:load <file>` reads
  the definitions of a file, `:reset` forgets the definitions made in the session, `:help` lists the commands and
  `:quit` (or the end of the input) stops. A line that is neither an expression nor a definition gets the parser's
  message for that line.
- **Formatter:** `forgc fmt` (below).

**Formatter.** `forgc fmt <file.forg>...` rewrites files in place, `--check` only lists the files that would
change and exits with 1 if there are any, and `--stdout` prints the formatted files. The layout:
- Lines are at most 120 characters wide where the code allows it. A group (an application, a list, a record, a
  `match`, an `if`) is on one line if it fits, and is broken otherwise.
- A `match`, list, record, `where` block or type definition whose first item is on a new line in the source stays
  broken, even if it would fit on one line. One that is on one line is joined if it fits.
- Lists of names, numbers and plain strings, and the names after `exposing`, are packed onto as few lines as fit.
  Other lists, records and blocks get one item per line when broken.
- A call that does not fit on one line gets one argument per line. If the last argument is a lambda, a list or a
  record, or one followed only by names (like a continuation followed by `world`), and the call fits up to it, the call
  stays on its line and that argument breaks inside, indented from the start of the line: `List.map (x ->`,
  `send url body [` or `File.readText path (r ->` … `]) world`.
- `else if` chains are flat: each `else if … then …` starts a line at the same indentation as the `if`.
- Blank lines are kept where the source has them, at most one in a row. Blank lines at the start of a block are
  dropped. No blank lines are added.

Comments are kept: a comment on its own line before a declaration, a match arm, a list item, a record field or
a constructor, at the end of the line of one of those, after the `[` or `{` that opens them, or after the last
item before the closing bracket. Comments before and after the module are kept as well. A comment anywhere else
(inside an expression, like between a function and its arguments) is the error `COMMENT I CANNOT KEEP`, and the file is
left as it is. Before writing, `fmt` parses its result again and checks that it gives the same syntax tree,
without the positions, and the same comments in the same order. If not, it reports `FORMATTER BUG` and leaves the
file as it is.

---

## 13. Projects and packages

> Partly implemented, only in `forgc`: the project file, `path` and `forgLib` dependencies, `mains`, `grammar`, `tests` and `forgc new`. Everything else is
> design. §13.1 and §13.2 say what works.

### 13.1 Project file
A project is described in `Project.forg`. It is an ordinary forg module that the compiler evaluates at compile time:

```
Project = module where [
  name    = "jarl/webshop";
  version = "0.3.0";
  kind    = App;                      # App, Library or Wrapper
  targets = [DotNet, Wasi];
  main    = "src/Main.forg";
  grammar = "src/Grammar.forg";
  tests   = ["tests"];
  deps = [
    git  "github.com/jarl/forg-json" "v1.2.0",
    path "../forg-util",
    git  "github.com/jarl/forg-npgsql" "v9.0.1"
  ];
]
```

- The project file gets no World, so it cannot do I/O. It is type-checked, and errors in it give ordinary
  error messages.
- It cannot import anything, because it is read before the packages are known. A definition that is not a setting has to
  be `private`.
- `name` is required. `kind` is `App` and `targets` is `[DotNet]` if they are left out.
- An app needs `main`. A library needs `modules = ["Json"]` instead, the names of the modules that others can import. The rest
  of its modules are internal, and importing one from outside is the error `INTERNAL MODULE`.
- `targets` uses the same targets as the compiler: `DotNet`, `Wasi`, `Browser` and `Llvm`.
- `mains` gives each target a program of its own, instead of one `main` for all of them:

  ```
  mains = [on DotNet "src/Server.forg", on Browser "src/Page.forg"];
  ```

  Without `targets`, the targets are those in `mains`. With `targets`, every target needs a program, and every program
  a target (`NO MAIN FOR TARGET`, `MAIN NOT USED`). A target has one program (`TWO MAINS FOR TARGET`), and a project
  has `main` or `mains`, not both (`TWO KINDS OF MAIN`). The programs can import the same modules, such as an `Api`
  module with the types they send each other, and each module is checked for every target that uses it.
- `grammar = "src/Grammar.forg"` names the grammar module of the project (§8.3). It is optional. It is a file of its own
  because it can import packages, and the compiler must read `deps` before it can find them.
- Without a project file, `forg build file.forg` works as before. `--grammar <file>` sets the grammar module.
- `forgLib` in `deps` is the libraries that come with the compiler (`lib/`). They are installed in the folder `lib`
  next to `Forg.Runtime.dll`, and `forgc` looks for them there, so a project does not have to know where forg is.
  `--lib <folder>` names another folder. If the folder is missing, the error is `PACKAGE NOT FOUND` with a hint
  about both.
- `tests = ["tests"]` names folders of test modules. It is optional. Each `.forg` file directly in such a folder is
  a test module: it is compiled with the program and its compile-time tests run (§8.2), but nothing imports it.
  - The folders are not searched below that level, so a subfolder has to be listed too (`["tests", "tests/http"]`).
    The files are read in the order of their names. A folder that does not exist is `FOLDER NOT FOUND`, and one
    outside the project is `OUTSIDE THE PROJECT`.
  - Test modules are only loaded when the whole project is checked, built or run: `forgc check`, `forgc build` and
    `forgc run` without a file. `forgc check src/Other.forg`, the language server and the other commands leave them out.
  - A test module belongs to the project, so it is read with the project's grammar, can import its `deps` and can import
    the internal modules of a library. An import is looked for next to the test module, then in the folder of the
    code (the folder of `main`, or of the target's program in `mains`, for an app; the project folder for a library), then in the packages.
  - A test module is an ordinary module: it only sees the names that are not `private`, and its name must be
    different from the other modules (`ShapesTests`). It can import the module with `main` (`import Main;`), whose
    names are then written `Main.greeting`.
  - `build` leaves the code of the test modules out of the program.
  - Only the test folders of the project being compiled are used. Those of its packages are not.
- `testsFor = [on DotNet "tests/server", on Browser "tests/page"]` names test folders for one target only, with the
  same rules as `tests`. With `mains`, a test of the server can use `Http` and a test of the page `Dom`, which only
  exist on their own targets, while `tests` holds the tests every target runs, such as those of a shared module. A
  target in `testsFor` that is not in `targets` is `TESTS NOT USED`.

**How `forgc` uses it:**
- It reads `Project.forg` in the folder it runs in, and does not look in the folders above. On wasm it could not see them.
- `forgc check` and `forgc build` need no file. They go through all of `targets`, and `--target` picks one of them. `build` puts
  each target in a folder of its own, like `out/dotnet`. For a library, `check` checks everything in `modules`.
  With `mains`, each target is checked and built with its own program.
- `forgc run` runs the first target that is not `Browser`. When the project has `mains` with a page and a program on
  another target, `run` first builds the page into `out/browser`, so a server can serve it from there, and then runs
  the other program. A project with only a page serves it, as before.
- `forgc check src/Other.forg` in the folder also uses the project file, so a file is always read with the same grammar and
  packages. A file outside the folder does not.
- `-I` and `--grammar` still work, and `--grammar` replaces the grammar in the project file.
- `kind = Wrapper`, `native` and `git` are the error `NOT SUPPORTED YET`.
- `compiler/` is a project itself (`compiler/Project.forg`, with `path "../lib"`), so `forgc check` and `forgc build` work in
  that folder. The F# compiler does not read project files, so it still builds forgc with `-I lib`.
- `compiler/Packages.forg` reads the project file. `Check.projectTarget` is the target it is checked for, where `main` can be a
  string and no effect that needs a host exists.

### 13.2 Importing packages
Each dependency becomes a library directory (§15, "Library directories"), like `-I`. Its modules are imported like
other files (§4.1b):

```
import Json exposing [ Value ];       # Json.forg or Json/ in jarl/forg-json
import Npgsql;                        # the forg API from the wrapper jarl/forg-npgsql
```

- Where the package comes from, and which version, is only in the project file. The source code does not change on
  upgrade.
- If the same module name exists in two dependencies, it is an error (`AMBIGUOUS MODULE`). The error message names
  both files.
- A module can only import from the packages in its own project's `deps`. The dependencies of a dependency are not visible.
- Each package is read with its own `grammar`, and never with that of the project that uses it.
- A folder without a `Project.forg` also works in `path`. It is then like a folder given with `-I`, so
  `path "../forg/lib"` gives the libraries that come with forg.
- Packages cannot depend on each other in a circle (`DEPENDENCY CYCLE`).
- Module names have to be different within one program, also for internal modules. The grammar module of a package is an
  exception, because nobody imports it.
- `forgc` on wasm only sees the folders it is given, so a package outside the project folder needs a `--dir` of its own.
- Targets are decided as for libraries with target files (§9.6): a package supports the intersection of its own
  targets and the targets of the packages it uses.

### 13.3 Wrapper projects
External dependencies (NuGet packages, npm packages, wasm components) and `import dotnet`, `import js` and
`import wit` are only allowed in a wrapper project:

```
Project = module where [
  name    = "jarl/forg-npgsql";
  kind    = Wrapper;
  native  = [ nuget "Npgsql" "9.0.1" ];
  targets = [DotNet];
]
```

- The wrapper gives a forg API with signatures. Users do not see the .NET, JS or WIT types directly.
- `native`, `import dotnet`, `import js` and `import wit` outside a wrapper are a compile error with a hint about
  `forg new --wrapper`.
- Which targets a wrapper supports follows from its target files and `native`.
- The libraries in `lib/` ship with the compiler and are considered trusted. They can use host imports in their
  target files.

### 13.4 Signing
A dependency must be signed if it touches World, exports syntax or is a wrapper. Other pure packages need no signature.
What `forgc` does of this so far is in §15, "Packages from git, the lock file and signing".

- **The compiler decides whether a package is effectful:** It is if a public value has `World` or `Syntax` in its
  type, if it uses a built-in effect, or if it is a wrapper. This is computed again on the user's side, so the
  package cannot lie about it.
- `forg publish` signs the manifest (hash of the source, hash of the public module signature, whether the package is
  effectful, and `native`) with an ed25519 key.
- Approved keys are in the project file or in the user's `trust.forg`. `forg add` shows the key of an effectful
  package and asks for approval, and the key is stored in `forg.lock`.
- The signature is checked on download and on every build. If it is missing, is wrong, or the package has changed
  key, it is a compile error until the user approves.
- A pure package that becomes effectful in a new version requires a signature and new approval.
- Your own project and `path` dependencies are not signed.

**Trust lists.** There is no central list of approved packages. Each user decides whom they trust, in a trust list:
`~/.forg/trust.forg`, or `trust = […]` in the project file. Only effectful packages are checked against it.

```
Trust = module where [
  keys = [
    key "ada" "ed25519:9f3c…e1",
    key "company-ci" "ed25519:41aa…07" only ["company/*"]
  ];
  include = [
    list "forg-core" "https://forg.dev/trust.forg" "ed25519:7b20…c4",
    list "company" "git@company:trust.git" "ed25519:41aa…07"
  ];
  distrust = [ key "old" "ed25519:aa01…99" ]
]
```

- `key` is a publisher the user trusts. `only` limits which package names that key may sign for.
- `include` adds the keys of another trust list. That list is signed too, with the key written next to it, so a list
  that was changed is rejected.
- `distrust` overrides everything that is included. What the user writes in their own list always wins.
- **When an effectful package is fetched or built:** the compiler checks the signature of its manifest, looks for the
  key in the user's own keys and then in the included lists, stops if the key is distrusted, and checks `only`. If the
  key is trusted, `forg.lock` stores the key and the list that trusted it. If not, it is a compile error that shows
  the key and what `forgc why` says about the package, and suggests `forgc trust <key>`.
- Included lists are fetched by `forg fetch` and `forg update`, not on every build, so builds work offline. They have
  versions and a release log like packages (§13.5), so they cannot be rolled back or swapped quietly. `forg update`
  shows what changed in them (a key added or removed).
- Pure packages never need trust. The lists only matter for packages that touch `World`, export syntax, or import
  from .NET, JavaScript or WIT.
- **Open:** how deep includes may go (perhaps two levels), whether an included list may also distrust keys or only add
  them, and whether forg has a default list that is on unless the user turns it off (§14).

### 13.5 Signed release list
Each package has a signed list of all its releases (`releases.forg`). Each row has the version, hash of the
source tree, hash of the public module signature, whether the package is effectful, `native` and key ID. The
publisher signs the whole list every time it changes.

- **No swapping of content:** A version cannot get new content, even if the git tag is moved.
- **No downgrade:** The client remembers the previous list and rejects an older list or a list where versions
  are missing.
- **Withdrawal:** A version can be marked `yanked` or `compromised` with a reason, and `forg build` warns.
- **New key pair:** The old key signs an entry saying the new one takes over. Then the key change can be checked,
  and the user does not need to approve the key again.
- **Changes are visible before download:** `forg update` sees from the list whether a new version changes the API or
  becomes effectful.
- Later, together with a registry: a shared append-only log (like Go's sumdb), so no one can show
  different lists to different users.

### 13.6 Versions
- The version is decided by the public signature, as in Elm: a removed or changed member gives a new major, a new
  member gives a new minor, otherwise a patch. `forg diff` shows the changes. Becoming effectful is a major change.

### 13.7 Lock file and cache
- `forg.lock` has the source, exact version or commit, sha256 of the source tree, hash of the signature and signing
  key for each dependency.
- Sources are stored in a content-addressed cache. Compiled modules and the results of compile-time tests are
  cached by hash of the source, compiler version and target.
- `forg build --offline` builds only from the cache. `forg vendor` copies the dependencies into the project.

### 13.8 Sources
- `git` (tag or commit), `path` and `url` with a required sha256.
- `nuget`, `npm` and wasm components only as `native` in wrappers.
- A central registry is deferred.

### 13.9 Commands
```
forg new [<skeleton>] <name>      create a new project (`forgc new` works, without --wrapper)
         [--wrapper]
forg add <source>@<version>       add a dependency and update forg.lock
forg fetch | update | vendor
forg build | run | check          without a file argument: the whole project
forg diff | publish               signature-based versioning and signing
forg why <package>                why the package is included, and whether it is effectful
```

**Skeletons.** `forg new` writes a `Project.forg` and the first source file from a skeleton:

| Skeleton | Targets | What it has |
|---|---|---|
| `console` (the default) | `DotNet`, `Wasi` | `main` prints a greeting, and a test of the greeting |
| `server` | `DotNet` | `deps = [forgLib]`, a router for `Http.serve`, and tests through `Http.simulate` |
| `browser` | `Browser` | a counter with `Dom.app`, and tests of `update` and of clicks through `simulate` |
| `web` | `DotNet`, `Browser` | `mains` with a server and its page and a shared `Api` module; the server serves `out/browser` with `Http.Static` and a count through `HttpJson`, the page loads and changes it through `Http.ClientJson`; tests for both in `testsFor` |
| `library` | `DotNet`, `Wasi`, `Browser` | `kind = Library` with one module, named after the project (`me/my-lib` gives `MyLib`) |

- Every skeleton has `tests = ["tests"]` (§13.1), and its tests are in a test module: `tests/MainTests.forg`, or
  `tests/MyLibTests.forg` for a library.
- The skeletons are strings in `compiler/Skeletons.forg`, not files, so `forgc new` also works on wasm, where
  `forgc` only sees the folders it is given.
- `forgc new <name>` is `forgc new console <name>`. An unknown skeleton is an error that lists the skeletons, and
  nothing is written.
- In `web`, `Server.api` takes the handler for the other paths, so its tests pass one that answers 404, and
  `main` passes `Static.files "out/browser"`. The page takes the `Client.HttpClient` the same way. A page gets no
  first message, so `main` loads the count before it starts `Dom.appWith`.

### 13.10 Installing and updating forg
forg itself is distributed like a signed package, so the same checks apply to it.

- **Installing:** `curl -sSf https://forg.dev/install.sh | sh` (or download the script and read it first) fetches the
  latest release, checks its sha256 and its signature with forg's key, and unpacks it to `~/.forg/versions/<version>/`
  (`forgc`, `lib/` and the runtime). It puts a small launcher in `~/.local/bin/forgc`. Nothing needs root, and nothing
  outside the user's home folder changes.
- **Updating:** `forgc upgrade` installs the latest stable release, `forgc upgrade <version>` a given one,
  `forgc upgrade --list` shows the releases and what changed, and `forgc upgrade --back` goes back to the previous one.
  Old versions stay in `~/.forg/versions/`.
- **The release list:** forg's releases are in a signed list in the same format as `releases.forg` (§13.5), so a
  release cannot get new content, an older list is rejected, and `yanked` or `compromised` releases give a warning.
- **A version per project:** `forg = "1.4";` in the project file makes the launcher use that version, and fetch it if
  it is missing. Without it the latest installed version is used.
- **What is shipped:** `forgc` for .NET (the assembly `forgc` builds of itself, which needs .NET 10) and `Forgc.wasm`
  (one file for every platform, which needs wasmtime or Node). Both are built reproducibly: compiling `forgc` with
  the shipped `forgc` gives the same bytes (the bootstrap fixed point), so anyone can check that a release was built
  from the source it names.
- **Keys:** releases are signed with the forg project's key. It comes with the installation and is in the
  `forg-core` trust list (§13.4). Everything else is trusted only through the user's own trust lists.
- **Open:** where releases are hosted, whether the .NET or the wasm build is the default, and whether `forgc upgrade`
  replaces itself or leaves the switch to the launcher (§14).

---

## 14. Deferred and open questions
- **Installing forg (§13.10):** where releases are hosted (GitHub Releases is the simplest), whether the .NET or the wasm
  build is the default, and whether `forgc upgrade` replaces itself or leaves the switch to the launcher.
- **Trust lists (§13.4):** the depth of includes, whether an included list may distrust keys, and whether there is a
  default list that is on unless the user turns it off. There is deliberately no central list of approved packages.
- **Packages:** central registry, shared log of releases and restricted World (`World<Console>`). The rest of the
  design is in §13.
- **Host imports in ordinary projects:** whether `import dotnet "System"` should also require a wrapper.
- **Custom syntax (§8.3):** how `forgc` on wasm could load a compiled grammar, and whether a syntax may later see
  types.
- **Strictness analysis:** the details are deferred.
- **Exact semantics of `also`** when branches fork from different World ancestors.
- **Representation of dynamic module values** in the runtime.
- **Error recovery in the parser:** `forgc` recovers at top-level definitions and inside `match`, `where`,
  `module where` blocks and the blocks of custom syntax (§15, "Parser error recovery").
- **Libraries:** versioning follows the packages (§13.6).
- **`Http` on LLVM (deferred):** `lib/Http` runs on .NET, on Node and under `wasmtime serve` (§15, "Requests from the
  host on WASI 0.3"). On LLVM it needs a server in the C runtime. See [lib/Http](../lib/Http/README.md).
- **`Http` on wasmtime:** whether state should be kept outside the instance (for example through `wasi:keyvalue`),
  since an instance only lives for some requests.
- **LLVM:** a way to call C (the counterpart of `import dotnet`).
- **Sugar for continuations:** `do Eff [ … ]` in `lib/Do.forg` (§8.3) is the library version.
  `tests/syntax/server/http.forg` is `tests/servers/http.forg` written with it and answers the same requests. It
  removes the parentheses of nested `wait`s and the `(x -> …)` of each continuation, but a handler of one line gets
  longer. Whether it goes into the core language, so that the F# compiler and files without a grammar have it too, is
  open.

---

## 15. Implementation status

The bootstrap compiler is written in F# (.NET 10) with FParsec.

```
src/Forg.Diagnostics   Elm-style error messages
src/Forg.Syntax        AST and FParsec parser
src/Forg.Types         HM type checker, exhaustiveness, prelude
src/Forg.Core          core IR and lowering from the AST
src/Forg.Backend.Cil   CIL via PersistedAssemblyBuilder
src/Forg.Runtime       (C#) thunks, closures, World graph, scheduler, built-in functions
src/forg               CLI: forg check | build | run [--dump-graph]
tests/                 golden tests: programs/*.forg (+ .out/.in) and errors/*.forg (+ .txt)
```

The tests run with `dotnet test tests/Forg.Tests`. The golden files are updated with `FORG_UPDATE_GOLDEN=1 dotnet test tests/Forg.Tests`.

### Milestone 1: what works
- Records, sum types, generics, `match` with exhaustiveness check, `if`, `let`/`where`, lambdas, currying and
  string interpolation.
- HM inference with signatures and let polymorphism.
- World with `wait`, `also`, continuations called at once with lazy promises, and a parallel
  scheduler on the thread pool.
- Built-in functions: `Console.print`, `Console.readLine`, `File.readText`, `File.writeText` and `Time.sleep`,
  plus a small selection from `String`, `List`, `Int` and `Float` (see `src/Forg.Types/Prelude.fs`).
- Elm-like error messages for parse errors, type errors, unknown names and fields (with suggestions), missing
  patterns, World errors, too many arguments, `=` used instead of `==` and missing `;`.

### Temporary deviations from the design
- **Operators (solved in 3b):** The operators used built-in type constraints instead of implicit modules.
- **Strings:** They use .NET's UTF-16 strings internally. `String.length` counts code points.
- **Error types:** `/` and `%` give `Result<a, String>`, and `File.readText` gives `Result<String, String>`.
  Custom error types come later.
- **EOF:** `Console.readLine` gives `""` at the end of input, not `Maybe`.
- **Unfinished constructs:** Modules as values, signatures, `implicit`, `try`/`?`, `test`, `import`, `export`,
  the `private` check and turbofish are not implemented yet.
- **Tail calls (solved):** The compiler now makes tail calls; see "Preparing for self-hosting: tail calls and
  strictness".

### Milestone 2: what works
- **Partial evaluation:** Top-level values that are not functions are computed at compile time and baked in as
  constants. Closed subexpressions inside functions (without free variables) are folded too.
  - **Budgets:** 2 000 000 steps per top-level value and 100 000 per subexpression. Recursion depth is limited
    to 100 000.
  - **When the compiler gives up:** Values that are too large (over 2 000 elements) or infinite are kept
    as lazy runtime code. A warning is given only when a top-level value does not finish, or when it crashes.
- **Compile-time tests:** `test "name" = …` runs with a budget of 50 000 000 steps, and `simulate` is in place.
- **Implementation:** The evaluator interprets the core IR with the runtime library's own values, so the result at
  compile time and at run time is the same by construction (`src/Forg.Core/PartialEval.fs`).
- **Not done yet:** inlining of constants across definitions, specialization of functions for known
  arguments and scheduling of static effect graphs at compile time.

### Milestone 3a: what works
- **`try … catch (e -> …)` with `x?`:** All `?` in a `try` are checked before the rest runs, and so can only use
  names from outside the `try`. The compiler gives its own error message otherwise.
- **Signatures:** `S<a> = sig where [ … ]`.
- **Modules:** `module where [ … ] :: S<T>` are values. The signature decides which members are visible, and
  `M.member` reads them.
- **Implicits:** `implicit` modules and implicit parameters `{D::S<a>}` are filled in by the compiler and can be
  overridden with `f {Module} …`. Implicit parameters are passed on to other functions that need them.
- **Error messages:** for missing and wrong members, unknown members, missing and ambiguous implicits,
  modules without a signature and `?` outside or too deep inside a `try`.

### Deviations in milestone 3a
- **Implicit parameters must be declared:** They are not inferred. Code that uses an implicit for a generic type
  must itself have a `{D::S<a>}` parameter, otherwise the compiler gives an error.
- **Same error type in `try`:** All `?` in a `try` must have the same error type. The common constraint `Show<e>`
  from §6.3 is not implemented.

### Milestone 3b: what works
- **Implicit modules with their own implicit parameters:** For example
  `implicit DescribeList {D::Describe<a>} = module where [ … ] :: Describe<List<a>>`. The compiler builds
  `DescribeList(DescribeInt)` itself, also across several levels.
- **Abstract types:** `T :: type` in signatures, `T = type …` inside modules and type aliases at top level.
  - **Sealing:** Named modules are sealed, so `IntSet.T` is opaque outside `IntSet`.
  - **`S.T` in parameter types:** `{S::Set<a>}` makes `S.T` available in later parameter types.
- **Functors:** functions from module to module, such as `MakeSet {C::Compare<a>} = module where [ … ] :: Set<a>`.
  `IntSet = MakeSet :: Set<Int>` finds `Compare<Int>` itself, and `MakeSet {Backwards}` gives it explicitly.
- **Operators on custom types:** `+ - *` and unary minus use `Num<a>`, `< <= > >=` use `Ord<a>` and `++` uses
  `Append<a>`. The signatures and modules for the built-in types (`NumInt`, `OrdString`, `AppendList` …) are in a
  prelude written in forg (`src/Forg.Types/Prelude.fs`).
  - **Fast path:** For built-in types the built-in operations are used directly.
  - **Generic code:** Code with `{N::Num<a>}` uses the module.

### Deviations after milestone 3b
- **`==` and `!=` are structural** for all types, including custom types, without any `Eq` module.
- **`/` and `%` only work on `Int` and `Float`.**
- **Implicit parameters are not inferred.** Generic code that uses operators without `{N::Num<a>}` only works
  with built-in types. The compiler explains this in the error message.
- **Functor results are transparent** until they are bound to a name (`IntSet = …`). Only then are they sealed.
  Sealing only works when the abstract type is not generic.
- **Tests cannot have `where`.**

### Milestone 4: what works
- **`import dotnet "Namespace" where [ … ]`:** imports the listed members. The types are inferred from metadata.
  - **What can be imported:** static and instance methods, constructors (`Type.new`), fields and properties.
  - **Type mapping:**

    | .NET | forg |
    |---|---|
    | integers | `Int` |
    | `double` and `float` | `Float` |
    | `string` | `String` |
    | `bool` | `Bool` |
    | arrays and `IEnumerable<T>` | `List` |
    | results that can be `null` (from nullability metadata) | `Maybe` |
    | `Task<T>` | waits for the result |
    | other classes and structs | opaque types (`StringBuilder`) |
  - **Overloads:** If there are several, one is chosen with an annotation (`Math.Max :: Int -> Int -> Int`). The
    widest number types are preferred.
  - **`pure`:** Members marked `pure` are ordinary functions and can run at compile time. With
    `Result<T, String>` as the result type, exceptions become `Err`.
  - **Effects:** Other members are effects. Effects with a result give the continuation a `Result<T, String>`.
- **Serialization per object:** Effects on the same mutable object (a .NET instance or a `Ref`)
  run one at a time, in the order they were put on World (§9.3).
- **`Ref`:** `Ref.new`, `Ref.read`, `Ref.write` and `Ref.modify`. `modify` is atomic and gives the new value.
- **Events as lazy lists:**
  - `Console.lines` gives the input lines. Each line is read only when the list is forced that far.
  - (The built-in `Http.serve`, `Http.method`, `Http.path`, `Http.body` and `Http.respond` are replaced by
    `lib/Http`.)
- **In simulations:** .NET effects become `DotNet` events with `Err` as the result.

### Deviations in milestone 4
- **Only listed members:** Only the members listed in `where [ … ]` are imported, not whole namespaces.
- **Interfaces:** They become opaque types, not signatures.
- **`export` and WIT import** came with the wasm backend; see "WIT import, `export` and components".
- **Error type:** Errors from .NET are `String`, not a separate `DotNetError` type.
- **Exceptions in pure calls:** An exception in a `pure` call without a `Result` annotation is a runtime error.
- **Performance:** Each imported member gets a compiled delegate (expression trees) and preselected conversions,
  so calls do not go through `MethodInfo.Invoke`. A call still costs about 0.2 µs extra, because the arguments
  are converted and boxed. A direct `call` in the generated code would remove most of the rest.

### Milestone 5 (first part): wasm backend
- **Commands:**
  - `forg build file.forg --target wasm` gives `Module.wasm`, which is a WasmGC module for WASI preview 1, and
    `Module.mjs`.
  - `forg run file.forg --target wasm --host wasmtime|node` runs it.
  - The same `.wasm` file runs on wasmtime (`wasmtime run -W gc=y,function-references=y --dir . Module.wasm`) and
    on Node 24 (`node Module.mjs`, which uses `node:wasi`).
- **No external tools:** The compiler writes the wasm binary format itself (`src/Forg.Backend.Wasm/Wasm.fs`).
- **The runtime library** is written as wasm instructions in a small F# DSL (`Runtime.fs`). It contains thunks,
  closures, data, show, equality, lazy lists, World and WASI I/O.
- **Representation:** The same as on .NET. Everything is `anyref`, thunks and closures are GC structs, and strings
  are UTF-8 arrays.
- **Effects** form a graph and overlap; see "Overlap within a branch and on wasmtime" below.
- **Tests:** All the golden programs, except the .NET import, give identical output on .NET, wasmtime and Node.
  The test suite runs them on both hosts.

- **Arbitrary-precision integers** (`Bignum.fs`): `Int` is i64 as long as the number fits. On overflow, and for
  large literals, a bignum library in wasm takes over. Each result is made as small as possible, so equal numbers
  always have the same representation.
  - Division truncates towards zero, and the remainder has the same sign as the dividend, as in .NET.
  - `List.range` counts with the same arithmetic, so a range may start or end past 64 bits.
- **Exact formatting of floating-point numbers:** the shortest form that reads back to the same value (Burger &
  Dybvig), with .NET's rules for scientific notation.
  - Fixed notation is used when the exponent is between −4 and 16, otherwise the form `1E+17` or `2.5E-05`.
  - The special values are written `Infinity`, `-Infinity`, `NaN` and `-0.0`. As an argument of a constructor, a
    float gets parentheses when it is below zero, so `Just -0.0` but `Just (-1.0)`, as on .NET.
  - When two shortest forms are equally close, the last digit is even, as in .NET's Dragon4
    (`5.960464477539062E-07`, not `…063`).
- **`Int.toFloat` is correctly rounded on both targets.** .NET's own conversion from `BigInteger` to `double`
  truncates, so the .NET runtime now rounds by itself.
- The program `tests/programs/numbers.forg` compares the edge cases on all three hosts.
- **Unicode strings:** `String.toUpper` and `String.toLower` map every code point with .NET's culture-invariant
  simple case mapping, and `String.trim` removes everything `Char.IsWhiteSpace` calls white space. The tables come
  from .NET: `src/Forg.Backend.Wasm/Unicode.fs` builds them, and `compiler/UnicodeTables.forg` is the same tables
  for forgc. On Linux, .NET takes the mappings from the ICU library on the machine, so they depend on its Unicode
  version. The file has Unicode 17. A test checks that it has every mapping .NET has, and that it only adds new pairs
  of letters, where each maps to the other. A mapping is stored as runs of
  (first, last, offset, step), searched by binary search; the runtime decodes UTF-8, maps each code point and encodes
  it again.
- **Parity tests** (`WasmParity`) run generated input through .NET, wasmtime and Node and compare the output: 10 000
  random doubles through `show`, 3 000 pairs of random big integers through the arithmetic, and every Unicode code
  point through the string functions. The golden programs `bigint.forg`, `floats.forg` and `unicode.forg` also run
  through forgc.

### Deviations on wasm
- **Continuations start when the result is there:** see "Overlap within a branch and on wasmtime".
- **Not available on wasm:** `import dotnet`, `simulate` and `simulateValue` when the program runs. Compile-time
  tests with `simulate` work, because the compiler runs them. The compiler points to the place in the code.

### WIT import, `export` and components
- **Exporting:** `Geometry = export module where [ … ] :: GeometryApi` exports the members of the signature, as in
  §9.7. The signature is declared in the module itself. The checker gives `EXPORT WITHOUT SIGNATURE`,
  `MISSING MEMBERS` and `UNEXPORTABLE TYPE` (functions as values, type variables, generic or recursive types,
  `World` on its own).
- **Types at the boundary (WIT):** `Int` is `s64`, `Float` is `f64`, `String`, `Bool`, `List`, `Maybe` (`option`) and
  `Result` map directly, records become `record`, sum types become `enum` when no constructor has fields and
  `variant` otherwise (each constructor has at most one field). An effect `… -> World -> World` becomes a function
  without a result, and an effect that gives its result to a continuation, `… -> (a -> World -> World) -> World ->
  World`, becomes a function that returns `a`.
- **Components:** `forg build file.forg --target wasm --component` gives a wasm component, `Module.wasm`, and the WIT
  file for its exports, `Module.wit` (package `forg:<module>`, interface `<signature>`). The compiler writes the
  component binary format itself: a small allocator module (memory and `cabi_realloc`), the program as a core module,
  the Canonical ABI conversions (`Canon.fs`) and the component around them (`Component.fs`, `ComponentBuild.fs`).
  A component with `main` exports `wasi:cli/run` and runs with `wasmtime run`. Its exports can be called with
  `wasmtime run --invoke 'describe("a square", 4)' Geometry.wasm`.
- **WASI 0.2 inside components:** The runtime still calls WASI preview 1 functions. In a component they are small
  functions that call WASI 0.2 instead (`wasi:cli/stdout`, `stderr`, `stdin`, `exit`, `wasi:io/streams`,
  `wasi:clocks/monotonic-clock`, `wasi:clocks/wall-clock`, `wasi:io/poll`).
- **Importing:** `import wit "forg:geometry/geometry-api" from "Geometry.wit" where [ pure area; report ]`. `from`
  gives a .wit file or a folder of them, relative to the source file. The records, variants and enums the imported
  functions use become forg types, so `Square 3.0` builds a WIT `shape`. A function is called as `<Interface>.<name>`
  (`GeometryApi.area`), and resource functions as `Counter.new` and `Counter.get`. Without `pure` a function is an
  effect, and its result goes to a continuation, as for .NET imports. Integers are checked when they cross the
  boundary. A WIT import is never run at compile time.
- **Composing:** `forg build App.forg --target wasm --component --with Geometry.wasm` puts the components together:
  the result instantiates `Geometry.wasm` and gives its exports to the imports of `App`. Interfaces the host has,
  like `wasi:cli/environment`, need no `--with`.
- **.NET:** On `dotnet` an exported module also becomes the static class `Forg.Exports.<Module>`, with one method per
  member (`Geometry.Describe(string, BigInteger)`). A module with exports and no `main` builds as a library.
  `import wit` is `NOT ON THIS TARGET` on `dotnet`.
- **Tests:** `tests/wit` has the exporting module (`Geometry.forg`), its golden `Geometry.wit`, a program that imports
  it (`App.forg`), a program that imports a WASI interface from the host (`Arguments.forg`) and the error messages
  (`tests/wit/errors`). The components are checked with `wasm-tools validate` when it is installed.

Still different from §9.7 and §9.2:
- **The typed layers:** The C# layer has only methods with `BigInteger`, `double`, `bool` and `string`; records, sum
  types, `Maybe`, `Result` and `List` are forg values (`object`), effects run synchronously and return `void` or the
  result instead of a `Task`. The JavaScript layer is described in "Exports for JavaScript"; the browser has
  none yet.
- **Lists are eager at the WIT boundary,** so an infinite list cannot be exported to a component.
- **Not yet in WIT:** `char`, `tuple`, `flags`, `result` without both types, and exporting resources. Resource
  handles from imports are never dropped.
- **Files in components:** `File.*` and `Process.args` do not work in a component yet (the WASI 0.2 functions for
  them are not wired up).
- **Wrapper projects (§13.3)** do not exist yet, so `import wit` is allowed in any program, like `import dotnet` and
  `import js`.
- **In `forgc`:** `forgc build --target wasm --component [--with <Other.wasm>]...` does the same as the F# compiler,
  with the same `.wit` file and the same errors (`tests/wit/errors` run through both):
  - `compiler/Wit.forg` reads WIT files, and `compiler/WitImports.forg` turns `import wit` into the types of the
    interface and typed built-ins before the program is checked, and checks `export module` against its signature.
  - `compiler/WasmCanon.forg` is the canonical ABI: the layout of WIT types in memory and the code that turns forg values
    into canonical values and back.
  - The component has the same core modules as the one from the F# compiler: memory, the preview 1 functions over WASI
    0.2, and the program, plus a small module that gives `wasi:cli/run` the result `_start` does not have.
  - **Calls to WIT go through `fd_write`:** the runtime's function indices are fixed, so the program cannot get one
    import per WIT function. It calls `fd_write` with a descriptor from `0x7F000000` up instead: `0x7F000000 + k`
    calls WIT function `k`, with its flat arguments in 8-byte slots, and the three below allocate, mark and release
    memory with `cabi_realloc`. The adapter module, which only exists in a component, sends these on, and a plain
    module never sees them.
  - **Exports** are core functions `export:<name>` of the program, lifted in the component and exported through a
    nested component that gives the types their names, as the F# compiler does. A module without `main` has no
    `wasi:cli/run`. Exports call an init function first, which `_start` calls too.
  - **The static .NET class:** `forgc build` on `dotnet` writes `Forg.Exports.<Module>` as its own type in the
    assembly (`compiler/CilCodegen.forg`), with the same methods, parameter names and conversions as the F#
    compiler. A module without `main` gets no entry point and is marked as a DLL.

### Preparing for self-hosting: multi-file programs
- **Imports:** `import X;`, `import A.B.X;` and `exposing`, as described in §4.1b.
- **Scope-aware renaming:** Each imported module's top-level names get the module name as a prefix, but local
  variables with the same name are left alone (`src/Forg.Syntax/Modules.fs`).
- **Names in output:** `show` shows constructors and records without the module name, as in the source code.
- **Error messages:** for missing modules (with suggestions), wrong module names, import cycles, private names,
  unknown names in `exposing`, and names that exist in an imported module but are used unqualified.
- **Fixed bug:** The type checker's counters were global, so two compilations at the same time could break each
  other. They are now thread-local.

### Preparing for self-hosting: the string library
- **Strings are sequences of Unicode code points.** Lengths and indexes count code points, the same on all targets.
  So `String.length` also counts code points on .NET, where it used to count graphemes.
- **New functions,** all with the data last for `|>`:
  - `String.codePoints`, `String.fromCodePoints` and `String.chars`. Invalid code points become U+FFFD.
  - `String.slice start end` clamps the indexes to the string.
  - `String.contains`, `String.startsWith`, `String.endsWith`, `String.indexOf` (gives `Maybe<Int>`),
    `String.replace` and `String.repeat`.
  - `String.toFloat` accepts `[+-]digits[.digits][e[+-]digits]` and is correctly rounded. On wasm it uses exact
    bignum arithmetic; subnormal results can differ there by one unit in the last place.
  - `Char.isDigit`, `isAlpha`, `isAlphaNum`, `isSpace`, `isUpper` and `isLower` take a code point and use
    ASCII classes, so the answer is the same on all targets.
- **String literals** have the escape `\u{hex}`.
- `tests/programs/strings.forg` compares .NET, wasmtime and Node.

### Preparing for self-hosting: collections
- **Always available:** `Map<k, v>`, `Set<a>` and `Vector<a>` are modules that all programs import, with the type
  exposed: `Map<String, Int>`, `Map.insert`, `Set.member`, `Vector.get`. The names `Map`, `Set` and `Vector` are
  reserved for them.
- **Written in forg** (`Prelude.modules` in `src/Forg.Types/Prelude.fs`), as AVL trees. Maps and sets are ordered by
  `compare`, vectors by position. Both backends compile the same code, and the constructors are hidden from
  programs.
- **Functions:**
  - `Map`: `empty`, `singleton`, `insert`, `get` (gives `Maybe`), `member`, `remove`, `update`, `size`, `isEmpty`,
    `toList`, `fromList`, `keys`, `values`, `foldl`, `foldr`, `map`, `filter` and `union`.
    `toList`/`fromList` use the record `Map.Entry` (`{ key, value }`).
  - `Set`: `empty`, `singleton`, `insert`, `remove`, `member`, `size`, `isEmpty`, `toList`, `fromList`, `union`,
    `intersect`, `diff`, `filter`, `map` and `foldl`.
  - `Vector`: `empty`, `length`, `get`, `set`, `push`, `fromList`, `toList`, `foldl`, `foldr`, `isEmpty` and `map`.
- **`compare :: a -> a -> Int`** is a new built-in function. It gives a total order on all values except
  functions:
  - numbers
  - strings by code point
  - `False` before `True`
  - data by constructor and then field by field, so lists are ordered lexicographically

  The answer is the same on .NET and wasm.
- **Comparison and display by content:** `==`, `compare` and `show` look at the contents of a collection, not at the
  shape of the tree. The collections are shown as `Map.fromList [...]`, `Set.fromList [...]` and
  `Vector.fromList [...]`.
- **Cost:** The modules are compiled into every program, and that costs about 50 ms per compilation.

### Preparing for self-hosting: tail calls and strictness
- **Tail calls on both targets:** Calls in tail position (the body of a function, the branches of `if` and `match`,
  the body of `let`) do not use the stack. On .NET this becomes a `tail.` call straight to the closure's code, and
  on wasm `return_call_ref`. wasmtime runs with `-W tail-call=y`, and Node supports it without flags.
- **Strictness analysis** (`src/Forg.Core/Strictness.fs`): A parameter is strict if the function body always
  evaluates it. In full calls, the arguments to strict parameters are computed before the call, instead of becoming
  thunks.
  - This applies to top-level functions and local functions (`where`, `let`).
  - So accumulators like `sumTo (n - 1) (acc + n)` do not build long chains of thunks.
  - The meaning is the same, because the function would have evaluated the argument anyway.
- **Test:** `tests/programs/loops.forg` runs loops with one million iterations: direct recursion, accumulator,
  mutual recursion, `match` and local helper functions, and loops over lazy lists. It runs on .NET, wasmtime and
  Node. Ten million iterations also work without the stack growing.

### Parser combinators in forg (`lib/Combinators.forg`)
- **A library in FParsec style, written in forg.** It is meant for writing the compiler in forg.
- **Input** is a `List<Int>` of code points. Backtracking is then just keeping the old state.
- **Values are built as the parser goes:** `map` gives `Done (f x)!`, so the result of a parse is a tree of finished
  nodes and not of pending `f x` applications. `manyCodes`, `many1Codes` and `skipWhile` read a run of characters
  in one loop and are what `manySatisfy`, `many1Satisfy` and `spaces` are built on.
- **Semantics as in FParsec:**
  - `orElse` tries the next alternative only when the first parser failed without consuming input.
  - `attempt` turns a failure after consuming into a failure without consuming.
  - Errors from the same position are merged into "expected a, b or c". `label` corresponds to `<?>`, and `quiet`
    removes the expectations from a parser that succeeded.
- **Pipelines instead of custom operators:** `succeed f |> keep p |> skip q`. There are also `map`, `map2`,
  `map3`, `andThen`, `next` (FParsec's `>>.`), `between`, `choice`, `optional`, `many`, `many1`, `skipMany`, `sepBy`,
  `sepBy1`, `sepEndBy`, `chainl1`, `lookahead`, `notFollowedBy`, `position`, `eof`, `satisfy`, `char`, `string`,
  `manyCodes`, `many1Codes`, `skipWhile`, `manySatisfy`, `many1Satisfy`, `spaces`, `spaces1`, `int` and `float`.
- **Recursive grammars** can refer to themselves directly, because the definitions are lazy. No
  `createParserForwardedToRef` is needed.
- `Combinators.parse p text` gives `Result<a, Problem>`, and `Combinators.describe` gives the text
  `line 3, column 7: expected a digit or `)``.
- **Examples and tests:** `tests/programs/calculator.forg` (precedence, parentheses, right-associative `^`) and
  `tests/programs/json.forg`. Both run on .NET, wasmtime and Node.

### Library directories and other changes
- **Library directories:** An import is first read relative to the importing file, then from each library directory
  given with `-I dir` or `FORG_PATH`. The tests use `lib`.
- **Annotated record literal:** `({ ... } :: Pos)` chooses the record type when several types have the same fields.
- **Better error messages:**
  - a hint when a keyword, such as `then` or `test`, is used as a name
  - a hint about `\{` when a `{` in a string is read as an interpolation
- **Fixed bug:** The type checker found dependencies between definitions without taking local names into account.
  - **What happened:** A local parameter `value` in the `Map` module was counted as a reference to a program's
    top-level `value`. Then the `Map` functions became monomorphic in that program.
  - **Now:** The dependency analysis takes parameters, `let`, `where`, patterns and lambdas into account.

### Self-hosting, step 1: the parser in forg (`compiler/`)
- **Files:**
  - `compiler/Ast.forg`: the syntax tree
  - `compiler/Parse.forg`: the whole grammar, written on `lib/Combinators.forg`
  - `compiler/Sexp.forg`: writes the tree as S-expressions
  - `compiler/Forgc.forg`: the main program
- **Running:** `forgc parse <file> [-I dir]` follows the imports the same way as the F# compiler and prints each
  module sorted by file path: `dotnet out/Forgc.dll parse compiler/Forgc.forg -I lib`.
- **Additional files:** `compiler/Util.forg` (lists, sorting, text) and `compiler/Diagnostics.forg` (positions,
  diagnostics and Elm-like output, like `Forg.Diagnostics`).
- **Shared format:** `forg parse <file> [-I dir]` writes the same format from the F# parser (`src/forg/Sexp.fs`).
  Each node has its position (`@line:column-line:column`), so the tests check the positions too.
- **Parse errors:** `Combinators` has gained FParsec's `<??>` (`context`), the end position of the last token (`markEnd`,
  `lastEnd`) and the name of the input (`parseNamed`, `inputName`). So `forgc` gives the same parse errors as the F#
  compiler, with the same text and position.
- **Tests (`SelfHostedParser`):**
  - `forgc` gives byte for byte the same tree as the F# parser for all files in `tests/programs`, `tests/servers`,
    `compiler` and `lib`.
  - On wasmtime and Node the same holds when `forgc` parses itself.
  - The parse errors in `tests/errors` are the same from `forgc` as from the F# compiler.
- **Performance tests (`SelfHostedPerformance`):**
  - The tests run without parallelism, and each measurement is the fastest of three runs.
  - The first test compares `forgc` parsing itself (`compiler/` and `lib/Combinators.forg`, 36 kB) with
    `forg parse` on the same files, both as separate processes.
  - The limit is in `Budget` in the tests. It was 12 times the F# time, was raised to 30 while the compiler was being
    finished, then lowered to 20 on .NET and 25 on wasm, then to 7 and 22, and is now 4.5 on .NET and 7 on wasm.
    In December 2026 (`compiler/` and `lib/Combinators.forg`, about 580 kB) the ratio was 2.9 on .NET, 4.5 on wasmtime and
    2.4 on Node, with other work on the machine. With the memory work on top it was 3.1 on .NET, 3.5 on wasmtime and
    1.4 on Node in one run; the F# time varies from run to run, and `forgc` alone went from 2.35 s to 2.14 s on .NET
    parsing the same sources (the wasm times are in the memory table below). Before the third round of work it was
    4.2 on .NET, 14.7 on wasmtime and 5.1 on Node, and before the second 11.0, 19.6 and 6.1. Scanning in `Combinators` runs
    of characters in one loop and evaluating its accumulators with postfix `!` helped every target, and so did `keep`
    and `skip` running both parsers directly instead of building a `map` parser at every step, and `advance`
    evaluating the new position at once.
  - What made it faster on .NET, found with `dotnet-trace` and by counting the objects each kind of code allocates:
    - Thunks no longer take a lock.
    - `True`/`False`, small integers and constructors without fields are shared values, and integer constants are
      static fields. `+`, `-` and `*` on small integers skip `BigInteger` arithmetic.
    - A record update copies once.
    - Programs run with server GC.
    - `Combinators` no longer keeps old errors alive, and turns keyword text into code points once.
    - A global function of n parameters is a static method with n parameters. A call with enough arguments calls it
      directly instead of applying a closure one argument at a time, which made a closure for every step.
    - A lambda applied where it is written (constructors are lambdas in core) binds its parameters to locals instead
      of making closures.
    - Arithmetic and comparison evaluate their arguments in place, and so do `let` bindings that the strictness pass
      marks with `force` because the body is certain to use them.
    - A field of a local passed as an argument is read at once when the record is already evaluated, instead of
      becoming a thunk.
    - The type initializer is split into small methods and each delegate is made when first used, because one large
      initializer took 400 ms to compile at start.
    - An `Int` is a boxed `long`; it becomes a `BigInteger` only when it does not fit, and a result that fits again
      goes back to `long`, so every value has one representation.
    - Constructors with up to three fields keep them inline (`Data0` to `Data3`, `DataN` with an array above that),
      and thunks with up to three free variables keep them inline (`Thunk1` to `Thunk3`, `ThunkN`). The thunk code gets
      the thunk itself. A thunk holds its code and later its value in one field, and its state in one `int`: `0`
      pending, `-1` done, otherwise the id of the thread that runs it. This cut `forgc` parsing itself from 5.2 GB
      to 3.9 GB allocated and from 1.1 GB to 0.9 GB peak memory.
    - Constructors with four and five fields are inline too (`Data4`, `Data5`), so the `State`, `Done` and
      `Problem` of `Combinators` need no array, and each `Data` class copies itself without `MemberwiseClone`.
    - A value points to a `Shape` (tag, constructor name, field names) that the program creates once in a static
      field, instead of carrying the name and the field names itself; a record no longer allocates an array of field
      names each time it is built. Matching reads the tag through the shape.
    - A match arm that builds the same constructor from the fields it just matched (`Failed c e -> Failed c e`)
      gives back the matched value. About 8 of the 18 million `Done` and `Failed` values were such copies. The same
      holds anywhere inside the arm and for a value matched in a nested pattern, as long as every field is the same
      variable or the same literal `Bool`.
    - The condition of an `if` is compiled to branches: a comparison calls a `Prims` method that gives a `bool`
      (`Less`, `Equal`, ...), and `&&` and `||` jump without making a boxed `Bool`.
    - A builtin applied to two or three arguments is called through `Fn.Call2`/`Call3`; builtins of two and three
      parameters are `Native2` and `Native3`, which do not make a `Native` for each argument.
  - Both .NET backends (`src/Forg.Backend.Cil` and `compiler/CilCodegen.forg`) do all of this, including making
    each delegate once and splitting the type initializer; before `CilCodegen.forg` did that, `forgc` built by itself
    was 15% slower than `forgc` built by the F# compiler. `forgc` builds itself on .NET in about 10 s, down from 37 s
    on the same machine.
  - What made it faster on wasm. Both wasm backends (`compiler/WasmCodegen.forg`, which builds the `forgc.wasm` that
    the test runs, and `src/Forg.Backend.Wasm`) do all of this:
    - A global function of n parameters is a wasm function of n parameters, called directly (with `return_call` in
      tail position) when there are enough arguments. Its value is a chain of closures that ends in that function.
    - A builtin applied to all its arguments calls its implementation at once instead of going through
      `builtinStep`, which made a `Partial`, an array and a closure for every argument.
    - A lambda applied where it is written binds its parameters to locals; arithmetic, comparison and `let`
      bindings marked with `force` are evaluated in place; `if` conditions that compare are i32 tests.
    - Integer constants and constructors without fields are globals made at start, and `mkInt` shares the boxed
      integers from -1024 to 262143. Constructor names and field-name arrays are immutable globals with
      constant initializers; before, every constructed value copied its name out of a data segment into a new array.
    - A field of a local passed lazily is read at once when the record is already evaluated, and a match arm that
      rebuilds the matched constructor gives back the matched value.
    - `String.join` and string interpolation measure the pieces and copy once; they concatenated pair by pair.
    - Before this, wasmtime took 12.1 s and Node 3.8 s for `forgc` parsing itself; after it 3.9 s and 1.8 s.
    - wasmtime uses its copying collector by default; with `-C collector=drc` the same run takes over 50 s.
  - Profiles: `dotnet-trace` samples at safepoints and blames allocation sites, so it was used only for inclusive
    times. Counting objects per kind, timing A/B builds interleaved, and `node --cpu-prof` for the wasm build
    showed more.
  - Memory, measured in December 2026 with `forgc` parsing `compiler/` and `lib/Combinators.forg` as they were before the
    third round of speed work (560 kB), output the same byte for byte. "Speed" is after that round alone, "Both"
    after it and the memory work together:

    | Measurement | Before | Speed | Both |
    |---|---|---|---|
    | Allocated on .NET | 3486 MB | 2382 MB | 1669 MB |
    | Peak working set, workstation GC | 235 MB | 197 MB | 128 MB |
    | Peak working set, server GC with 4 heaps (median of 3) | 622 MB | 489 MB | 378 MB |
    | Smallest `DOTNET_GCHeapHardLimit` that works | 159 MB | 124 MB | 50 MB |
    | Peak RSS on wasmtime (compiled module cached) | 1544 MB | 600 MB | 609 MB |
    | Peak RSS on Node | 667 MB | 429 MB | 368 MB |
    | Time on wasmtime | 12.5 s | 3.8 s | 2.9 s |
    | Time on Node | 4.0 s | 1.7 s | 1.1 s |

    What did it, found with a walk of the heap from the parse result and by counting allocations per constructor:
    - `forgc parse` prints each module on its own (`Console.print` chained with `wait`), so a syntax tree can be
      freed once its text is out. Before, all trees stayed alive until the text of the last one was joined. This
      halved the smallest heap.
    - A span evaluates its two positions, and `Combinators.advance` evaluates the offset, line and column it computes.
      Before, each span held two pending thunks and a `Combinators.Pos` through them, and each position field was a
      forced thunk left as an indirection to a boxed integer. The live heap after parsing went from 51 MB to 30 MB.
    - `Combinators.region f p` gives `f` the input name, the start position and the end mark around `p` in one step,
      and `Combinators.ending f` the name and end mark, with the same errors as `position`, `inputName` and `lastEnd`
      chained with `andThen`. `Parse.located` used to build about ten parser closures and replies per node.
      `region` reads the name and start after `p` has run, so the state and input at the start are not kept alive
      meanwhile.
    - The shapes, `Data4`/`Data5` and the reuse of matched values above.
    - The constructor names on wasm above.
    - The s-expression printer builds each node with one string interpolation instead of a chain of `++`.
  - wasmtime keeps compiled modules in a cache. The first run of a new `.wasm` file also compiles it and peaks much
    higher, so memory is measured on a later run.
  - The second test measures how long the F# compiler takes to compile `forgc`, phase by phase.
  - Run with `dotnet test tests/Forg.Tests --filter SelfHosted --logger "console;verbosity=detailed"` to see the numbers.
- **Numbers at introduction:**

  | Measurement | Time |
  |---|---|
  | `forgc` on .NET | 800 ms (110 ms startup) |
  | `forgc` on wasmtime | 510 ms |
  | `forgc` on Node | 370 ms (80 ms startup) |
  | `forg parse` (F#) as a process | 150 ms |
  | `forg parse` (F#) in process, warm | 19 ms |
  | The F# compiler compiles `forgc`, warm | 92 ms: parse 30, type check 9, partial evaluation and strictness 9, CIL 19, wasm 24 |

  So the parsing itself in forg is about 35 times slower than FParsec when startup is subtracted.
- **Compiling itself:** For now `forgc` can only parse. When the type checker and backend are written in forg,
  the performance test is extended to compare the whole compilation.
- **The module loader (`compiler/Modules.forg`):** It reads the imports, finds cycles and missing modules, checks
  `exposing` and `private` and rewrites the names to qualified names, just like `Forg.Modules`.
  - `forg resolve <file>` and `forgc resolve <file>` print the whole program after this step, or the errors.
  - The tests compare both for all programs, all error tests and the compiler itself.
  - `compiler/Prelude.forg` is generated from `Forg.Prelude` (built-in functions, types, operators and the source
    code of `Map`, `Set` and `Vector`). A test checks that the file is up to date; `FORG_UPDATE_GOLDEN=1` writes it
    again.
- **The type checker (`compiler/Types.forg`, `compiler/Check.forg`, `compiler/Exhaustive.forg`):**
  - It follows `Forg.Check` function by function: HM with levels, constraints (`Num`, `Ord`, `Eq`, `Append`,
    `WorldLike`), signatures, abstract types and sealing, implicit modules, deferred operators, `try`/`?`,
    exhaustive `match` and the same Elm-like error messages.
  - The F# version uses mutable union-find and exceptions. In forg it is a state monad (`Types.Step`): the state
    holds the type variables (link, level and constraints), and errors are passed as values (`Failure`).
  - The tables that lowering needs (fields, records, module members, implicit arguments) use the id of the node
    (`Ast.exprId`), which `compiler/Number.forg` gives every expression before type checking.
  - `forg types <file>` and `forgc types <file>` print the type of each global name, or the errors. The tests
    compare them for all programs and error tests that do not import from .NET.
  - Import from .NET is done with a metadata reader written in forg (see "Import from .NET in forgc").
- **Lowering and strictness (`compiler/Core.forg`, `compiler/Strictness.forg`):** They produce the same Core program
  as `Forg.Core` and `Forg.Strictness`, with the same variable numbers too. `forg core <file> [--strict]` and
  `forgc core <file> [--strict]` print the program (`src/forg/CoreText.fs`, `compiler/CoreText.forg`), and the tests
  compare them for all programs and for the compiler itself.
- **The wasm backend (`compiler/Wasm.forg`, `WasmLib.forg`, `WasmRuntime.forg`, `WasmCodegen.forg`):**
  - `forgc build <file> --target wasm [-o dir]` builds a WASI command, and `--target browser` a page (see "The
    browser target in forgc").
  - The runtime in `WasmRuntime.forg` was machine-translated from `Runtime.fs` and `Bignum.fs`. The two have grown
    apart since then (`forgc` has the page runtime and the loop that returns to the page), so the bytes are no
    longer the same as from `forg build --target wasm`.
  - The `-o` directory must already exist.
- **Bootstrap on wasm:** `forgc`, compiled by itself to wasm and run on wasmtime, compiles itself to
  exactly the same bytes. The `Bootstrap` test checks the fixed point: stage 2 and stage 3 must be equal.
- **The CIL backend (`compiler/Binary.forg`, `Cil.forg`, `Pe.forg`, `CilCodegen.forg`):**
  - `forgc build <file> [-o dir] [--runtime Forg.Runtime.dll]` makes a .NET assembly without Reflection.Emit.
    `Pe.forg` writes the PE file and the ECMA-335 metadata itself: tables, heaps (`#~`, `#Strings`, `#US`, `#GUID`,
    `#Blob`) and method bodies.
  - The code is the same as from `src/Forg.Backend.Cil/Cil.fs`: one static method per lambda and per thunk,
    `Forg.Runtime` for values and primitives, and `tail.` calls in tail position. The bytes are not the same as from F#.
  - The file has one section (`.text`) and no import stub. `dotnet` does not need the stub for an IL-only assembly.
  - The assembly references `System.Runtime`, `System.Runtime.Numerics` and `Forg.Runtime`. `forgc` copies
    `Forg.Runtime.dll` from the path in `--runtime` (default: `Forg.Runtime.dll` in the working directory) and writes
    `<name>.runtimeconfig.json`.
  - The code generator's state is updated through `match`, which forces the old value. Otherwise each new
    thunk holds on to the whole previous state, and building `forgc` took 5 minutes and 6 GB instead of one minute.
- **Import from .NET in `forgc` (`compiler/Metadata.forg`, `DotNet.forg`, `declareImports` in `Check.forg`):**
  - `forgc` reads .NET metadata itself, from the dlls in the shared .NET runtime. So it also works when `forgc`
    runs on wasm.
  - **Where:** `--dotnet <dir>` points to the directory with the dlls (for example
    `/usr/lib/dotnet/shared/Microsoft.NETCore.App/10.0.16`). Without the flag, `forgc` tries `10.0.60` down to
    `10.0.0` under the usual install directories, since `File.list` does not list directories.
  - **Which dlls:** only when the program has `import dotnet`, and then in the order the F# compiler uses:
    `System.Private.CoreLib`, the namespace itself, `System.Runtime`, `System.Console`, `System.Collections`,
    `System.Net.Http` and `System.Text.Json`.
    - If an imported type is missing there, `forgc` reads all the dlls in `Microsoft.NETCore.App` and
      `Microsoft.AspNetCore.App` (same version). This matches the index of the framework in `DotNet.fs`.
    - Forwarded types (`ExportedType`) are followed to the assembly where they are defined.
    - Files that are not .NET assemblies are skipped.
  - **Callbacks (§9.2):**
    - A delegate parameter becomes a forg function when the delegate gives `Task` or `Task<T>`.
    - The type arguments of generic delegates (`Func<HttpContext, Task>`) are substituted into `Invoke`.
    - Delegates that .NET gives back cannot be used.
  - **Interfaces:** Members are taken from the interface and all the interfaces it inherits, with the type
    arguments substituted (`IHeaderDictionary.Keys` from `IDictionary<string, StringValues>`).
  - **Overloads and error messages:**
    - A member with `::` can be narrowed to a subtype of the parameter (`TextWriter.Write :: StringWriter -> …`).
    - Names with `get_` and `set_` can be imported.
    - `char` is ranked last among overloads.
    - A member that exists but cannot be used gets its own explanation.
  - `runtimeconfig.json` includes `Microsoft.AspNetCore.App` when the program uses types from there.
  - The semantics are the same as in `DotNet.fs`:
    - Inherited instance members are included, and an overridden member is only counted once.
    - Overloads are sorted stably by the same ranking, in metadata order.
    - `Maybe` comes from `NullableAttribute`, `NullableContextAttribute` and `MaybeNullAttribute`.
  - The runtime binds the member with a spec string that `Interop.cs` reads. The types are written there with
    simple assembly names (`System.Math, System.Private.CoreLib`), which `Type.GetType` accepts.
  - `simulateValue` now also exists in the evaluator in `forgc`, so the tests in `lib/Http` run at compile time.
  - **At compile time** the evaluator of `forgc` cannot call .NET. A global that needs it is computed when the program
    runs. A test that needs it runs as compiled code (see "Tests that call .NET" below), and on wasm, where `forgc`
    cannot load code, it is not run and `forgc` gives the warning `TEST NOT RUN`.
  - The wasm runtime now resolves absolute paths against the preopened directories. With
    `wasmtime --dir /usr/lib/dotnet`, `forgc.wasm` can therefore read the runtime. The Node runner only opens `.`.
- **Bootstrap on .NET:** `forgc` compiled by the F# compiler builds `forgc` (stage 2), and stage 2 builds stage 3.
  Stage 2 and stage 3 are equal. Each step takes about one minute.
- **Runtime:** Continuations after an effect and the effects themselves now run on their own threads with a 256 MB
  stack (`BigStack` in `Forg.Runtime`), like the main thread. Before, they ran on the thread pool with a normal stack,
  and long lazy chains gave a stack overflow.
- **`Bytes`:** a built-in type for binary data with constant-time lookup. `Bytes.length :: Bytes -> Int`,
  `Bytes.get :: Int -> Bytes -> Int` (error outside the range), `Bytes.toList :: Bytes -> List<Int>` and
  `Bytes.fromList :: List<Int> -> Bytes` (takes each number modulo 256). `show` gives `Bytes.fromList [1, 2]`.
  - On .NET the value is the class `Bytes` in `Forg.Runtime`. On wasm and in the compile-time evaluator it is a
    constructor named `<bytes>`, which cannot be written in forg, around a byte array or a list.
  - A `Bytes` value does not become a constant at compile time. It is computed when the program runs.
  - **Slicing and text:** `Bytes.slice :: Int -> Int -> Bytes -> Bytes` (start and end are clamped like
    `String.slice`), `Bytes.concat :: List<Bytes> -> Bytes`, `Bytes.fromString :: String -> Bytes` (UTF-8),
    `Bytes.toString :: Bytes -> Maybe<String>` (`Nothing` when the bytes are not valid UTF-8: overlong forms,
    surrogates and code points above U+10FFFF are invalid) and `Bytes.toStringLossy :: Bytes -> String`, which
    replaces each maximal invalid subsequence with U+FFFD, as .NET and the WHATWG decoder do. There is no
    `Bytes.empty`, because a builtin is a function; `Bytes.fromList []` is the empty value. base64 and hex are not
    builtins (see `lib/Crypto`).
- **`File.readBytes`:** `String -> (Result<Bytes, String> -> World -> World) -> World -> World`, on `dotnet` and
  `wasi`. `forgc` uses it to copy the runtime and to read .NET metadata.
- **The F# backend for wasm** does not have `Bytes` or `File.readBytes`. So it no longer builds `forgc`;
  the tests build `forgc.wasm` with `forgc`. Since `lib/Http` has binary bodies it does not build `lib/Http` for Node
  either. Since `lib/Http` declares its `byte[]` members as `Bytes` (§9.2), the F# compiler no longer builds it on
  .NET either, so the server tests only build with `forgc` (`ForgcServers`, on .NET and Node).
- **Compile-time evaluation (`compiler/Eval.forg`, `compiler/PartialEval.forg`):**
  - A lazy interpreter for Core, built as an abstract machine (CEK) where the continuation is a list of frames. So
    recursion in the program does not use the stack of `forgc`.
  - Thunks live in a heap with the states `Pending`, `Delayed`, `Ready` and `Busy`. A `Busy` thunk that is
    forced again gives "This value depends on itself". If evaluation is interrupted, the thunk goes back to
    `Pending`, as in the runtime.
  - Each function call pushes a frame on the continuation, also in tail position. The limit is 100 000 calls, and
    the budgets are the same as in F#: 2 000 000 steps for a global, 50 000 000 for a test.
  - All pure built-in functions, `show`, `==` and `compare` follow the runtime. `simulate` runs the effects against a
    simulated World with the same events.
  - Global values are computed and become constants when possible. The tests run, and this gives the same errors and
    warnings as in F#.
  - Closed subexpressions inside functions are folded too (`foldClosed`), as in F#, with one difference:
    `forgc` does not try expressions that contain a lambda.
    - **Why:** In the compiler, most closed subexpressions build parsers and other functions, which cannot become
      constants. Trying them all made `forgc check` of itself three times slower (19 s to 61 s).
    - **Now:** With the filter it costs about 3 s. An attempt leaves no trace in the evaluator's heap, since a
      successful one becomes a constant.
  - `forgc check <file> [--target …]` corresponds to `forg check`. `ForgcErrors` checks it against the golden files in
    `tests/errors`.
- **The F# compiler is a bootstrapper:** It only needs to compile `compiler/Forgc.forg`. New language features,
  optimizations and backends are written only in `forgc`.
  - The tests that compare with the F# output (`SelfHostedParser`) were a tool while the compiler was translated.
    They are removed when they get in the way.
  - `ForgcPrograms` builds all the programs with `forgc`, runs them on .NET, wasmtime and Node and checks
    the output against the golden files. These tests and the fixed points are the ones that must keep passing.
  - wasmtime runs with its default stack. `forgc` used to need `max-wasm-stack=268435456`, because counters and
    state in a few places were updated lazily and built chains as long as the program: the variable counter in
    `Core.fresh`, the state of the wasm code generator, and the folds in `WasmCodegen.resolve` and `finish`. They
    now force the old value with `match` at each step, and `forgc.wasm` builds itself with the default stack.
- **Fixed bug:** The position in `Combinators` was built as a chain of lazy expressions, one per character. A long string
  literal exhausted the stack on wasmtime. `satisfy` now computes the position at once.
- **Fixed bug:** `Console.print` on wasm lost everything after the first 64 kB when stdout was a pipe under Node.
  - **Why:** Node gives `EAGAIN` when the pipe is full, and then the rest of the text was dropped.
  - **Now:** The runtime writes again until everything is written. It retries on `EAGAIN` and only uses the number of
    bytes written when the call succeeds.

### Libraries with target files, callbacks, Json and Http (rest of milestone 4)
- **Library directories with target files (§9.6):** `import Http` reads `Http.forg`, or `Http/module.forg` and the
  target file for the target. Both compilers do this (`src/Forg.Syntax/Modules.fs` and `compiler/Modules.forg`), and
  the tests compare `forg resolve` and `forgc resolve` as before.
  - `--host wasmtime|node` exists on `forg check`, `build`, `run` and `resolve` and on `forgc resolve`, together with
    `--target`. `forg run --target wasm` uses the host it runs on.
  - The targets a library supports are computed from its files and the libraries it imports, for `dotnet`, `wasi` on
    wasmtime, `wasi` on Node and `browser`. The tests `tests/errors/library-not-on-target`, `library-missing-member`
    and `library-wrong-type` show the error messages, and `tests/programs/targetfiles` chooses a target file on .NET,
    wasmtime and Node.
  - `forg parse` and `forgc parse` follow directories and print `module.forg` and all the target files.
- **Callbacks (§9.2) on .NET:** A delegate type that returns `Task` or `Task<B>` becomes a forg function with
  `World` at the end, and the runtime makes the delegate (`src/Forg.Runtime/Callbacks.cs`). Tested by
  `tests/programs/callbacks.forg` (`Task.Run`) and `CallbackRule` in the tests.
  - Delegates only go from forg to .NET. A member that gives a delegate back to forg (`IApplicationBuilder.Build`)
    cannot be imported, and the error message says why.
  - An argument to a callback that can be `null` (`Nullable<T>`, or a reference type marked as nullable) becomes
    `Maybe`. If another argument gets `null`, the `Task` fails with a message that names the argument.
- **More from `import dotnet`:**
  - `get_X` and `set_X` can be imported by name, so properties can be set (`HttpResponse.set_StatusCode`) and
    indexers read (`IHeaderDictionary.get_Item`).
  - An interface also has the members of the interfaces it inherits (`IHeaderDictionary.Keys`).
  - An annotation can use a subclass where .NET expects a base type or an interface, such as
    `RunExtensions.Run :: WebApplication -> …` where the method takes `IApplicationBuilder`. This also applies to the
    receiver of an instance method (`TextWriter.Write :: StringWriter -> String -> World`).
  - When both a `char` and a `string` overload fit, `string` is chosen.
  - Types are found in all assemblies in the shared frameworks, including ASP.NET Core. The compiler references
    `Microsoft.AspNetCore.App`, and a program gets it in `runtimeconfig.json` only when it imports something from
    there.
- **`simulateValue`** is a new built-in function in the core (§8.2).
- **`lib/Json`** is pure forg and gives the same result on .NET, wasmtime and Node (`tests/programs/jsonlib.forg`).
- **`lib/Http`** (`module.forg` and `dotnet.forg`) runs on ASP.NET Core (Kestrel), and **`lib/HttpJson.forg`**
  connects Http and Json. `Servers` in the tests starts `tests/servers/http.forg` and sends real requests: routing,
  404, headers, query, UTF-8 in the body, JSON, a handler that never responds and one that crashes.
- **The built-in `Http.*` and the type `Request` are removed.** Their test (`tests/servers/counter.forg`) is replaced
  by `tests/servers/http.forg`. (`tests/errors-wasm/http-not-on-wasi` showed the error for the library until `Http`
  got a file for hostless wasi.)
- **Fixed bug:** A barrier (`!`) or `&` hid errors in the effects before it, so the program ended with code 0 even
  if an effect had failed. The error now carries on, and the effects after the barrier still run (§5.6).
- **Fixed bug:** Effects on the same object waited for each other in the order they were put on World. An effect
  after a `!` could then wait for an effect that the `!` itself was waiting for, and the program hung. The rule in
  §9.3 is made precise. The waiting holds no thread, so many effects on one `Ref` do not tie up the thread pool
  (`tests/programs/contention.forg`).
- **Abstract types in `<Module>Sig`** (`T :: type`) must be defined as a type in `module.forg` or the target file,
  otherwise `MISSING MEMBERS` lists them. The type is not sealed: users of the library see what `T` is.

### Deviations from the design for Http and Json
- **Routing:** List expressions do not have `...rest`, so routing is written `match List.cons req.method req.path
  [ … ]` and not `match [req.method, ...req.path] [ … ]`.
- **`Http.pure` is named `Http.pureHandler`**, because `pure` is a keyword.
- **The signature** that the target files are checked against is found by name (`<Module>Sig`). A file cannot be
  annotated with `:: HttpSig`, as the sketch shows.
- **`readText` is in `module.forg`.** `Request` has an extra field, `readBody`, that the target file fills with the
  effect that reads the body. Then `simulate`, `get` and `post` can make requests without a host. The field is one
  reason user code should not make `Request` literals.
- **`Config`** also has `address` (default `0.0.0.0`). `HttpError` is `ReadError String | InvalidBody String`.
- **500:** A handler that never responds gives 500 with the text "The handler did not respond.". A handler that
  crashes before it responds gives 500 from ASP.NET with an empty body, and the server prints `forg: <message>`. If
  the server cannot start, the program exits with code 1.
- **Paths and query:** `req.path` is URL-decoded, including `%2F`. Kestrel decodes `%25` before the rest, so
  `%252F` also becomes `/`; the library does not see the raw path, because `IHttpRequestFeature.RawTarget` requires
  a generic method. In the query, `+` is a space. `Http.simulate` decodes the same way, and the tests check both.
- **Tests:** The Http tests are in `tests/servers/http.forg` and not in `lib/Http/tests.forg`. The C# tests start the
  same server on .NET and on Node and send the same requests.
- **Implicits:** Implicit parameters are chosen before the type is known. So `HttpJson.read req (r -> …)` is
  ambiguous until the continuation is annotated, as `(r::Result<List<Int>, Http.HttpError> -> …)`.
- **Json** also has `pair`, `describe`, `toValue`, `fromValue` and the helpers `string`, `float`, `int`, `bool`,
  `list`, `andThen` and `map` for `FromJson` instances. `JsonError` is `SyntaxError String | Expected String Value |
  MissingField String`. Integers are written without decimals, and `NaN` and infinity become `null`. A surrogate
  without a partner in a `\u` escape becomes U+FFFD.
- **Streams are effects, not lazy lists:** The roadmap had `Body = … | Stream (List<Bytes>)` (§7.1). A lazy list
  can only be filled by pure code, or by a built-in that blocks inside pure code like `Console.lines`, and the chunks
  of a stream or the messages of a WebSocket come from effects (timers, `Ref`s, the socket). Filling a list from
  effects would need a new built-in in every runtime. So the body is `Stream ((Bytes -> World -> World) -> World ->
  World)`: an effect that gets a `write` effect, and the response ends when that effect is done. WebSockets take the
  same approach: `Body | Upgrade (Socket -> World -> World)`, where `Socket` has `receive`, `send` and `close` effects.
- **`Forg.Runtime` has `WebSocketReceiver` and `WebSocketSender`** for ASP.NET Core, because `WebSocket.ReceiveAsync`
  writes into a buffer that the caller owns, and forg copies a `byte[]` argument (§9.7), so the buffer would never
  come back. Programs import them with `import dotnet "Forg.Runtime"`. The F# compiler finds them because it has the
  runtime loaded. `forgc` reads the metadata of `Forg.Runtime.dll` when a program imports that namespace: the file
  from `--runtime`, or the one next to `forgc` itself (`AppContext.BaseDirectory`), so `forgc check` needs no
  `--runtime`. On wasm `forgc` has no folder of its own, so it needs `--runtime` there.
- **`lib/Crypto`** has SHA-256, HMAC-SHA256, random bytes, RS256 and ES256 checks and PBKDF2 on .NET and Node, as
  effects that give `Result` (see `lib/Crypto/README.md`). `Forg.Runtime` has `Signatures.VerifyRs256` and
  `VerifyEs256`, because forg cannot fill `RSAParameters` or `ECParameters`. `Http.Auth` reads Basic credentials
  with `Crypto.fromBase64`.
- **`Http.Client`** (`lib/Http/Client/`) sends requests on .NET and Node and has `Client.fromHandler` for tests
  (see the Http README). On .NET it goes through `HttpExchange` and `ClientResponse` in `Forg.Runtime`, so that forg
  does not have to map `HttpRequestMessage`, `HttpHeaders` and `HttpContent`. The forg type is `HttpClient`, so the
  helper hands out a `ClientHandle` instead of a .NET `HttpClient`.
- **`lib/Jwt.forg`** checks JWS tokens (RFC 7515/7519): `Jwt.parseJwks`, `Jwt.decode`, `Jwt.verify checks keys
  token` and `Jwt.checkClaims`. The allowed algorithms are always given (`Jwt.checks` allows RS256 and ES256), and
  `alg: none` is never accepted. HS256 needs `secret` and compares with `Crypto.constantTimeEquals`. The key is
  picked by `kid` and key type. `exp` is required; `exp`, `nbf`, `iss` and `aud` are checked against `now` (Unix
  milliseconds) with a skew of 60 s. `Jwt.verifyWith` takes the signature check as an argument, for compile-time tests.
- **`Http.Oidc`** (`lib/Http/Oidc.forg`) is pure forg on top of `Http.Client`, `Http.Cookies`, `Jwt` and `Crypto`
  (see the Http README). It is tested at compile time with `Oidc.startWith` and a fake provider, and end to end by
  `ForgcOidc`, where the C# test runs a provider on port 18769 that signs RS256 ID tokens and checks PKCE, and the
  forg app (`tests/servers/oidc.forg`, port 18768) runs on .NET and Node.
- **Fixed bug: request fields outlived their request on ASP.NET Core.** `toRequest` in `lib/Http/dotnet.forg` built
  `query`, `headers` and `path` as lazy lists of .NET calls on the `HttpRequest`. A value made from them and kept
  past the end of the request (in a `Ref`, say) failed when it was first needed in a later request, because the
  `HttpContext` was gone by then. A `!` on the list did not help: it evaluates only the first cell. `toRequest` now
  copies every name and value while the request runs (`settledTexts`, `settledEntries`), and `Http.Oidc` no longer
  needs its own `!`. Node keeps its request objects, so it never showed there. `ForgcServers` keeps a query and a
  header from one request and reads them in the next.
- **Fixed bug: a crashing handler on .NET printed nothing.** `serveWith` removed every ASP.NET log provider, so the
  exception Kestrel logs before it answers 500 went nowhere. `Forg.Runtime.CrashLog` now replaces them with one
  provider that prints `forg: <message>` for each logged error with an exception, once per distinct message (a
  failure reaches Kestrel once for every effect branch it ended). Node already printed the same line.
- **Layer-3 hooks are functions, not a submodule:** the plan had `Http.Dotnet.serveWith hooks`, but a nested
  module needs a signature, and neither a signature nor a record type in a target file can name a .NET type such
  as `WebApplicationBuilder`. So `dotnet.forg` has `Http.serveOnDotnet onBuilder onApp` and `wasi.node.forg` has
  `Http.serveOnNode onServer`, outside `HttpSig`. There is no subtyping between .NET types, so the app hook gets the
  `IApplicationBuilder` that `UseWebSockets` gives back. A program's own `import dotnet` shares member names with
  the library's: declaring `UseResponseCompression` with another type than `dotnet.forg` does is a type error.
- **Field names of records should not repeat across modules:** inference picks a record type by its fields, so a
  library record with a field like `body` or `send` makes `resp.body` ambiguous in every module that imports it
  (`AMBIGUOUS RECORD`). `Http.Client`'s `ClientRequest` therefore has `verb`, `url`, `sentHeaders` and `payload`,
  `HttpClient` has `exchange`, and `Jwt` uses `jwkId`, `publicKey`, `expectIssuer` and the like.
- **JS import names are global to the program:** an alias (`NodeCrypto`) and an opaque type (`Hash`) declared in
  one module are the same name in every other module, and one module's member types replace another's. So each
  library's target file uses its own prefix (`CryptoNode`, `CryptoHash`).
- **Ranges in `Http.Static`:** Only one range is served. A request with several ranges (`bytes=0-1,5-6`) gets the
  whole file as 200, which RFC 9110 allows, so there is no `multipart/byteranges`. A range that cannot be parsed, or
  another unit, also gives 200. The part is `Body | FilePart path start length`, a new constructor next to
  `FromFile`. Neither `FilePart` nor a 206 is compressed; ASP.NET Core's `ResponseCompression` also leaves responses
  with `Content-Range` alone.
- **`Forg.Runtime` has `ResponseCompressionSetup.Add services enableForHttps`** for `Config.compressionOverTls` on
  ASP.NET Core. `EnableForHttps` can only be set in an options callback, and a forg `Action<T>` callback runs as its
  own call that the host does not wait for (§9.2), so the helper calls `AddResponseCompression` with the callback
  itself. `Forg.Runtime` has a `FrameworkReference` to `Microsoft.AspNetCore.App` for it. Compression over TLS is
  opt-in because of BREACH; `encodingFor` allows it only when both `compression` and `compressionOverTls` are on,
  so Node follows the same rule.
- **HTTP dates:** `Http.httpDate` writes IMF-fixdate from Unix milliseconds, and `Http.parseHttpDate` only reads
  IMF-fixdate. The two obsolete forms (RFC 850 and asctime) give `Nothing`, so such an `If-Modified-Since` is ignored
  and an `If-Range` with one never matches. Dates are compared to the second.
- **`FileStat.modified`** is Unix milliseconds on both hosts. On .NET it was `DateTime.Ticks` before, so the ETags
  of `Http.Static` changed once.
- **One `SendFileAsync` overload:** An import has one member per name, so `dotnet.forg` imports only the overload
  with `offset` and `count`. `FromFile` therefore reads the length of the file with `FileInfo` before it sends it.
- **Node:** See "JS import, JSPI and Http on Node" below.

### JS import, JSPI and Http on Node (milestone 5)
- **`import js "module" as Alias where [ … ]`** (§9.2) works on wasm when the host is Node (`--target wasm --host
  node`). Both parsers read the form, and the tests compare the trees. `forgc` has it too (see "JS import in forgc").
  On .NET it gives `NOT ON THIS TARGET`, and on wasm without `--host node` it gives `NOT AVAILABLE ON WASM`.
- **Glue in `.mjs`:** With `--host node` the compiler makes an `.mjs` that loads the JS modules, converts values at
  the boundary and starts the program. The wasm module exports small helpers (strings via linear memory, numbers,
  lists, `Maybe`, `Result`, `apply` and running a branch). Without `--host node`, the `.wasm` and `.mjs` are as before
  and run on both hosts.
- **JSPI:** `_start` and each callback are called with `WebAssembly.promising`, and effects from JS are
  `WebAssembly.Suspending`. If JS gives a `Promise`, only that branch waits. Node goes on with other events, and other
  branches (callbacks, such as requests) run in the meantime. `Time.sleep` also waits without blocking on Node.
- **Callbacks (§9.2) from JS:** A parameter of type `A -> World -> World` becomes a JS function that starts a new
  World branch and gives a `Promise<void>`. `A -> (B -> World -> World) -> World -> World` gives a `Promise<B>`, which
  is rejected if the continuation is never called. If the branch fails, the promise is rejected, and the message is
  printed as `forg: …` on stderr.
- **Thunks on several stacks:** When one branch waits, another can force a thunk the first one is in the middle of.
  The second then waits until the value is ready, instead of reporting a loop. A loop on the same stack still gives
  "This value depends on itself".
- **Crashes:** On Node, a crash in forg code throws a JS error instead of ending the process. If it happens in `main`,
  `forg: …` is printed and the code is 1, as before. If it happens in a callback, only that branch fails.
- **Only what is used is compiled:** The wasm backend now only includes global values that `main` reaches.
  `Http.simulate` (which uses `simulateValue`) therefore does not stop a server from building for wasm.
- **`lib/Http/wasi.node.forg`** implements `HttpSig` with `node:http`, `node:events` and `node:stream/consumers`.
  `tests/servers/http.forg` no longer uses `Int32.Parse` to crash, but a value that depends on itself, so the same file
  builds for both targets. `Servers` in the tests runs it on .NET and on Node, including `HttpJson`.
- **Test program:** `tests/node/jsimport.forg` shows promises, callbacks, `Eff<B>` callbacks, `pure` with `Result` and
  constants on Node, and is compared with a golden file.

### Deviations in JS import and Http on Node
- **Types are required** on every JS member, since there is no metadata. TypeScript declarations are not read.
- **`Int` is `number`** at the boundary for JS import, not `bigint` as for `export` in §9.7.
- **Overlap** happens between branches, within a branch and while a branch waits for JS; see "Overlap within a branch
  and on wasmtime". Files still block, because they go through WASI preview 1.
- **The browser:** The glue uses `node:wasi` and only exists for Node. The form of the import is the same for the
  browser.
- **Port in use:** .NET prints `forg: WebApplication.RunAsync failed: …`, Node prints `Http.serve: Error: listen
  EADDRINUSE …`. Both exit with code 1.
- **500 on a crash** has the text "Internal Server Error" on Node and an empty body on .NET.
- **A callback that fails** where JS does not look at the promise (such as `setTimeout`) is only noted as `forg: …` on
  stderr.

### Overlap within a branch and on wasmtime (milestone 5)
- **The World on wasm** is now a graph, as on .NET (`World.cs`): a barrier node and the nodes put on the World since
  it. `!` joins them into a new barrier, `before` puts that barrier in front of the next effect, and `&` merges two
  worlds (each pending node once, and a join of the two barriers if they differ).
- **Event loop:** `_start` builds the graph of `main world` and then runs a loop on one thread. It runs the nodes whose
  dependencies are done, in the order they became ready. `Time.sleep` and `Console.readLine` start and stay pending,
  so independent effects overlap: two `Time.sleep 200` on the same world take 200 ms, also on wasmtime.
- **One place that blocks:** `poll_oneoff`, with a clock subscription for the nearest sleep and an `fd_read`
  subscription on stdin while a line is wanted. On wasmtime that is WASI preview 1 itself. On Node the `.mjs` gives an
  async `poll_oneoff` as `WebAssembly.Suspending`, calls `_start` through `WebAssembly.promising` and reads stdin as a
  stream, so timers and input keep going while the program waits. The same `.wasm` runs on both hosts.
- **File reads:** `File.readText` and `File.readBytes` open the file and then read one piece of 64 KiB each time the
  loop has no node that is ready, so sleeps, input and other reads go on while a large file is read: a small file
  read after a large one is done first. `fd_read` on a file may answer errno 6 (nothing yet), and then the loop
  waits in `poll_oneoff` with an `fd_read` subscription for that descriptor too. At most 16 files are being read at
  a time; the next reads wait in a queue. A read whose call is cancelled closes its file before the next piece.
  While `Console.lines` waits for a line, reads wait too. Writes, `File.list` and `File.createFolder` still run to
  the end in their node. With `--host node` the pieces are read between the nodes of one tick, so other forg effects
  go on, but events from JS wait until the reads are done. Only programs built by `forgc` read this way; the F#
  backend still reads a whole file in one node.
- **Continuations:** The continuation of an effect with a result (`Console.readLine`, `File.readText`, `Ref.read` …)
  runs when the result is there, as a node of its own. Forcing the result therefore never waits. Effects in the
  continuation that do not use the result start a little later than on .NET, where the continuation gets a promise
  at once. Barriers and data dependencies are the same.
- **Mutable objects (§9.3):** Each node runs to the end without being interrupted, so two effects on one `Ref` never
  overlap, and effects that are ready at the same time run in the order they became ready. No node waits for an
  effect on the same object that is not ready yet.
- **`Console.lines`:** Forcing the next line from pure code cannot be suspended, so no other effect starts until the
  line is there. Sleeps that end meanwhile are still noted.
- **With `--host node` and JS imports:** JS effects are nodes too. Nodes that run forg code (actions,
  continuations, JS calls) run on a stack of their own (`forg_run_node` through `WebAssembly.promising`), so a branch
  that waits for a `Promise` does not stop the loop. A callback from JS builds its graph and runs the loop itself, or
  waits (suspended) until the stack that already runs the loop has finished its part. If a node fails, the error goes
  to the nodes after it: a callback's promise is rejected (Http answers 500), and in `main` the program prints
  `forg: …` and exits with code 1, as before.
- **forgc:** `compiler/WasmRuntime.forg` and `WasmCodegen.forg` have the same World, loop and `.mjs`, so programs
  that forgc builds overlap too.
- **In components:** the `poll_oneoff` shim subscribes one `wasi:io` pollable per subscription
  (`subscribe-duration` for the clock, `input-stream.subscribe` for stdin) and waits with `wasi:io/poll.poll`;
  `clock_time_get` is `wasi:clocks/wall-clock.now` for the realtime clock and `wasi:clocks/monotonic-clock.now` for
  the monotonic one (on WASI 0.3 the realtime clock is `wasi:clocks/system-clock.now`). Effects from WIT imports are nodes like JS imports, and the
  exports run their effect through the same loop.
- **WASI 0.3:** `forgc build --target wasm --component --p3` (`compiler/WasiP3.forg`) gives a component on WASI 0.3
  (`@0.3.0`). It runs with `wasmtime run -S p3 -W component-model-async=y,component-model-async-stackful=y,component-model-more-async-builtins=y`
  and the usual GC flags. The runtime still calls the preview 1 functions. A second core module gives them over WASI
  0.3:
  - `run` is lifted as an async function without a callback (stackful), so the loop may block inside it, and it ends
    with `task.return`.
  - Output goes to a `stream<u8>` per file descriptor, given to `wasi:cli/stdout.write-via-stream` the first time, and
    written with `stream.write`. The writable ends are dropped when the program ends.
  - Input is read with an async `stream.read` into a buffer of 64 KiB. `poll_oneoff` starts an async
    `monotonic-clock.wait-for` for the nearest sleep, puts it and the pending read in one waitable set and waits with
    `waitable-set.wait`. A sleep that is still running when input comes is cancelled with `subtask.cancel`.
  - Files go through `wasi:filesystem@0.3.0`: the preopened folders of `get-directories` are the descriptors 3 and up,
    `path_open` is `open-at`, `fd_read` and `fd_write` use `read-via-stream` and `write-via-stream`, `fd_readdir` reads
    the whole `read-directory` stream on its first call, and `path_create_directory` is `create-directory-at`. `fd_close`
    drops the writable end and waits for the future of the write, so the file is complete when the next call reads it.
    At most 64 files are open at a time.
  - A file is read like stdin, with an async `stream.read` into a buffer of 64 KiB that belongs to the descriptor's
    place in the table. When the read is not done at once, the stream joins the waitable set and `fd_read` answers
    errno 6; `poll_oneoff` takes `fd_read` subscriptions for files, and an event says which stream it is for.
    `fd_close` cancels a read that is still running with `stream.cancel-read`. wasmtime 52 has so far answered every
    file read at once, so this path is there for hosts and files that are slower, and no test reaches it; that reads
    overlap on wasmtime comes from the loop reading a piece at a time.
  - **WIT:** `import wit` and `export module` work with `--p3` too. The adapter always has three more imports, `mark`,
    `release` and `wit-dispatch`, so its function indices stay the same: `fd_write` sees the descriptors of WIT calls as
    on WASI 0.2, and `wit-dispatch` comes from a small third core module that imports the lowered WIT functions and
    `env.memory`. The lowered imports are synchronous, which an async stackful task may call. Exports are lifted as
    synchronous functions as on WASI 0.2, and a module without `main` has no `wasi:cli/run`. `--with` composes with
    both sets of WASI imports, 0.2 and 0.3, so a component on WASI 0.3 can use a provider built for either; a
    component on WASI 0.2 needs providers on WASI 0.2.
- **What remains for WASI 0.3:** A file write still blocks the loop until it is done, and an error from the future
  of a file read is not looked at (a component on WASI 0.2 has no files at all). Next is `wasi:http` for `lib/Http`.
- **Tests:** `WasmOverlap` checks that two parallel 200 ms sleeps overlap on wasmtime and on Node. All golden
  programs give the same output on .NET, wasmtime and Node, also when forgc builds them. `Wit` runs
  `tests/wit/Geometry` exported, `App` composed with a provider on WASI 0.3 and on WASI 0.2, and `Arguments` importing
  from the host, all as components on WASI 0.3. Four more tests read files on WASI 0.3: a sleep of 1 ms ends while
  8 MB are read, a small file is done before a large one opened first, 40 files are read at once, and a call that
  times out stops reading.

### Requests from the host on WASI 0.3 (milestone 5)
A component built with `--target wasm --component --p3` whose program uses `Serve.requests` exports
`wasi:http/handler@0.3.0` and runs under `wasmtime serve -S p3,cli` (`cli` because the adapter also imports the
file system). `wasmtime serve` owns the listener, TLS and HTTP/2.

- **Not through `import wit`:** the interface needs streams, futures, tuples, async functions and resources in an
  export, none of which the WIT support has. So it is written by hand in `compiler/WasiP3.forg`, as files are: the
  instance type of `wasi:http/types` (`httpTypesInstance`, with the whole `error-code` variant, which the result of
  `handle` needs), the lowered functions and the stream and future builtins for its types (`httpImports`), and the
  export.
- **Three core modules take part.** A module of its own (`httpModule`) reads a request and sends the answer; it is
  instantiated before the adapter. The adapter gets one more import, `http-dispatch`, and passes the operations of
  the program on to it. A small module instantiated last (`handlerModule`) has `handle`: begin the request, run
  `_start` the first time, call the program's `forg_serve`, end the request. A component that does not serve gets a
  function that does nothing for `http-dispatch` (`no-http` in the dispatch module), and imports nothing from
  `wasi:http`.
- **From the program to the adapter** the three builtins use the channel WIT calls use: `fd_write` with a reserved
  descriptor (`WasmLib.serveCall`), an operation, an argument and an address for the answer. So the runtime's list
  of imports is unchanged, and on a host without the adapter the call is an ordinary failed write, which is how
  `Serve.requests` knows that it cannot serve.
- **One request:** `begin` reads the method, the path, the headers (`fields.copy-all`) and the whole body
  (`request.consume-body`, read to its end) into memory. `forg_serve` builds the handler's arguments from that and
  runs the handler as a call of its own, named `request`, with the loop exports use. `Serve.start` makes the
  `fields` and the `response` with a body stream, sets the status and gives the response to the host with
  `task.return`; the task goes on after that. `Serve.write` writes a piece to the body stream, and `Serve.finish`
  closes it and writes the trailers. If the handler finishes without starting an answer, `end` returns the error
  `internal-error`, which wasmtime turns into a 500.
- **Streamed answers:** wasmtime passes a piece on when it is written, so `Http.stream` and `Http.sse` send each
  chunk as the handler makes it (the first event of the test comes about 400 ms before the second). A write waits
  until the host has taken the piece (a synchronous `stream.write`), so while a slow client takes one, the timers
  of that request do not fire; making writes nodes of the loop is not done. A piece is in memory only during its
  write (`mark` and `release` around it). An answer that was started and never finished, because the handler
  ended or its call was cancelled, is finished by `end`: the client gets what was written and the response ends.
  Writes to a client that has gone do nothing; the call is not cancelled as it is on Node.
- **State is per instance.** `main` runs once per instance, at its first request, and a `Ref` lives as long as the
  instance. wasmtime 52 keeps an instance for up to 128 requests (`--max-instance-reuse-count`), so state is not
  shared by all requests of a server, and a program must not count on it.
- **One request at a time per instance.** The runtime has one ready queue, one waitable set and one scratch area,
  so two tasks in one instance would run each other's nodes. `begin` and `end` turn `backpressure` on and off around
  a request, and wasmtime sends a request that comes meanwhile to another instance. Checked with two slow requests
  at once: both are answered after the time of one.
- **Memory:** the data of a request is released when it ends (`mark` and `release` of the allocator), unless the
  adapter made something that has to stay during it (the file table, a file buffer, the buffer of stdin); it says
  so with the operation `keep`, and that request releases nothing.
- **`lib/Http/wasi.forg`** puts `Http` on these builtins: `serveWith` registers with `Serve.requests`, and each
  request gets what it gets on Node (the call's label, `timeout`, `maxBodyBytes`, only the first answer counts, 503
  when it is cancelled, 500 when the handler does not answer). `randomToken` is `Serve.token`, 16 bytes from
  `wasi:random` as hex. Since the file is `wasi.forg`, a hostless wasm build of a program with `Http` is no longer
  `NOT ON THIS TARGET`; outside a served component `Serve.requests` says on stderr that the host cannot serve.
  What differs from the other hosts is in `lib/Http/README.md`, "On wasmtime": the `Config` fields the host owns,
  state per instance, no WebSockets.
- **File information:** `Http.fileStat` is `Serve.stat`, so `Http.Static` serves a folder with its validators and
  ranges. The runtime asks through preview 1 (`path_filestat_get`, following links), one more import that every
  wasm host has to answer: wasmtime and Node's WASI do, the page's `wasi` object answers "no such file", the
  WASI 0.2 adapter, which has no files, answers "not supported", and the WASI 0.3 adapter calls
  `descriptor.stat-at` and fills in the three fields the runtime reads (the type, the size and the time of change).
- **Headers the host refuses:** `fields.from-list` refuses the whole list when one header is forbidden
  (`Connection`, for one). `Serve.start` then adds the headers one at a time with `fields.append` and leaves out
  only the refused ones.
- **Requests to other servers:** `lib/Http/Client/wasi.forg` puts `Http.Client` on `Serve.send`, which goes through
  `wasi:http/client`. The request module makes the `fields` and a `request` with a body stream, sets the method (as
  `other`, which the host reads as the usual methods), the scheme, the authority and the path, and calls `send`
  lowered async, because the host reads the body while the call runs: it starts the call, writes the body and the
  trailers, and waits for the call on a waitable set of its own. Then it reads the status, the headers and the
  whole body. The request and its answer are in memory only during the call (`mark` and `release`). The module and
  the imports from `wasi:http` are there when a program uses `Serve.requests` or `Serve.send`, so a program that
  only sends runs under `wasmtime run -S p3,http`. Limits: the loop stands still until the answer is there, so
  nothing else of that request runs and its timeout cannot fire meanwhile; redirects are not followed
  (`followRedirects` does nothing); a url has to be absolute; `maxBytes` is checked after the body is read; and
  every failure is a `ConnectError` with the name of the host's `error-code` case
  (`WasmLib.httpErrorNames`, which the instance type is made from as well).
- **Not yet:** the request's body is read whole before the handler runs. `Crypto` has no hostless wasi file.
  Several requests at once in one instance.
- **Tests:** `ServedByWasmtime` builds `tests/servers/wasi.forg` and sends it the plain requests of the other server
  test under `wasmtime serve`: routes, the query and its decoding, a header, bodies as text, bytes and JSON, the
  body limit, a session with its cookie, a stream, events that arrive apart, a file and a part of one, 426, 404,
  the handler that does not answer, and the timeout. From `Http.Static` it asks for a file (type, length,
  `Last-Modified`, `Accept-Ranges`), the same with a matching `If-None-Match`, bytes, `HEAD`, a path out of the
  folder, a range and a range past the end; and a response with a forbidden header keeps its other headers.
  Three routes use `Http.Client`: a `POST` with a body to the server's own port (another instance answers), a
  `GET` with a header, and a port nobody listens on. `tests/errors/serve-on-dotnet` has the error on a target without the builtins.
  `tests/errors-wasm/http-not-on-wasi` is gone, since `Http` now has a file for wasi.

### `before` and evaluating with `!`
- **Infix `!` is now `before`:** `Console.print "a" before Console.print "b"`. `before` is a keyword, with the
  lowest precedence and right-associative, as `!` was. Earlier entries in this section use the old spelling.
- **Postfix `!` evaluates any value now (§2.8).** On a World or an effect it is still a barrier. The type checker
  records which one each `!` is, and the lowering to the core language gives `CForce` for a value and a barrier for
  a World or an effect. Before, `!` on a value that was not World was a type error; the test for it is now
  `tests/errors/before-on-value`.
- **`Combinators` builds values as it goes:** forgc parsing itself (`compiler/Forgc.forg` and its imports) on .NET went
  from 4.0 s and 450 MB peak to 3.1 s and 273 MB with workstation GC, and from 3.1 s and 1.06 GB to 2.7 s and
  0.77 GB with server GC (4 heaps). Before, most of the live heap during a parse was pending `f x` applications
  from `Combinators.map`.

### `also` and `wait`
- **`&` is now `also`, and `before` is now `wait`.** Both are keywords with the same precedence and associativity as
  before. Earlier entries in this section use the old spellings.
- **`wait` can come last.** `before` needed something after it, so a function that had to finish before its caller's
  next effects ended in `(…)!`. Now it ends in `wait`. The syntax tree has `EBarrier` for that, and it lowers to the
  same barrier primitive as before, so the runtimes are unchanged.
- **Custom syntax (§8.3):** `&` is free for a grammar to define as an operator. `also` cannot be replaced, since an
  operator in a grammar is made of symbols.
- **`!` only evaluates.** It has its own node, `EForce`, which always lowers to `CForce`. `!` directly on a World or an
  effect is a type error that points to `wait` (`tests/errors/force-on-world`), so old code cannot lose its order
  without anyone noticing. In a generic function such as `same x = x!`, `x` can still be a World.

### The browser target and DOM (milestone 5)
- **Commands:** `forg build file.forg --target browser` gives `Module.wasm`, `Module.mjs` (JS glue) and
  `index.html`, which has `<div id="root">` and loads the glue. `forg run file.forg --target browser [--port n]`
  builds into a temporary folder, serves it on `http://localhost:8000/` (or the next free port) and prints the URL.
- **The same backend:** The page uses the wasm backend and its effect graph ("Overlap within a branch and on
  wasmtime"). The glue gives the module small WASI functions: output goes to `console.log` (stdout) and
  `console.error` (stderr), line by line, a panic stops the page with `forg: …` on the console, stdin is empty, and
  `clock_time_get` reads `performance.now()`. `poll_oneoff` is async (`WebAssembly.Suspending`, with `_start` run
  through `WebAssembly.promising`) and waits with `setTimeout`, so `Time.sleep` waits without blocking the page and
  independent sleeps overlap, as on Node. JS import (§9.2) needs `--host node` and is not available in the browser yet.
- **Effects:** `Dom.app`, `Dom.query` and `Node.setAttribute` are nodes in the effect graph, like the other effectful
  built-ins: an action that gets the built-in's arguments (`action:domApp`, `action:domQuery`,
  `action:nodeSetAttribute`). `Dom.app` finds the root, makes the app and asks the page to show it; the page calls
  `step` in a microtask, so the first view is shown while other effects of `main` still wait (for example a
  `Time.sleep`).
- **Values:** `Html` is `Element tag attrs children` or `Text s`, and `Attr` is `Attr name value`, `On event msg` or
  `OnValue event f`. The .NET runtime (`src/Forg.Runtime/Dom.cs`) and the wasm runtime
  (`src/Forg.Backend.Wasm/Dom.fs`) use the same shapes. A DOM node is an `externref` from the page, held as an
  `anyref`; `show` gives `<node>`.
- **The virtual DOM:** The runtime keeps the shown tree: for each node the view it came from, the DOM node and its
  children. A new view is compared with it: the same tag keeps the node, attributes are set or removed when they
  differ, text is changed in place, children are compared by position, extra ones are added or removed, and anything
  else is built anew. Each change is one call to a small JS function (`create`, `text`, `setAttr`, `removeAttr`,
  `setText`, `append`, `replace`, `remove`, `listen`, `unlisten`). Strings go through linear memory as UTF-8.
  `value` and `checked` are also set as properties, so inputs follow the state.
- **Events:** `Dom.app` keeps a log of messages. The message list reads it by position. A
  handler appends its message (`dispatch`), and the page then calls `step`, which shows every view that can be
  computed from the messages so far. When the next view needs a message that has not come yet, forcing the list
  calls a JS function that throws. The page catches it, and `unwind` marks the thunks that were being evaluated as
  not evaluated, so the work is done again after the next event. `step` remembers how deep the evaluation was when
  it started, and `unwind` only resets what came after, so a `main` that waits in `poll_oneoff` at the same time is
  not touched. Because messages are read by position, nothing is
  lost or repeated, also when a view needs more than one new message (for example after `List.filter`).
- **Tests:** `tests/browser/*.forg` are built for the browser and run in Node with a small fake DOM
  (`tests/browser/harness.mjs`). The harness performs the actions in `<name>.events` and prints the page and the
  number of new DOM nodes after each one, so the golden files show that views are patched rather than rebuilt.
  Programs in `tests/programs` that only use the core give the same console output in a page (`parallel.forg` and
  `callbacks.forg` sleep there). `clock.forg` shows a page while two sleeps overlap.
  The counter and todo apps were also checked by hand in a browser with `forg run --target browser`.

### Deviations for the browser
- **JSPI in the F# compiler:** A page built by `forg` needs JS promise integration (`WebAssembly.Suspending`) for
  `Time.sleep`. Without it the program runs, and a `Time.sleep` stops it with an error on the console. A page built
  by `forgc` does not need it (see "The browser target in forgc").
- **Messages from handlers are not graph nodes:** `step` and `dispatch` run directly from the event handler, not as
  nodes in the loop. They only evaluate views (pure code) and change the DOM, so they need nothing from the loop, and
  they run while `main` waits in `poll_oneoff`. Forcing the message list happens in pure code, which cannot be
  suspended (as for `Console.lines`), so the throw, `unwind` and retry stay. A view cannot start effects, so there is
  nothing yet that would need a handler to wake the loop.
- **Few events in the F# compiler:** `forg` only has `Html.onClick` and `Html.onInput`; the other handlers are in
  `forgc`.
- **Children by position in the F# compiler:** `forg` has no keys, so inserting at the front of a list changes every
  item after it. `forgc` has `Html.key`.
- **Messages are kept** in the log until the message list has read them.
- `List.scan` works in `forgc` too (evaluator and wasm runtime), and `tests/programs/scan.forg` checks it on every host.

### The browser target in forgc (milestone 6)
The F# compiler is to be replaced by `forgc`, so the browser target goes on in `forgc`. The F# backend keeps the
browser support described above.

- **Compile-time tests:** The evaluator in `compiler/Eval.forg` runs `Dom.app`, `Dom.query`, `Node.setAttribute` and
  `Html.*` the way `src/Forg.Runtime/Dom.cs` does, with the same `Render` and `Dom` events and the same error texts.
  `ForgcErrors` checks `tests/errors/simulate-page-event.forg`, and `forgc eval --target browser` evaluates page code.
- **`forgc build --target browser`** writes `<Name>.wasm`, `<Name>.mjs` and `index.html`, like `forg build --target
  browser`. `compiler/WasmDom.forg` is the virtual DOM, the message log, `step`, `dispatch` and `unwind`, ported
  from `src/Forg.Backend.Wasm/Dom.fs`, with the same value shapes and the same page functions. `WasmDom.pageRunner`
  is the glue.
- **One list of functions for both builds:** Function indexes come from the one list `WasmRuntime.allDeclarations`,
  and imports must come first. The page functions (`query`, `create` …) are `PageDecl`s right after the WASI
  imports. In a page they are imports from the module `dom`; in a WASI build they are functions that trap, which
  are never called, because the type checker only allows `Dom.*` and `Html.*` in the browser. The DOM runtime is in
  every build. `trackEval` is a global that is 1 only in a page; while it is set, forcing a thunk records it for
  `unwind`.
- **More events:** `Html.onChange`, `Html.onKeyDown`, `Html.onSubmit`, `Html.onFocus`, `Html.onBlur` and
  `Html.onCheck` are `On` and `OnValue` attributes like the first two, and `Html.onCheck` is a new shape,
  `OnChecked "check" f` (tag 3), whose function gets a `Bool`. The page listens for `change` for it, and the
  event name `check` keeps it apart from an `Html.onChange` on the same element. The glue sends the value for
  `input` and `change`, `"true"` or `"false"` for `check` and the key for `keydown`, and calls `preventDefault` for
  `submit`. `tests/pages/form.forg` uses all of them, and `tests/pages/errors` has the error for an action
  `simulate` does not know.
- **Keys:** `Html.key k` is the attribute shape `Key k` (tag 4). It is not set on the DOM and not shown in `Render`.
  When children are compared, a new child with a key takes the old child with the same key, wherever it is, and a
  new child without a key takes the old child at the same place if that one has no key either. The old children
  that were not taken are removed, and the others are patched. Then the children are put in order from the last
  one to the first with the page function `place`, which only moves a node that is not already right before the
  next one. Without keys this is the same as comparing by position. `tests/pages/keyed.forg` adds at the front,
  reverses and drops, and `harness.mjs` prints how many nodes were moved.
- **`Dom.appWith`:** The app state has a sixth slot with the effects function (`Dom.app` leaves it empty).
  `dom.push` appends a message to the log, and when there are effects it starts `effects msg send` as a call of its
  own. `send` is a partial application of the internal builtin `dom.send` to the app; its action pushes the message
  and asks the page to step, and a handler's message goes through the same push in `dispatch`. After a handler the
  glue ticks the loop, so the effects run. `tests/pages/effects.forg` loads after a sleep, and `harness.mjs` has the
  action `wait <ms>` to show the page after a sent message.
- **No JSPI:** In a page, `_start` only sets the loop up (`pageSetup`). The page then calls the export `forg_tick`:
  it wakes the sleeping nodes whose time has come (`wakeDue`), runs nodes until the loop is idle (`drive`), and
  returns the next deadline in nanoseconds, or -1 when `main` is done. The page calls it again with `setTimeout`.
  The loop never blocks, so `poll_oneoff` is not needed, and sleeps overlap as on the other hosts. `step` and
  `dispatch` run between ticks.
- **Tests:** `ForgcBrowser` builds every page in `tests/browser`, the graph viewer and every program in
  `tests/programs` with `forgc`, runs them in `tests/browser/harness.mjs` and compares them with the same golden
  files as the F# compiler. Each one runs twice, the second time with `--no-jspi`, which removes
  `WebAssembly.Suspending` and `WebAssembly.promising` before the page loads.

The milestones:

1. **Vertical slice to .NET:** parser, HM types, records, sum types, match, generics, lambdas, World runtime with
   a parallel scheduler and Elm-like error messages.
2. Partial evaluator with a budget, compile-time tests and `simulate`.
3. Modules as values, signatures, abstract types, implicits and `try`/`?`.
4. .NET import from metadata, `export`, `Ref` and event lists, callbacks (§9.2), libraries with target files (§9.6),
   `lib/Json` and `lib/Http` for `dotnet`.
5. Wasm backend (WasmGC + WASI). Done: the first part, arbitrary-precision integers, exact formatting of
   floating-point numbers, Unicode case mapping and trimming, JS import, overlap between branches with JSPI on Node,
   `lib/Http` on Node, WIT import, `export`, wasm components, overlap within a branch and on wasmtime through
   `poll_oneoff`, the browser target with DOM, components on WASI 0.3 from `forgc` with sleeps, stdin and files,
   file reads that overlap, and `lib/Http` under `wasmtime serve` with streamed answers. Remaining for Http on WASI
   0.3: static files and the client.
6. Tooling (LSP, graph visualization, REPL, formatter) and self-hosting. Done: `forgc fmt`, `type`, `def`, `symbols`,
   `lsp` with a VS Code extension, `eval`, `repl`, the effect graph as JSON with a viewer, on wasm and static, and parser
   recovery, and the browser target in `forgc`. Remaining: the deviations listed in the sections below.

### Calls: one World and one graph per call from the host
- **Calls (§5.8):** `main`, every callback from the host and every exported function now start a call with its own
  World. `Call.current`, `Call.cancel`, `Call.timeout`, `Call.onCancel` and `Call.label` are core builtins on
  .NET and wasm (the F# backend and `forgc`), and `simulate` gives the new event `Cancel`.
- **Cancelling:** A cancelled call skips the effects that have not started. On .NET, `Time.sleep` waits on the
  call's `CancellationToken`. On wasm, a sleeping node of a cancelled call wakes at once, and a timeout is a timer
  in the same list as the sleeps that does not keep the call alive.
- **Cleanup:** An effect from `Call.onCancel` runs as a call of its own. On .NET the host's `Task` waits for it. On
  wasm its last node is added as a dependency of the cancelled call's last node.
- **`WORLD IN A REF`:** Both compilers look at the value given to `Ref.new` after inference
  (`tests/errors/world-in-ref`). A `Ref` whose type is still generic there is not checked. The run-time checks
  catch the rest: adding an effect to a call that has ended, and merging Worlds from two calls.
- **Callbacks that return nothing (§9.2):** `Action` delegates become effects in both compilers. Overloads that take
  such a delegate are ranked after the ones that take a `Func<…, Task>`, so `Task.Run (w -> …)` still waits.
- **`--dump-graph`** groups the nodes by call on .NET. (The wasm dump came later: "The effect graph on wasm".)
- **`lib/Http`:** `Config` has `timeout` and `shutdownTimeout`. Each request gets a label (`GET /users/42`), a
  cleanup that answers 503, and a link from the host's signal to `Call.cancel` (`HttpContext.RequestAborted` with
  `CancellationToken.Register` on ASP.NET Core, the `close` event of the response on Node). On ASP.NET Core,
  shutdown is the host's own, with `UseShutdownTimeout`. On Node, SIGTERM and SIGINT call `server.close()`, and
  `closeAllConnections()` after `shutdownTimeout`. The HTTP/2 server of `Config.tls` has no `closeAllConnections`, so
  it keeps its TLS sockets (`secureConnection`) in a `Ref` and calls `destroy()` on each one instead. A socket is
  used rather than the `session` event because HTTP/1.1 connections (`allowHTTP1`) have no HTTP/2 session.
- **Tests:** `tests/programs/timeouts` (all targets and `forgc`), the graph and kept-World tests in `Programs`, and
  `tests/servers/http.forg` with a timed out request, an aborted request and a shutdown while a request is running,
  on ASP.NET Core and on Node.

### JS import in forgc (milestone 6)
`forgc build --target wasm --host node` runs `import js` programs and `lib/Http` on Node. The language is the same
as with the F# compiler; the way the host drives the program is the one forgc pages use, so it needs no JSPI for
JavaScript calls.

- **Checking:** `Check.forg` does what F# `DeclareJsImport` does, with the same errors and the same descriptor
  `js:<arity>:<form>:<json>`. A program that only imports from JavaScript does not look for the .NET runtime.
- **Only what `main` reaches** is compiled to wasm (`Core.reachable`), as in F#. So `Http.simulate`, which uses
  `simulateValue`, does not stop a server from being built.
- **One import for all JavaScript calls:** Function indexes come from one static list, so the imports cannot depend
  on the program. Every JavaScript import is a small generated function that calls the one import `forg.call
  (index, arguments, node)`. The runner keeps the descriptors in a list and looks the call up by index. A pure call
  (`p`) returns its value at once. An effect (`v` or `e`) is a node of kind `kJsCall`: the call starts, the node
  stays started, and when the promise settles the runner calls `forg_settle`, which completes the node (or fails it
  for `v`) and the loop goes on.
- **Driven by the host:** With `--host node` the program is built like a page: `_start` only sets the loop up, and
  the runner calls `forg_tick`. It returns the next deadline, -2 when it waits for the host (a JavaScript call or
  stdin), or -1 when `main` is done and nothing waits. Stdin is read without blocking, and a waiting
  `Console.readLine` is served when data comes. `Console.lines`, which blocks inside pure code, still uses
  `poll_oneoff` with JSPI, so the runner calls `forg_tick` through `WebAssembly.promising`.
- **Callbacks:** A JavaScript callback starts a call of its own (`forg_run`, or `forg_run_eff` for an `Eff<B>`),
  and the runner ticks the loop. It keeps a promise per call that settles when the call's barrier is done, or
  for `forg_run_eff` when the continuation has been called, so the rules of §9.2 hold.
- **Panics fail a node, not the program:** In a driven build `panic` calls the import `forg.panic`, which throws.
  The runner calls `forg_abort`, which resets the thunks that were being evaluated (the tracking pages use for
  `unwind`) and fails the node that was running, and the loop goes on. Only a failed `main` ends the program.
  `tests/servers/http.forg` checks this with `/crash`.
- **In pages:** The page glue has the same host code, so `import js` works in a page built by forgc too (the F#
  compiler has no JavaScript imports in pages). Modules are loaded with `import()` relative to the glue, and
  `"globalThis"` is the page's global object. `tests/pages/jsimport.forg` uses a pure call in a view, a timer callback
  and a promise with an `Eff` callback, with and without JSPI.
- **Tests:** `ForgcServers` runs `tests/node/jsimport.forg` against its golden file and `tests/servers/http.forg`
  on ASP.NET Core and on Node, all built by forgc. `ForgcErrors` runs the JavaScript import errors.

### Exports for JavaScript (milestone 6)
`forgc build <file> --target wasm --host node` on a module with exports and no `main` gives a library for Node
(§9.7): `<Module>.wasm`, `<Module>.mjs` with `export const <Module> = { load }`, and `<Module>.d.ts`. With a `main`
the build is a program as before.

- **Types** are the ones a component has, since the exports are checked into WIT types (`WitImports.toWit`).
  `compiler/JsExports.forg` turns them into the descriptors the runner reads and into TypeScript:

  | forg | JavaScript | descriptor |
  |---|---|---|
  | `Int` | `bigint`, within 64 bits | `"n"` |
  | `Float`, `Bool`, `String` | number, boolean, string | `"f"`, `"b"`, `"s"` |
  | record | an object with the forg field names | `["r", name, [[field, d]…]]` |
  | sum type | `{ tag: "Circle", value }` or `{ tag: "Small" }` | `["u", [[constructor, d or null]…]]`, in tag order |
  | `Maybe<a>` | the value or `undefined` | `["m", d]` |
  | `List<a>` | a result is a generator that forces the list as it is read; an argument is any iterable | `["g", d]` |
  | `Result<a, e>` | as the result of a function: the `Ok` value, or a thrown `ForgError` with `.error` (a rejected promise for an effect); inside other data: `{ tag: "Ok", value }` or `{ tag: "Err", value }` | `["x", d, d]` |

- **Functions:** A pure member is a function that gives its value. `… -> World -> World` gives a `Promise<void>`
  that settles when the call's barrier is done, and an effect with a continuation gives a promise of its result.
  They run as calls of their own with `forg_run` and `forg_run_eff`, exactly as a JavaScript callback does.
- **In the wasm module** each export is a function `export:<name>` without parameters that gives the global; the
  runner applies the arguments. Four more host functions build what JavaScript could not: `forg_env` and
  `forg_env_set` (the fields), `forg_mk_data` (a record or a constructor) and `forg_label` (the name of the next
  call, for the effect graph). `drive` answers -1 when there is no `main` to wait for.
- **The runner** (`WasmHost.libraryRunner`) shares `hostCode` and the Node host with the program runner. `load()`
  instantiates the module once. A library never ends the process: an error rejects the calls that are waiting, and a
  panic in a pure member is thrown to its caller, after which the module can be called again.
- **Deviations from §9.7:** the field of a constructor is `value`, not its name, since a WIT variant has no field
  names and a constructor has at most one field. Functions, `Bytes` and abstract types cannot cross. There is no
  layer for the browser.
- **Members against the signature:** `forgc` took the types at the boundary from the signature without comparing
  them with the members, so `half :: Int -> Int; half n = "text"` passed and failed at the boundary when the
  program ran. `Check.checkExports` now unifies each member of the exported signature with its definition, after
  the module is inferred, and gives the `TYPE MISMATCH` the F# compiler gives ("The `half` member of this module
  does not match the `Api` signature", `tests/wit/errors/wrong-member`).
- **Tests:** `tests/wit/geometry.mjs` calls every export of `Geometry` from Node, with the golden
  `tests/wit/geometry.node.out` and the declarations in `tests/wit/Geometry.d.ts`; unit tests in `JsExports`.

### `forgc run` (milestone 6)
- `forgc run [<file.forg>] [--target wasm|browser] [--host node] [--port <port>] [<argument>...]` builds the program
  into `<temp>/forgc-run/<name>-<target>` and runs it: `dotnet <Name>.dll` on .NET, `wasmtime run` for wasm, `node
  <Name>.mjs` with `--host node`. The arguments after the file go to the program, and forgc exits with its exit
  code. In a project it runs the project's first target.
- With `--target browser` it serves the folder at `http://localhost:<port>/` (8080 by default) until it is
  stopped. Paths with `..` give 404, and `.html`, `.mjs`, `.wasm` and `.css` get their content types.
- **`compiler/Host`** does the work, like `compiler/Stdio`: `dotnet.forg` starts processes with `Process` and
  serves with `HttpListener` through `import dotnet`, and `wasi.forg` says that `run` only works when forgc runs on
  .NET. `lib/Http` is not used here, since its bodies are text and a page needs to send `.wasm` files.
- **Tests:** `ForgcRun` checks the arguments and the exit code of a program, and that a page is served.

### `forgc run --watch` and `forgc check --watch` (milestone 6)
- When a source file is saved, the program is checked, tested, built and started again. A page reloads by itself. After
  an error the old version keeps running, and the error is shown.
- **One process per build:** the `forgc` that watches starts `forgc` again for each build, with the same arguments and
  the internal option `--watch-into <folder>`. So an error can still end the process, and all memory is given back. The
  build writes `report-<target>` files in the folder: the folders to watch, the command to start, the folder to serve
  and the version files of pages. `compiler/Watch.forg` reads and writes them.
- **What is watched:** in a project, its folder and those of its packages outside the cache, with everything below except
  `out`, `bin`, `obj`, `node_modules` and names that start with a dot. Without a project, the folders of the loaded files,
  not the ones below. Files that end in `.forg`, `.c`, `.h`, `.wit`, `.js`, `.mjs` or `.json` count, so a new file or one
  that an import asked for starts a build. After an error, the folders from before are kept as well.
- **Changes** are found by reading the modification times every 200 ms. A build starts when two readings are equal. If
  something changed during a build, the result is thrown away and it is built again.
- **Order of effects:** a continuation inside another does not wait for the effects around it, so `compiler/Watcher.forg`
  puts `first wait` where a reading has to come before or after a build.
- **Stopping the old program:** SIGTERM, again after 2 seconds, and SIGKILL after 1 more. The new one starts when the old
  one has ended, since both may want the same port. A program that ends by itself is started again at the next save.
- **Pages:** in watch mode the script of a page asks for `<Name>.version` in its own folder twice a second and reloads
  when it changes. It does so only on `localhost`, `127.0.0.1` and `[::1]`, since a project with a server has its page in
  `out/browser`, which `forgc build` also uses.
- **`compiler/Supervisor`** starts and stops processes and reads folders. It is only implemented on .NET.
- **Not yet:** `--watch` in the native `forgc`. If the watcher itself is killed with SIGKILL, the program it started goes
  on running. The last build stays in `<temp>/forgc-watch/`.

### `lib/HttpClient` (milestone 6)
`lib/HttpClient` is an HTTP client for pages, .NET and Node, written in forg on top of JS import and .NET import (§9.2). Its API is in
[lib/HttpClient/README.md](../lib/HttpClient/README.md).

- **Target files:** `module.forg` has the types, the signature `HttpClientSig` and everything pure. Only `send` is
  per target: `browser.forg` and `wasi.node.forg` call `fetch` (the same code), and `dotnet.forg` uses
  `System.Net.Http.HttpClient`. There is nothing for wasmtime.
- **The same requests on every host:** `sentHeaders` in `module.forg` adds `Content-Type: text/plain; charset=utf-8`
  to a request with a body and no content type. On .NET the content type goes on the `StringContent` through
  `MediaTypeHeaderValue.Parse`, so .NET does not add a charset of its own, and the other headers go on the request with
  `TryAddWithoutValidation`.
- **The status on .NET:** forg cannot turn the enum `HttpStatusCode` into an `Int`, so `send` reads
  `HttpStatusCode.ToString "D"`, which is the number as text.
- **No object literals in forg:** The second argument of `fetch` is built with `Object.fromEntries` from a list of
  pairs, and the headers are put on it with `Reflect.set` as a list of pairs, which `fetch` takes as `HeadersInit`.
  A GET or HEAD gets no `body` entry, because `fetch` refuses a body on them even when it is empty.
- **The client is a value:** `Client` is the type of `send`. Code that fetches takes a `Client`, so compile-time
  tests can pass `HttpClient.fake`, which answers with a pure function. `fetch` cannot run in `simulate`.
- **Tests:** `tests/pages/httpclient.forg` clicks through a GET, a 404 and a POST with a header. `harness.mjs` answers
  `fetch` for paths that start with `/` and prints each request, and passes other URLs to Node's own `fetch`.
  `lib/HttpClient/module.forg` and `lib/HttpClientJson.forg` have compile-time tests with `HttpClient.fake`.
  `ForgcClients` builds `tests/clients/httpclient.forg` for .NET and for Node, runs it against an echo server in the
  test (`HttpListener`), and both must print `tests/clients/httpclient.out`: GET, POST with UTF-8 and a header, PUT
  with its own content type, 404, a refused connection and JSON.
- **Merged into `Http.Client` (milestone 7):** `lib/HttpClient` and `Http.Client` did the same job, so `lib/HttpClient`
  and `lib/HttpClientJson.forg` are gone. `Http.Client` took over `fake`, `request`, `expectText` with `BadStatus`,
  `describe`, the default text content type and the browser, and `Http.ClientJson` took over the JSON layer.
  `NetworkError` is `ConnectError`, and `HttpClient.send` is a client from `Client.start`. For the browser, `lib/Http`
  got `browser.forg` (the pure part, no server) and `Http.Client` got its own `browser.forg` with `fetch`, which always
  follows redirects. URLs may start with `/` for pages. `harness.mjs` decodes a `Uint8Array` body before it prints
  the request. The program in `tests/clients/httpclient.forg` is now `Fetcher`, since a module named `Client` hides
  the library's.

### Formatter (milestone 6)
- **`forgc fmt`** (§12) is the module `compiler/Format.forg`. It prints the syntax tree with `Source`, the printer that
  `forgc expand` also uses, so the formatter and `expand` share their layout.
- **Comments:** The parser still drops comments. `Format.scan` finds them, and the blank lines, in the text on its
  own: it skips strings and the interpolations in them. `Source` wraps each declaration, arm, list item, record field and
  constructor in `Layout.Mark` with the lines it spans, and marks where blocks open (`Layout.Head`) and close
  (`Layout.Tail`). `Format` walks the document once and puts each comment at the first mark it comes before
  (`Layout.Comment`, on a line of its own) or at the end of the mark whose last line it is on (`Layout.Trailing`,
  written when the line ends). `forgc expand` ignores the marks.
- **Tests:** `tests/format/*.forg` with the `.formatted` golden files, formatting a golden file again changes
  nothing, `tests/format/errors/`, `--check` and rewriting in place, and every file of `compiler/` and `lib/`
  formats without errors. `tests/format/operators` mixes operators from a grammar with built-in ones. Unit tests in `compiler/Layout.forg` and `compiler/Format.forg`.
- **Custom syntax:** A file with a `grammar`, or in a project with one, is read with the words of its grammar
  (`Modules.formWords` loads it the way `check` does). Before printing, the formatter puts the words back between the
  parts of each form, following the form's shape (`Ast.FWord`): a block stays a block of items, and the pieces of
  `Commas` and `Optional` are written inline. A file that
  its grammar reads as a language (`Syntax.language`) is the error `WRITTEN IN A LANGUAGE`.
- **Operators from a grammar** are written like built-in ones, with the precedence and the side the grammar gives
  them. The formatter hands the printer an operator as its form with the kind (`left:9`, `right:4`) between the two
  sides, and `Source.infix` reads both kinds of operator into one shape, so parentheses come out the same way for
  both. Two operators of the same precedence that group to different sides keep their parentheses. Before this the
  printer took every such operator for one of precedence 6, and `(x <|> y) == z` was the error `FORMATTER BUG`.
- **Deviations:** In a string with
  `{…}`, escapes like `\u{e9}` become the character itself.
- **Literals** keep the text they were written with: numbers like `1.50e3`, and strings without `{…}` with their
  escapes.
- **A whole project:** Without files, in a folder with a `Project.forg`, `forgc fmt` formats `Project.forg` and every
  module the project loads from its own folder.

### Parser error recovery (milestone 6)
- **Top-level definitions:** When a definition of a module does not parse, `forgc` notes the error and skips to the
  next definition: past the first `;` outside brackets, or to the first line that starts as far left as the broken
  definition, whichever comes first. Strings and comments are skipped as a whole, so a `;` or `]` in them does not
  count. Then it goes on parsing. `forgc check` reports one error per broken definition, and does not check the
  types of a file with parse errors, so there are no follow-on errors.
- **Blocks:** Inside a `match`, a `where` block, `module where [ … ]` and the block of a custom syntax form (`do f [ … ]`),
  a broken arm, definition or step is skipped the
  same way, up to the next `;` or the `]` of the block, and the rest of the block is read. After a skipped item a
  missing `;` is not a second error. The error keeps the context it would have had (`the branches of a match`), since
  Combinators now keeps recovered errors as notes in its state and `context` adds its name to the notes made inside it.
  A closing bracket at the start of a line, as far left as the item, still belongs to the item.
- **For tools:** `Parse.parsePartial` gives the definitions that did parse together with the errors, for the LSP.
- **Tests:** `tests/recovery/` (only for `forgc`: the F# compiler still stops at the first parse error), and unit
  tests in `compiler/Parse.forg`. The messages for a single error are the same as before.

### `forgc type` and `forgc def` (milestone 6)
- **Types:** `Check.typesOf` runs the checker with `recording` on. Every inferred expression, every parameter, every
  pattern variable and every top-level value notes its span and its type in the checker's state. At the end the
  types at the asked place are written out with the final substitution, so a type variable that was solved later
  is shown as the solved type. The table is also there when the program has type errors.
- **Definitions:** `Query.definitionAt` needs no types. It walks the definition at the place with the names in
  scope (parameters, `where` and `let` definitions, pattern variables) and falls back to the top-level values,
  types, constructors and signatures of the whole loaded program, where imported names already have their
  qualified names (`Geometry.square`). Built-in functions are named as such.
- **Fields and imports:** A record field is found by its name, since field names are unique in a program, and a name in
  `import … exposing` goes to the definition in that module. Names inside custom syntax are found where the user wrote
  them ("Errors in generated code").
- **Deviations:** Normal `check` pays for one look at the `recording` flag per expression.
- **Tests:** `tests/query/*.queries` with one command per line and the answers in `.out`, and unit tests in
  `compiler/Query.forg`.

### `forgc lsp` (milestone 6)
- **`compiler/Lsp.forg`** speaks the protocol and nothing else. `Forgc` gives it three services as functions:
  check a document, the type at a place (`Check.typesOf`) and the definition at a place (`Query.definitionAt`).
  Each request loads the document from memory and its imports from disk, and type-checks again.
- **`compiler/Stdio.forg`** reads a number of bytes from stdin with `Console.readBytes` and writes stdout without a
  newline with `Console.write`, since a message does not end with a newline. Both work on .NET and wasm, so `forgc
  lsp` runs on wasmtime too; on wasm it sees only the folders it is given (`--dir`), and gives `MODULE NOT FOUND` for
  imports outside them.
- **Projects:** Started in a folder with a `Project.forg`, the server reads files with the project's packages, its
  grammar and its first target, as `forgc check` does; otherwise with the libraries given by `-I`. If the project
  file has errors, it says so on stderr and goes on without it. Relative paths in answers (a definition in a
  package) are made absolute with the folder from `initialize` (`rootUri`, or the first of `workspaceFolders`).
- **Columns** are UTF-16 units, as the protocol says. The server turns them into code points with the text of the open
  document. In a file that is not open, a character outside the BMP still counts as one unit.
- **Imported files:** Errors in a file that the document imports are published under that file's URI. When they are
  gone, the next check of the document publishes an empty list for that file.
- **Compile-time tests** run on every change, as in `forgc check`: a test that fails is an error at the test, and
  `TEST NOT RUN` is a warning.
- **Tests:** `tests/lsp/session.out` is a scripted session (open a document with a type error, go to a definition,
  fix it, hover, format, an unknown request, shutdown), on .NET and wasmtime, and unit tests in `compiler/Lsp.forg`.


### VS Code extension (milestone 6)
- **`editors/vscode/`** highlights `.forg` files with a TextMate grammar (`syntaxes/forg.tmLanguage.json`) and starts
  `forgc lsp` for errors, hover, go to definition, formatting and the outline. `forg.server.command` and
  `forg.server.libraries` choose the command and the `-I` folders.
- **Package:** `npm run package` in that folder makes `forg-0.1.0.vsix` with `@vscode/vsce` (fetched by `npx`), and
  `code --install-extension` installs it. The manifest names the repository, and `.vscodeignore` leaves the lock
  file out. A link into `~/.vscode/extensions` still works while changing the extension (see its README).
- **Tests:** `EditorSupport` checks that the grammar highlights every keyword of the parser, and that the files the
  manifest names are there and not left out of the package.
- **Deviations:** Nothing builds the package or tests it inside VS Code; that needs npm and the network.
### Errors in generated code (milestone 6)
- Code that a form makes has the span of the whole form, and the pieces the user wrote keep their own spans, so hover
  and go to definition work on them. `Modules` notes where each form was used before it is expanded
  (`Loaded.forms`). A type error whose span is exactly that of a form gets one more paragraph: the code there was made
  by the syntax, on that line, and if what is written there looks right, the mistake may be in the syntax. An error in
  a piece the user wrote does not get it (`tests/syntax/errors/step-type`, `user-type`); errors in generated code do
  (`no-codec`, `partial-pattern`). `forgc check`, `build` and the language server add it.

### `forgc eval` (milestone 6)
- The expression becomes a definition at the end of the module (an empty module, or the file given with `--load`),
  which is loaded and type-checked as usual. The definition is lowered to the core language and computed by the
  evaluator that runs compile-time tests, with the same budget. An effect is checked a second time with a definition
  that runs it with `simulate` and shows the events.
- **Input:** `--input <line>` (repeated) gives the lines `Console.readLine` reads in the simulation.
- **`Eff<a>`:** A value of type `(a -> World -> World) -> World -> World` runs with `simulateValue`, and eval prints the
  value it gives, its type and the events.
- **Errors** in the expression point at the expression itself (`<expression>`, line 1), also with `--load`.
- **Compile time:** The evaluator gets the same compile-time values as `forgc check`, so `Syntax.expand` works.
- **Calls to .NET:** When the evaluator stops at a call to .NET and `forgc` runs on .NET, eval compiles the module in
  memory with one more global, a function that gives the text of the value (`show` of it, or the events), and calls
  it with `Compiled.call`, as compile-time tests do ("Tests that call .NET"). The same limits hold, and a value that
  takes more than 100 000 000 steps is "I gave up after 100,000,000 steps". No real effects happen: in the
  simulation a .NET effect is a `DotNet` event with an error result. `forgc repl` answers the same way. A step limit
  or a recursion that is too deep now passes through the wrapper of a .NET call (`Interop.cs`) as it is, instead of
  as "`Math.Max` failed", so a compile-time test stopped inside one is `TEST DID NOT FINISH`, not `TEST CRASHED`.
- **Deviations:** On wasm and LLVM `forgc` cannot load code, so there a call to .NET is still "I gave up because it
  calls .NET".
- **Tests:** `tests/eval/dotnet.cases` calls .NET. `tests/eval/*.cases`, one expression per line, with the answers in `.out`; a line that starts with `--`
  sets options for the lines after it.

### `forgc repl` (milestone 6)
- `compiler/Repl.forg` reads lines and keeps the session: the loaded file and the definitions made so far, as text.
  `Forgc` gives it three services as functions, the same ones `forgc eval` uses: answer an expression, give its
  type, and check a list of definitions. Each line builds the module again from the file and the definitions.
- Lines are read through `Stdio.readLine`, which reads bytes until a newline, since `Console.readLine` gives `""` both
  for an empty line and at the end of the input. It runs on .NET, wasmtime and Node.
- `forgc eval` no longer prints `Found N errors.` after its messages.
- **Tests:** `tests/repl/session.in` with the expected output in `session.out`, on .NET, wasmtime and Node.

### The effect graph as JSON (milestone 6)
- `Graph` in `src/Forg.Runtime/World.cs` notes, besides the text line, the ids of the dependencies of each node, and
  with a `.json` file the time when the dependencies were done and when the node was done (`ContinueWith` on the
  tasks). The times are written when the program ends; a start that a race puts after the end is cut to the end.
  A node that never finished has `null` times.
- **Viewer:** `tools/graph/Viewer.forg`, built with `forg build --target browser`. The JSON is pasted into a field and
  read with `lib/Json`. The timeline has one row per node, sorted by start, with a bar; the layers view puts each node
  one layer after its deepest dependency. Both place their boxes at pixel positions with `style`, and draw an edge from
  each dependency to the node that waits for it: a line right from the end of the dependency, down or up in the gap
  before the node, and right to an arrow at its start. The lines are `div`s one pixel wide, since there is no SVG and
  no square root to draw a slanted line. A dependency that is not in the list (a continuation) gets no edge, and an edge
  that skips a layer can cross the boxes of the layer between. Its pure parts have
  compile-time tests, and `tests/graph/viewer.events` drives it in the fake DOM of the browser tests.
- **From an exported module:** A module called through `Forg.Exports.<Module>` writes its graph too. `Graph` reads
  `FORG_DUMP_GRAPH` when it is first used, not in `RunMain`, and an exported effect writes when its call has ended:
  the JSON file is written again with every call so far, and the text form prints the calls it has not printed
  yet, under one `-- effect graph --` heading. A callback that is still running then has the nodes it had so far.
  The call has the name of the exported function (`-- call #2 Measure --`), from `Exports.RunNamed` and
  `RunNamedFor`; `Run` and `RunFor` stay for the F# backend, with the label `export`. In a wasm component built with
  `--dump-graph`, an export dumps after its effect is done (`-- call #1 measure --`); `graph.dump` goes on after the
  last call it printed, so several exports called in one instance do not repeat each other.
- **From JavaScript:** A library built with `--dump-graph` prints the calls it has not printed yet each time its
  loop has nothing left to do, each under the name of the exported function.
- **Not yet:** `forgc run --dump-graph` on .NET sets nothing; the variable `FORG_DUMP_GRAPH` does.
- **Tests:** `tests/programs/parallel` with a JSON dump: the three sleeps overlap and the print starts after them. `Geometry`
  called from .NET with a JSON dump, and its component called with `wasmtime --invoke`.

### The effect graph on wasm (milestone 6)
- `forgc build --target wasm --dump-graph` builds a program that writes its effect graph to stderr when `main` is
  done, in the text format of .NET: `-- effect graph --`, then one block per call (`-- call #1 main --`) with a line
  per node, `#5 barrier <- #2, #3`. It works the same on wasmtime and Node, since it only uses `fd_write`.
- **How:** In the runtime of `forgc` (`compiler/WasmRuntime.forg`) a node has two more fields, an id from a counter and
  a label code. An effect passes its label in its kind (`kind + 100 × code`), and `newNode` splits it, so nothing
  that runs between the call and the new node can change the label. With the flag, `newNode` keeps a list of the
  nodes and `addDep` a list of the edges (before it skips a dependency that is done, so the edges are the same as on
  .NET). Joins and continuations get the call of their World. `graph.dump` writes the blocks.
- **JSON with times:** `forgc build --target wasm --dump-graph=<file>.json` (also with `forgc run`, `--component` and
  `--p3`) writes the graph in the JSON format of .NET to that file when `main` is done, instead of the text. With it, a
  node has two more fields: the time it became ready to run (`enqueue`, when its dependencies are done) and the time it
  completed or failed (`complete`, `failNode`), in nanoseconds since the program started, from `clock_time_get`.
  They are written in milliseconds with three decimals; a node without a time has `null`. The file is written with
  `File.writeText`, so the program needs the folder (`--dir .` on wasmtime). Without a file nothing is timed.
- **Differences from .NET:** wasm also shows its continuation nodes and a last barrier for `main`, and lists the
  dependencies of a barrier in another order. Only `forgc` has the dump, not the F# wasm backend.
- **Tests:** `GraphParity` builds `parallel`, `barrier`, `wait` and `continuations` for .NET and for wasm, and checks
  that for every effect the effects it waits for (through barriers and joins) are the same on .NET, wasmtime and Node.
  The JSON of `tests/programs/parallel` is checked on wasmtime and Node as on .NET: the sleeps overlap, last at least
  400 ms, and the print starts after them.

### Packages from git, the lock file and signing (milestone 6)
- **Sources:** `deps` takes `git "<address>" "<tag or commit>"` and `url "<address>" "<sha256>"` (a zip archive) next
  to `path`. `forgc fetch` gets them, and the packages they use, into the cache: `$FORG_CACHE`, or
  `$HOME/.cache/forg`. A git package is a shallow clone without `.git`; a url is checked against its sha256 before it
  is unpacked. Before the fetch, `check`, `build` and `run` stop with `PACKAGE NOT FETCHED`.
- **Lock file:** `forg.lock` has one line per package: `git <address> <pinned> sha256:<tree> key:<public key or ->`.
  The tree hash is the sha256 of every file's path, length and bytes, sorted by path, without `forg.sig`, `forg.lock`,
  `releases.forg`, hidden files and `out/`. Every `check`, `build` and `run` computes it again, so a package that was
  changed in the cache is an error, and `forgc fetch` refuses a package that now has other files for the same version.
- **Effectful:** `Effectful.reportOf` (`compiler/Effectful.forg`) finds a package effectful if it has a grammar, uses
  host imports, or has a public value with `World`, `Syntax.Syntax` or `Syntax.Code` in its type. `forgc why` lists the
  packages, which are effectful, the first five reasons, and which packages use them.
- **Keys and signatures:** Ed25519 (RFC 8032) is written in forg (`compiler/Ed25519.forg`), with SHA-512 and SHA-256
  from the host (`compiler/Digest/`). `forgc key new <file>` writes a secret seed as hex and prints the public key.
  `forgc publish --key <file>` writes `forg.sig`: the package name, tree hash, whether it is effectful, the public key,
  and the signature of those lines.
- **Checks:** For each effectful package from git or a url, the signature must be valid, be for the files in the cache,
  not call an effectful package pure, use the key in `forg.lock` if one is there (`KeyChanged` otherwise), and use a
  trusted key. Trusted keys are `trust = [...]` in the project file and the lines of `$HOME/.config/forg/trust`, which
  `forgc trust <key>` adds to. Each problem has its own message, which says what to do.
- **Release list:** `forgc publish --version <v>` also adds `release <v> tree <hash> effectful yes|no` to
  `releases.forg` and signs the whole list. A version that is there with other files is an error. `forgc withdraw <v>
  yanked|compromised <reason>` marks a version, and `forgc handover --key <old> --new-key <new>` adds a line in which the
  old key signs the new one, which then signs the list. `forgc fetch` clones the default branch of each git package,
  checks the chain of keys and the signature of its `releases.forg`, and that the fetched version is in it with the same
  tree hash. It keeps the last accepted list in the cache (`releases/<address>/accepted.forg`); a newer list must have
  every version of it with the same tree, and a new key needs a handover. A yanked version is a warning, a compromised
  one an error. A package without `releases.forg` is not checked against one.
- **Not done yet:** trust lists with `include`, `distrust` and `only`; the hash of the public signature and `native` in
  the manifest and the list; `forg add`, `update`, `vendor`, `diff` and `--offline`; a content-addressed cache of
  compiled modules; release lists for url packages; on wasm, `forgc` has no `download`, `run` or `unzip`, so `fetch`
  works only on .NET.
- **Tests:** `Signing` (RFC 8032's first key, the effectful flow from untrusted to trusted to tampered, a pure package
  that is locked, the release list with yank, handover, compromise and a changed list), `Projects` (`forgc why`,
  `PACKAGE NOT FETCHED`), and the tests in `Ed25519.forg`, `Lock.forg`, `Signing.forg` and `Releases.forg`.

### The static effect graph (milestone 6)
- `forgc graph [<file.forg>] [--input <line>]... [--json]` runs `main` at compile time in a simulated World, as
  `simulate` does, and prints the graph its effects make, in the text format of `--dump-graph` or, with `--json`, in the
  JSON format with `null` times. No effect is done: input comes from `--input`, files are kept in memory, and
  `Time.sleep` and `Call.timeout` take no time.
- **How:** A World in the evaluator (`compiler/Eval.forg`) is `VWorld sim frontier`. The frontier is a barrier node and
  the pending nodes, as in `World.cs`, and each World operation makes nodes as .NET does: an effect depends on the
  barrier and is added to the pending nodes, `wait` makes a barrier of the pending nodes and the barrier (none if
  nothing is pending), `also` joins two barriers, and an effect with a result gets two `continuation` nodes, which are
  numbered before the continuation runs and are not printed. Only the World of `forgc graph` is traced; `simulate`,
  compile-time tests and `forgc eval` make no nodes (frontier `0`).
- **When `main` cannot run at compile time:** it calls .NET, the budget of the compile-time tests runs out, or it
  crashes. Then the graph up to there is printed, and stderr says why it stops.
- **Differences from .NET:** a timeout never fires, so no cancelled call shows; `Process.args` is empty; a program that
  reads files sees only the ones it wrote. Where .NET builds a continuation on another thread, its nodes can get other
  numbers, but they wait for the same effects.
- **Tests:** `GraphParity` checks for `parallel`, `barrier`, `wait`, `continuations`, `events`, `readbytes`,
  `trycatch`, `folders` and `contention` that every effect waits for the same effects as in the dump of .NET, and that
  `--json` and a program that gives up give what they should. Most of `tests/programs` give the same text as .NET.

### Tests that call .NET (milestone 6)
- A compile-time test that the evaluator cannot run because it calls .NET is run as compiled code when `forgc` runs
  on .NET, during `check`, `build` and `run`. `forgc` compiles the program in memory with one more global per such test,
  a function that ignores its argument and gives the test's value, and calls it with `Compiled.call`, as it does for a
  language (§8.3). A test `a == b` also gets a global for `show a` and one for `show b`, so a failure shows both sides,
  as in the evaluator.
- The same limits hold as for a language: 100 000 000 function calls, and recursion that goes too deep is stopped.
  This gives `TEST DID NOT FINISH`; an exception gives `TEST CRASHED`.
- No real effects happen: a test gets no World, and in a `simulate` a .NET effect gives a `DotNet` event and an error
  result.
- `Compiled.call` finds the global in any of the `ForgProgram` types, since a large program is split into several.
- On wasm `forgc` cannot load code, so the warning `TEST NOT RUN` stays. It also stays for a program built for another
  target than .NET: there the test calls JavaScript, which the compiled .NET code cannot do. A global that needs .NET is still computed
  when the program runs; folding it at compile time would need its value back as a constant, and is not done.
- **Tests:** `CompiledTests`: the tests of `tests/programs/dotnet.forg` pass, a failing one shows both sides, and on
  wasmtime they are not run.

### Dead code removal (milestone 6)
- `forgc build` gives every backend only the top-level definitions that `main` reaches (`Core.withoutDeadCode`,
  through `Core.reachable`), from all modules of the program: the file, its imports and the libraries. The wasm
  backend did this on its own before; now it happens once in `Forgc.emitFor`, so .NET, wasm and pages all get it.
- **Components:** With `--component`, the functions of the `export module` are roots too, next to `main`
  (`Core.withoutDeadCode` takes a list of roots). The wasm backend's own filter already kept them, but when the two
  branches were merged, `emitFor` cut them away first. The export wrappers then found no global for the function,
  read global 0 (an `i64`) instead, and wasmtime refused the component (`export:area`, "expected anyref, found i64").
- **When:** After partial evaluation, so a definition that became a constant no longer keeps the definitions it was
  computed from. `forgc check`, `forgc core`, the compile-time tests and `Syntax.expand` still see every definition,
  and a module without `main` is still `NO MAIN`.
- **Why:** Most of a library is not used by a given program. On .NET `Barrier` goes from 37 888 to 4 096 bytes and
  `Calculator` from 105 984 to 53 760.
- **Not yet:** Unused `let` bindings and branches inside a definition stay, and so do unused parts of the wasm runtime.
- **Tests:** `tests/programs/deadcode` has an unused definition with a .NET import. It builds and runs on .NET,
  wasmtime and Node, and its .NET assembly has no trace of the unused definition.

### Test folders (milestone 6)
- `tests = ["tests"]` in `Project.forg` (§13.1). `Packages.open` lists the folders of the root project only, and
  `Forgc.runTargets` puts the files in `Workspace.testFiles` for a whole-project `check` or `build`, together with
  `Workspace.codeFolder`.
- `Modules.loadProgramRoot` visits the test files after the root, as if each were imported under the name of its file.
  `places` also looks in `codeFolder` for an import from a test file.
- A test module can import the root module. The root's names have no module prefix in the program, so in a module
  that imports the root, the renamer drops the root's prefix from qualified names (`Main.greeting` becomes
  `greeting`). The root itself is left alone, so a root called `Process` can still use `Process.args`.
- `build` leaves the test modules out through the dead code removal: `main` does not reach them.
- Every skeleton of `forgc new` has `tests = ["tests"]`, and its tests moved from the main module to a test module in
  `tests/`.
- `forgc run` without a file runs the test folders too, since it builds the program. With `mains`, the folder of the
  code is the folder of the target's program.
- **Tests:** `tests/projects/shapes/tests` (internal modules, the grammar and a package), `tests/projects/shop/tests`
  (the main module; the test folder of the `shapes` package does not run), a build without the test code, and
  `tests/projects/errors/` with `tests-folder-missing`, `tests-outside`, `tests-private` and `failing-test`.

### LLVM backend (milestone 7)
- `forgc build <file> --target llvm --runtime <forg_runtime.c>` writes `<Module>.ll` (textual LLVM IR) and the runtime
  `forg_runtime.c` to the out folder, and links them with clang into the program `<Module>`:
  `clang -O2 <Module>.ll forg_runtime.c -lgc -lgmp -lm -lpthread`. It tries `clang`, then `clang-21` down to `clang-18`.
  `--emit-ll` stops before linking. `--lto` adds `-flto`, so clang optimizes the program and the runtime together and
  inlines the small functions of the runtime (forcing, arithmetic, field access) into the program. It is off unless
  asked for, since a large program links much slower with it. Measured in December 2026: a list of three million
  constructors built and matched went from 2.0 s and 811 MB to 0.63 s and 326 MB, and a loop of 20 million additions
  from 0.20 s to 0.09 s; `forgc` itself links in 64 s instead of 24 s and then checks itself in 18.7 s
  instead of 21.2 s.
  forgc on wasmtime cannot start clang, so it prints the command instead; forgc built
  with `--target wasm --host node` starts it through `node:child_process` and links. Without
  clang the message says what to install: clang, libgc and libgmp (on Ubuntu `clang-21 libgc-dev libgmp-dev`).
- **Code generator** (`compiler/LlvmCodegen.forg`): it reads the same `Core.Program` as the wasm backend and follows its
  structure: a worklist of lambdas, thunks, direct functions and curried steps, closure conversion with
  `Strictness.freeVars`, and the cases of a `match` as tests in order. It only compiles the globals that `main` reaches.
  The Unicode tables of `compiler/UnicodeTables.forg` go into the module as constants.
- **Values** are pointers. An `Int` that fits in 63 bits and a `Bool` are tagged in the pointer (lowest bit 1 for an
  `Int`, `010` for a `Bool`); everything else is an object with a kind in its first word. Closures and thunks keep their
  free variables in the object. Literal strings, floats, constructors without fields, closures without free variables
  and the globals are constants in the module, so they cost nothing at run time.
- **Tail calls:** every forg function uses the `tailcc` convention, and calls in tail position are `tail call`, which
  LLVM guarantees for `tailcc` even when the two functions take a different number of arguments. A call through a
  closure has one signature, `(closure, argument)`. The C runtime calls forg code through small functions in the module
  (`forg_apply`, `forg_enter`), and forg code calls a closure made in C through `forg_ccode` and `forg_cthunk`.
- **Runtime** (`src/Forg.Runtime.Llvm/forg_runtime.c`): C with Boehm GC (conservative, so it needs no help from the
  generated code), GMP for big integers (with its memory in the GC heap), thunks, show, equality, lazy lists, the built-in
  functions and the World graph. The graph is that of the wasm runtime, and its nodes run on several threads when their
  dependencies are done (see "Several threads on LLVM"). Each thread has a 1 GB stack.
  `Int` follows .NET (division truncates, results are as small as possible); `Int.toFloat` and `String.toFloat` round
  correctly; `show` on a `Float` is the shortest form that reads back, with .NET's notation.
- **`--dump-graph`** prints the effect graph in the same text as on wasm.
- **Target files:** a library can have `llvm.forg`. `compiler/Stdio`, `compiler/Loader` and `compiler/Spawn` have one, so
  forgc builds itself as a native program. That forgc checks `compiler/Forgc.forg` in about 12 s with a peak of
  1.7 GB, against 21 s and 1.1 GB on .NET (December 2026). The memory is higher because the collector does not move
  objects.
- **`Process.run`** (dotnet and llvm, §9.1) starts a program. forgc uses it for clang through `compiler/Spawn`, and
  programs use it through `lib/Command`.
- **Starting programs on Node:** `compiler/Spawn` and `lib/Command` have a `wasi.node.forg` that uses `import js`:
  `child_process.spawn` with `stdio: "inherit"`, so the child writes straight to the same stdout and stderr, and then
  `events.once(child, "exit")` for the exit code. A program that cannot start gives `Err` with Node's message (`spawn x
  ENOENT`), and one stopped by a signal gives `Err` too. forgc on Node only reaches files below the folder it runs in
  (the `.mjs` opens `.`), like forgc on wasmtime with `--dir .`.
- **Tests:** `ForgcProcessesOnNode` runs `tests/programs/command.forg` on Node, and builds forgc for Node, which then
  builds and links `tests/programs/barrier.forg` with clang.
- **Tests:** `ForgcPrograms` runs every golden program natively too (a `<name>.llvm.out` replaces `<name>.out`).
  `GraphParity` compares the order of the effects with .NET, and `Bootstrap` checks that the native forgc gives the
  same `Forgc.ll` as forgc on .NET. They are skipped when clang is not installed.

### Deviations on LLVM
- **Not available:** `import dotnet`, `import js`, `import wit`, `Compiled.call`, the DOM, and `simulate` and
  `simulateValue` when the program runs (compile-time tests with `simulate` work, as on wasm). `Http` has no `llvm`
  file yet.
- **Continuations start when the result is there**, as on wasm.
- **One thread per core:** .NET starts a thread for every effect that is ready. Here the others wait for a free thread.
- **Only forgc** has the backend; the F# compiler says that the llvm target is only built by forgc.

### Several threads on LLVM (milestone 7)
Effects that do not depend on each other now run in parallel in native programs too. All of it is in
`src/Forg.Runtime.Llvm/forg_runtime.c`; the generated code is the same as before.

- **Threads:** as many as the cores the program may use. `FORG_THREADS` sets another number, and 1 gives the old
  behavior. A thread that waits for a value, for stdin or for `Process.run` does not count, so another can take over.
- **When a thread is started:** a thread that finishes an effect takes the next one itself, and calls for help only if
  there is more. Pure code can also add effects while it computes. A small watcher looks at the queue every millisecond
  and calls for help if the same effect is still first, so a chain of short effects stays on one thread.
- **Lazy values** have an owner while they are evaluated. Another thread that needs the value waits for it. If threads
  wait for each other in a ring, the program stops with "This value depends on itself", as on one thread.
- **Restarts** of deep evaluations (see "Collapsing lazy chains") are counted per thread.
- **`Ref`:** reads, writes and modifications of one `Ref` run one at a time, in a queue that holds no thread.
- **Cleanups** from `Call.onCancel` are built as an effect of their own, and the call ends after them.
- **Output** is flushed before a thread goes to rest, so text is shown while the program waits for a timer or for input.
  Before, it could stay in the buffer until the program ended.
- **Memory:** the collector has one lock, and four threads that only made objects were slower than one. Each thread
  now has its own store of free objects up to 256 bytes, and fetches up to 256 blocks of 4 kB at a time when there are
  several threads. The heap starts at 32 MB, since the collector's own threads cost more than they give when it runs
  often on little data. A program that makes few objects still uses 14 MB.

  | 8 independent jobs, 4 cores (January 2027) | Before | 1 thread | 2 threads | 4 threads |
  |---|---|---|---|---|
  | `fib 33` | 0.36 s | 0.35 s | 0.18 s | 0.12 s |
  | Build and sum trees | 0.41 s | 0.31 s | 0.22 s | 0.24 s |
  | `map`, `filter` and `foldl` on lists | 1.53 s | 0.85 s | 0.65 s | 0.78 s |
  | Join short strings | 0.42 s | 0.18 s | 0.12 s | 0.10 s |

- **Limit:** programs that mostly make objects gain little from more than two threads, since blocks are still
  handed out under one lock and every thread stops during a collection.
- **Programs without parallel work:** `cheap.forg` went from 3.1 s to 1.7 s, `chains.forg` from 1.5 s to 1.0 s and
  `loops.forg` from 0.12 s to 0.11 s, because of the store of free objects. 200 000 prints in a row went from 0.29 s to
  0.38 s. The native `forgc` takes the same time to check a file.
- **Tests:** `tests/programs/shared.forg` has 24 effects that need the same lazy list and tree, and some programs run ten
  times with 1 and 16 threads.

### Collapsing lazy chains (milestone 7)
A value updated lazily at every step builds one pending computation per step, as in
`{ s | total = mix s.total x }` in a fold: each new `total` holds the record of the step before, whose `total` is
pending too. Forcing the last one used to recurse once per step and ran out of stack: after a few thousand steps on
wasmtime, and after about a million on .NET. Two mechanisms now handle it, without changing what a program computes.

- **Cheap values are computed at once**, so many chains are never built: see "Computing cheap values at once" below.
  - A lazy record counter `{ s | count = s.count + 1 }` over a million steps went from a stack overflow (5.4 s and
    610 MB until the crash on .NET) to 0.5 s and 200 MB, and runs on wasmtime and Node too.
- **Deep forcing restarts closer to the top** (`Thunk` in `src/Forg.Runtime/Values.cs`, `thunkEval`, `thunkRun` and
  `thunkCatching` in `compiler/WasmRuntime.forg`, `forg_force` in `src/Forg.Runtime.Llvm/forg_runtime.c`):
  - Each thread counts how many thunks it is evaluating inside each other. When a thunk would start at depth 10 000
    (1 000 on wasm, whose stack is small), the evaluation stops and unwinds to the thunk at nine tenths of that depth
    (9 000, or 900 on wasm). Every thunk on the way goes back to not evaluated, as after any interrupted evaluation. On
    .NET the evaluation also stops when the stack is nearly full.
  - The catching thunk then evaluates the thunk where it stopped, from its own, shallower place. That one may stop again
    further down, and so on, until the bottom of the chain is reached. Then each value is computed on the way back, and
    finally the catching thunk runs its own code again, which now finds the deep value ready.
  - Nothing is computed that the program did not need: the thunk where it stopped was about to be evaluated anyway. So
    errors and infinite loops show up exactly where they did before. The code of the thunks in the last tenth before the
    limit runs again after a restart, so a long chain costs about one tenth more.
  - The catcher sits near the limit, not at the top, because the outermost thunk is often the code that builds the
    chain (the `foldl`). Restarting there would build a new chain each time. Near the limit, little code runs twice. A
    thunk at depth 0 also catches, for threads with a small stack on .NET.
  - **Effects:** a restart is only allowed when no effect node was made, no simulated event was recorded and no .NET
    method was called since the attempt started, since these would happen again. Otherwise evaluation goes deeper as
    before.
  - **Limits:** a thunk that stops more than four times, which happens when its own code builds a new chain each time,
    runs once more with restarts off, as before this change. More than 100 000 waiting thunks give the error "This value
    is nested too deeply to compute (probably an infinite loop)."
    - **Why:** with only the catching thunk limited (to 100 times), a thunk deeper down that built its own chain made
      `forgc.wasm` restart 1.2 million times in a minute while building itself.
  - On .NET a `catch` block runs while the frames of the exception are still on the stack, so the restart happens after
    the `catch`, and a thunk resets itself in a `finally` rather than with `catch` and rethrow, which made each restart
    quadratic in the depth. On wasm the restart is the exception tag 0 (`throw` and `try_table`); wasmtime now runs with
    `-W …,exceptions=y`. On LLVM it is `setjmp`/`longjmp` with a list of the thunks being evaluated.
  - **The F# compiler's wasm backend** (`src/Forg.Backend.Wasm`, which builds the `WasmOnWasmtime` and `WasmOnNode`
    tests) has the same restart in `thunkEval`, `thunkRun` and `thunkCatching` in `Runtime.fs`, with the same limits,
    exception tag 0 and a `nodeCount` that `newNode` raises. `Wasm.fs` encodes `throw`, `try_table` and the tag
    section. It has no cheap eagerness. Restarts are off in its builds for `--host node` with JavaScript imports, for
    the browser and for components: there threads switch stacks while a thunk is being evaluated, the browser keeps its
    own list of thunks being evaluated, and components run without `exceptions=y`. Those builds evaluate deep chains
    as before.
- **Test:** `tests/programs/chains.forg` (input 300 000) runs a lazy record counter, a record field updated through a
  function, a pair rebuilt in a lazy argument and a chain carried across effects, and never forces a field whose value
  loops forever. It gives the same output on .NET, wasmtime, Node and LLVM. Before, it ran out of stack on wasmtime and
  Node.
- **Measured** (December 2026, a million steps of `{ s | total = mix s.total x }`): .NET 2.0 s and 335 MB (stack overflow
  before), wasmtime 1.3 s, Node 1.0 s, LLVM 0.5 s and 260 MB. forgc building itself on .NET takes the same time as before
  (21.6–22.2 s against 21.8–22.9 s, Release runtime). `forgc.wasm` building itself on wasmtime restarts about 24 000
  times and takes 45–52 s against 47–50 s before, with the same peak memory.

### Local functions as top-level functions (milestone 7)
A function bound by `let` or `where`, such as the `go` of a loop, used to be a thunk around a closure: both were
allocated on every call of the function around it, and each call of `go` went through the general application, one
argument at a time. Only top-level functions were called directly.

- **The pass (`compiler/Lift.forg`):** before the strictness pass, `forgc` moves such a function to the top level. The
  variables it uses from its surroundings become its first parameters, and every call passes them. Functions of the
  same `let` that call each other move together, and each gets the variables the others need.
- **Which functions:** only those that are called with all their arguments everywhere they are used. A function that
  is passed on as a value, or called with too few arguments, stays a closure, since moving it would build a partial
  application at every use.
- **Names:** the new function of `f` is `f$fn1`, `f$fn2`, and so on. `forgc core` prints the program before this pass,
  so it still matches the F# compiler.
- **What it gives:** direct calls, tail calls and strict arguments for local functions on every target, as top-level
  functions already had.
- **Measured** (December 2026, a `where` loop of 20 million steps against the same loop at top level, which takes
  0.66 s on .NET, 1.4 s on wasmtime, 0.45 s on Node and 0.21 s on LLVM): the local loop went from 1.14 s to 0.66 s on
  .NET, from 3.3 s to 1.4 s on wasmtime, from 0.63 s to 0.44 s on Node, and from 1.45 s to 0.21 s on LLVM. `forgc`
  checking itself uses about 5 % less CPU time.

### Shared strings and released lists on wasm (milestone 7)
- **String literals:** a string literal of up to 256 bytes is now one constant per module, as constructor names already
  were. Before, each evaluation of the literal allocated the string and copied its bytes, also in the arms of a `match`
  on strings. Strings are never changed in place, so sharing one is safe. Longer literals are still copied from the
  data of the module.
- **Comparing:** string equality first checks whether both sides are the same string. The test for `Map`, `Set` and
  `Vector` values in `==`, `compare` and `show` compares against shared names instead of allocating five strings.
- **`List.foldl`, `List.length` and `List.sum`** take the list out of their argument array before they walk it. The
  array kept the start of the list alive, so a fold over a lazy list such as `List.range 1 n` held all of it in memory.
- **Measured** (December 2026): a `match` on string literals in a loop of three million steps went from 1.06 s to 0.34 s
  on Node and from 0.90 s to 0.69 s on wasmtime. `List.foldl` over `List.range 1 5000000` went from 1.93 s and 962 MB to
  0.28 s and 87 MB on Node, and from 2.0 s and 1.1 GB to 1.1 s and 118 MB on wasmtime.
- **`show`:** showing a list first collects the text of each element and joins them once, and showing a string counts
  the characters to escape and fills the result once. Before, every element and every byte made a new copy of all the
  text so far. A list of 20 000 records and a string of a million bytes took 47 s on wasmtime and 235 s on Node; they
  now take 0.19 s and 0.25 s (.NET 0.31 s).
- **`wait` in a loop:** the code that runs the second effect of `a wait b` now ends in a tail call. Before, a loop
  such as `step n = Console.print "line" wait step (n - 1)` used one stack frame per step and stopped with "call stack
  exhausted" before 20 000 steps, on wasmtime and on Node. 100 000 steps now take 0.6 s.

### No tiered compilation on .NET (milestone 7)
A program compiled by `forgc` for .NET now has `"System.Runtime.TieredCompilation": false` in its
`runtimeconfig.json`, next to `System.GC.Server`.

- **Why:** with tiers, .NET first compiles a method quickly and without optimizing, and such code keeps every local
  variable alive until the method returns. `main`, and other code that runs once and for a long time, stays in that
  first tier, so it held on to values it no longer needed: a fold over `List.range 1 n` kept the whole list in memory.
  Without tiers every method is optimized the first time it runs.
- **The cost** is start-up time, since optimizing takes longer than the quick compile: a small program starts 15 to 35 ms
  slower, and `forgc` built by itself checks a small program in 0.39 s instead of 0.21 s.
- **To get tiers back** for one run, set the environment variable `DOTNET_TieredCompilation=1`; it wins over the file.
- **Measured** (December 2026): `List.foldl` over `List.range 1 5000000` went from 2.0 s and 536 MB to 0.9 s and 69 MB,
  and `tests/programs/loops.forg` from 0.63 s to 0.38 s. `chains.forg` and `forgc` checking itself take the same time.

### Forcing and small integers in place on LLVM (milestone 7)
Generated LLVM code called the C runtime for every force, addition, subtraction and comparison, and clang cannot
inline across the two files without `--lto`. `forgc` now writes five small functions into each `.ll`, marked
`alwaysinline`, and calls them instead:

- **`forg_force_here`** returns its argument when it is an immediate (a small integer or a boolean) or a heap value
  that is not a thunk, and calls `forg_force` only for a thunk.
- **`forg_add_here` and `forg_sub_here`** compute on the tagged words when both sides are small integers, with
  LLVM's overflow-checked add and subtract, and call `forg_add` or `forg_sub` for anything else or on overflow.
- **`forg_equal_here` and `forg_compare_here`** compare the tagged words when both sides are small integers, and call
  `forg_equal` or `forg_compare` otherwise.
- **Measured** (December 2026, without `--lto`): a loop of 20 million additions went from 0.20 s to 0.04 s, and three
  million constructors built and matched from 2.0 s and 811 MB to 0.66 s and 325 MB. The native `forgc` links in 29 s
  instead of 24 s and checks itself in 18.6 s instead of 21.2 s.

### Threads for effects are reused on .NET (milestone 7)
Every effect on .NET runs as a task on a thread with a 256 MB stack, since the effect may force a deeply nested value.
`BigStack` used to start a new thread for each such task, which cost about 85 microseconds per effect.

- **Now** a thread that has finished its task waits up to a second for the next one. A new task goes to the thread that
  became idle last, and a new thread is started only when none is idle. So a task still never waits behind another
  task, and effects overlap as before.
- **Measured** (December 2026): 200 000 `Console.print` chained with `wait` took 17 s and now take 1.1 s (LLVM 0.3 s,
  wasmtime and Node 0.6 s for 100 000).
- **Checked:** `parallel`, `barrier`, `wait`, `continuations`, `callbacks`, `contention`, `timeouts`, `events`, `clock`,
  `process` and `trycatch` in `tests/programs` gave their golden output in 20 runs each.

### Simpler lets (milestone 7)
Every `let` binding that the strictness pass did not force became a thunk on all three targets, also when it was
never used, only renamed a value, or built a constructor or a function. `compiler/Simplify.forg` runs after the
strictness pass and rewrites each `let`:

- **Unused bindings** are removed, and so are bindings that only other unused bindings use.
- **A binding that is a copy** (a variable from outside the `let`, an integer, a boolean, a top-level name or a
  constructor without fields) is removed, and its uses get the value.
- **A binding that builds a value** (a constructor with fields, a function, a string or a float) is built at once
  instead of through a thunk. Building it evaluates none of its fields, so nothing more is computed than before. This
  is only done when no binding of the same `let` uses it and it uses none of them, because the bindings of a `let` may
  refer to each other and those built at once are made in order.
- `forgc core` prints the program before this pass, so it still matches the F# compiler.
- **Measured** (December 2026, a function with five such bindings called five million times): .NET 1.17 s to 0.81 s,
  wasmtime 2.56 s to 1.33 s, Node 0.54 s to 0.37 s, LLVM 1.31 s to 0.60 s. `forgc` checking itself takes the same time.

### Inlining small functions (milestone 7)
`compiler/Inline.forg` runs first of the optimizing passes, before local functions are moved and before strictness.

- **Inlining:** a call of a top-level function with all its arguments is replaced by the body of the function, with
  the arguments bound by a `let`, when the body has at most 16 nodes and does not call the function itself. The copy
  gets new variable numbers. Calls inside a copied body are not looked at again, so two small functions that call
  each other cannot grow without end.
- **Cleaning up** what that leaves:
  - a function applied where it is written becomes a `let`, which also covers constructors, since a constructor with
    fields is such a function;
  - a `let` inside the value of a binding moves out to the `let` around it;
  - a binding used once, and not inside a function, is put where it is used;
  - a `match` or a field access on a value known to be a certain constructor picks the case or the field while
    compiling, also through a `let`-bound variable;
  - a `match` on an `if` whose two branches give constructors moves into both branches, when its cases are small.
- **Laziness is kept:** arguments stay lazy bindings, a binding is only moved when it is used once outside any
  function, and the arguments of a known constructor are named first, so nothing is computed twice or earlier.
- `forgc core` prints the program before this pass.
- **Measured** (December 2026): a loop of ten million steps that calls four small functions, building a record and
  a `Maybe` on the way, went from 1.72 s to 1.14 s on .NET, 2.92 s to 2.01 s on wasmtime, 0.78 s to 0.51 s on Node and
  2.30 s to 0.49 s on LLVM. The loop with five `let` bindings above went on to 0.48 s, 0.56 s, 0.28 s and 0.02 s.
  `forgc` built with it is 1 % larger and checks itself in the same time.

### Computing cheap values at once (milestone 7)
Where the code generators would make a thunk, they first ask `compiler/Cost.forg` whether the expression is cheap. If
it is, the program looks at the values the expression needs when it gets there. If they are all evaluated already, the
result is computed on the spot and no thunk is made. Otherwise the thunk is made as before.

- **The rule:** this never changes what a program computes. A cheap expression cannot fail, cannot loop and never
  evaluates a pending value. The answer comes from the shape of the expression alone, not from running or timing
  anything, so a build always gives the same bytes.
- **What is cheap**, up to 32 nodes in all:
  - `+`, `-`, `*`, `==`, `!=`, `<`, `<=`, `>` and `>=`, also inside each other, on variables, literals and fields of
    variables. The variables and fields must be evaluated numbers, strings or booleans.
  - `if` with such a condition. Only what the condition needs must be ready. Each branch must be cheap itself, or a
    value that is already there or only has to be built: a variable, a field, a literal, a function or a constructor.
  - `match` on a variable, a field or a cheap expression, with branches as for `if`. The patterns may not look inside
    a field, since that would evaluate the field.
  - `let` with cheap bindings and a cheap body, and a field of a variable.
  - A record update of a variable or a field, `{ s | … }`. Only the record itself must be evaluated. The new fields are
    asked about on their own, and become thunks if they are not cheap.
- **What is never cheap:** a function call (except to a quick function, see "Knowing which functions are quick" below),
  a built-in function, `/` and `%` (an error would show up too early), string interpolation, and anything on `World`.
  Small functions are covered anyway, because `compiler/Inline.forg` has put their bodies in place first. So is a `!`
  inside a branch: it would run too early.
- **Branches** are asked about again where they stand. When the condition is ready but a branch is not, only the branch
  becomes a thunk.
- **`let`:** `compiler/Simplify.forg` moves a cheap binding that no other binding of its `let` uses into a `let` of its
  own, and that one is computed at once too. Bindings that refer to each other stay together as thunks.
- **How the backends share it:** `Cost.early` gives the values to check and the expression with those values replaced by
  new local variables. Their numbers are negative, and a negative variable is known to be ready, so a value is checked
  once (see "Knowing which values are ready" below). The checks are `Prims.Settled` and `Prims.Evaluated` on .NET,
  `settled` and `evaluated` on wasm, and `forg_settled` and `forg_evaluated` on LLVM.
- **Limits:** a multiplication of very large integers counts as cheap, as it did before. The F# compiler does not have
  this pass.
- **Test:** `tests/programs/cheap.forg` has a loop for each form, and values that loop forever if they are evaluated too
  early. The rules themselves have tests in `Cost.forg`.
- **Measured** (December 2026, compared with only single operations being cheap):

  | Program | .NET | wasmtime | Node | LLVM |
  |---|---|---|---|---|
  | `chains.forg` | 2.5 s → 0.8 s | 1.7 s → 1.0 s | 2.1 s → 1.2 s | 1.6 s → 1.3 s |
  | `cheap.forg` | 4.9 s → 1.9 s | 3.1 s → 1.9 s | 4.2 s → 2.0 s | 1.8 s → 1.8 s |
  | `loops.forg` | 0.5 s | 0.4 s | 0.2 s | 0.1 s |

  `loops.forg` is unchanged, since its arguments were strict already. On LLVM `cheap.forg` spends its time in the garbage
  collector, on a field that is never ready and so builds a long chain; without that field it went from 1.8 s to 0.65 s.
  `forgc` checking itself on .NET went from 33 s to 31 s, and `forgc` is 0.5 % larger.

### Knowing which values are ready (milestone 7)
`compiler/Ready.forg` works out which variables always hold an evaluated value, so that the program neither checks nor
forces them. It runs on the whole program after dead code is removed.

- **Three states:** *scalar* (an evaluated number, string or boolean), *evaluated* (not a thunk) and *unknown*.
- **Where the knowledge comes from:**
  - a parameter is as ready as the least ready argument at any call. A function that is passed on as a value, `main`
    and everything that is exported can be called with anything, so their parameters are unknown;
  - a variable in a pattern is as ready as that field is wherever the constructor is built. Constructors that the
    runtime builds too (`Just`, `Cons`, …) and records are unknown. No fields are tracked in a program with exports, or
    with foreign imports on another target than .NET;
  - what a function returns, once it is forced;
  - what has just been forced: after `if x > 0` or `match x`, or a `let` whose value is computed at once, the variable
    is ready in the code that follows. That code uses a new variable for the forced value.
- **How it is solved:** it starts by assuming that everything is ready and weakens that until nothing changes. A function
  is looked at again only when something it depends on has changed.
- **How it is written down:** variable `v` becomes `-2v - 1` when it is scalar and `-2v - 2` when it is evaluated
  (`Core.scalarVar`, `Core.evaluatedVar`), so the code generators need no table.
- **Types help:** an operand of `+`, `-` or `*`, or of a comparison with a literal, is a number or string by its type, so
  `Cost.forg` only asks whether it is evaluated. For `==` between two variables it must still see that they are scalar.
- **No double forcing on .NET:** the generated code forced the operands of `+`, `==` and so on, and then `Prims.Add` and
  the others forced them again. Now only `Prims` does.
- **Counted** (December 2026, `forgc` on .NET checking itself, with counters in a copy of the runtime):

  | | Before | Without double forcing | With the analysis |
  |---|---|---|---|
  | Checks whether a value is ready | 95 million | 96 million | 37 million |
  | Forcing a value that is no thunk | 1273 million | 895 million | 866 million |
  | Forcing a thunk that is done | 187 million | 188 million | 158 million |
  | Thunks made | 74 million | 74 million | 75 million |

- **Measured:** `forgc` checking itself went from about 23 s to 21 s. Nearly all of that is the double forcing. The
  analysis itself gives between 0 and 3 %, which is close to the noise, since a check that succeeds costs very little.
  It takes 2 to 3 s of the 34 s it takes to build `forgc`. `chains.forg`, `cheap.forg` and `loops.forg` take the same
  time on wasmtime, Node and LLVM as before.
- **What the count says:** the checks were never the expensive part. The 75 million thunks are, and four of five are
  evaluated in the end. Making fewer of them needs strictness inside records and constructors, and numbers without
  objects need to know what is a number, which this analysis tells.
- **Test:** `tests/programs/ready.forg` calls the same functions and builds the same constructors with ready values and
  with values that loop forever. `Ready.forg` has tests for parameters.

### Making fewer thunks (milestone 7)
The thunks were counted by the place that makes them (December 2026, `forgc` on .NET checking itself, one thunk in 97
sampled). Of 75 million:

| What is delayed | Share | Evaluated in the end |
|---|---|---|
| A call to a known function | 47 % | 71 % |
| A record update | 14 % | 96 % |
| An element of `++` on lists, made by the runtime | 10 % | 99 % |
| `List.cons` | 7 % | 95 % |
| A field that was not ready | 5 % | 61 % |

Three changes follow from it:

- **What a needed binding needs is needed too** (`compiler/Strictness.forg` and `src/Forg.Core/Strictness.fs`). In
  `let c = double b in if c > a then c else a` the pass saw that `c` is needed, but not that `b` is, so `b` was passed as
  a thunk. It goes through the bindings from the last to the first. A binding that is needed by an earlier one in the
  same `let` can be missed, which only costs a thunk.
- **`List.cons a b` builds a cell** (`compiler/Simplify.forg`). It becomes the same constructor as in `[a, ...b]`, which
  needs no thunk. A `List.cons` with one argument is still a function.
- **A record update is cheap** when the record is evaluated (see "Computing cheap values at once").

- **Measured:** `forgc` checking itself makes 52 million thunks instead of 75 million, and takes 18.3 s instead of
  19.9 s. `forgc` builds itself in 28.8 s instead of 30.8 s and is 0.2 % larger. `built.forg` went from 1.05 s to 0.54 s
  on .NET, 1.05 s to 0.81 s on wasmtime, 1.35 s to 1.11 s on Node and 0.89 s to 0.49 s on LLVM. `cheap.forg` and
  `chains.forg` take the same time as before.
- **Strictness inside constructors** was considered and not built. After these changes, fields that were evaluated at
  least 99 % of the time are about 8 % of the thunks, and that is an upper bound. Most other fields must be lazy: the
  parser builds many error messages that nobody reads. Elements of `++` were then the largest single source, see below.
- **Test:** `tests/programs/built.forg` has each of the three forms, with values that loop forever where they must not be
  evaluated, and a list that contains itself. `Strictness.forg` and `Cost.forg` have tests for the rules.

### Copying more of a list at once in `++` (milestone 7)
`xs ++ ys` on lists built one cell and a thunk for the rest, so every element of `xs` cost a thunk. Now it copies several
cells at once, in `Prims.AppendList` on .NET, `appendList` and `appendCells` in `compiler/WasmRuntime.forg`, and
`appendList` in `src/Forg.Runtime.Llvm/forg_runtime.c`:

- **It never evaluates more than before.** It only goes on while the rest of `xs` is already evaluated. When it is not,
  the rest becomes a thunk. When `xs` ends, `ys` is put last as it is, evaluated or not. So `[1, 2] ++ forever n` still
  gives its first two elements.
- **The size grows.** The first piece is at most 4 cells, and each piece after that at most twice as large as the one
  before, up to 32. Lists of up to 4 elements need no thunk at all.
  - **Why not 32 at once:** a loop that only looks at the first element of `xs ++ [n]`, where `xs` has 100 elements, was
    then 5 to 11 times slower.
- **Limits:** that loop is still 1.4 to 2 times slower than with one cell at a time. The F# compiler's wasm runtime still
  copies one cell at a time.
- **Measured** (December 2026): `forgc` checking itself makes 45 million thunks instead of 52 million, and takes 18.1 s
  instead of 19.0 s. Appends are 1 % of the thunks, not 14 %.

  | Program | .NET | wasmtime | Node | LLVM |
  |---|---|---|---|---|
  | `append.forg` | 0.59 s → 0.35 s | 0.76 s → 0.33 s | 0.85 s → 0.38 s | 0.48 s → 0.19 s |
  | Only the first element, 3 million times | 0.39 s → 0.56 s | 0.45 s → 0.70 s | 0.16 s → 0.22 s | 0.74 s → 1.49 s |

- **Test:** `tests/programs/append.forg` has lists around each size where a piece ends, lists without an end on both
  sides, a rest that loops forever and a list appended to itself.

### Knowing which functions are quick (milestone 7)
After the changes above, 68 % of the remaining thunks were calls to known functions. Many of those do almost nothing:
`ret x = State (s -> …)` and `andThen f c = State (s -> …)` only build a value, so the thunk cost more than the call.
`compiler/Quick.forg` makes a summary of each global function and marks the calls that can be computed at once. It runs
last, after `compiler/Ready.forg`.

- **A quick function** is sure to finish in a few steps without failing. Its body only has literals, variables,
  constructors, functions, record updates, `if`, `match` with flat patterns, `let`, the operations that are cheap in
  `Cost.forg`, and full calls to functions that are quick already, 32 steps in all. What it delays does not count,
  except for quick calls inside it.
- **The summary** also says which parameters must be evaluated first: those that it computes with, chooses on or opens.
  A function that needs more than that, such as a field of a parameter, is not quick.
- **How it is used:** a full call to a quick function where a thunk would be made becomes `Core.CQuick needs call`.
  `Cost.early` treats it as cheap: if the arguments it needs are evaluated when the program gets there, the call is made
  at once, otherwise the thunk is made as before. The code generators only see an ordinary call.
- **Recursion:** `from n = List.cons n (from (n + 1))` only builds a cell, but if the call inside it ran at once it
  would never end. So each quick function gets a number when it is found, and the body of a quick function only marks
  calls to functions with a lower number. A function inside the body runs later and may mark all of them.
- **Measured** (December 2026), compared with the version before:
  - `forgc` checking itself makes 35 million thunks instead of 45 million, and builds itself in 28.3 s instead of 29.6 s,
    with the new pass included. Checking takes about 1 % less time, which is within the noise. `forgc` is 6 % smaller,
    because a call that needs nothing has no thunk code.
  - A state monad written as above: .NET 0.46 s to 0.39 s, wasmtime 0.66 s to 0.51 s, Node 0.19 s to 0.15 s and LLVM
    1.98 s to 1.71 s.
- **Limits:** local functions and built-in functions are never quick. Nor are functions that only recurse a little, such
  as `Map.get`, since how much is not known. Comparing two values of unknown type is not quick either, since they can be
  large.
- **Tried and not kept:** taking `let` bindings apart again after this pass, and `&&` and `||` in conditions. Neither
  changed the number of thunks by more than 0.1 %.
- **Test:** `tests/programs/quick.forg` has functions that build endless values, call each other, divide and get values
  that loop forever. `Quick.forg` and `Cost.forg` have tests for the rules.

### A smaller table of shared integers on .NET (milestone 7)
`Prims.IntOf` shares the objects of small integers, so that they are made only once. The table went from -1024 up to
262143, and now stops at 16383.

- **Why:** a large table does not fit in the processor's cache. A loop on numbers spread up to 200 000 took 92 ns a round
  with the old table and 26 ns with the new one.
- **Measured** (December 2026): `loops.forg` 0.42 s to 0.36 s, `cheap.forg` 1.68 s to 1.52 s, `chains.forg` 0.68 s to
  0.63 s, `append.forg` 0.41 s to 0.38 s and `built.forg` 0.95 s to 0.83 s. `forgc` checking itself takes the same time
  and memory.
- **Wasm keeps the old size:** there a smaller table made some programs faster and others slower.
- **Next:** `docs/plans/machine-integers.md` has the plan for loops that use no number objects at all.

### Small integers in place on .NET (milestone 7)
`+`, `-` and the comparisons in `Prims` first check whether both sides are evaluated 64-bit integers, and .NET puts that
check and the operation in place. Everything else is a call as before: pending values, floats, strings, large integers, and
results that do not fit in 64 bits.

- **Measured** (January 2027): `forgc` checks itself in 20.8 s instead of 21.9 s, with the same memory. `loops.forg` takes
  0.30 s instead of 0.35 s. `cheap.forg`, `chains.forg`, `append.forg` and `built.forg` are within 0.03 s of before.
- **Other targets:** LLVM already did this. Wasm is unchanged.
- **Tests:** `limits.forg` adds, subtracts and compares the numbers around the largest and smallest 64-bit integer.

### A quick check for thunks on .NET (milestone 7)
`Thunk.Force` is called for nearly every value that is used, and first has to see whether the value is a thunk. `Thunk` has
subclasses, so `is Thunk` made .NET search through the base classes of the value. This was 16 % of the processor time when
`forgc` checked itself.

- **Now** `Force` first looks for the two most common values, 64-bit integers and constructors with two fields, and .NET
  puts that check in place. Otherwise the type is compared with the five thunk types, one by one.
- **A new kind of thunk** must be added to `Thunk.HasThunkType`. If not, it is treated as a finished value. A test fails
  when a kind is not tested.
- **Measured** (January 2027): `forgc` checks itself in 20.1 s instead of 21.6 s. The small test programs are within 0.05 s
  of before.

### Long chains of pending values in a loop on .NET (milestone 7)
A value that waits for another, which waits for a third, and so on, was computed by recursion. At depth 10 000 the runtime
threw an exception to start again closer to the top (see "Collapsing lazy chains"), and exceptions are slow on .NET: 581 of
them took 1.2 of the 2.0 seconds of `cheap.forg`.

- **`compiler/Needs.forg`** finds what a thunk always needs: a variable, or a field of one (`c.total`, `o.inner.total`). Both
  sides of a sum are needed, but a branch counts only when every branch needs the same. Arguments of a function count when
  strictness analysis has marked them as forced. What is stored in a constructor or a record does not count.
- **The list follows the code of the thunk**, as a string that is the target of its delegate: for each need, the number of
  fields, the slot in the thunk, and the fields. So a thunk takes no more memory than before.
- **From depth 100** `Thunk.Run` first looks for a needed value that is pending, and then for one that it needs, and so on.
  They wait in a stack on the heap and are computed from the bottom up, each one without going deeper.
- **Nothing is computed that the program did not need**, since the thunk that waits cannot finish without it. When several
  needed values fail, another one than before may fail first.
- **Everything else works as before**, with recursion and restarts: chains where the next value is not always needed, or is
  behind a function call. Values that depend on themselves give the same error.
- **Measured** (January 2027): `cheap.forg` 2.2 s to 0.9 s, `built.forg` 1.2 s to 0.4 s, `needed.forg` 5.6 s to 1.6 s.
  `forgc` checks itself in the same time, and its file is 1 % larger.
- **Wasm and LLVM** still use recursion and restarts.
- **Tests:** `needed.forg` has chains through fields, nested fields, names, branches and constructors, and chains where a
  value that loops forever must not be computed. `Needs.forg` has tests for the rules.

### Fewer objects for lists on .NET (milestone 7)
- **Lazy lists from the library:** each element of `List.range`, `List.map`, `List.filter`, `List.take` and `List.scan`, and
  each piece of a chunked `++`, had a thunk with a C# lambda, which is two more objects of about 100 bytes together. Now
  they use `Thunk2` and `Thunk3` with code that is shared, as compiled programs do. `List.range` counts with 64-bit
  integers when both ends fit.
- **Functions of two arguments:** `List.foldl` and `List.scan` give their function two arguments at a time, but a closure
  takes one, so each element made one more closure. When the function is written in the call, or is the name of a
  top-level function with two parameters, `compiler/CilCodegen.forg` makes a `Closure2`, whose method takes both.
- **Not covered:** functions that are given to other functions, such as your own `fold`, still take one argument at a time.
- **Measured** (January 2027): `cheap.forg` uses 322 MB instead of 449 MB and takes 0.70 s instead of 0.85 s, `chains.forg`
  330 MB instead of 503 MB and 0.57 s instead of 0.69 s, and `loops.forg` 231 MB instead of 327 MB and 0.31 s instead of
  0.35 s. `forgc` checks itself in the same time.
- **Test:** `lists.forg` has the ends of `List.range` around the largest 64-bit integer, lists that are only partly used,
  and folds with functions that are captured, named, partly given, or give a function back.

### Closures in one object on .NET (milestone 7)
- **One object:** a closure was a `Closure` and an array with the values it captured. Now `Closure1` to `Closure3` have the
  values in fields, as thunks do, and only `ClosureN` has an array. Of the closures `forgc` makes when it checks itself,
  97 % capture at most three values.
- **Calling:** every `Fn` has its code in `Code`, which takes the function itself and the argument. The delegates are
  closed over an unused string, because .NET calls a static method faster that way than through an open delegate.
- **Code that doubled:** a call in tail position had one path for closures and one for functions from the library, and both
  paths contained the argument. When the argument was a function with such a call inside, the code doubled for each level:
  12 nested functions gave a file of 8.5 MB. Now there is one path, and the same program is 11 kB.
- **Both compilers:** the F# compiler makes the same closures, since the first `forgc` runs on the same runtime.
- **Measured** (January 2027): `forgc` allocates 12.3 GB instead of 13.3 GB when it checks itself, takes about 7 % less time,
  and its file is 5 % smaller. A program that mostly makes and calls closures allocates 16 % less and takes about 7 % less
  time. `loops`, `cheap`, `chains`, `append`, `built` and `needed` make few closures and take the same time.
- **Tests:** `closures.forg` captures up to six values and gives functions some of their arguments, and `nested.forg` has
  24 nested functions.

### Loops on plain numbers on .NET (milestone 7)
- **What:** a function that calls itself in tail position and computes an integer for the next round gets a second method,
  where its integer parameters are 64-bit numbers in local variables and the next round is a jump. `compiler/Integers.forg`
  finds the integers, `compiler/Rounds.forg` plans the rounds, and `compiler/CilCodegen.forg` writes the code.
- **Numbers that do not fit:** the method starts with objects, and hands over to the ordinary method when an argument is not
  a 64-bit number. When a result in a round is too large, it gives up and calls the ordinary method with the parameters
  from the start of the round, which then computes the round with numbers of any size.
- **Nothing large is computed twice:** giving up is only allowed before the first function call in a round. After that,
  only the arguments of the next round are computed again, with objects.
- **Numbers as objects:** where a number is stored, returned or given to another function, the object is made once per
  round, and only if it is needed.
- **`/` and `%`:** they give a `Result`, but when it is opened at once (`match n / 2 [ Ok h -> h; Err _ -> 0 ]`) or compared
  (`n % 2 == Ok 0`), the loop uses the number inside and makes no `Ok`. It gives up when the divisor is 0 or -1, so the
  ordinary method takes care of `Err` and of the smallest 64-bit number divided by -1.
- **Meaning:** only `+`, `-`, `*`, `/`, `%`, comparisons and choices between them are computed before it is known that they are
  needed. They cannot fail or go on forever, and a value that is still pending is never forced for them.
- **Not covered:** a `Result` that is stored or returned, functions that call each other, and results.
- **Measured** (January 2027, with about 0.1 s to start): 50 million rounds of a sum take 0.18 s instead of 1.33 s, counting
  down 0.15 s instead of 0.71 s, and two loops inside each other 0.18 s instead of 0.82 s. The longest Collatz
  sequence up to 150,000 takes 0.19 s instead of 1.86 s, and primes up to 150,000 0.14 s instead of 0.54 s. They make no objects. A loop on
  numbers that are always too large takes the same time as before. `loops.forg` takes 0.26 s instead of 0.42 s, and `forgc`
  the same time, with a file that is 2.8 % larger.
- **`chains.forg` takes about 5 % more time**, although each part of it alone is as fast or faster. Its last part used to
  make objects, which moved the first garbage collection to a moment with little live data. Without that part, the old
  version has the same long pause.
- **Tests:** `integers.forg` passes the limits in the first, a middle and the last round, in both directions, and
  `division.forg` has divisors that pass 0 and -1, and negative numbers.

### Loops on plain numbers on wasm (milestone 7)
- **What:** the same loops as on .NET, from the same plan in `compiler/Rounds.forg`. `compiler/WasmCodegen.forg` writes
  them with `i64` locals in a `loop`. The ordinary function is called `<name>$ordinary`.
- **Giving up:** the loop is inside a block, and a number that does not fit leaves that block. The code after it calls
  the ordinary function with the parameters from the start of the round.
- **Limits:** `+` and `-` are checked by their signs, or by one comparison when the right side is a constant. Two
  factors that fit in 32 bits need no more checks; others are checked by dividing the product (`mulFits` in
  `compiler/WasmRuntime.forg`).
- **Measured** (January 2027, including the start):

  | | wasmtime before | wasmtime | Node before | Node |
  |---|---|---|---|---|
  | Sum, 10 million rounds | 0.88 s | 0.02 s | 0.33 s | 0.07 s |
  | Counting down, 10 million rounds | 0.52 s | 0.02 s | 0.24 s | 0.07 s |
  | Longest Collatz sequence, to 50,000 | 1.07 s | 0.03 s | 0.51 s | 0.07 s |
  | Primes by division, to 100,000 | 0.53 s | 0.02 s | 0.24 s | 0.07 s |
  | Two loops inside each other, 2000 x 2000 | 0.43 s | 0.02 s | 0.24 s | 0.05 s |
  | `loops.forg`, 1 million | 0.39 s | 0.22 s | 0.20 s | 0.14 s |

  `cheap.forg` takes the same time, and `chains.forg` the same or slightly less. The wasm files of these programs are
  1 to 4 % larger, and `forgc` 1.3 %.
- **Tests:** `limits.forg` computes `+`, `-`, `*`, `/` and `%` in loops for pairs of numbers around 0, 32 bits and 64
  bits. The expected output comes from Python. `integers.forg` and `division.forg` also run on wasm.

### Results as plain numbers (milestone 7)
- **What:** a function that gives an integer and uses its own result in a computation, such as `fib`, gets a version that
  takes its integers as `i64` and gives two results: a number, and an object that is only set when the number does not fit
  in 64 bits. `compiler/Results.forg` plans the function without knowing the target. `compiler/WasmCodegen.forg`
  writes three functions: `<name>$direct`, which others call, `<name>$number`, and `<name>$ordinary` for arguments that do
  not fit. `compiler/CilCodegen.forg` writes the same three methods (`$e`, `$r` and `$d`); there the object is a `ref`
  parameter. LLVM: see "Plain numbers on LLVM".
- **Large numbers:** when a result does not fit, the computation goes on with objects from there. Nothing is computed
  twice, also when a function calls itself several times.
- **`/` and `%`** with a literal that is not 0 or -1 use the number inside `Ok` when it is opened or compared at once.
- **Only the result has to be an integer:** a function that counts in a tree or a list makes no object for the count.
- **Tail calls:** a function that ends with a call to another function stays as it is, since such a call must not use the
  stack. For the same reason the ordinary version stays in itself when it ends with a call to itself.
- **Lazy arguments** that are not known to be needed are still passed as objects. Integers are found from how they are
  used, not from type annotations (`compiler/Integers.forg`).
- **Not covered:** functions that only call each other.
- **Measured** (January 2027, including the start):

  | | wasmtime before | wasmtime | Node before | Node |
  |---|---|---|---|---|
  | `fib 36` | 1.89 s | 0.14 s | 0.99 s | 0.16 s |
  | `choose 28 11` | 2.64 s | 0.17 s | 1.31 s | 0.16 s |
  | Sum without an accumulator, 20 million calls | 1.32 s | 0.27 s | 0.63 s | 0.13 s |
  | Size of a tree, 2.6 million nodes | 0.59 s | 0.53 s | 0.38 s | 0.39 s |

  | | .NET before | .NET |
  |---|---|---|
  | `fib 36` | 0.55 s | 0.33 s |
  | `choose 28 11` | 0.61 s | 0.32 s |
  | Sum without an accumulator, 20 million calls | 0.81 s | 0.43 s |
  | Sum that is 4 million calls deep | 3.38 s | 0.37 s |
  | Sum of a tree, 100 times 131,071 numbers | 1.08 s | 0.71 s |

  The start takes about 0.14 s of the time on .NET.
- **Depth on .NET:** a sum can go 4.2 million calls deep instead of 8.4 million.
- **Depth on Node:** each call uses more of the stack. A sum can go about 9,300 calls deep instead of 11,900, and the
  length of a list 9,200 instead of 10,900. On wasmtime the depth is the same as before.
- **Tests:** `results.forg`, with expected output from Python: results and arguments that pass 64 bits, trees, lazy
  arguments that never end, and a million tail calls that go back and forth across the limit.

### Plain numbers on LLVM (milestone 7)
Small integers never had an object on LLVM, but each step still checked and unpacked them, and `*`, `/` and `%` called
the C runtime. `/` and `%` also made a `Result`. The plans of `compiler/Rounds.forg` (loops) and
`compiler/Results.forg` (results) are now used here too, in `compiler/LlvmCodegen.forg`.

- **Loops** become `<name>$rounds`, which takes `i64` for its integers and ends with a tail call to itself. LLVM turns that
  into a loop. When a number does not fit, it goes on in `<name>$ordinary`.
- **Results** become `<name>$number`, which gives `%Number`: an `i64` and a pointer in two registers. The pointer is only
  set when the number does not fit in 64 bits.
- **Small functions** for arithmetic, comparison, boxing and unboxing are written into each `.ll` and marked
  `alwaysinline`. Checks that are not needed are left to LLVM to remove.
- **63 and 64 bits:** an integer in a pointer has 63 bits, and a plain number has 64. Numbers between are big integers
  outside these functions. Arguments of that size start in the ordinary version.
- **Measured** (processor time, January 2027):

  | | Before | Now | .NET | C with overflow checks |
  |---|---|---|---|---|
  | `fib 36` | 0.18 s | 0.09 s | | |
  | `choose 28 11` | 0.18 s | 0.10 s | | |
  | Collatz to 300 000 | 1.05 s | 0.14 s | 0.29 s | 0.10 s |
  | Primes to 400 000 | 1.29 s | 0.06 s | 0.22 s | 0.04 s |
  | `*`, `+` and `%`, 20 million rounds | 0.54 s | 0.11 s | 0.26 s | 0.11 s |
  | Sum, 100 million rounds | 0.10 s | 0.06 s | 0.25 s | 0.04 s |

  The native `forgc` checks a file about 8 % faster. The depth of the stack is the same as before.
- **Tests:** `borders.forg` has loops and results around 62, 63 and 64 bits, with the same answers from Python.

### Bytes for what forgc writes, and numbered stores (milestone 7)
- **`File.write :: String -> Bytes -> World -> World`** writes a `Bytes` value to a file in one step. `forgc` builds
  the .NET image and the wasm module from `Bytes` chunks that are joined once (`Bytes.concat`), and writes them with
  `File.write`. Before, both were lists with one cell per byte that were appended, measured and copied several times:
  - `compiler/Pe.forg`: the metadata streams, the method bodies and the headers are `Bytes`;
  - `compiler/Cil.forg`: a method body is packed when the method is finished;
  - `compiler/Wasm.forg`: every section and every function body is packed (`Wasm.encoded`; `Wasm.encode` still gives
    the list, for the component writer).
  `Bytes.concat` now also exists on LLVM, since the native `forgc` needs it.
- **`compiler/Cells.forg`** is a store for values with the keys 0, 1, 2, …: a tree with eight branches per level, so a
  lookup or a change takes no comparisons and no rebalancing. The compile-time evaluator keeps its cells in it and the
  unifier its type variables; both used a `Map` before.
- **Compiled tests only for .NET programs:** a test that the evaluator cannot run is run as compiled code (see "Tests
  that call .NET"). For a program built for another target such a test calls JavaScript, so it is not run and the
  warning `TEST NOT RUN` stays; before, `forgc` tried to run it on .NET and the test crashed.
- **How it was found:** `perf` needs root on the development machine and the .NET sampling profiler points at the
  wrong functions for lazy code, so `forgc` was built with `--target llvm --emit-ll`, linked with `clang -pg`, and
  profiled with `gprof`. That profile only sees time in the program itself, not in the garbage collector.
- **Measured** (December 2026, `forgc` on .NET working on its own source): `check` went from 19.0 s to 15.5 s,
  building for .NET from 28.5 s and 2.6 GB to 23.2 s and 2.0 GB, and building for wasm from 30.1 s and 4.1 GB to
  25.8 s and about 3 GB. The files written are the same byte for byte.
- **Left as it is:** the compile-time evaluator runs about a million steps per second and never frees a cell, so a
  test that builds a `Map` of 6,000 entries takes 13 s and 1.7 GB (19 s and 2.7 GB before `Cells`). Computing the
  constants of `forgc` takes about 3 s of a `check` and its tests 1.4 s. The parser is limited by what its combinators
  allocate (4 s for 550 kB). Both need another design, not a faster store.
