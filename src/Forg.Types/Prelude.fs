/// Types of the built-in functions. These must agree with Forg.Runtime/Builtins.cs.
/// They come in two lists: `core` (every target) and `targetOnly` (some targets).
module Forg.Prelude

/// The platforms forg compiles for.
type Target =
    | DotNet
    | Wasi
    | Browser

    member t.Name =
        match t with
        | DotNet -> "dotnet"
        | Wasi -> "wasi"
        | Browser -> "browser"

    static member All = [ DotNet; Wasi; Browser ]

    /// `wasm` is accepted for `wasi`, the target the wasm backend builds for.
    static member Parse(name: string) =
        if name = "wasm" then Some Wasi else Target.All |> List.tryFind (fun t -> t.Name = name)

/// Built-in functions that exist on every target. Programs that only use these run anywhere.
let core =
    [ // effects every host can do
      "Console.print", "String -> World -> World"
      "Time.sleep", "Int -> World -> World"
      "Ref.new", "a -> (Ref<a> -> World -> World) -> World -> World"
      "Ref.read", "Ref<a> -> (a -> World -> World) -> World -> World"
      "Ref.write", "Ref<a> -> a -> World -> World"
      "Ref.modify", "Ref<a> -> (a -> a) -> (a -> World -> World) -> World -> World"
      "simulate", "List<String> -> (World -> World) -> List<Event>"
      // pure
      "show", "a -> String"
      "String.length", "String -> Int"
      "String.trim", "String -> String"
      "String.toUpper", "String -> String"
      "String.toLower", "String -> String"
      "String.join", "String -> List<String> -> String"
      "String.split", "String -> String -> List<String>"
      "String.toInt", "String -> Maybe<Int>"
      "String.fromInt", "Int -> String"
      // Strings are sequences of Unicode code points; indices and lengths count code points.
      "String.codePoints", "String -> List<Int>"
      "String.fromCodePoints", "List<Int> -> String"
      "String.chars", "String -> List<String>"
      "String.slice", "Int -> Int -> String -> String"
      "String.contains", "String -> String -> Bool"
      "String.startsWith", "String -> String -> Bool"
      "String.endsWith", "String -> String -> Bool"
      "String.indexOf", "String -> String -> Maybe<Int>"
      "String.replace", "String -> String -> String -> String"
      "String.repeat", "Int -> String -> String"
      "String.toFloat", "String -> Maybe<Float>"
      // ASCII character classes, on code points (the same answer on every target).
      "Char.isDigit", "Int -> Bool"
      "Char.isAlpha", "Int -> Bool"
      "Char.isAlphaNum", "Int -> Bool"
      "Char.isSpace", "Int -> Bool"
      "Char.isUpper", "Int -> Bool"
      "Char.isLower", "Int -> Bool"
      "Int.toFloat", "Int -> Float"
      "Float.round", "Float -> Int"
      "List.length", "List<a> -> Int"
      "List.head", "List<a> -> Maybe<a>"
      "List.map", "(a -> b) -> List<a> -> List<b>"
      "List.filter", "(a -> Bool) -> List<a> -> List<a>"
      "List.foldl", "(a -> b -> b) -> b -> List<a> -> b"
      "List.range", "Int -> Int -> List<Int>"
      "List.repeat", "Int -> a -> List<a>"
      "List.reverse", "List<a> -> List<a>"
      "List.take", "Int -> List<a> -> List<a>"
      "List.sum", "List<Int> -> Int"
      "List.cons", "a -> List<a> -> List<a>" ]

/// Built-in functions that only exist on some targets, with the targets they exist on.
/// Using one when compiling for another target is a compile error.
let targetOnly =
    let stdin = [ DotNet; Wasi ] // a browser page has no stdin
    let files = [ DotNet; Wasi ] // a browser page has no filesystem
    let server = [ DotNet ] // a page cannot listen on a port, and WASI has no sockets to listen on

    [ "Console.readLine", "(String -> World -> World) -> World -> World", stdin
      "Console.lines", "(List<String> -> World -> World) -> World -> World", stdin
      "File.readText", "String -> (Result<String, String> -> World -> World) -> World -> World", files
      "File.writeText", "String -> String -> World -> World", files
      "Http.serve", "Int -> (List<Request> -> World -> World) -> World -> World", server
      "Http.method", "Request -> String", server
      "Http.path", "Request -> String", server
      "Http.body", "Request -> String", server
      "Http.respond", "Request -> Int -> String -> World -> World", server ]

/// Built-in types and their number of type parameters. They exist on every target; `Request` is only
/// useful where `Http.serve` exists, since that is the only way to get one.
let builtinTypes =
    [ "Int", 0
      "Float", 0
      "String", 0
      "Bool", 0
      "World", 0
      "List", 1
      "Maybe", 1
      "Result", 2
      "Event", 0
      "Ref", 1
      "Request", 0 ]

/// Declarations written in forg that every module can use. The operators use these signatures for
/// user-defined types: `a + b` on a `Vector` needs an implicit `Num<Vector>` module.
let source =
    """
Num<a> = sig where [
  add :: a -> a -> a;
  sub :: a -> a -> a;
  mul :: a -> a -> a;
  negate :: a -> a
];
Ord<a> = sig where [ compare :: a -> a -> Int ];
Append<a> = sig where [ append :: a -> a -> a ];

implicit NumInt = module where [
  add a b = a + b; sub a b = a - b; mul a b = a * b; negate a = -a
] :: Num<Int>;
implicit NumFloat = module where [
  add a b = a + b; sub a b = a - b; mul a b = a * b; negate a = -a
] :: Num<Float>;
implicit OrdInt = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<Int>;
implicit OrdFloat = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<Float>;
implicit OrdString = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<String>;
implicit AppendString = module where [ append a b = a ++ b ] :: Append<String>;
implicit AppendList = module where [ append a b = a ++ b ] :: Append<List<a>>
"""

/// For each operator on user-defined types: the signature and the member it calls.
let operatorMembers =
    [ "+", ("Num", "add")
      "-", ("Num", "sub")
      "*", ("Num", "mul")
      "<", ("Ord", "compare")
      "<=", ("Ord", "compare")
      ">", ("Ord", "compare")
      ">=", ("Ord", "compare")
      "++", ("Append", "append") ]
    |> Map.ofList
