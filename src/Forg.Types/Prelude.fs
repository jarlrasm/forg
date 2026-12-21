/// Types of the built-in functions. These must agree with Forg.Runtime/Builtins.cs.
module Forg.Prelude

let signatures =
    [ "Console.print", "String -> World -> World"
      "Console.readLine", "(String -> World -> World) -> World -> World"
      "File.readText", "String -> (Result<String, String> -> World -> World) -> World -> World"
      "File.writeText", "String -> String -> World -> World"
      "Time.sleep", "Int -> World -> World"
      "show", "a -> String"
      "String.length", "String -> Int"
      "String.trim", "String -> String"
      "String.toUpper", "String -> String"
      "String.toLower", "String -> String"
      "String.join", "String -> List<String> -> String"
      "String.split", "String -> String -> List<String>"
      "String.toInt", "String -> Maybe<Int>"
      "String.fromInt", "Int -> String"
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
      "List.cons", "a -> List<a> -> List<a>"
      "simulate", "List<String> -> (World -> World) -> List<Event>"
      "Ref.new", "a -> (Ref<a> -> World -> World) -> World -> World"
      "Ref.read", "Ref<a> -> (a -> World -> World) -> World -> World"
      "Ref.write", "Ref<a> -> a -> World -> World"
      "Ref.modify", "Ref<a> -> (a -> a) -> (a -> World -> World) -> World -> World"
      "Console.lines", "(List<String> -> World -> World) -> World -> World"
      "Http.serve", "Int -> (List<Request> -> World -> World) -> World -> World"
      "Http.method", "Request -> String"
      "Http.path", "Request -> String"
      "Http.body", "Request -> String"
      "Http.respond", "Request -> Int -> String -> World -> World" ]

/// Built-in types and their number of type parameters.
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
