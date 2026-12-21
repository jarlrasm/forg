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
      "simulate", "List<String> -> (World -> World) -> List<Event>" ]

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
      "Event", 0 ]
