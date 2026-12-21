/// Exhaustiveness checking for `match`, finding examples of values that no branch covers.
/// Follows Maranget, "Warnings for pattern matching" (2007).
module Forg.Exhaustive

open System.Collections.Generic
open Forg.Ast
open Forg.Env

/// A simplified pattern: lists are desugared to Nil/Cons, literals are kept as text.
type Pat =
    | Any
    | Ctor of name: string * args: Pat list
    | Literal of string

let rec simplify (p: Pattern) : Pat =
    match p with
    | PWild _
    | PVar _ -> Any
    | PInt(i, _) -> Literal(string i)
    | PString(s, _) -> Literal("\"" + s + "\"")
    | PCon(n, args, _) -> Ctor(n.Text, List.map simplify args)
    | PList(items, rest, _) ->
        let tail =
            match rest with
            | Some r -> simplify r
            | None -> Ctor("Nil", [])

        List.foldBack (fun item acc -> Ctor("Cons", [ simplify item; acc ])) items tail

/// Returns example patterns (one per missing case) that are not matched by any row.
let rec private missing (ctors: Dictionary<string, CtorInfo>) (rows: Pat list list) (width: int) : Pat list list =
    if width = 0 then
        if rows.IsEmpty then [ [] ] else []
    else
        let heads =
            rows
            |> List.choose (fun r ->
                match r with
                | Ctor(n, _) :: _ -> Some n
                | _ -> None)
            |> List.distinct

        let siblings =
            match heads with
            | n :: _ ->
                match ctors.TryGetValue n with
                | true, c -> Some c.Siblings
                | _ -> None
            | [] -> None

        let complete =
            match siblings with
            | Some sibs -> sibs |> List.forall (fun (n, _) -> List.contains n heads)
            | None -> false

        let defaultRows =
            rows
            |> List.choose (fun r ->
                match r with
                | Any :: rest -> Some rest
                | _ -> None)

        if complete then
            siblings.Value
            |> List.collect (fun (name, arity) ->
                let specialized =
                    rows
                    |> List.choose (fun r ->
                        match r with
                        | Ctor(n, args) :: rest when n = name -> Some(args @ rest)
                        | Any :: rest -> Some(List.replicate arity Any @ rest)
                        | _ -> None)

                missing ctors specialized (arity + width - 1)
                |> List.map (fun w ->
                    let args = List.take arity w
                    Ctor(name, args) :: List.skip arity w))
        else
            let rest = missing ctors defaultRows (width - 1)

            let examples =
                match siblings with
                | Some sibs ->
                    let unused = sibs |> List.filter (fun (n, _) -> not (List.contains n heads))

                    match unused with
                    | [] -> [ Any ]
                    | us -> us |> List.map (fun (n, arity) -> Ctor(n, List.replicate arity Any))
                | None -> [ Any ]

            // Literal columns (Int, String) can never be complete.
            rest |> List.collect (fun w -> examples |> List.map (fun ex -> ex :: w))

/// Render a pattern the way the user would write it.
let rec render (p: Pat) : string =
    let atomic p =
        match p with
        | Ctor(_, _ :: _) when not (isList p) -> "(" + render p + ")"
        | _ -> render p

    match p with
    | Any -> "_"
    | Literal s -> s
    | Ctor("Nil", []) -> "[]"
    | Ctor("Cons", _) ->
        let rec items p acc =
            match p with
            | Ctor("Cons", [ h; t ]) -> items t (render h :: acc)
            | Ctor("Nil", []) -> List.rev acc, None
            | other -> List.rev acc, Some(render other)

        let xs, rest = items p []

        match rest with
        | None -> "[" + String.concat ", " xs + "]"
        | Some r -> "[" + String.concat ", " xs + ", ..." + r + "]"
    | Ctor(n, []) -> n
    | Ctor(n, args) -> n + " " + (args |> List.map atomic |> String.concat " ")

and private isList p =
    match p with
    | Ctor(("Cons" | "Nil"), _) -> true
    | _ -> false

/// The missing cases of a match, rendered as patterns. Empty if the match is exhaustive.
let check (ctors: Dictionary<string, CtorInfo>) (patterns: Pattern list) : string list =
    let rows = patterns |> List.map (fun p -> [ simplify p ])
    missing ctors rows 1 |> List.map (List.head >> render) |> List.distinct |> List.truncate 6
