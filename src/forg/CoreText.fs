module Forg.CoreText

open Forg.Core

let private quote = Sexp.quote

let private list (head: string) (items: string list) =
    match items with
    | [] -> "(" + head + ")"
    | _ -> "(" + head + " " + String.concat " " items + ")"

let private primName (op: PrimOp) =
    match op with
    | Add -> "Add"
    | Sub -> "Sub"
    | Mul -> "Mul"
    | Div -> "Div"
    | Mod -> "Mod"
    | Eq -> "Eq"
    | Neq -> "Neq"
    | Lt -> "Lt"
    | Le -> "Le"
    | Gt -> "Gt"
    | Ge -> "Ge"
    | Append -> "Append"
    | Merge -> "Merge"
    | Then -> "Then"
    | Barrier -> "Barrier"

let private int (i: System.Numerics.BigInteger) = i.ToString(System.Globalization.CultureInfo.InvariantCulture)

let rec pattern (p: CPat) =
    match p with
    | CPAny -> "_"
    | CPBind v -> sprintf "v%d" v
    | CPCon(tag, name, args) -> list "pcon" (string tag :: name :: List.map pattern args)
    | CPBool b -> if b then "true" else "false"
    | CPInt i -> int i
    | CPString s -> quote s

let rec expr (e: CExpr) : string =
    match e with
    | CLocal v -> sprintf "v%d" v
    | CGlobal n -> list "global" [ n ]
    | CBuiltin n -> list "builtin" [ n ]
    | CInt i -> int i
    | CFloat f -> list "float" [ Forg.Runtime.Prims.Show(box f) ]
    | CString s -> quote s
    | CBool b -> if b then "true" else "false"
    | CApp(f, a) -> list "app" [ expr f; expr a ]
    | CLam(v, b) -> list "lam" [ sprintf "v%d" v; expr b ]
    | CLet(binds, body) -> list "let" [ list "" (binds |> List.map (fun (v, x) -> list (sprintf "v%d" v) [ expr x ])); expr body ]
    | CCon(tag, name, fields, args) ->
        let fs =
            match fields with
            | Some ns -> list "fields" ns
            | None -> "-"

        list "con" ([ string tag; name; fs ] @ List.map expr args)
    | CPrim(op, args) -> list "prim" (primName op :: List.map expr args)
    | CIf(c, t, f) -> list "if" [ expr c; expr t; expr f ]
    | CMatch(s, arms) -> list "match" (expr s :: (arms |> List.map (fun (p, b) -> list "case" [ pattern p; expr b ])))
    | CField(r, i) -> list "field" [ expr r; string i ]
    | CUpdate(r, fs) -> list "update" (expr r :: (fs |> List.map (fun (i, v) -> list (string i) [ expr v ])))
    | CConcat parts ->
        list "concat" (parts |> List.map (function
            | Choice1Of2 s -> quote s
            | Choice2Of2 x -> expr x))
    | CForce x -> list "force" [ expr x ]

let programText (p: Program) =
    let globals = p.Globals |> List.map (fun (n, e) -> list "global" [ n; expr e ])
    let tests = p.Tests |> List.map (fun (n, _, e) -> list "test" [ quote n; expr e ])
    String.concat "\n" (globals @ tests) + "\n"
