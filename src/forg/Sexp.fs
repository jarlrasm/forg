module Forg.Sexp

open System.Text
open Forg.Ast

let quote (s: string) =
    "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("\n", "\\n").Replace("\t", "\\t").Replace("\r", "\\r") + "\""

let private list (head: string) (items: string list) =
    match items with
    | [] -> "(" + head + ")"
    | _ -> "(" + head + " " + String.concat " " items + ")"

let rec typeExpr (t: TypeExpr) =
    match t with
    | TName(n, [], _) -> n.Text
    | TName(n, args, _) -> list n.Text (List.map typeExpr args)
    | TVar n -> "'" + n.Text
    | TFun(a, b, _) -> list "->" [ typeExpr a; typeExpr b ]

let rec pattern (p: Pattern) =
    match p with
    | PWild _ -> "_"
    | PVar n -> list "pvar" [ n.Text ]
    | PInt(i, _) -> list "pint" [ i.ToString(System.Globalization.CultureInfo.InvariantCulture) ]
    | PString(s, _) -> list "pstring" [ quote s ]
    | PCon(n, args, _) -> list "pcon" (n.Text :: List.map pattern args)
    | PList(items, rest, _) ->
        list "plist" (List.map pattern items @ (rest |> Option.map (fun r -> list "rest" [ pattern r ]) |> Option.toList))

let private flag (name: string) (on: bool) = if on then [ name ] else []

let rec expr (e: Expr) : string =
    match e with
    | EVar n -> list "var" [ n.Text ]
    | ECon n -> list "con" [ n.Text ]
    | EInt(i, _) -> list "int" [ i.ToString(System.Globalization.CultureInfo.InvariantCulture) ]
    | EFloat(f, _) -> list "float" [ Forg.Runtime.Prims.Show(box f) ]
    | EString(parts, _) ->
        list "string" (parts |> List.map (function
            | Lit s -> quote s
            | Interp x -> list "interp" [ expr x ]))
    | EApp(f, a, _) -> list "app" [ expr f; expr a ]
    | ELam(ps, body, _) -> list "lam" [ list "params" (List.map param ps); expr body ]
    | EIf(c, t, f, _) -> list "if" [ expr c; expr t; expr f ]
    | EMatch(s, arms, _) -> list "match" (expr s :: (arms |> List.map (fun a -> list "arm" [ pattern a.Pattern; expr a.Body ])))
    | ELet(d, body, _) -> list "let" [ valueDecl d; expr body ]
    | EBinOp(op, l, r, _) -> list "op" [ op.Text; expr l; expr r ]
    | EBarrier(x, _) -> list "barrier" [ expr x ]
    | ENeg(x, _) -> list "neg" [ expr x ]
    | EField(x, f, _) -> list "field" [ expr x; f.Text ]
    | ERecord(fs, _) -> list "record" (fs |> List.map (fun (n, v) -> list n.Text [ expr v ]))
    | EUpdate(r, fs, _) -> list "update" (expr r :: (fs |> List.map (fun (n, v) -> list n.Text [ expr v ])))
    | EList(xs, _) -> list "list" (List.map expr xs)
    | EAnnot(x, t, _) -> list "annot" [ expr x; typeExpr t ]
    | ETry(b, h, _) -> list "try" [ expr b; expr h ]
    | EQuestion(x, _) -> list "question" [ expr x ]
    | EModule(ds, _) -> list "module" (List.map decl ds)
    | EImplicitArg(x, _) -> list "implicit-arg" [ expr x ]

and param (p: Param) =
    match p.Implicit, p.Type with
    | true, Some t -> list "implicit" [ p.Name.Text; typeExpr t ]
    | _, Some t -> list ":" [ p.Name.Text; typeExpr t ]
    | _, None -> p.Name.Text

and valueDecl (d: ValueDecl) =
    list
        "value"
        ([ d.Name.Text ]
         @ flag "private" d.Private
         @ flag "implicit" d.Implicit
         @ [ list "params" (List.map param d.Params); expr d.Body ]
         @ (if d.Where.IsEmpty then [] else [ list "where" (List.map decl d.Where) ]))

and decl (d: Decl) : string =
    match d with
    | DValue v -> valueDecl v
    | DSig(n, t, _) -> list "sig" [ n.Text; typeExpr t ]
    | DType t ->
        let body =
            match t.Body with
            | Record fs -> list "record" (fs |> List.map (fun (n, ft) -> list n.Text [ typeExpr ft ]))
            | Sum cs ->
                list
                    "sum"
                    (cs
                     |> List.map (fun c ->
                         list c.Name.Text (c.Fields |> List.map (fun f ->
                             match f.Label with
                             | Some l -> list ":" [ l.Text; typeExpr f.Type ]
                             | None -> typeExpr f.Type))))
            | Alias target -> list "alias" [ typeExpr target ]

        list "type" [ t.Name.Text; list "tparams" (t.TParams |> List.map (fun p -> p.Text)); body ]
    | DSigDecl s ->
        list
            "signature"
            ([ s.Name.Text; list "tparams" (s.TParams |> List.map (fun p -> p.Text)); list "abstract" (s.Abstract |> List.map (fun a -> a.Text)) ]
             @ (s.Members |> List.map (fun (n, t) -> list "member" [ n.Text; typeExpr t ])))
    | DImport i ->
        list
            "import-dotnet"
            (quote i.Namespace
             :: (i.Entries |> List.map (fun e -> list "entry" (flag "pure" e.Pure @ [ e.Name.Text ] @ (e.Type |> Option.map typeExpr |> Option.toList)))))
    | DModuleImport i ->
        list "import" [ list "path" (i.Path |> List.map (fun n -> n.Text)); list "exposing" (i.Exposing |> List.map (fun n -> n.Text)) ]
    | DTest(name, _, body, _) -> list "test" [ quote name; expr body ]

let moduleText (file: string) (m: Module) =
    let sb = StringBuilder()
    sb.Append("(file ").Append(quote file).Append(" ").Append(m.Name.Text).Append('\n') |> ignore

    for d in m.Decls do
        sb.Append("  ").Append(decl d).Append('\n') |> ignore

    sb.Append(")\n").ToString()
