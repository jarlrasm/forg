module Forg.Sexp

open System.Text
open Forg.Ast

let quote (s: string) =
    "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("\n", "\\n").Replace("\t", "\\t").Replace("\r", "\\r") + "\""

let private list (head: string) (items: string list) =
    match items with
    | [] -> "(" + head + ")"
    | _ -> "(" + head + " " + String.concat " " items + ")"

let private at (s: Forg.Diagnostics.Span) = sprintf "@%d:%d-%d:%d" s.Start.Line s.Start.Col s.End.Line s.End.Col

let private spanned (head: string) (s: Forg.Diagnostics.Span) (items: string list) = list head (at s :: items)

let rec typeExpr (t: TypeExpr) =
    match t with
    | TName(n, args, s) -> spanned n.Text s (List.map typeExpr args)
    | TVar n -> "'" + n.Text + at n.Span
    | TFun(a, b, s) -> spanned "->" s [ typeExpr a; typeExpr b ]

let rec pattern (p: Pattern) =
    match p with
    | PWild s -> spanned "_" s []
    | PVar n -> spanned "pvar" n.Span [ n.Text ]
    | PInt(i, s) -> spanned "pint" s [ i.ToString(System.Globalization.CultureInfo.InvariantCulture) ]
    | PString(v, s) -> spanned "pstring" s [ quote v ]
    | PCon(n, args, s) -> spanned "pcon" s (n.Text :: List.map pattern args)
    | PList(items, rest, s) ->
        spanned "plist" s (List.map pattern items @ (rest |> Option.map (fun r -> list "rest" [ pattern r ]) |> Option.toList))

let private flag (name: string) (on: bool) = if on then [ name ] else []

let rec expr (e: Expr) : string =
    let sp = spanned
    let s = e.Span

    match e with
    | EVar n -> sp "var" s [ n.Text ]
    | ECon n -> sp "con" s [ n.Text ]
    | EInt(i, _) -> sp "int" s [ i.ToString(System.Globalization.CultureInfo.InvariantCulture) ]
    | EFloat(f, _) -> sp "float" s [ Forg.Runtime.Prims.Show(box f) ]
    | EString(parts, _) ->
        sp "string" s (parts |> List.map (function
            | Lit v -> quote v
            | Interp x -> list "interp" [ expr x ]))
    | EApp(f, a, _) -> sp "app" s [ expr f; expr a ]
    | ELam(ps, body, _) -> sp "lam" s [ list "params" (List.map param ps); expr body ]
    | EIf(c, t, f, _) -> sp "if" s [ expr c; expr t; expr f ]
    | EMatch(x, arms, _) -> sp "match" s (expr x :: (arms |> List.map (fun a -> list "arm" [ pattern a.Pattern; expr a.Body ])))
    | ELet(d, body, _) -> sp "let" s [ valueDecl d; expr body ]
    | EBinOp(op, l, r, _) -> sp "op" s [ op.Text + at op.Span; expr l; expr r ]
    | EBarrier(x, _) -> sp "barrier" s [ expr x ]
    | EForce(x, _) -> sp "force" s [ expr x ]
    | ENeg(x, _) -> sp "neg" s [ expr x ]
    | EField(x, f, _) -> sp "field" s [ expr x; f.Text + at f.Span ]
    | ERecord(fs, _) -> sp "record" s (fs |> List.map (fun (n, v) -> list n.Text [ expr v ]))
    | EUpdate(r, fs, _) -> sp "update" s (expr r :: (fs |> List.map (fun (n, v) -> list n.Text [ expr v ])))
    | EList(xs, _) -> sp "list" s (List.map expr xs)
    | EAnnot(x, t, _) -> sp "annot" s [ expr x; typeExpr t ]
    | ETry(b, h, _) -> sp "try" s [ expr b; expr h ]
    | EQuestion(x, _) -> sp "question" s [ expr x ]
    | EModule(ds, _) -> sp "module" s (List.map decl ds)
    | EImplicitArg(x, _) -> sp "implicit-arg" s [ expr x ]

and param (p: Param) =
    match p.Implicit, p.Type with
    | true, Some t -> list "implicit" [ p.Name.Text + at p.Name.Span; typeExpr t ]
    | _, Some t -> list ":" [ p.Name.Text + at p.Name.Span; typeExpr t ]
    | _, None -> p.Name.Text + at p.Name.Span

and valueDecl (d: ValueDecl) =
    spanned
        "value"
        d.Span
        ([ d.Name.Text + at d.Name.Span ]
         @ flag "private" d.Private
         @ flag "implicit" d.Implicit
         @ [ list "params" (List.map param d.Params); expr d.Body ]
         @ (if d.Where.IsEmpty then [] else [ list "where" (List.map decl d.Where) ]))

and decl (d: Decl) : string =
    match d with
    | DValue v -> valueDecl v
    | DSig(n, t, s) -> spanned "sig" s [ n.Text + at n.Span; typeExpr t ]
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

        spanned "type" t.Span [ t.Name.Text; list "tparams" (t.TParams |> List.map (fun p -> p.Text)); body ]
    | DSigDecl s ->
        spanned
            "signature"
            s.Span
            ([ s.Name.Text; list "tparams" (s.TParams |> List.map (fun p -> p.Text)); list "abstract" (s.Abstract |> List.map (fun a -> a.Text)) ]
             @ (s.Members |> List.map (fun (n, t) -> list "member" [ n.Text; typeExpr t ])))
    | DImport i ->
        spanned
            ("import-" + i.Kind)
            i.Span
            (quote i.Namespace
             :: (i.Alias |> Option.map (fun a -> a.Text + at a.Span) |> Option.toList)
             @ (i.From |> Option.map (fun f -> "from " + quote f) |> Option.toList)
             @ (i.Entries |> List.map (fun e -> spanned "entry" e.Span (flag "pure" e.Pure @ [ e.Name.Text + at e.Name.Span ] @ (e.Type |> Option.map typeExpr |> Option.toList)))))
    | DModuleImport i ->
        spanned "import" i.Span [ list "path" (i.Path |> List.map (fun n -> n.Text + at n.Span)); list "exposing" (i.Exposing |> List.map (fun n -> n.Text + at n.Span)) ]
    | DTest(name, nameSpan, body, s) -> spanned "test" s [ quote name + at nameSpan; expr body ]
    | DExport(signature, s) -> spanned "export" s (signature |> Option.map (fun n -> n.Text + at n.Span) |> Option.toList)

let moduleText (file: string) (m: Module) =
    let sb = StringBuilder()
    sb.Append("(file ").Append(quote file).Append(" ").Append(m.Name.Text + at m.Name.Span).Append('\n') |> ignore

    for d in m.Decls do
        sb.Append("  ").Append(decl d).Append('\n') |> ignore

    sb.Append(")\n").ToString()
