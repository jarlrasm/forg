/// The surface syntax tree produced by the parser.
module Forg.Ast

open System.Numerics
open Forg.Diagnostics

type Name = { Text: string; Span: Span }

type TypeExpr =
    /// `Int`, `List<a>`, `Map<String, Int>`
    | TName of name: Name * args: TypeExpr list * span: Span
    /// a type variable, `a`
    | TVar of Name
    /// `a -> b`
    | TFun of TypeExpr * TypeExpr * Span

    member t.Span =
        match t with
        | TName(_, _, s) -> s
        | TVar n -> n.Span
        | TFun(_, _, s) -> s

type Pattern =
    | PWild of Span
    | PVar of Name
    | PInt of BigInteger * Span
    | PString of string * Span
    /// `Just x`, `Circle r`, `True`
    | PCon of Name * Pattern list * Span
    /// `[]`, `[a, b]`, `[x, ...rest]`
    | PList of Pattern list * rest: Pattern option * Span

    member p.Span =
        match p with
        | PWild s -> s
        | PVar n -> n.Span
        | PInt(_, s) -> s
        | PString(_, s) -> s
        | PCon(_, _, s) -> s
        | PList(_, _, s) -> s

type Expr =
    /// a variable, possibly qualified: `x`, `Console.print`
    | EVar of Name
    /// a constructor: `Just`, `True`
    | ECon of Name
    | EInt of BigInteger * Span
    | EFloat of float * Span
    | EString of StrPart list * Span
    | EApp of Expr * Expr * Span
    | ELam of Param list * Expr * Span
    | EIf of Expr * Expr * Expr * Span
    | EMatch of Expr * MatchArm list * Span
    | ELet of ValueDecl * Expr * Span
    /// infix operator application
    | EBinOp of op: Name * Expr * Expr * Span
    /// postfix `!`
    | EBarrier of Expr * Span
    | ENeg of Expr * Span
    | EField of Expr * Name * Span
    | ERecord of (Name * Expr) list * Span
    | EUpdate of Expr * (Name * Expr) list * Span
    | EList of Expr list * Span
    /// `(e :: T)`
    | EAnnot of Expr * TypeExpr * Span

    member e.Span =
        match e with
        | EVar n
        | ECon n -> n.Span
        | EInt(_, s)
        | EFloat(_, s)
        | EString(_, s) -> s
        | EApp(_, _, s)
        | ELam(_, _, s)
        | EIf(_, _, _, s)
        | EMatch(_, _, s)
        | ELet(_, _, s)
        | EBinOp(_, _, _, s)
        | EBarrier(_, s)
        | ENeg(_, s)
        | EField(_, _, s)
        | ERecord(_, s)
        | EUpdate(_, _, s)
        | EList(_, s)
        | EAnnot(_, _, s) -> s

and StrPart =
    | Lit of string
    | Interp of Expr

and MatchArm = { Pattern: Pattern; Body: Expr }

and Param = { Name: Name; Type: TypeExpr option }

and ValueDecl =
    { Name: Name
      Params: Param list
      Body: Expr
      Where: Decl list
      Private: bool
      Span: Span }

and CtorField = { Label: Name option; Type: TypeExpr }

and Ctor = { Name: Name; Fields: CtorField list }

and TypeBody =
    | Record of (Name * TypeExpr) list
    | Sum of Ctor list

and TypeDecl =
    { Name: Name
      TParams: Name list
      Body: TypeBody
      Span: Span }

and Decl =
    | DValue of ValueDecl
    | DSig of Name * TypeExpr * Span
    | DType of TypeDecl
    /// `test "name" = expr`, run at compile time
    | DTest of name: string * nameSpan: Span * body: Expr * span: Span

type Module = { Name: Name; Decls: Decl list }
