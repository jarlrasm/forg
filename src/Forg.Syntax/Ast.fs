module Forg.Ast

open System.Numerics
open Forg.Diagnostics

type Name = { Text: string; Span: Span }

type TypeExpr =
    | TName of name: Name * args: TypeExpr list * span: Span
    | TVar of Name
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
    | PCon of Name * Pattern list * Span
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
    | EVar of Name
    | ECon of Name
    | EInt of BigInteger * Span
    | EFloat of float * Span
    | EString of StrPart list * Span
    | EApp of Expr * Expr * Span
    | ELam of Param list * Expr * Span
    | EIf of Expr * Expr * Expr * Span
    | EMatch of Expr * MatchArm list * Span
    | ELet of ValueDecl * Expr * Span
    | EBinOp of op: Name * Expr * Expr * Span
    | EBarrier of Expr * Span
    | EForce of Expr * Span
    | ENeg of Expr * Span
    | EField of Expr * Name * Span
    | ERecord of (Name * Expr) list * Span
    | EUpdate of Expr * (Name * Expr) list * Span
    | EList of Expr list * Span
    | EAnnot of Expr * TypeExpr * Span
    | ETry of Expr * Expr * Span
    | EQuestion of Expr * Span
    | EModule of Decl list * Span
    | EImplicitArg of Expr * Span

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
        | EForce(_, s)
        | ENeg(_, s)
        | EField(_, _, s)
        | ERecord(_, s)
        | EUpdate(_, _, s)
        | EList(_, s)
        | EAnnot(_, _, s)
        | ETry(_, _, s)
        | EQuestion(_, s)
        | EModule(_, s)
        | EImplicitArg(_, s) -> s

and StrPart =
    | Lit of string
    | Interp of Expr

and MatchArm = { Pattern: Pattern; Body: Expr }

and Param =
    { Name: Name
      Type: TypeExpr option
      Implicit: bool }

and ValueDecl =
    { Name: Name
      Params: Param list
      Body: Expr
      Where: Decl list
      Private: bool
      Implicit: bool
      Span: Span }

and CtorField = { Label: Name option; Type: TypeExpr }

and Ctor = { Name: Name; Fields: CtorField list }

and TypeBody =
    | Record of (Name * TypeExpr) list
    | Sum of Ctor list
    | Alias of TypeExpr

and TypeDecl =
    { Name: Name
      TParams: Name list
      Body: TypeBody
      Span: Span }

and SigDecl =
    { Name: Name
      TParams: Name list
      Members: (Name * TypeExpr) list
      Abstract: Name list
      Span: Span }

and ImportEntry =
    { Pure: bool
      Name: Name
      Type: TypeExpr option
      Span: Span }

and ModuleImport =
    {
      Path: Name list
      Exposing: Name list
      Span: Span }

    member i.ModuleName = (List.last i.Path).Text

and ImportDecl =
    { Kind: string
      Namespace: string
      Alias: Name option
      From: string option
      Entries: ImportEntry list
      Span: Span }

and Decl =
    | DValue of ValueDecl
    | DSig of Name * TypeExpr * Span
    | DType of TypeDecl
    | DSigDecl of SigDecl
    | DImport of ImportDecl
    | DModuleImport of ModuleImport
    | DTest of name: string * nameSpan: Span * body: Expr * span: Span
    | DExport of signature: Name option * span: Span

type Module = { Name: Name; Decls: Decl list }
