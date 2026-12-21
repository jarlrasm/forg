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
    /// `try body catch handler`
    | ETry of Expr * Expr * Span
    /// postfix `?`: unwrap an `Ok` inside a `try`
    | EQuestion of Expr * Span
    /// `module where [ ... ]`
    | EModule of Decl list * Span
    /// `{M}` as an argument: pass an implicit module explicitly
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
      /// `{S::Show<a>}`: filled in by the compiler from the implicit modules in scope
      Implicit: bool }

and ValueDecl =
    { Name: Name
      Params: Param list
      Body: Expr
      Where: Decl list
      Private: bool
      /// `implicit X = module ...`: a candidate for implicit parameters
      Implicit: bool
      Span: Span }

and CtorField = { Label: Name option; Type: TypeExpr }

and Ctor = { Name: Name; Fields: CtorField list }

and TypeBody =
    | Record of (Name * TypeExpr) list
    | Sum of Ctor list
    /// `T = type Tree<a>`: another name for a type (used for abstract type members of modules)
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
      /// Abstract type members: `T :: type`
      Abstract: Name list
      Span: Span }

and ImportEntry =
    { Pure: bool
      /// `Math.Sqrt`, `StringBuilder.new`
      Name: Name
      Type: TypeExpr option
      Span: Span }

/// `import Compiler.Lexer exposing [ tokenize; Token ]`
and ModuleImport =
    { /// The path, like ["Compiler"; "Lexer"]; the module is known by the last part.
      Path: Name list
      /// Names that can be used without the module name.
      Exposing: Name list
      Span: Span }

    member i.ModuleName = (List.last i.Path).Text

and ImportDecl =
    { Kind: string
      Namespace: string
      Entries: ImportEntry list
      Span: Span }

and Decl =
    | DValue of ValueDecl
    | DSig of Name * TypeExpr * Span
    | DType of TypeDecl
    /// `Show<a> = sig where [ show :: a -> String ]`
    | DSigDecl of SigDecl
    /// `import dotnet "System" where [ pure Math.Sqrt; ... ]`
    | DImport of ImportDecl
    /// `import Shapes;` another forg module, from Shapes.forg
    | DModuleImport of ModuleImport
    /// `test "name" = expr`, run at compile time
    | DTest of name: string * nameSpan: Span * body: Expr * span: Span

type Module = { Name: Name; Decls: Decl list }
