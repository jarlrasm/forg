module Forg.Env

open System.Collections.Generic
open Forg.Ast
open Forg.Types

type CtorInfo =
    { Name: string
      TypeName: string
      Tag: int
      Arity: int
      Siblings: (string * int) list
      Scheme: Scheme
      Hidden: bool }

type RecordInfo =
    { Name: string
      Fields: (string * Type) list
      Params: int list
      Type: Type }

    member r.FieldNames = r.Fields |> List.map fst

    member r.Index(field: string) = r.Fields |> List.findIndex (fun (n, _) -> n = field)

    member r.Instantiate() =
        let scheme = { Vars = r.Params; Type = TCon("$record", r.Type :: (r.Fields |> List.map snd)) }

        match instantiate scheme with
        | TCon(_, t :: fields) -> t, List.zip (r.FieldNames) fields
        | _ -> failwith "unreachable"

type ImplicitArg = { Name: string; Args: ImplicitArg list }

type Checked =
    { Module: Module
      Ctors: Dictionary<string, CtorInfo>
      Records: Dictionary<string, RecordInfo>
      FieldIndex: Dictionary<Expr, int>
      RecordOf: Dictionary<Expr, RecordInfo>
      Globals: Dictionary<string, Scheme>
      MemberAccess: Dictionary<Expr, string * int>
      ModuleOf: Dictionary<Expr, RecordInfo>
      ImplicitArgs: Dictionary<Expr, ImplicitArg list>
      OperatorImplicits: Dictionary<Expr, ImplicitArg * int>
      Evaluated: Dictionary<Expr, bool>
      Imports: Dictionary<string, string>
      Wit: Wit.Usage }

let refDict<'k, 'v when 'k: not struct> () = Dictionary<'k, 'v>(HashIdentity.Reference)
