/// Information about declared types that the checker collects and later phases use.
module Forg.Env

open System.Collections.Generic
open Forg.Ast
open Forg.Types

type CtorInfo =
    { Name: string
      TypeName: string
      Tag: int
      Arity: int
      /// All constructors of the type, as (name, arity).
      Siblings: (string * int) list
      /// fields -> result type
      Scheme: Scheme
      /// Constructors that users cannot write (Nil, Cons).
      Hidden: bool }

type RecordInfo =
    { Name: string
      /// Field names and types, in declaration order (which is also the runtime layout).
      Fields: (string * Type) list
      /// The generic parameters of the record type.
      Params: int list
      Type: Type }

    member r.FieldNames = r.Fields |> List.map fst

    member r.Index(field: string) = r.Fields |> List.findIndex (fun (n, _) -> n = field)

    /// Instantiate the record type's parameters, returning the record type and its field types.
    member r.Instantiate() =
        let scheme = { Vars = r.Params; Type = TCon("$record", r.Type :: (r.Fields |> List.map snd)) }

        match instantiate scheme with
        | TCon(_, t :: fields) -> t, List.zip (r.FieldNames) fields
        | _ -> failwith "unreachable"

/// A module filled in for an implicit parameter: an implicit module or implicit parameter by name,
/// applied to the modules for its own implicit parameters (`DescribeList(DescribeInt)`).
type ImplicitArg = { Name: string; Args: ImplicitArg list }

/// What the checker found out, for the later phases.
type Checked =
    { Module: Module
      Ctors: Dictionary<string, CtorInfo>
      Records: Dictionary<string, RecordInfo>
      /// For each `EField`, the index of the field in the record.
      FieldIndex: Dictionary<Expr, int>
      /// For each `ERecord` and `EUpdate`, the record type.
      RecordOf: Dictionary<Expr, RecordInfo>
      /// Types of top-level definitions.
      Globals: Dictionary<string, Scheme>
      /// For each `M.member` (an `EVar`) that reads a module member: the module and the member's index.
      MemberAccess: Dictionary<Expr, string * int>
      /// For each `EModule`, its signature (which gives the order of its members).
      ModuleOf: Dictionary<Expr, RecordInfo>
      /// For each reference to a function with implicit parameters, the modules the compiler filled in.
      ImplicitArgs: Dictionary<Expr, ImplicitArg list>
      /// Operators (`EBinOp`, `ENeg`) on user-defined types: the module and the index of the member to call.
      OperatorImplicits: Dictionary<Expr, ImplicitArg * int>
      /// Imported .NET members by forg name, with the spec the runtime uses to call them.
      Imports: Dictionary<string, string> }

let refDict<'k, 'v when 'k: not struct> () = Dictionary<'k, 'v>(HashIdentity.Reference)
