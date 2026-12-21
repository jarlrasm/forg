/// Type representation, unification and printing.
module Forg.Types

open System.Collections.Generic
open Forg.Diagnostics

/// A constraint on a type variable, standing in for the traits that are not implemented yet
/// (milestone 3 replaces these with implicit modules).
type Constraint =
    /// Int or Float (`+ - * / %`, negation)
    | Num
    /// Int, Float or String (`< <= > >=`)
    | Ord
    /// anything but functions and World (`== !=`)
    | Eq
    /// String or List (`++`)
    | Append
    /// World or World -> World (`&`, `!`)
    | WorldLike

type Type =
    | TCon of string * Type list
    | TFn of Type * Type
    | TVar of TV
    /// A type variable from a signature, which must stay polymorphic.
    | TSkolem of string * int
    /// The type of something that already had an error. Unifies with everything.
    | TError

and TV =
    { Id: int
      mutable Link: Type option
      mutable Level: int
      mutable Constraints: Constraint list }

type Scheme = { Vars: int list; Type: Type }

let mono t = { Vars = []; Type = t }

let tInt = TCon("Int", [])
let tFloat = TCon("Float", [])
let tString = TCon("String", [])
let tBool = TCon("Bool", [])
let tWorld = TCon("World", [])
let tList a = TCon("List", [ a ])
let tMaybe a = TCon("Maybe", [ a ])
let tResult a e = TCon("Result", [ a; e ])
let tEffect = TFn(tWorld, tWorld)

/// The checker's state, per thread, so several programs can be checked at the same time (the tests do).
type TypeState =
    [<System.ThreadStatic; DefaultValue>]
    static val mutable private nextId: int

    [<System.ThreadStatic; DefaultValue>]
    static val mutable private level: int

    [<System.ThreadStatic; DefaultValue>]
    static val mutable private arity: Dictionary<string, int>

    static member NextId() =
        TypeState.nextId <- TypeState.nextId + 1
        TypeState.nextId

    /// The current let-nesting level, for generalisation.
    static member Level
        with get () = TypeState.level
        and set v = TypeState.level <- v

    /// Signatures with abstract type members carry them as extra, hidden type arguments.
    /// This records how many arguments the user sees, so they are printed the way they were written.
    static member VisibleArity =
        if isNull TypeState.arity then TypeState.arity <- Dictionary<string, int>()
        TypeState.arity

let freshVar () =
    TVar
        { Id = TypeState.NextId()
          Link = None
          Level = TypeState.Level
          Constraints = [] }

let freshConstrained c =
    match freshVar () with
    | TVar v ->
        v.Constraints <- [ c ]
        TVar v
    | t -> t

let rec prune t =
    match t with
    | TVar({ Link = Some l } as v) ->
        let r = prune l
        v.Link <- Some r
        r
    | _ -> t

/// Fully resolve a type (follow all links).
let rec resolve t =
    match prune t with
    | TCon(n, args) -> TCon(n, List.map resolve args)
    | TFn(a, b) -> TFn(resolve a, resolve b)
    | t -> t

// ---------------------------------------------------------------------------
// Printing

/// Prints types with stable names for type variables (a, b, c ...) within one message.
type Printer() =
    let names = Dictionary<int, string>()

    member _.Name(id: int) =
        match names.TryGetValue id with
        | true, n -> n
        | _ ->
            let i = names.Count
            let n = if i < 26 then string (char (int 'a' + i)) else sprintf "t%d" i
            names[id] <- n
            n

    member this.Print(t: Type) = this.Go(t, false)

    member private this.Go(t: Type, inArrowLeft: bool) : string =
        match prune t with
        | TCon(n, []) -> n
        | TCon(n, args) ->
            // A type named like its module (the prelude's Map.Map) is shown by its short name.
            let n =
                match n.Split('.') with
                | [| m; t |] when m = t -> t
                | _ -> n

            let shown =
                match TypeState.VisibleArity.TryGetValue n with
                | true, k -> List.truncate k args
                | _ -> args

            if shown.IsEmpty then n else sprintf "%s<%s>" n (shown |> List.map this.Print |> String.concat ", ")
        | TFn(a, b) ->
            let s = sprintf "%s -> %s" (this.Go(a, true)) (this.Go(b, false))
            if inArrowLeft then "(" + s + ")" else s
        | TVar v -> this.Name v.Id
        | TSkolem(n, _) -> n
        | TError -> "?"

let show (t: Type) = Printer().Print t

let constraintText c =
    match c with
    | Num -> "a number (`Int` or `Float`)"
    | Ord -> "something comparable (`Int`, `Float` or `String`)"
    | Eq -> "something that can be compared with `==` (not a function)"
    | Append -> "something that can be appended (`String` or a `List`)"
    | WorldLike -> "a `World` or an effect (`World -> World`)"

// ---------------------------------------------------------------------------
// Unification

/// Why two types have to be equal. Used to write good error messages.
type Reason =
    | ArgReason of fn: string option * index: int * argSpan: Span
    | IfCondition of Span
    | IfBranches of thenSpan: Span * elseSpan: Span
    | MatchArms of first: Span * this: Span * index: int
    | PatternReason of Span
    | OperatorLeft of op: string * Span
    | OperatorRight of op: string * Span
    | ListElement of first: Span * this: Span * index: int
    | Annotation of name: string * Span
    | AnnotationExpr of Span
    | RecordField of field: string * Span
    | MainType of Span
    | TestReason of name: string * Span
    | CatchHandler of Span
    | ModuleMember of name: string * signature: string * Span
    | QuestionReason of Span
    | Generic of Span

exception Mismatch of expected: Type * actual: Type
exception ConstraintFailed of Constraint * Type
exception InfiniteType of TV * Type

let rec private occursAdjust (v: TV) (t: Type) =
    match prune t with
    | TVar w ->
        if w.Id = v.Id then raise (InfiniteType(v, t))
        if w.Level > v.Level then w.Level <- v.Level
    | TCon(_, args) -> args |> List.iter (occursAdjust v)
    | TFn(a, b) ->
        occursAdjust v a
        occursAdjust v b
    | _ -> ()

let rec private satisfies (c: Constraint) (t: Type) =
    match c, prune t with
    | _, TError -> true
    | _, TVar v ->
        if not (List.contains c v.Constraints) then v.Constraints <- c :: v.Constraints
        true
    | Num, TCon(("Int" | "Float"), []) -> true
    | Ord, TCon(("Int" | "Float" | "String"), []) -> true
    | Append, TCon("String", [])
    | Append, TCon("List", [ _ ]) -> true
    | Eq, TFn _ -> false
    | Eq, TCon("World", []) -> false
    | Eq, TCon(_, args) -> args |> List.forall (satisfies Eq)
    | Eq, TSkolem _ -> true
    | WorldLike, TCon("World", []) -> true
    | WorldLike, TFn(a, b) ->
        (try
            unifyRaw a tWorld
            unifyRaw b tWorld
            true
         with Mismatch _ ->
             false)
    | _ -> false

and unifyRaw (expected: Type) (actual: Type) : unit =
    match prune expected, prune actual with
    | TError, _
    | _, TError -> ()
    | TVar a, TVar b when a.Id = b.Id -> ()
    | TVar a, t
    | t, TVar a ->
        occursAdjust a t
        let constraints = a.Constraints
        a.Link <- Some t

        for c in constraints do
            if not (satisfies c t) then raise (ConstraintFailed(c, t))
    | TCon(n1, a1), TCon(n2, a2) when n1 = n2 && a1.Length = a2.Length ->
        List.iter2 (fun x y ->
            try
                unifyRaw x y
            with Mismatch _ ->
                raise (Mismatch(expected, actual))) a1 a2
    | TFn(a1, b1), TFn(a2, b2) ->
        try
            unifyRaw a1 a2
            unifyRaw b1 b2
        with Mismatch _ ->
            raise (Mismatch(expected, actual))
    | TSkolem(_, i), TSkolem(_, j) when i = j -> ()
    | _ -> raise (Mismatch(expected, actual))

// ---------------------------------------------------------------------------
// Generalisation and instantiation

let generalize (t: Type) : Scheme =
    let vars = HashSet<int>()

    let rec go t =
        match prune t with
        | TVar v when v.Level > TypeState.Level -> vars.Add v.Id |> ignore
        | TCon(_, args) -> List.iter go args
        | TFn(a, b) ->
            go a
            go b
        | _ -> ()

    go t
    { Vars = List.ofSeq vars; Type = t }

let instantiate (s: Scheme) : Type =
    if s.Vars.IsEmpty then
        s.Type
    else
        let map = Dictionary<int, Type>()

        let rec go t =
            match prune t with
            | TVar v when List.contains v.Id s.Vars ->
                match map.TryGetValue v.Id with
                | true, t -> t
                | _ ->
                    let fresh = freshVar ()

                    match fresh with
                    | TVar f -> f.Constraints <- v.Constraints
                    | _ -> ()

                    map[v.Id] <- fresh
                    fresh
            | TCon(n, args) -> TCon(n, List.map go args)
            | TFn(a, b) -> TFn(go a, go b)
            | t -> t

        go s.Type

/// Split a function type into its parameter types and final result.
let rec arrows (t: Type) =
    match prune t with
    | TFn(a, b) ->
        let ps, r = arrows b
        a :: ps, r
    | t -> [], t

/// Find the first place where two types differ, for "the difference is ..." notes.
let rec firstDifference (a: Type) (b: Type) : (Type * Type) option =
    match prune a, prune b with
    | TCon(n1, a1), TCon(n2, a2) when n1 = n2 && a1.Length = a2.Length ->
        List.zip a1 a2 |> List.tryPick (fun (x, y) -> firstDifference x y)
    | TFn(x1, y1), TFn(x2, y2) ->
        match firstDifference x1 x2 with
        | Some d -> Some d
        | None -> firstDifference y1 y2
    | TVar _, _
    | _, TVar _
    | TError, _
    | _, TError -> None
    | TSkolem(_, i), TSkolem(_, j) when i = j -> None
    | x, y -> Some(x, y)
