/// Hindley-Milner type inference with Elm-style error messages.
module Forg.Check

open System.Collections.Generic
open Forg.Diagnostics
open Forg.Ast
open Forg.Types
open Forg.Env

exception TypeErr of Diagnostic

let private fail d = raise (TypeErr d)

let private code (s: string) = "`" + s + "`"

// ---------------------------------------------------------------------------
// Messages

/// Extra hints for common mistakes, based on the two types that did not match.
let private hintFor (expected: Type) (actual: Type) : string option =
    match resolve expected, resolve actual with
    | TCon("World", []), TFn(TCon("World", []), TCon("World", [])) ->
        Some "This looks like an effect that still needs a `World`. Did you forget to pass the world along as the last argument?"
    | TFn(TCon("World", []), TCon("World", [])), TCon("World", []) ->
        Some "This is already a `World`, but an effect (a function that still takes the `World`) is needed here. Try leaving out the world argument."
    | TCon(a, []), TCon(b, []) when a.Contains "." && b.Contains "." ->
        let ma = a.Substring(0, a.IndexOf '.')
        let mb = b.Substring(0, b.IndexOf '.')
        Some(sprintf "These are the abstract types of two different modules, `%s` and `%s`, so their values cannot be mixed, even if the modules were made the same way." ma mb)
    | TCon(n, []), _ when n.Contains "." ->
        let m = n.Substring(0, n.IndexOf '.')
        Some(sprintf "`%s` is abstract: outside `%s`, only the functions in `%s` can create values of this type or look inside them." n m m)
    | _, TCon(n, []) when n.Contains "." ->
        let m = n.Substring(0, n.IndexOf '.')
        Some(sprintf "`%s` is abstract: outside `%s`, only the functions in `%s` can create values of this type or look inside them." n m m)
    | TCon("Float", []), TCon("Int", []) ->
        Some "Forg never converts numbers on its own. Use `Int.toFloat` to turn an `Int` into a `Float`."
    | TCon("Int", []), TCon("Float", []) ->
        Some "Forg never converts numbers on its own. Use `Float.round` to turn a `Float` into an `Int`."
    | TCon("String", []), (TCon(("Int" | "Float" | "Bool"), []) as t) ->
        let article = if show t = "Int" then "an" else "a"
        Some(sprintf "Use `show` or string interpolation like \"{x}\" to turn %s %s into a `String`." article (code (show t)))
    | TCon("Result", [ ok; _ ]), a when resolve a = resolve ok ->
        Some "This function is given a `Result`, because the operation might fail. Use `match` on it to handle both `Ok` and `Err`, like `r -> match r [ Ok text -> ...; Err e -> ... ]`."
    | e, TCon("Result", [ ok; _ ]) when resolve e = resolve ok ->
        Some "This is a `Result`, so it might be an error. Use `match` to handle both `Ok` and `Err`."
    | e, TCon("Maybe", [ v ]) when resolve e = resolve v ->
        Some "This is a `Maybe`, so the value might be missing. Use `match` to handle both `Just` and `Nothing`."
    | _ -> None

let private differenceNote (p: Printer) (expected: Type) (actual: Type) : Para list =
    match firstDifference expected actual with
    | Some(e, a) when resolve e <> resolve expected || resolve a <> resolve actual ->
        [ Text(sprintf "The difference is that one has %s where the other has %s." (code (p.Print e)) (code (p.Print a))) ]
    | _ -> []

let private mismatch (reason: Reason) (expected: Type) (actual: Type) : Diagnostic =
    let p = Printer()
    let e = p.Print expected
    let a = p.Print actual
    let note = differenceNote p expected actual
    let hint =
        match hintFor expected actual with
        | Some h -> Some h
        | None ->
            match firstDifference expected actual with
            | Some(x, y) -> hintFor x y
            | None -> None

    let span, intro, details =
        match reason with
        | ArgReason(fn, i, sp) ->
            let who =
                match fn with
                | Some f -> code f
                | None -> "this function"

            sp,
            sprintf "The %s argument to %s is not what I expect:" (ordinal i) who,
            [ Text "This argument is:"; Block a; Text(sprintf "But %s needs the %s argument to be:" who (ordinal i)); Block e ]
        | IfCondition sp ->
            sp,
            "This `if` condition does not evaluate to a `Bool` value, `True` or `False`.",
            [ Text "It is:"; Block a; Text "But I need this `if` condition to be a `Bool` value." ]
        | IfBranches(_, elseSpan) ->
            elseSpan,
            "The two branches of this `if` produce different types of values.",
            [ Text "The `then` branch has type:"
              Block e
              Text "But the `else` branch is:"
              Block a ]
        | MatchArms(_, sp, i) ->
            sp,
            sprintf "The %s branch of this `match` does not match all the previous branches:" (ordinal i),
            [ Text(sprintf "The %s branch is:" (ordinal i)); Block a; Text "But all the previous branches result in:"; Block e ]
        | PatternReason sp ->
            sp,
            "This pattern does not match the value it is matched against:",
            [ Text "The pattern is for:"; Block a; Text "But the value being matched is:"; Block e ]
        | OperatorLeft(op, sp) ->
            sp,
            sprintf "The left side of (%s) is not what I expect:" op,
            [ Text "It is:"; Block a; Text(sprintf "But (%s) needs the left side to be:" op); Block e ]
        | OperatorRight(op, sp) ->
            sp,
            sprintf "The right side of (%s) is not what I expect:" op,
            [ Text "It is:"; Block a; Text(sprintf "But (%s) needs the right side to be:" op); Block e ]
        | ListElement(_, sp, i) ->
            sp,
            sprintf "The %s element of this list does not match the previous ones:" (ordinal i),
            [ Text(sprintf "The %s element is:" (ordinal i)); Block a; Text "But all the previous elements are:"; Block e ]
        | Annotation(name, sp) ->
            sp,
            sprintf "Something is off with the body of the %s definition:" (code name),
            [ Text "The body is:"; Block a; Text(sprintf "But the type annotation on %s says it should be:" (code name)); Block e ]
        | AnnotationExpr sp ->
            sp,
            "This expression does not match its type annotation:",
            [ Text "The expression is:"; Block a; Text "But the annotation says:"; Block e ]
        | RecordField(field, sp) ->
            sp,
            sprintf "The %s field of this record is not what I expect:" (code field),
            [ Text "It is:"; Block a; Text "But the record type needs it to be:"; Block e ]
        | ModuleMember(name, sigName, sp) ->
            sp,
            sprintf "The %s member of this module does not match the %s signature:" (code name) (code sigName),
            [ Text "It is:"; Block a; Text(sprintf "But the %s signature says it should be:" (code sigName)); Block e ]
        | CatchHandler sp ->
            sp,
            "The `catch` handler is not what I expect:",
            [ Text "It is:"
              Block a
              Text "But it has to take the error from the `?` and give the same type of value as the `try` body:"
              Block e ]
        | QuestionReason sp ->
            sp,
            "I can only use `?` on a `Result`:",
            [ Text "This is:"; Block a; Text "But `?` needs:"; Block e ]
        | TestReason(name, sp) ->
            sp,
            sprintf "The test \"%s\" does not evaluate to a `Bool`:" name,
            [ Text "It is:"; Block a; Text "But a test must be `True` or `False`." ]
        | MainType sp ->
            sp,
            "The `main` definition has the wrong type:",
            [ Text "It is:"; Block a; Text "But `main` must take the `World` and return it:"; Block e ]
        | Generic sp -> sp, "These types do not match:", [ Text "One is:"; Block a; Text "And the other is:"; Block e ]

    let hint =
        match reason, hint with
        | MainType _, None ->
            Some "A program's `main` takes the World and returns it with effects added, like `main world = Console.print \"Hello\" world`."
        | _, h -> h

    error "TYPE MISMATCH" span intro (details @ note) hint

let private reasonSpan reason =
    match reason with
    | ArgReason(_, _, s)
    | IfCondition s
    | IfBranches(_, s)
    | MatchArms(_, s, _)
    | PatternReason s
    | OperatorLeft(_, s)
    | OperatorRight(_, s)
    | ListElement(_, s, _)
    | Annotation(_, s)
    | AnnotationExpr s
    | RecordField(_, s)
    | MainType s
    | TestReason(_, s)
    | CatchHandler s
    | ModuleMember(_, _, s)
    | QuestionReason s
    | Generic s -> s

let private constraintFailed (reason: Reason) (c: Constraint) (t: Type) : Diagnostic =
    let p = Printer()
    let what = p.Print t

    let opName =
        match reason with
        | OperatorLeft(op, _)
        | OperatorRight(op, _) -> Some op
        | _ -> None

    let fnName =
        match reason with
        | ArgReason(Some f, i, _) -> Some(f, i)
        | _ -> None

    let intro =
        match opName, c with
        | _, _ when fnName.IsSome ->
            let f, i = fnName.Value
            sprintf "The %s argument to %s is not what I expect:" (ordinal i) (code f)
        | Some "!", _ -> "The `!` operator does not work on this value:"
        | Some "&", _ -> "The `&` operator does not work on this value:"
        | Some op, _ -> sprintf "I cannot use (%s) on this value:" op
        | None, WorldLike -> "The `!` operator does not work on this value:"
        | None, _ -> "This value cannot be used here:"

    let sigOf c =
        match c with
        | Num -> Some "Num"
        | Ord -> Some "Ord"
        | Append -> Some "Append"
        | _ -> None

    let hint =
        match c, resolve t with
        | _, TCon(typeName, _) when fnName.IsSome && (sigOf c).IsSome && not (List.contains typeName [ "Int"; "Float"; "String"; "List"; "Bool" ]) ->
            let f, _ = fnName.Value
            let s = (sigOf c).Value
            Some(sprintf "%s uses operators without an implicit parameter, so it only works with built-in types. To make it work with %s, give it one, like `%s {N::%s<a>} x::a = ...`." (code f) (code typeName) f s)
        | Num, TCon("String", []) -> Some "To put strings together, use `++`."
        | Num, TCon("List", _) -> Some "To put lists together, use `++`."
        | Num, TFn _ when opName = Some "-" ->
            Some "If you meant a negative number, put it in parentheses, like `f (-3)`. Without them, `f -3` means `f` minus 3."
        | WorldLike, _ ->
            Some "`!` and `&` work on a `World`, or on an effect, which is a function from `World` to `World`. Make sure the world has been passed in."
        | Eq, TFn _ -> Some "Functions cannot be compared with `==`, because there is no way to tell if two functions always give the same answer."
        | _ -> None

    error "TYPE MISMATCH" (reasonSpan reason) intro
        [ Text "It is:"; Block what; Text(sprintf "But this needs %s." (constraintText c)) ]
        hint

let private infinite (reason: Reason) (v: TV) (t: Type) : Diagnostic =
    let p = Printer()
    let name = p.Print(TVar v)

    error "INFINITE TYPE" (reasonSpan reason) "I am inferring a weird self-referential type here:"
        [ Text(sprintf "The type %s would have to be equal to:" (code name)); Block(p.Print t) ]
        (Some "This usually means a function is applied to itself, or something is used both as a function and as an argument to that same function. Try adding type annotations to find the problem.")

let private unify (reason: Reason) (expected: Type) (actual: Type) =
    try
        unifyRaw expected actual
    with
    | Mismatch _ -> fail (mismatch reason expected actual)
    | ConstraintFailed(c, t) -> fail (constraintFailed reason c t)
    | InfiniteType(v, t) -> fail (infinite reason v t)

let private unknownName (kind: string) (name: Name) (candidates: string seq) : Diagnostic =
    let close = suggestions name.Text candidates

    let intro =
        match name.Text.Split('.') with
        | [| m; f |] when candidates |> Seq.exists (fun c -> c.StartsWith(m + ".")) ->
            sprintf "The %s module does not have a %s %s:" (code m) (code f) kind
        | _ -> sprintf "I cannot find a %s %s:" (code name.Text) kind

    let details =
        match close with
        | [] -> []
        | xs -> [ Text "These names seem close though:"; Block(String.concat "\n" xs) ]

    let inModule =
        candidates |> Seq.tryFind (fun c -> c.EndsWith("." + name.Text) && System.Char.IsUpper c[0] && c.Split('.').Length = 2)

    let hint =
        match close, inModule with
        | _, Some q when not (name.Text.Contains ".") ->
            let m = q.Substring(0, q.IndexOf '.')
            Some(sprintf "%s is defined in the %s module. Write %s, or add it to the import: `import ... exposing [ %s ]`." (code name.Text) (code m) (code q) name.Text)
        | _ ->
        match close with
        | [] when System.Char.IsUpper name.Text[0] && not (name.Text.Contains ".") ->
            Some "Constructors must be declared in a type, like `Shape = type | Circle r::Float | Square s::Float`."
        | [] -> Some "Is there a typo? Names are case sensitive."
        | _ -> None

    error (if kind = "type" then "UNKNOWN TYPE" else "UNKNOWN NAME") name.Span intro details hint

// ---------------------------------------------------------------------------
// The checker

type private Env =
    { Locals: Map<string, Scheme>
      /// Type variables in scope from annotations, by name.
      TypeVars: Map<string, Type>
      /// How many leading implicit parameters each function in scope has.
      ImplicitCounts: Map<string, int>
      /// Implicit parameters in scope (`{S::Show<a>}`), which can fill in other implicit parameters.
      ImplicitParams: (string * Type) list }

let private emptyEnv =
    { Locals = Map.empty
      TypeVars = Map.empty
      ImplicitCounts = Map.empty
      ImplicitParams = [] }

/// An implicit parameter that has to be filled in once the types are known.
type private Pending =
    { Required: Type
      Function: string
      Span: Span
      LocalCandidates: (string * Type) list
      mutable Chosen: ImplicitArg option }

/// Could these two types be made equal? (No side effects; type variables match anything.)
let rec private couldMatch (a: Type) (b: Type) =
    match prune a, prune b with
    | TVar _, _
    | _, TVar _
    | TError, _
    | _, TError -> true
    | TCon(n1, a1), TCon(n2, a2) -> n1 = n2 && a1.Length = a2.Length && List.forall2 couldMatch a1 a2
    | TFn(a1, b1), TFn(a2, b2) -> couldMatch a1 a2 && couldMatch b1 b2
    | TSkolem(_, i), TSkolem(_, j) -> i = j
    | _ -> false

/// Does the type contain a type variable that has been generalised (is polymorphic)?
let rec private hasGenericVar (t: Type) =
    match prune t with
    | TVar v -> v.Level > TypeState.Level
    | TCon(_, args) -> List.exists hasGenericVar args
    | TFn(a, b) -> hasGenericVar a || hasGenericVar b
    | _ -> false

type Checker(m: Module, target: Prelude.Target) =
    let diagnostics = List<Diagnostic>()
    let ctors = Dictionary<string, CtorInfo>()
    let records = Dictionary<string, RecordInfo>()
    let typeArity = Dictionary<string, int>()
    let fieldIndex = refDict<Expr, int> ()
    let recordOf = refDict<Expr, RecordInfo> ()
    let globals = Dictionary<string, Scheme>()
    let builtins = Dictionary<string, Scheme>()
    /// Target-only builtins that do not exist on this target, with the targets they do exist on.
    let notOnTarget = Dictionary<string, Prelude.Target list>()
    let mutable skolemId = 0
    /// The enclosing `try` expressions: their error type and the local names in scope at the `try`.
    let mutable tries: (Type * Map<string, Scheme>) list = []
    let signatures = Dictionary<string, RecordInfo>()
    /// Record types declared in the prelude.
    let preludeRecords = HashSet<string>()
    let mutable recordHint: RecordInfo option = None
    /// Abstract type members of each signature, in order (they follow the signature's own parameters).
    let sigAbstract = Dictionary<string, string list>()
    /// Type aliases: parameters and the type they stand for.
    let aliases = Dictionary<string, Name list * TypeExpr>()
    /// Abstract types of sealed modules, like `IntSet.T`.
    let opaqueTypes = Dictionary<string, Type>()
    /// Imported .NET members: forg name -> runtime spec.
    let imports = Dictionary<string, string>()
    /// .NET types used by imports, by forg name.
    let dotnetTypes = Dictionary<string, System.Type>()
    let memberAccess = refDict<Expr, string * int> ()
    let moduleOf = refDict<Expr, RecordInfo> ()
    let pending = List<Pending>()
    let implicitSlots = refDict<Expr, Pending list> ()
    /// Operators on user-defined types: the implicit module to call, and the member index.
    let operatorSlots = refDict<Expr, Pending * int> ()
    /// Operators whose operand type is decided at the end of their definition group, once it is known:
    /// the environment, the operator expression, its symbol, the built-in constraint, the operand type
    /// and the span to blame.
    let deferredOps = List<Env * Expr * string * Constraint * Type * Span>()
    /// Modules marked `implicit`, with their number of implicit parameters.
    let implicitModules = List<string * Scheme * int>()

    // ---- types ------------------------------------------------------------

    let rec convertType (vars: Dictionary<string, Type>) (makeVar: string -> Type) (t: TypeExpr) : Type =
        match t with
        | TypeExpr.TVar n ->
            match vars.TryGetValue n.Text with
            | true, v -> v
            | _ ->
                let v = makeVar n.Text
                vars[n.Text] <- v
                v
        | TypeExpr.TFun(a, b, _) -> TFn(convertType vars makeVar a, convertType vars makeVar b)
        | TypeExpr.TName(n, [], _) when vars.ContainsKey n.Text -> vars[n.Text]
        | TypeExpr.TName(n, [], _) when opaqueTypes.ContainsKey n.Text -> opaqueTypes[n.Text]
        | TypeExpr.TName(n, args, _) when aliases.ContainsKey n.Text && (fst aliases[n.Text]).Length = args.Length ->
            let ps, target = aliases[n.Text]
            let aliasVars = Dictionary<string, Type>()

            for p, a in List.zip ps args do
                aliasVars[p.Text] <- convertType vars makeVar a

            convertType aliasVars makeVar target
        | TypeExpr.TName(n, args, sp) ->
            match typeArity.TryGetValue n.Text with
            | true, arity when arity = args.Length ->
                let hidden =
                    match sigAbstract.TryGetValue n.Text with
                    | true, members -> members |> List.map (fun m -> makeVar (n.Text + "." + m))
                    | _ -> []

                TCon(n.Text, (args |> List.map (convertType vars makeVar)) @ hidden)
            | true, arity ->
                fail (
                    error "BAD TYPE ARGUMENTS" sp
                        (sprintf "The %s type needs %d type argument%s, but I see %d:" (code n.Text) arity (if arity = 1 then "" else "s") args.Length)
                        []
                        (if arity = 0 then Some(sprintf "Write just %s, without `<...>`." (code n.Text)) else Some(sprintf "Write it like %s<%s>." n.Text (String.concat ", " (List.init arity (fun i -> string (char (int 'a' + i)))))))
                )
            | _ -> fail (unknownName "type" n typeArity.Keys)

    let flexible (vars: Dictionary<string, Type>) = convertType vars (fun _ -> freshVar ())

    let skolem (vars: Dictionary<string, Type>) =
        convertType vars (fun name ->
            skolemId <- skolemId + 1
            TSkolem(name, skolemId))

    let declareTypes () =
        for name, arity in Prelude.builtinTypes do
            typeArity[name] <- arity

        let addCtor typeName tag (siblings: (string * int) list) hidden (vars: int list) (fields: Type list) (result: Type) =
            let name, arity = siblings[tag]

            ctors[name] <-
                { Name = name
                  TypeName = typeName
                  Tag = tag
                  Arity = arity
                  Siblings = siblings
                  Scheme =
                    { Vars = vars
                      Type = List.foldBack (fun f acc -> TFn(f, acc)) fields result }
                  Hidden = hidden }

        // Built-in sum types.
        TypeState.Level <- 1
        let a = freshVar ()
        let e = freshVar ()
        TypeState.Level <- 0

        let idOf t =
            match t with
            | TVar v -> v.Id
            | _ -> 0

        addCtor "Bool" 0 [ "True", 0; "False", 0 ] false [] [] tBool
        addCtor "Bool" 1 [ "True", 0; "False", 0 ] false [] [] tBool
        addCtor "Maybe" 0 [ "Just", 1; "Nothing", 0 ] false [ idOf a ] [ a ] (tMaybe a)
        addCtor "Maybe" 1 [ "Just", 1; "Nothing", 0 ] false [ idOf a ] [] (tMaybe a)
        addCtor "Result" 0 [ "Ok", 1; "Err", 1 ] false [ idOf a; idOf e ] [ a ] (tResult a e)
        addCtor "Result" 1 [ "Ok", 1; "Err", 1 ] false [ idOf a; idOf e ] [ e ] (tResult a e)
        let events = [ "Print", 1; "ReadLine", 0; "ReadFile", 1; "WriteFile", 2; "Sleep", 1; "Barrier", 0; "DotNet", 1 ]
        let tEvent = TCon("Event", [])
        addCtor "Event" 0 events false [] [ tString ] tEvent
        addCtor "Event" 1 events false [] [] tEvent
        addCtor "Event" 2 events false [] [ tString ] tEvent
        addCtor "Event" 3 events false [] [ tString; tString ] tEvent
        addCtor "Event" 4 events false [] [ tInt ] tEvent
        addCtor "Event" 5 events false [] [] tEvent
        addCtor "Event" 6 events false [] [ tString ] tEvent
        addCtor "List" 0 [ "Nil", 0; "Cons", 2 ] true [ idOf a ] [] (tList a)
        addCtor "List" 1 [ "Nil", 0; "Cons", 2 ] true [ idOf a ] [ a; tList a ] (tList a)

        let typeDecls =
            m.Decls
            |> List.choose (function
                | DType t -> Some t
                | _ -> None)

        // First register all names, so types can refer to each other.
        for t in typeDecls do
            match t.Body with
            | Alias target -> aliases[t.Name.Text] <- (t.TParams, target)
            | _ -> ()

            if typeArity.ContainsKey t.Name.Text then
                diagnostics.Add(
                    error "DUPLICATE TYPE" t.Name.Span (sprintf "There are multiple types named %s:" (code t.Name.Text)) []
                        (Some "Rename one of them, so I know which one you mean.")
                )
            else
                typeArity[t.Name.Text] <- t.TParams.Length

        let sigDecls =
            m.Decls
            |> List.choose (function
                | DSigDecl s -> Some s
                | _ -> None)

        for s in sigDecls do
            if typeArity.ContainsKey s.Name.Text then
                diagnostics.Add(
                    error "DUPLICATE TYPE" s.Name.Span (sprintf "There are multiple types or signatures named %s:" (code s.Name.Text)) []
                        (Some "Rename one of them, so I know which one you mean.")
                )
            else
                typeArity[s.Name.Text] <- s.TParams.Length

        for s in sigDecls do
            try
                TypeState.Level <- 1
                let vars = Dictionary<string, Type>()
                let paramVars = s.TParams |> List.map (fun p -> let v = freshVar () in vars[p.Text] <- v; v)
                let abstractVars = s.Abstract |> List.map (fun a -> let v = freshVar () in vars[a.Text] <- v; v)

                let members =
                    s.Members
                    |> List.map (fun (n, te) ->
                        n.Text,
                        convertType vars (fun name ->
                            fail (
                                error "UNBOUND TYPE VARIABLE" te.Span
                                    (sprintf "The %s signature uses an unbound type variable %s:" (code s.Name.Text) (code name)) []
                                    (Some(sprintf "Add it as a parameter of the signature, like %s<%s> = sig where [ ... ]" s.Name.Text name))
                            )) te)

                signatures[s.Name.Text] <-
                    { Name = s.Name.Text
                      Fields = members
                      Params = (paramVars @ abstractVars) |> List.map idOf
                      Type = TCon(s.Name.Text, paramVars @ abstractVars) }

                if not s.Abstract.IsEmpty then
                    sigAbstract[s.Name.Text] <- s.Abstract |> List.map (fun a -> a.Text)
                    TypeState.VisibleArity[s.Name.Text] <- s.TParams.Length
            with TypeErr d ->
                diagnostics.Add d

        for t in typeDecls do
            try
                TypeState.Level <- 1
                let vars = Dictionary<string, Type>()
                let paramVars = t.TParams |> List.map (fun p -> let v = freshVar () in vars[p.Text] <- v; v)
                let ids = paramVars |> List.map idOf
                let result = TCon(t.Name.Text, paramVars)

                let convert (te: TypeExpr) =
                    convertType vars (fun name ->
                        fail (
                            error "UNBOUND TYPE VARIABLE" te.Span
                                (sprintf "The %s type uses an unbound type variable %s:" (code t.Name.Text) (code name)) []
                                (Some(sprintf "Add it as a type parameter, like %s<%s> = type ..." t.Name.Text name))
                        )) te

                match t.Body with
                | Record fields ->
                    let fs = fields |> List.map (fun (n, te) -> n.Text, convert te)
                    if t.Span.File.StartsWith Modules.preludePrefix then preludeRecords.Add t.Name.Text |> ignore

                    records[t.Name.Text] <-
                        { Name = t.Name.Text
                          Fields = fs
                          Params = ids
                          Type = result }
                | Sum cs ->
                    let siblings = cs |> List.map (fun c -> c.Name.Text, c.Fields.Length)

                    cs
                    |> List.iteri (fun i c ->
                        if ctors.ContainsKey c.Name.Text then
                            fail (
                                error "DUPLICATE CONSTRUCTOR" c.Name.Span
                                    (sprintf "The constructor %s is already defined by another type:" (code c.Name.Text)) []
                                    (Some "Constructor names must be unique within a module.")
                            )

                        // The constructors of the prelude's types (Map, Set, Vector) are hidden from programs.
                        let hidden = t.Span.File.StartsWith Modules.preludePrefix
                        addCtor t.Name.Text i siblings hidden ids (c.Fields |> List.map (fun f -> convert f.Type)) result)
                | Alias _ -> ()
            with TypeErr d ->
                diagnostics.Add d

        TypeState.Level <- 0

    // ---- names ------------------------------------------------------------

    /// Every top-level name in the program (including imported modules), known before checking.
    let topLevelNames =
        m.Decls
        |> List.choose (function
            | DValue v -> Some v.Name.Text
            | _ -> None)

    let allNames (env: Env) =
        Seq.concat [ env.Locals |> Map.toSeq |> Seq.map fst; topLevelNames :> seq<_>; globals.Keys :> seq<_>; builtins.Keys :> seq<_> ]

    let tryValue (env: Env) (name: string) : Scheme option =
        match env.Locals.TryFind name with
        | Some s -> Some s
        | None ->
            match globals.TryGetValue name with
            | true, s -> Some s
            | _ ->
                match builtins.TryGetValue name with
                | true, s -> Some s
                | _ -> None

    /// A variable, or `M.member` for a module value `M`.
    let lookupVar (env: Env) (e: Expr) (n: Name) : Type =
        match notOnTarget.TryGetValue n.Text with
        | true, targets when not (env.Locals.ContainsKey n.Text || globals.ContainsKey n.Text) ->
            let names = targets |> List.map (fun t -> t.Name) |> String.concat ", "

            fail (
                error "NOT ON THIS TARGET" n.Span
                    (sprintf "%s does not exist on the %s target:" (code n.Text) (code target.Name))
                    [ Text(sprintf "It only exists on: %s." names)
                      Text "Everything in the core library works on every target, but this one needs something that not every platform has." ]
                    (Some "Use only core builtins in code meant for every target, or pass the effect in from target-specific code.")
            )
        | _ -> ()

        match tryValue env n.Text with
        | Some s -> instantiate s
        | None ->
            let dot = n.Text.IndexOf '.'

            match (if dot > 0 then tryValue env (n.Text.Substring(0, dot)) else None) with
            | Some moduleScheme ->
                let moduleName = n.Text.Substring(0, dot)
                let memberName = n.Text.Substring(dot + 1)
                let tm = instantiate moduleScheme

                match prune tm with
                | TCon(sigName, _) when signatures.ContainsKey sigName ->
                    let info = signatures[sigName]

                    if not (List.contains memberName info.FieldNames) then
                        let close = suggestions memberName info.FieldNames

                        fail (
                            error "UNKNOWN MEMBER" n.Span
                                (sprintf "The %s module (a %s) does not have a %s member:" (code moduleName) (code sigName) (code memberName))
                                (match close with
                                 | [] -> [ Text(sprintf "The %s signature has these members:" (code sigName)); Block(String.concat "\n" info.FieldNames) ]
                                 | xs -> [ Text "Maybe you want one of these?"; Block(String.concat "\n" xs) ])
                                None
                        )

                    let t, fields = info.Instantiate()
                    unifyRaw t tm
                    memberAccess[e] <- (moduleName, info.Index memberName)
                    fields |> List.find (fun (f, _) -> f = memberName) |> snd
                | TError -> TError
                | other ->
                    fail (
                        error "NOT A MODULE" n.Span (sprintf "%s is not a module, so it has no %s member:" (code moduleName) (code (n.Text.Substring(dot + 1))))
                            [ Text "It is:"; Block(show other) ]
                            (Some "Members can only be read from modules with a signature, like `S.show` where `S` has the type `Show<a>`.")
                    )
            | None -> fail (unknownName "variable" n (allNames env))

    /// The candidates and resolution of implicit parameters happen at the end (see Run), once types are known.
    let implicitCount (env: Env) (name: string) = env.ImplicitCounts.TryFind name |> Option.defaultValue 0

    let lookupCtor (n: Name) : CtorInfo =
        match ctors.TryGetValue n.Text with
        | true, c when not c.Hidden || n.Span.File.StartsWith Modules.preludePrefix -> c
        | _ ->
            let visible = ctors.Values |> Seq.filter (fun c -> not c.Hidden) |> Seq.map (fun c -> c.Name)
            fail (unknownName "constructor" n visible)

    let recordWithFields (sp: Span) (names: string list) (exact: bool) : RecordInfo =
        let candidates =
            records.Values
            |> Seq.filter (fun r ->
                if exact then
                    Set.ofList r.FieldNames = Set.ofList names
                else
                    names |> List.forall (fun n -> List.contains n r.FieldNames))
            |> List.ofSeq

        // A record type of the prelude (Map.Entry) never makes a program's own records ambiguous.
        let candidates =
            match candidates |> List.filter (fun r -> not (preludeRecords.Contains r.Name)) with
            | [] -> candidates
            | own -> own

        match candidates with
        | [ r ] -> r
        | [] ->
            let fieldsText = names |> List.map code |> String.concat ", "

            let close =
                records.Values
                |> Seq.sortByDescending (fun r -> names |> List.filter (fun n -> List.contains n r.FieldNames) |> List.length)
                |> Seq.truncate 3
                |> Seq.map (fun r -> sprintf "%s = type %s" r.Name (r.Fields |> List.map (fun (n, t) -> n + "::" + show t) |> String.concat ", "))
                |> List.ofSeq

            fail (
                error "UNKNOWN RECORD" sp
                    (sprintf "I cannot find a record type with %s %s:" (if exact then "exactly the fields" else "the fields") fieldsText)
                    (if close.IsEmpty then [] else [ Text "These record types exist:"; Block(String.concat "\n" close) ])
                    (Some "Records must be declared as a type first, like `Person = type name::String, age::Int`.")
            )
        | many ->
            fail (
                error "AMBIGUOUS RECORD" sp
                    "I cannot tell which record type this is. Several types have these fields:"
                    [ Block(many |> List.map (fun r -> r.Name) |> String.concat "\n") ]
                    (Some "Add a type annotation, like `(value :: Person)`, so I know which one you mean.")
            )

    let fieldMissing (sp: Span) (r: RecordInfo) (field: Name) : Diagnostic =
        let close = suggestions field.Text r.FieldNames

        error "UNKNOWN FIELD" field.Span (sprintf "This %s record does not have a %s field:" (code r.Name) (code field.Text))
            (match close with
             | [] -> [ Text "It has these fields:"; Block(String.concat "\n" r.FieldNames) ]
             | xs -> [ Text "Maybe you want one of these?"; Block(String.concat "\n" xs) ])
            None

    // ---- patterns ---------------------------------------------------------

    let rec checkPattern (bindings: Dictionary<string, Type>) (p: Pattern) (expected: Type) : unit =
        let bind (n: Name) t =
            if bindings.ContainsKey n.Text then
                fail (
                    error "DUPLICATE PATTERN VARIABLE" n.Span (sprintf "The name %s is used more than once in this pattern:" (code n.Text)) []
                        (Some "Each variable in a pattern must have its own name. Use `_` for parts you do not need.")
                )

            bindings[n.Text] <- t

        match p with
        | PWild _ -> ()
        | PVar n -> bind n expected
        | PInt(_, sp) -> unify (PatternReason sp) expected tInt
        | PString(_, sp) -> unify (PatternReason sp) expected tString
        | PCon(n, args, sp) ->
            let c = lookupCtor n

            if args.Length <> c.Arity then
                fail (
                    error "BAD PATTERN" sp
                        (sprintf "The %s constructor needs %d argument%s, but this pattern has %d:" (code n.Text) c.Arity (if c.Arity = 1 then "" else "s") args.Length)
                        []
                        (Some(sprintf "Write it like %s%s." n.Text (String.replicate c.Arity " _")))
                )

            let fields, result = arrows (instantiate c.Scheme)
            unify (PatternReason sp) expected result
            List.iter2 (checkPattern bindings) args fields
        | PList(items, rest, sp) ->
            let a = freshVar ()
            unify (PatternReason sp) expected (tList a)

            for i in items do
                checkPattern bindings i a

            rest |> Option.iter (fun r -> checkPattern bindings r (tList a))

    // ---- expressions ------------------------------------------------------

    let rec infer (env: Env) (e: Expr) : Type =
        match e with
        | EVar n when ctors.ContainsKey n.Text && not ctors[n.Text].Hidden -> instantiate ctors[n.Text].Scheme
        | EVar n -> withImplicits env e n.Text (lookupVar env e n) []
        | ECon n when not (ctors.ContainsKey n.Text) && (tryValue env n.Text).IsSome ->
            withImplicits env e n.Text (lookupVar env e n) []
        | ECon n -> instantiate (lookupCtor n).Scheme
        | EInt _ -> tInt
        | EFloat _ -> tFloat
        | EString(parts, _) ->
            for part in parts do
                match part with
                | Interp x -> infer env x |> ignore
                | Lit _ -> ()

            tString
        | EApp _ -> inferApp env e
        | ELam(ps, body, _) ->
            let vars = Dictionary<string, Type>(env.TypeVars)

            let pts =
                ps
                |> List.map (fun p ->
                    p.Name.Text,
                    match p.Type with
                    | Some t -> flexible vars t
                    | None -> freshVar ())

            let locals = pts |> List.fold (fun acc (n, t) -> Map.add n (mono t) acc) env.Locals
            let tb = infer { env with Locals = locals } body
            List.foldBack (fun (_, t) acc -> TFn(t, acc)) pts tb
        | EIf(c, t, f, _) ->
            unify (IfCondition c.Span) tBool (infer env c)
            let tt = infer env t
            let tf = infer env f
            unify (IfBranches(t.Span, f.Span)) tt tf
            tt
        | EMatch(scrutinee, arms, sp) ->
            let ts = infer env scrutinee
            let mutable result = None

            arms
            |> List.iteri (fun i arm ->
                let bindings = Dictionary<string, Type>()
                checkPattern bindings arm.Pattern ts
                let locals = bindings |> Seq.fold (fun acc kv -> Map.add kv.Key (mono kv.Value) acc) env.Locals
                let tb = infer { env with Locals = locals } arm.Body

                match result with
                | None -> result <- Some(tb, arm.Body.Span)
                | Some(first, firstSpan) -> unify (MatchArms(firstSpan, arm.Body.Span, i + 1)) first tb)

            let missingCases = Exhaustive.check ctors (arms |> List.map (fun a -> a.Pattern))

            if not missingCases.IsEmpty then
                diagnostics.Add(
                    error "MISSING PATTERNS" { sp with End = scrutinee.Span.End } "This `match` does not have branches for all possibilities:"
                        [ Text "Missing possibilities include:"; Block(String.concat "\n" missingCases) ]
                        (Some "Forg functions never crash, so every possibility needs a branch. Add branches for these, or use `_` to cover the rest.")
                )

            match result with
            | Some(t, _) -> t
            | None -> freshVar ()
        | ELet(d, body, _) ->
            let env' = inferGroup env [ DValue d ]
            infer env' body
        | EBinOp(op, l, r, _) -> inferOp env e op l r
        | EBarrier(x, sp) ->
            let t = freshConstrained WorldLike
            unify (OperatorLeft("!", x.Span)) t (infer env x)
            t
        | ENeg(x, _) ->
            let tx = infer env x
            deferredOps.Add(env, e, "negate", Num, tx, x.Span)
            tx
        | EField(r, f, sp) ->
            let tr = infer env r

            let info =
                match prune tr with
                | TCon(n, _) when records.ContainsKey n -> records[n]
                | TVar _ -> recordWithFields sp [ f.Text ] false
                | TError -> raise (TypeErr(error "" sp "" [] None))
                | other ->
                    fail (
                        error "NOT A RECORD" r.Span (sprintf "This is not a record, so it has no %s field:" (code f.Text))
                            [ Text "It is:"; Block(show other) ]
                            None
                    )

            if not (List.contains f.Text info.FieldNames) then fail (fieldMissing sp info f)
            let t, fields = info.Instantiate()
            unify (Generic r.Span) t tr
            fieldIndex[e] <- info.Index f.Text
            fields |> List.find (fun (n, _) -> n = f.Text) |> snd
        | ERecord(fields, sp) ->
            let names = fields |> List.map (fun (n, _) -> n.Text)

            match names |> List.countBy id |> List.tryFind (fun (_, c) -> c > 1) with
            | Some(dup, _) ->
                let n = fields |> List.findBack (fun (n, _) -> n.Text = dup) |> fst
                fail (error "DUPLICATE FIELD" n.Span (sprintf "This record has the field %s more than once:" (code dup)) [] None)
            | None -> ()

            let info =
                match recordHint with
                | Some(hinted: RecordInfo) when Set.ofList hinted.FieldNames = Set.ofList names -> hinted
                | _ -> recordWithFields sp names true

            recordHint <- None
            let t, types = info.Instantiate()

            for n, v in fields do
                let ft = types |> List.find (fun (x, _) -> x = n.Text) |> snd
                unify (RecordField(n.Text, v.Span)) ft (infer env v)

            recordOf[e] <- info
            t
        | EUpdate(r, fields, sp) ->
            let tr = infer env r

            let info =
                match prune tr with
                | TCon(n, _) when records.ContainsKey n -> records[n]
                | _ -> recordWithFields sp (fields |> List.map (fun (n, _) -> n.Text)) false

            let t, types = info.Instantiate()
            unify (Generic r.Span) t tr

            for n, v in fields do
                match types |> List.tryFind (fun (x, _) -> x = n.Text) with
                | Some(_, ft) -> unify (RecordField(n.Text, v.Span)) ft (infer env v)
                | None -> fail (fieldMissing sp info n)

            recordOf[e] <- info
            t
        | EList(items, _) ->
            let a = freshVar ()
            let mutable first = None

            items
            |> List.iteri (fun i x ->
                let t = infer env x

                match first with
                | None ->
                    unify (Generic x.Span) a t
                    first <- Some x.Span
                | Some f -> unify (ListElement(f, x.Span, i + 1)) a t)

            tList a
        | EAnnot(EModule(decls, msp) as moduleExpr, te, sp) ->
            let vars = Dictionary<string, Type>(env.TypeVars)
            let t = flexible vars te

            match prune t with
            | TCon(sigName, _) when signatures.ContainsKey sigName ->
                let info = signatures[sigName]
                let st, members = info.Instantiate()
                unifyRaw st t

                // Abstract type members: inside the module they are known (`T = type Tree<a>`).
                let abstractNames = sigAbstract.TryGetValue sigName |> function | true, ns -> ns | _ -> []

                let slots =
                    match prune st with
                    | TCon(_, args) -> args |> List.skip (args.Length - abstractNames.Length)
                    | _ -> []

                for n, slot in List.zip abstractNames slots do
                    vars[n] <- slot

                for d in decls do
                    match d with
                    | DType { Name = n; TParams = []; Body = Alias target } when List.contains n.Text abstractNames ->
                        unify (Generic target.Span) vars[n.Text] (flexible vars target)
                    | DType td ->
                        fail (
                            error "TYPE IN MODULE" td.Name.Span
                                (sprintf "%s is not an abstract type member of the %s signature:" (code td.Name.Text) (code sigName))
                                [ Text "Inside a module, `T = type ...` defines one of the abstract types the signature declares with `T :: type`." ]
                                (Some "Declare other types at the top level of the file.")
                        )
                    | _ -> ()

                let moduleEnv =
                    { env with TypeVars = vars |> Seq.fold (fun acc kv -> Map.add kv.Key kv.Value acc) env.TypeVars }

                let env' = inferGroup moduleEnv decls

                let defined =
                    decls
                    |> List.choose (function
                        | DValue v -> Some(v.Name.Text, v)
                        | _ -> None)
                    |> Map.ofList

                let missing = members |> List.filter (fun (n, _) -> not (defined.ContainsKey n))

                if not missing.IsEmpty then
                    let p = Printer()

                    fail (
                        error "MISSING MEMBERS" te.Span
                            (sprintf "This module does not have everything the %s signature needs:" (code sigName))
                            [ Text "These members are missing:"
                              Block(missing |> List.map (fun (n, mt) -> sprintf "%s :: %s" n (p.Print mt)) |> String.concat "\n") ]
                            (Some "Add a definition for each of them inside the module.")
                    )

                for n, mt in members do
                    let d = defined[n]
                    unify (ModuleMember(n, sigName, d.Name.Span)) mt (instantiate env'.Locals[n])

                moduleOf[moduleExpr] <- info
                t
            | _ ->
                fail (
                    error "NOT A SIGNATURE" te.Span "A module has to be checked against a signature, but this is not one:"
                        [ Text "It is:"; Block(show t) ]
                        (Some "Declare a signature like `Show<a> = sig where [ show :: a -> String ]` and write `module where [ ... ] :: Show<Person>`.")
                )
        | EAnnot(x, te, sp) ->
            let vars = Dictionary<string, Type>(env.TypeVars)
            let t = flexible vars te

            match x, prune t with
            | ERecord _, TCon(n, _) when records.ContainsKey n -> recordHint <- Some records[n]
            | _ -> ()

            unify (AnnotationExpr x.Span) t (infer env x)
            t
        | EModule(_, sp) ->
            fail (
                error "MODULE NEEDS A SIGNATURE" sp "I need to know the signature of this module:"
                    [ Text "The signature says which members the module has and what their types are. Everything else in the module stays private." ]
                    (Some "Add it after the module, like `module where [ ... ] :: Show<Person>`.")
            )
        | EImplicitArg(_, sp) ->
            fail (
                error "UNEXPECTED IMPLICIT" sp "I did not expect an implicit argument here:"
                    [ Text "`{M}` passes a module explicitly to a function with implicit parameters, like `describe {ShowPerson} ola`. It has to come right after the function, before the other arguments." ]
                    None
            )
        | ETry(body, handler, _) ->
            let errType = freshVar ()
            tries <- (errType, env.Locals) :: tries

            let tb =
                try
                    infer env body
                finally
                    tries <- List.tail tries

            unify (CatchHandler handler.Span) (TFn(errType, tb)) (infer env handler)
            tb
        | EQuestion(x, sp) ->
            match tries with
            | [] ->
                fail (
                    error "MISPLACED ?" sp "I found a `?` that is not inside a `try`:"
                        [ Text "A `?` takes the value out of an `Ok`. If it is an `Err`, the `catch` handler of the surrounding `try` is used instead, so there has to be one." ]
                        (Some "Wrap the expression like `try ... catch (e -> ...)`, or use `match` on the `Result`.")
                )
            | (errType, outerLocals) :: _ ->
                // The value is checked before the rest of the `try` runs, so it can only use names from outside it.
                let rec names e =
                    match e with
                    | EVar n -> [ n ]
                    | EApp(a, b, _)
                    | EBinOp(_, a, b, _) -> names a @ names b
                    | EQuestion(a, _)
                    | EField(a, _, _)
                    | EBarrier(a, _)
                    | ENeg(a, _)
                    | EAnnot(a, _, _) -> names a
                    | EString(parts, _) ->
                        parts
                        |> List.collect (function
                            | Interp x -> names x
                            | Lit _ -> [])
                    | EList(xs, _) -> List.collect names xs
                    | ERecord(fs, _) -> fs |> List.collect (snd >> names)
                    | EUpdate(r, fs, _) -> names r @ (fs |> List.collect (snd >> names))
                    | EIf(a, b, c, _) -> names a @ names b @ names c
                    | ELam(_, b, _) -> names b
                    | EMatch(a, arms, _) -> names a @ (arms |> List.collect (fun arm -> names arm.Body))
                    | ELet(d, b, _) -> names d.Body @ names b
                    | ETry(a, b, _) -> names a @ names b
                    | EImplicitArg(x, _) -> names x
                    | EModule _
                    | ECon _
                    | EInt _
                    | EFloat _ -> []

                let inner =
                    names x
                    |> List.tryFind (fun n ->
                        match env.Locals.TryFind n.Text, outerLocals.TryFind n.Text with
                        | Some s, Some o -> not (obj.ReferenceEquals(s, o))
                        | Some _, None -> true
                        | _ -> false)

                match inner with
                | Some n ->
                    fail (
                        error "? TOO DEEP" n.Span (sprintf "This `?` uses %s, which is defined inside the `try`:" (code n.Text))
                            [ Text "All the `?` values in a `try` are checked before the rest of it runs, so they can only use names from outside the `try`." ]
                            (Some "Move the `try` further in, so it is inside the place that defines this name, or use `match` on the `Result`.")
                    )
                | None -> ()

                let ok = freshVar ()
                unify (QuestionReason x.Span) (tResult ok errType) (infer env x)
                ok

    /// Applications are checked as a whole (`f a b c`) so messages can say "the 2nd argument to `f`".
    and inferApp (env: Env) (e: Expr) : Type =
        let rec spine e acc =
            match e with
            | EApp(f, a, _) -> spine f (a :: acc)
            | f -> f, acc

        let head, allArgs = spine e []

        let fnName =
            match head with
            | EVar n
            | ECon n -> Some n.Text
            | _ -> None

        let explicitImplicits =
            allArgs
            |> List.takeWhile (function
                | EImplicitArg _ -> true
                | _ -> false)

        let args = allArgs |> List.skip explicitImplicits.Length

        let mutable t =
            match head, explicitImplicits with
            | _, [] -> infer env head
            | EVar n, _ -> withImplicits env head n.Text (lookupVar env head n) explicitImplicits
            | ECon n, _ when not (ctors.ContainsKey n.Text) -> withImplicits env head n.Text (lookupVar env head n) explicitImplicits
            | _, first :: _ ->
                fail (error "UNEXPECTED IMPLICIT" first.Span "This function does not take implicit arguments:" [] None)

        args
        |> List.iteri (fun i arg ->
            match prune t with
            | TFn(p, r) ->
                unify (ArgReason(fnName, i + 1, arg.Span)) p (infer env arg)
                t <- r
            | TVar _ ->
                let p = freshVar ()
                let r = freshVar ()
                unify (Generic head.Span) t (TFn(p, r))
                unify (ArgReason(fnName, i + 1, arg.Span)) p (infer env arg)
                t <- r
            | TError -> t <- TError
            | other ->
                let expectedCount = i
                let p = Printer()

                let intro =
                    match fnName with
                    | Some f when expectedCount > 0 ->
                        sprintf "The %s function expects %d argument%s, but it got %d instead." (code f) expectedCount (if expectedCount = 1 then "" else "s") args.Length
                    | Some f -> sprintf "%s is not a function, but it is given %d argument%s." (code f) args.Length (if args.Length = 1 then "" else "s")
                    | None -> sprintf "This is not a function, but it is given %d argument%s." args.Length (if args.Length = 1 then "" else "s")

                let hint =
                    match other with
                    | TCon("World", []) -> Some "The result is already a `World`. Maybe some arguments ended up in the wrong place, or you need `&` or `!` to combine effects?"
                    | _ -> Some "Are there any missing commas or parentheses?"

                fail (
                    error "TOO MANY ARGS" (Span.Union(head.Span, (List.last args).Span)) intro
                        [ Text(sprintf "After %d argument%s, the result has type:" expectedCount (if expectedCount = 1 then "" else "s")); Block(p.Print other) ]
                        hint
                ))

        t

    /// A reference to a function with leading implicit parameters: use the explicitly given modules,
    /// and leave the rest to be filled in once all types are known.
    and withImplicits (env: Env) (head: Expr) (name: string) (t: Type) (explicitArgs: Expr list) : Type =
        let count = implicitCount env name

        if explicitArgs.Length > count then
            fail (
                error "TOO MANY IMPLICITS" explicitArgs[count].Span
                    (if count = 0 then sprintf "%s does not have implicit parameters:" (code name)
                     else sprintf "%s has only %d implicit parameter%s:" (code name) count (if count = 1 then "" else "s"))
                    []
                    None
            )

        let mutable t = t
        let slots = List<Pending>()

        for i in 0 .. count - 1 do
            match prune t with
            | TFn(p, r) ->
                if i < explicitArgs.Length then
                    let arg =
                        match explicitArgs[i] with
                        | EImplicitArg(x, _) -> x
                        | x -> x

                    unify (ArgReason(Some name, i + 1, explicitArgs[i].Span)) p (infer env arg)
                else
                    let slot =
                        { Required = p
                          Function = name
                          Span = head.Span
                          LocalCandidates = env.ImplicitParams
                          Chosen = None }

                    pending.Add slot
                    slots.Add slot

                t <- r
            | _ -> ()

        if slots.Count > 0 then implicitSlots[head] <- List.ofSeq slots
        t

    /// Is this operand of a user-defined type (or a type with an implicit parameter in scope), so that the
    /// operator has to use an implicit module instead of the built-in operation?
    and userOperand (env: Env) (c: Constraint) (t: Type) : bool =
        let builtin =
            match c, prune t with
            | Num, TCon(("Int" | "Float"), [])
            | Ord, TCon(("Int" | "Float" | "String"), [])
            | Append, TCon("String", [])
            | Append, TCon("List", [ _ ]) -> true
            | _ -> false

        match prune t with
        | TCon _ -> not builtin
        | TVar _
        | TSkolem _ ->
            let sigName =
                match c with
                | Num -> "Num"
                | Ord -> "Ord"
                | _ -> "Append"

            env.ImplicitParams
            |> List.exists (fun (_, pt) ->
                match prune pt with
                | TCon(s, [ arg ]) -> s = sigName && resolve arg = resolve t
                | _ -> false)
        | _ -> false

    /// Record that the operator `e` calls `member` of an implicit `sigName<t>` module.
    and operatorModule (env: Env) (e: Expr) (opText: string) (sigName: string) (memberName: string) (t: Type) =
        let slot =
            { Required = TCon(sigName, [ t ])
              Function = sprintf "(%s)" opText
              Span = e.Span
              LocalCandidates = env.ImplicitParams
              Chosen = None }

        pending.Add slot
        operatorSlots[e] <- (slot, signatures[sigName].Index memberName)

    /// Decide the operators recorded since `start`: an implicit module for user-defined types,
    /// otherwise the built-in operation (which needs the operand type to satisfy the constraint).
    and settleOperators (start: int) =
        let items = [ for i in start .. deferredOps.Count - 1 -> deferredOps[i] ]
        deferredOps.RemoveRange(start, deferredOps.Count - start)

        for env, e, op, c, t, sp in items do
            try
                let user =
                    if op = "negate" then Some("Num", "negate") else Prelude.operatorMembers.TryFind op

                match user with
                | Some(sigName, memberName) when userOperand env c t ->
                    operatorModule env e (if op = "negate" then "-" else op) sigName memberName t
                | _ -> unify (OperatorLeft((if op = "negate" then "-" else op), sp)) (freshConstrained c) t
            with TypeErr d ->
                if d.Title <> "" then diagnostics.Add d

    and inferOp (env: Env) (e: Expr) (op: Name) (l: Expr) (r: Expr) : Type =
        let both c result =
            let tl = infer env l

            if Prelude.operatorMembers.ContainsKey op.Text then
                // Built-in operation or implicit module: decided once the operand type is known.
                unify (OperatorRight(op.Text, r.Span)) tl (infer env r)
                deferredOps.Add(env, e, op.Text, c, tl, l.Span)
                result tl
            else
                let t = freshConstrained c
                unify (OperatorLeft(op.Text, l.Span)) t tl
                unify (OperatorRight(op.Text, r.Span)) t (infer env r)
                result t

        match op.Text with
        | "+"
        | "-"
        | "*" -> both Num id
        | "/"
        | "%" -> both Num (fun t -> tResult t tString)
        | "<"
        | "<="
        | ">"
        | ">=" -> both Ord (fun _ -> tBool)
        | "=="
        | "!=" -> both Eq (fun _ -> tBool)
        | "++" -> both Append id
        | "&" -> both WorldLike id
        | "&&"
        | "||" ->
            unify (OperatorLeft(op.Text, l.Span)) tBool (infer env l)
            unify (OperatorRight(op.Text, r.Span)) tBool (infer env r)
            tBool
        | "|>" ->
            // x |> f  is  f x
            let tx = infer env l
            let tf = infer env r
            let result = freshVar ()
            let fnName =
                match r with
                | EVar n -> Some n.Text
                | _ -> None

            match prune tf with
            | TFn(p, res) ->
                unify (ArgReason(fnName, 1, l.Span)) p tx
                res
            | _ ->
                unify (OperatorRight("|>", r.Span)) (TFn(tx, result)) tf
                result
        | ">>" ->
            let a = freshVar ()
            let b = freshVar ()
            let c = freshVar ()
            unify (OperatorLeft(op.Text, l.Span)) (TFn(a, b)) (infer env l)
            unify (OperatorRight(op.Text, r.Span)) (TFn(b, c)) (infer env r)
            TFn(a, c)
        | "!" ->
            let t = freshConstrained WorldLike
            unify (OperatorLeft("!", l.Span)) t (infer env l)
            unify (OperatorRight("!", r.Span)) tEffect (infer env r)
            t
        | other -> failwithf "unknown operator %s" other

    // ---- definitions --------------------------------------------------------

    /// The type of a definition: parameters -> body, with its `where` block in scope.
    and inferValue (env: Env) (d: ValueDecl) (vars: Dictionary<string, Type>) : Type =
        let pts =
            d.Params
            |> List.map (fun p ->
                let t =
                    match p.Type with
                    | Some t -> flexible vars t
                    | None -> freshVar ()

                // `{S::Set<a>}` makes the abstract types of S available as `S.T`.
                match prune t with
                | TCon(sigName, args) when sigAbstract.ContainsKey sigName ->
                    let names = sigAbstract[sigName]

                    for n, slot in List.zip names (args |> List.skip (args.Length - names.Length)) do
                        vars[p.Name.Text + "." + n] <- slot
                | _ -> ()

                p.Name.Text, t)

        let locals = pts |> List.fold (fun acc (n, t) -> Map.add n (mono t) acc) env.Locals

        let implicitParams =
            List.zip d.Params pts
            |> List.filter (fun (p, _) -> p.Implicit)
            |> List.map snd

        let env' =
            { env with
                Locals = locals
                ImplicitParams = implicitParams @ env.ImplicitParams
                TypeVars = Seq.fold (fun acc (kv: KeyValuePair<string, Type>) -> Map.add kv.Key kv.Value acc) env.TypeVars vars }
        let env'' = inferGroup env' d.Where
        let tb = infer env'' d.Body
        List.foldBack (fun (_, t) acc -> TFn(t, acc)) pts tb

    /// Check a group of definitions (a module, a `where` block or a `let`). Mutually recursive
    /// definitions are found with Tarjan's algorithm and generalised together.
    and inferGroup (env: Env) (decls: Decl list) : Env =
        let values =
            decls
            |> List.choose (function
                | DValue v -> Some v
                | _ -> None)

        let sigs =
            decls
            |> List.choose (function
                | DSig(n, t, sp) -> Some(n.Text, (n, t, sp))
                | _ -> None)
            |> Map.ofList

        // Duplicates
        let seen = HashSet<string>()

        for v in values do
            if not (seen.Add v.Name.Text) then
                diagnostics.Add(
                    error "DUPLICATE DEFINITION" v.Name.Span (sprintf "There are multiple definitions named %s:" (code v.Name.Text)) []
                        (Some "Rename one of them, so I know which one you mean.")
                )

        for KeyValue(name, (n, _, _)) in sigs do
            if not (values |> List.exists (fun v -> v.Name.Text = name)) then
                diagnostics.Add(
                    error "MISSING DEFINITION" n.Span (sprintf "There is a type annotation for %s, but no definition:" (code name)) []
                        (Some(sprintf "Add a definition like `%s = ...` right after the annotation." name))
                )

        let values = values |> List.distinctBy (fun v -> v.Name.Text)
        let names = values |> List.map (fun v -> v.Name.Text) |> Set.ofList

        // Dependencies between definitions in this group.
        let rec patternNames (p: Pattern) : string list =
            match p with
            | PVar n -> [ n.Text ]
            | PCon(_, args, _) -> List.collect patternNames args
            | PList(items, rest, _) -> List.collect patternNames items @ (rest |> Option.toList |> List.collect patternNames)
            | _ -> []

        let localNames (ds: Decl list) =
            ds
            |> List.choose (function
                | DValue v -> Some v.Name.Text
                | _ -> None)
            |> Set.ofList

        let rec refs (bound: Set<string>) (e: Expr) : string list =
            let go = refs bound

            match e with
            | EVar n
            | ECon n ->
                let prefix = n.Text.Split('.')[0]

                [ n.Text; prefix ]
                |> List.filter (fun x -> names.Contains x && not (bound.Contains x))
                |> List.distinct
            | EModule(ds, _) ->
                let inner = Set.union bound (localNames ds)

                ds
                |> List.collect (function
                    | DValue v -> declRefs inner v
                    | _ -> [])
            | EImplicitArg(x, _) -> go x
            | EInt _
            | EFloat _ -> []
            | EString(parts, _) ->
                parts
                |> List.collect (function
                    | Interp x -> go x
                    | Lit _ -> [])
            | EApp(a, b, _)
            | EBinOp(_, a, b, _) -> go a @ go b
            | ELam(ps, b, _) -> refs (ps |> List.fold (fun acc p -> Set.add p.Name.Text acc) bound) b
            | EBarrier(b, _)
            | ENeg(b, _)
            | EField(b, _, _)
            | EAnnot(b, _, _)
            | EQuestion(b, _) -> go b
            | ETry(a, b, _) -> go a @ go b
            | EIf(a, b, c, _) -> go a @ go b @ go c
            | EMatch(s, arms, _) ->
                go s @ (arms |> List.collect (fun a -> refs (Set.union bound (Set.ofList (patternNames a.Pattern))) a.Body))
            | ELet(d, b, _) ->
                let inner = Set.add d.Name.Text bound
                declRefs inner d @ refs inner b
            | ERecord(fs, _) -> fs |> List.collect (snd >> go)
            | EUpdate(r, fs, _) -> go r @ (fs |> List.collect (snd >> go))
            | EList(xs, _) -> xs |> List.collect go

        and declRefs (bound: Set<string>) (d: ValueDecl) =
            let withParams = d.Params |> List.fold (fun acc p -> Set.add p.Name.Text acc) bound
            let inner = Set.union withParams (localNames d.Where)

            refs inner d.Body
            @ (d.Where
               |> List.collect (function
                   | DValue v -> declRefs inner v
                   | _ -> []))

        let deps = values |> List.map (fun v -> v.Name.Text, declRefs Set.empty v |> List.distinct) |> Map.ofList

        // Tarjan's strongly connected components, in dependency order.
        let index = Dictionary<string, int>()
        let low = Dictionary<string, int>()
        let stack = Stack<string>()
        let onStack = HashSet<string>()
        let sccs = List<string list>()
        let mutable counter = 0

        let rec strong v =
            index[v] <- counter
            low[v] <- counter
            counter <- counter + 1
            stack.Push v
            onStack.Add v |> ignore

            for w in deps[v] do
                if not (index.ContainsKey w) then
                    strong w
                    low[v] <- min low[v] low[w]
                elif onStack.Contains w then
                    low[v] <- min low[v] index[w]

            if low[v] = index[v] then
                let mutable comp = []
                let mutable go = true

                while go do
                    let w = stack.Pop()
                    onStack.Remove w |> ignore
                    comp <- w :: comp
                    if w = v then go <- false

                sccs.Add comp

        for v in values do
            if not (index.ContainsKey v.Name.Text) then strong v.Name.Text

        let byName = values |> List.map (fun v -> v.Name.Text, v) |> Map.ofList
        let mutable env = env

        for comp in sccs do
            let group = comp |> List.map (fun n -> byName[n])
            TypeState.Level <- TypeState.Level + 1

            // Signatures: a rigid version to check the body against, and a scheme for everyone else.
            let sigTypes =
                group
                |> List.choose (fun d ->
                    sigs.TryFind d.Name.Text
                    |> Option.bind (fun (_, te, _) ->
                        try
                            let rigidVars = Dictionary<string, Type>()
                            let rigid = skolem rigidVars te
                            let flexVars = Dictionary<string, Type>()
                            let flex = flexible flexVars te
                            Some(d.Name.Text, (rigid, rigidVars, flex))
                        with TypeErr diag ->
                            diagnostics.Add diag
                            None))
                |> Map.ofList

            let operatorsStart = deferredOps.Count
            let placeholders = group |> List.map (fun d -> d.Name.Text, freshVar ()) |> Map.ofList

            let groupLocals =
                group
                |> List.fold
                    (fun acc d ->
                        match sigTypes.TryFind d.Name.Text with
                        | Some(_, _, flex) ->
                            TypeState.Level <- TypeState.Level - 1
                            let s = generalize flex
                            TypeState.Level <- TypeState.Level + 1
                            Map.add d.Name.Text s acc
                        | None -> Map.add d.Name.Text (mono placeholders[d.Name.Text]) acc)
                    env.Locals

            let implicitCountOf (d: ValueDecl) =
                d.Params |> List.takeWhile (fun p -> p.Implicit) |> List.length

            let counts =
                group |> List.fold (fun acc d -> Map.add d.Name.Text (implicitCountOf d) acc) env.ImplicitCounts

            let groupEnv = { env with Locals = groupLocals; ImplicitCounts = counts }
            let failed = HashSet<string>()

            for d in group do
                try
                    match sigTypes.TryFind d.Name.Text with
                    | Some(rigid, rigidVars, _) ->
                        let vars = Dictionary<string, Type>(rigidVars)
                        let t = inferValue groupEnv d vars
                        unify (Annotation(d.Name.Text, d.Body.Span)) rigid t
                    | None ->
                        let t = inferValue groupEnv d (Dictionary<string, Type>())
                        unify (Generic d.Name.Span) placeholders[d.Name.Text] t
                with TypeErr diag ->
                    if diag.Title <> "" then diagnostics.Add diag
                    failed.Add d.Name.Text |> ignore

            settleOperators operatorsStart
            TypeState.Level <- TypeState.Level - 1

            for d in group do
                let scheme =
                    if failed.Contains d.Name.Text then
                        mono TError
                    else
                        match sigTypes.TryFind d.Name.Text with
                        | Some(_, _, flex) -> generalize flex
                        | None -> generalize placeholders[d.Name.Text]

                // Seal named modules: outside, their abstract types are opaque (`IntSet.T`).
                let scheme =
                    match prune scheme.Type with
                    | TCon(sigName, args) when sigAbstract.ContainsKey sigName && System.Char.IsUpper d.Name.Text[0] ->
                        let names = sigAbstract[sigName]
                        let visible = List.take (args.Length - names.Length) args
                        let slots = List.skip (args.Length - names.Length) args

                        let rec closed t =
                            match prune t with
                            | TVar _ -> false
                            | TCon(_, xs) -> List.forall closed xs
                            | TFn(a, b) -> closed a && closed b
                            | _ -> true

                        let sealedSlots =
                            List.zip names slots
                            |> List.map (fun (n, slot) ->
                                if closed slot then
                                    let opaque = TCon(d.Name.Text + "." + n, [])
                                    opaqueTypes[d.Name.Text + "." + n] <- opaque
                                    opaque
                                else
                                    slot)

                        { scheme with Type = TCon(sigName, visible @ sealedSlots) }
                    | _ -> scheme

                env <-
                    { env with
                        Locals = Map.add d.Name.Text scheme env.Locals
                        ImplicitCounts = Map.add d.Name.Text (implicitCountOf d) env.ImplicitCounts }

                if d.Implicit && not (failed.Contains d.Name.Text) then
                    let count = implicitCountOf d
                    let ps, result = arrows scheme.Type

                    match prune result with
                    | TCon(sigName, _) when signatures.ContainsKey sigName && ps.Length = count ->
                        implicitModules.Add(d.Name.Text, scheme, count)
                    | other ->
                        diagnostics.Add(
                            error "IMPLICIT NOT A MODULE" d.Name.Span (sprintf "Only modules can be implicit, but %s is not one:" (code d.Name.Text))
                                [ Text "It is:"; Block(show other) ]
                                (Some "An implicit value has to be a module with a signature, like `implicit ShowPerson = module where [ ... ] :: Show<Person>`.")
                        )

        env

    /// Give imported .NET members forg types, from their metadata.
    member _.DeclareImports() =
        let opaque (t: System.Type) : Type =
            let name = t.Name

            match dotnetTypes.TryGetValue name with
            | true, existing when existing <> t ->
                TCon(t.FullName, [])
            | _ ->
                if not (dotnetTypes.ContainsKey name) && not (typeArity.ContainsKey name) then
                    dotnetTypes[name] <- t
                    typeArity[name] <- 0

                TCon(name, [])

        for d in m.Decls do
            match d with
            | DImport imp ->
                for entry in imp.Entries do
                    try
                        let typeName, memberName =
                            let i = entry.Name.Text.IndexOf '.'
                            entry.Name.Text.Substring(0, i), entry.Name.Text.Substring(i + 1)

                        let t =
                            match DotNet.findType imp.Namespace typeName with
                            | Some t -> t
                            | None ->
                                fail (
                                    error "UNKNOWN .NET TYPE" entry.Name.Span
                                        (sprintf "I cannot find a .NET type %s in the namespace %s:" (code typeName) (code imp.Namespace)) []
                                        (Some "Check the spelling, and that the type is public and part of the .NET framework.")
                                )

                        let all = DotNet.candidates opaque t memberName

                        if all.IsEmpty then
                            let close = suggestions memberName (DotNet.memberNames t)

                            fail (
                                error "UNKNOWN .NET MEMBER" entry.Name.Span
                                    (sprintf "The .NET type %s has no member %s that forg can use:" (code typeName) (code memberName))
                                    (match close with
                                     | [] -> [ Text "It may not exist, or use types forg cannot convert (generic methods, `out` parameters, pointers)." ]
                                     | xs -> [ Text "These names seem close though:"; Block(String.concat "\n" xs) ])
                                    None
                            )

                        let p = Printer()
                        let describe (c: DotNet.Candidate) = p.Print c.Plain

                        // Pick the overload: by annotation if given, otherwise there must be only one.
                        let chosen, wrapResult =
                            match entry.Type with
                            | Some te ->
                                let wanted = flexible (Dictionary()) te

                                let wrapped, plainWanted =
                                    match entry.Pure, arrows wanted with
                                    | true, (ps, TCon("Result", [ r; TCon("String", []) ])) ->
                                        true, List.foldBack (fun a acc -> TFn(a, acc)) ps r
                                    | _ -> false, wanted

                                match all |> List.filter (fun c -> resolve c.Plain = resolve plainWanted) with
                                | c :: _ -> c, wrapped
                                | [] ->
                                    fail (
                                        error "NO MATCHING .NET OVERLOAD" te.Span
                                            (sprintf "None of the overloads of %s has this type:" (code entry.Name.Text))
                                            [ Text "The ones forg can use are:"; Block(all |> List.map describe |> List.distinct |> String.concat "\n") ]
                                            (Some "Write one of them after `::`. For a pure function, `Result<a, String>` as the result turns exceptions into `Err`.")
                                    )
                            | None ->
                                match all |> List.distinctBy describe with
                                | [ c ] -> c, false
                                | many ->
                                    fail (
                                        error "AMBIGUOUS .NET MEMBER" entry.Name.Span
                                            (sprintf "%s has several overloads, so I need to know which one you mean:" (code entry.Name.Text))
                                            [ Block(many |> List.map describe |> String.concat "\n") ]
                                            (Some(sprintf "Add the type of the one you want, like `%s :: %s`." entry.Name.Text (describe many.Head)))
                                    )

                        if entry.Pure && chosen.Result.IsNone then
                            fail (
                                error "PURE WITHOUT RESULT" entry.Span (sprintf "%s does not return anything, so it cannot be `pure`:" (code entry.Name.Text))
                                    [ Text "A pure function is only useful for its result. Something that returns nothing is only useful for its effect." ]
                                    (Some "Remove `pure`, so that it becomes an effect that runs when the World does.")
                            )

                        let forgType =
                            match entry.Pure, chosen.Result with
                            | true, Some r ->
                                let r = if wrapResult then tResult r tString else r
                                List.foldBack (fun a acc -> TFn(a, acc)) chosen.ParamTypes r
                            | _, None -> List.foldBack (fun a acc -> TFn(a, acc)) chosen.ParamTypes tEffect
                            | false, Some r ->
                                let k = TFn(tResult r tString, tEffect)
                                List.foldBack (fun a acc -> TFn(a, acc)) chosen.ParamTypes (TFn(k, tEffect))

                        builtins[entry.Name.Text] <- mono forgType
                        imports[entry.Name.Text] <- DotNet.spec chosen entry.Pure wrapResult
                    with TypeErr d ->
                        diagnostics.Add d
                        // Uses of a failed import should not give more errors.
                        builtins[entry.Name.Text] <- mono TError
            | _ -> ()

    member this.Run() : Result<Checked, Diagnostic list> =
        TypeState.Level <- 0
        declareTypes ()
        this.DeclareImports()

        let declareBuiltin name sigText =
            let te = Parser.parseType sigText
            TypeState.Level <- 1
            let t = flexible (Dictionary()) te
            TypeState.Level <- 0
            builtins[name] <- generalize t

        for name, sigText in Prelude.core do
            declareBuiltin name sigText

        // Target-only builtins get their types on every target, so a use on the wrong target gives
        // one clear error instead of an unknown name.
        for name, sigText, targets in Prelude.targetOnly do
            declareBuiltin name sigText
            if not (List.contains target targets) then notOnTarget[name] <- targets

        let env = inferGroup emptyEnv m.Decls

        for KeyValue(n, s) in env.Locals do
            globals[n] <- s

        let testEnv = { env with TypeVars = Map.empty; ImplicitParams = [] }

        for d in m.Decls do
            match d with
            | DTest(name, _, body, _) ->
                try
                    TypeState.Level <- 1
                    unify (TestReason(name, body.Span)) tBool (infer testEnv body)
                    TypeState.Level <- 0
                with TypeErr diag ->
                    TypeState.Level <- 0
                    if diag.Title <> "" then diagnostics.Add diag
            | _ -> ()

        settleOperators 0

        // Fill in implicit parameters, now that all types are known.
        let printer = Printer()

        /// Find the module for `req`. Implicit modules with implicit parameters of their own are
        /// applied to modules found the same way.
        let rec resolveImplicit (p: Pending) (req: Type) (depth: int) : Result<ImplicitArg, Diagnostic> =
            let sigText = printer.Print req

            let exactLocal = p.LocalCandidates |> List.tryFind (fun (_, t) -> resolve t = resolve req)

            match exactLocal with
            | Some(name, _) -> Result.Ok { Name = name; Args = [] }
            | None when depth > 8 ->
                Result.Error(
                    error "IMPLICIT TOO DEEP" p.Span (sprintf "I gave up looking for a %s module for %s:" (code sigText) (code p.Function))
                        [ Text "Implicit modules kept needing other implicit modules, more than 8 levels deep." ]
                        None
                )
            | None ->
                let candidates =
                    (p.LocalCandidates |> List.map (fun (n, t) -> n, [], t))
                    @ (implicitModules
                       |> Seq.map (fun (n, s, count) ->
                           let ps, result = arrows (instantiate s)
                           n, List.take count ps, result)
                       |> List.ofSeq)
                    |> List.filter (fun (_, _, t) -> couldMatch req t)

                match candidates with
                | [ (name, needs, t) ] when not (hasGenericVar req) ->
                    unifyRaw req t

                    let args = needs |> List.map (fun n -> resolveImplicit p n (depth + 1))

                    match args |> List.tryPick (function
                                     | Result.Error d -> Some d
                                     | _ -> None) with
                    | Some d -> Result.Error d
                    | None ->
                        Result.Ok
                            { Name = name
                              Args =
                                args
                                |> List.map (function
                                    | Result.Ok a -> a
                                    | Result.Error _ -> failwith "unreachable") }
                | [] ->
                    let sigName =
                        match prune req with
                        | TCon(n, _) -> n
                        | _ -> sigText

                    let intro =
                        if depth = 0 then
                            sprintf "%s needs an implicit %s module, but I cannot find one:" (code p.Function) (code sigText)
                        else
                            sprintf "%s needs an implicit module, and to build it I need a %s module, but I cannot find one:" (code p.Function) (code sigText)

                    // Modules with the right signature that are not marked `implicit`.
                    let explicitOnly =
                        globals
                        |> Seq.filter (fun kv -> System.Char.IsUpper kv.Key[0] && couldMatch req (instantiate kv.Value))
                        |> Seq.map (fun kv -> kv.Key)
                        |> List.ofSeq

                    let isOperator = p.Function.StartsWith "("

                    let skeleton =
                        match prune req with
                        | TCon(n, _) when isOperator && signatures.ContainsKey n ->
                            let members = signatures[n].FieldNames |> List.map (fun f -> sprintf "  %s ... = ...;" f) |> String.concat "\n"
                            [ Text "Define one with the members of the signature, like:"
                              Block(sprintf "implicit %s%s = module where [\n%s\n] :: %s" n (sigText.Replace(n, "").Trim('<', '>')) (members.TrimEnd(';')) sigText) ]
                        | _ -> []

                    let hint =
                        match explicitOnly with
                        | _ when isOperator -> sprintf "Operators on your own types use implicit modules. For built-in types like `Int` and `String` they work without one."
                        | m :: _ ->
                            sprintf "%s has this signature, but it is not marked `implicit`. Pass it explicitly, like `%s {%s} ...`." (code m) p.Function m
                        | [] ->
                            sprintf "Define one like `implicit My%s = module where [ ... ] :: %s`, or pass a module explicitly like `%s {MyModule} ...`." sigName sigText p.Function

                    Result.Error(
                        error "NO IMPLICIT FOUND" p.Span intro
                            (Text "There is no module marked `implicit` with this signature in scope, and no implicit parameter for it." :: skeleton)
                            (Some hint)
                    )
                | [ _ ] ->
                    Result.Error(
                        error "AMBIGUOUS IMPLICIT" p.Span (sprintf "I cannot tell which %s module to use for %s:" (code sigText) (code p.Function))
                            [ Text "This code works for many types, so the module has to come from the caller." ]
                            (Some(sprintf "Add an implicit parameter like `{S::%s}` to the function this code is in." sigText))
                    )
                | many ->
                    Result.Error(
                        error "AMBIGUOUS IMPLICIT" p.Span (sprintf "There are several implicit modules that could be used for %s here:" (code p.Function))
                            [ Text(sprintf "These all match %s:" (code sigText)); Block(many |> List.map (fun (n, _, _) -> n) |> String.concat "\n") ]
                            (Some(sprintf "Pass one explicitly, like `%s {%s} ...`." p.Function (many.Head |> fun (n, _, _) -> n)))
                    )

        for p in pending do
            match resolveImplicit p p.Required 0 with
            | Result.Ok arg -> p.Chosen <- Some arg
            | Result.Error d -> diagnostics.Add d

        let implicitArgs = refDict<Expr, ImplicitArg list> ()

        for KeyValue(e, slots) in implicitSlots do
            implicitArgs[e] <- slots |> List.map (fun s -> defaultArg s.Chosen { Name = "?"; Args = [] })

        let operatorImplicits = refDict<Expr, ImplicitArg * int> ()

        for KeyValue(e, (slot, index)) in operatorSlots do
            operatorImplicits[e] <- (defaultArg slot.Chosen { Name = "?"; Args = [] }, index)

        match globals.TryGetValue "main" with
        | true, s ->
            let decl =
                m.Decls
                |> List.pick (function
                    | DValue v when v.Name.Text = "main" -> Some v
                    | _ -> None)

            try
                unify (MainType decl.Name.Span) tEffect (instantiate s)
            with TypeErr d ->
                diagnostics.Add d
        | _ -> ()

        if diagnostics.Count > 0 then
            Result.Error(List.ofSeq diagnostics)
        else
            Result.Ok
                { Module = m
                  Ctors = ctors
                  Records = records
                  FieldIndex = fieldIndex
                  RecordOf = recordOf
                  Globals = globals
                  MemberAccess = memberAccess
                  ModuleOf = moduleOf
                  ImplicitArgs = implicitArgs
                  OperatorImplicits = operatorImplicits
                  Imports = imports }

/// Type check a module for a target, together with the prelude (Prelude.source), whose definitions become part of it.
let check (target: Prelude.Target) (m: Module) =
    Checker({ m with Decls = Parser.parseDecls "<prelude>" Prelude.source @ m.Decls }, target).Run()
