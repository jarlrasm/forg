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
    | Generic s -> s

let private constraintFailed (reason: Reason) (c: Constraint) (t: Type) : Diagnostic =
    let p = Printer()
    let what = p.Print t

    let opName =
        match reason with
        | OperatorLeft(op, _)
        | OperatorRight(op, _) -> Some op
        | _ -> None

    let intro =
        match opName, c with
        | Some "!", _ -> "The `!` operator does not work on this value:"
        | Some "&", _ -> "The `&` operator does not work on this value:"
        | Some op, _ -> sprintf "I cannot use (%s) on this value:" op
        | None, WorldLike -> "The `!` operator does not work on this value:"
        | None, _ -> "This value cannot be used here:"

    let hint =
        match c, resolve t with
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

    let hint =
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
      TypeVars: Map<string, Type> }

type Checker(m: Module) =
    let diagnostics = List<Diagnostic>()
    let ctors = Dictionary<string, CtorInfo>()
    let records = Dictionary<string, RecordInfo>()
    let typeArity = Dictionary<string, int>()
    let fieldIndex = refDict<Expr, int> ()
    let recordOf = refDict<Expr, RecordInfo> ()
    let globals = Dictionary<string, Scheme>()
    let builtins = Dictionary<string, Scheme>()
    let mutable skolemId = 0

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
        | TypeExpr.TName(n, args, sp) ->
            match typeArity.TryGetValue n.Text with
            | true, arity when arity = args.Length -> TCon(n.Text, args |> List.map (convertType vars makeVar))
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
        currentLevel <- 1
        let a = freshVar ()
        let e = freshVar ()
        currentLevel <- 0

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
        let events = [ "Print", 1; "ReadLine", 0; "ReadFile", 1; "WriteFile", 2; "Sleep", 1; "Barrier", 0 ]
        let tEvent = TCon("Event", [])
        addCtor "Event" 0 events false [] [ tString ] tEvent
        addCtor "Event" 1 events false [] [] tEvent
        addCtor "Event" 2 events false [] [ tString ] tEvent
        addCtor "Event" 3 events false [] [ tString; tString ] tEvent
        addCtor "Event" 4 events false [] [ tInt ] tEvent
        addCtor "Event" 5 events false [] [] tEvent
        addCtor "List" 0 [ "Nil", 0; "Cons", 2 ] true [ idOf a ] [] (tList a)
        addCtor "List" 1 [ "Nil", 0; "Cons", 2 ] true [ idOf a ] [ a; tList a ] (tList a)

        let typeDecls =
            m.Decls
            |> List.choose (function
                | DType t -> Some t
                | _ -> None)

        // First register all names, so types can refer to each other.
        for t in typeDecls do
            if typeArity.ContainsKey t.Name.Text then
                diagnostics.Add(
                    error "DUPLICATE TYPE" t.Name.Span (sprintf "There are multiple types named %s:" (code t.Name.Text)) []
                        (Some "Rename one of them, so I know which one you mean.")
                )
            else
                typeArity[t.Name.Text] <- t.TParams.Length

        for t in typeDecls do
            try
                currentLevel <- 1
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

                        addCtor t.Name.Text i siblings false ids (c.Fields |> List.map (fun f -> convert f.Type)) result)
            with TypeErr d ->
                diagnostics.Add d

        currentLevel <- 0

    // ---- names ------------------------------------------------------------

    let allNames (env: Env) =
        Seq.concat [ env.Locals |> Map.toSeq |> Seq.map fst; globals.Keys :> seq<_>; builtins.Keys :> seq<_> ]

    let lookupVar (env: Env) (n: Name) : Type =
        match env.Locals.TryFind n.Text with
        | Some s -> instantiate s
        | None ->
            match globals.TryGetValue n.Text with
            | true, s -> instantiate s
            | _ ->
                match builtins.TryGetValue n.Text with
                | true, s -> instantiate s
                | _ -> fail (unknownName "variable" n (allNames env))

    let lookupCtor (n: Name) : CtorInfo =
        match ctors.TryGetValue n.Text with
        | true, c when not c.Hidden -> c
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
        | EVar n -> lookupVar env n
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
        | EBinOp(op, l, r, _) -> inferOp env op l r
        | EBarrier(x, sp) ->
            let t = freshConstrained WorldLike
            unify (OperatorLeft("!", x.Span)) t (infer env x)
            t
        | ENeg(x, _) ->
            let t = freshConstrained Num
            unify (OperatorRight("-", x.Span)) t (infer env x)
            t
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

            let info = recordWithFields sp names true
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
        | EAnnot(x, te, sp) ->
            let vars = Dictionary<string, Type>(env.TypeVars)
            let t = flexible vars te
            unify (AnnotationExpr x.Span) t (infer env x)
            t

    /// Applications are checked as a whole (`f a b c`) so messages can say "the 2nd argument to `f`".
    and inferApp (env: Env) (e: Expr) : Type =
        let rec spine e acc =
            match e with
            | EApp(f, a, _) -> spine f (a :: acc)
            | f -> f, acc

        let head, args = spine e []

        let fnName =
            match head with
            | EVar n
            | ECon n -> Some n.Text
            | _ -> None

        let mutable t = infer env head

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

    and inferOp (env: Env) (op: Name) (l: Expr) (r: Expr) : Type =
        let both c result =
            let t = freshConstrained c
            unify (OperatorLeft(op.Text, l.Span)) t (infer env l)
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
                p.Name.Text,
                match p.Type with
                | Some t -> flexible vars t
                | None -> freshVar ())

        let locals = pts |> List.fold (fun acc (n, t) -> Map.add n (mono t) acc) env.Locals
        let env' = { env with Locals = locals; TypeVars = Seq.fold (fun acc (kv: KeyValuePair<string, Type>) -> Map.add kv.Key kv.Value acc) env.TypeVars vars }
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
        let rec refs (e: Expr) : string list =
            match e with
            | EVar n -> if names.Contains n.Text then [ n.Text ] else []
            | ECon _
            | EInt _
            | EFloat _ -> []
            | EString(parts, _) ->
                parts
                |> List.collect (function
                    | Interp x -> refs x
                    | Lit _ -> [])
            | EApp(a, b, _)
            | EBinOp(_, a, b, _) -> refs a @ refs b
            | ELam(_, b, _)
            | EBarrier(b, _)
            | ENeg(b, _)
            | EField(b, _, _)
            | EAnnot(b, _, _) -> refs b
            | EIf(a, b, c, _) -> refs a @ refs b @ refs c
            | EMatch(s, arms, _) -> refs s @ (arms |> List.collect (fun a -> refs a.Body))
            | ELet(d, b, _) -> declRefs d @ refs b
            | ERecord(fs, _) -> fs |> List.collect (snd >> refs)
            | EUpdate(r, fs, _) -> refs r @ (fs |> List.collect (snd >> refs))
            | EList(xs, _) -> xs |> List.collect refs

        and declRefs (d: ValueDecl) =
            refs d.Body
            @ (d.Where
               |> List.collect (function
                   | DValue v -> declRefs v
                   | _ -> []))

        let deps = values |> List.map (fun v -> v.Name.Text, declRefs v |> List.distinct) |> Map.ofList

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
            currentLevel <- currentLevel + 1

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

            let placeholders = group |> List.map (fun d -> d.Name.Text, freshVar ()) |> Map.ofList

            let groupLocals =
                group
                |> List.fold
                    (fun acc d ->
                        match sigTypes.TryFind d.Name.Text with
                        | Some(_, _, flex) ->
                            currentLevel <- currentLevel - 1
                            let s = generalize flex
                            currentLevel <- currentLevel + 1
                            Map.add d.Name.Text s acc
                        | None -> Map.add d.Name.Text (mono placeholders[d.Name.Text]) acc)
                    env.Locals

            let groupEnv = { env with Locals = groupLocals }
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

            currentLevel <- currentLevel - 1

            for d in group do
                let scheme =
                    if failed.Contains d.Name.Text then
                        mono TError
                    else
                        match sigTypes.TryFind d.Name.Text with
                        | Some(_, _, flex) -> generalize flex
                        | None -> generalize placeholders[d.Name.Text]

                env <- { env with Locals = Map.add d.Name.Text scheme env.Locals }

        env

    member _.Run() : Result<Checked, Diagnostic list> =
        currentLevel <- 0
        declareTypes ()

        for name, sigText in Prelude.signatures do
            let te = Parser.parseType sigText
            currentLevel <- 1
            let t = flexible (Dictionary()) te
            currentLevel <- 0
            builtins[name] <- generalize t

        let env = inferGroup { Locals = Map.empty; TypeVars = Map.empty } m.Decls

        for KeyValue(n, s) in env.Locals do
            globals[n] <- s

        let testEnv = { Locals = env.Locals; TypeVars = Map.empty }

        for d in m.Decls do
            match d with
            | DTest(name, _, body, _) ->
                try
                    currentLevel <- 1
                    unify (TestReason(name, body.Span)) tBool (infer testEnv body)
                    currentLevel <- 0
                with TypeErr diag ->
                    currentLevel <- 0
                    if diag.Title <> "" then diagnostics.Add diag
            | _ -> ()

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
                  Globals = globals }

/// Type check a module.
let check (m: Module) = Checker(m).Run()
