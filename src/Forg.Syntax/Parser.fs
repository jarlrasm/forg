module Forg.Parser

open System
open System.Numerics
open FParsec
open Forg.Diagnostics
open Forg.Ast

type State = { File: string; LastEnd: Position }

type P<'a> = Parser<'a, State>

let private comment: P<unit> = pchar '#' >>. skipRestOfLine true

let private ws: P<unit> = spaces >>. skipMany (comment >>. spaces)

let private markEnd: P<unit> =
    getPosition >>= fun p -> updateUserState (fun s -> { s with LastEnd = p })

let private lexeme (p: P<'a>) : P<'a> = p .>> markEnd .>> ws

let toPos (p: Position) = { Line = int p.Line; Col = int p.Column }

let private spanFrom (start: Position) : P<Span> =
    getUserState
    |>> fun st ->
        { File = st.File
          Start = toPos start
          End = toPos st.LastEnd }

let private withSpan (p: P<'a>) : P<'a * Span> =
    getPosition >>= fun s -> p >>= fun x -> spanFrom s |>> fun sp -> x, sp

let keywords =
    set
        [ "module"; "where"; "type"; "sig"; "let"; "in"; "if"; "then"; "else"; "match"; "import"; "exposing"; "pure"
          "private"; "implicit"; "test"; "try"; "catch"; "export"; "also"; "wait" ]

let private identChar c = isAsciiLetter c || isDigit c || c = '_' || c = '\''

let private lowerRaw: P<string> = many1Satisfy2 (fun c -> isAsciiLower c || c = '_') identChar

let private upperRaw: P<string> = many1Satisfy2 isAsciiUpper identChar

let private notKeyword (s: string) : P<string> =
    if keywords.Contains s then fail "keyword" else preturn s

let private lowerIdent: P<Name> =
    attempt (withSpan (lexeme (lowerRaw >>= notKeyword)))
    |>> (fun (t, sp) -> { Text = t; Span = sp })
    <?> "a name"

let private upperIdent: P<Name> =
    withSpan (lexeme upperRaw) |>> (fun (t, sp) -> { Text = t; Span = sp })
    <?> "a capitalized name"

let private keyword (k: string) : P<unit> =
    lexeme (attempt (pstring k >>. notFollowedBy (satisfy identChar))) <?> sprintf "`%s`" k

let private symNot (s: string) (notBefore: string) : P<unit> =
    let p =
        if notBefore = "" then
            skipString s
        else
            attempt (skipString s >>. notFollowedBy (anyOf notBefore))

    lexeme p <?> sprintf "`%s`" s

let private sym (s: string) = symNot s ""

let private equals = symNot "=" "="
let private arrow = sym "->"
let private colons = sym "::"
let private semi = sym ";"
let private comma = sym ","

let private bracketBlock (p: P<'a>) : P<'a list> =
    sym "[" >>. sepEndBy p semi .>> sym "]"

let private typeExpr, typeExprRef = createParserForwardedToRef<TypeExpr, State> ()

let private typeArgs: P<TypeExpr list> =
    lexeme (pchar '<') >>. sepBy1 typeExpr comma .>> (lexeme (pchar '>') <?> "`>`")

let private typeAtom: P<TypeExpr> =
    let named =
        getPosition
        >>= fun start ->
            let qualified =
                withSpan (lexeme (attempt (upperRaw .>>. (pchar '.' >>. upperRaw))))
                |>> fun ((m, t), sp) -> { Text = m + "." + t; Span = sp }

            (qualified <|> upperIdent) .>>. opt (attempt typeArgs) >>= fun (n, args) ->
                spanFrom start |>> fun sp -> TName(n, defaultArg args [], sp)

    choice
        [ named
          lowerIdent |>> TVar
          sym "(" >>. typeExpr .>> sym ")" ]
    <?> "a type"

do
    typeExprRef.Value <-
        getPosition
        >>= fun start ->
            typeAtom .>>. opt (arrow >>. typeExpr) >>= fun (a, rest) ->
                match rest with
                | None -> preturn a
                | Some b -> spanFrom start |>> fun sp -> TFun(a, b, sp)

let private pattern, patternRef = createParserForwardedToRef<Pattern, State> ()

let private intLiteral: P<BigInteger * Span> =
    withSpan (lexeme (attempt (opt (pchar '-') .>>. many1Satisfy isDigit .>> notFollowedBy (pchar '.'))))
    |>> fun ((neg, digits), sp) ->
        let v = BigInteger.Parse(digits)
        (if neg.IsSome then -v else v), sp

let private stringPiece: P<string> =
    let unicode =
        pchar 'u' >>. pchar '{' >>. many1Satisfy isHex .>> pchar '}'
        >>= fun hex ->
            let cp = if hex.Length <= 6 then Convert.ToInt32(hex, 16) else -1

            if Text.Rune.IsValid cp then
                preturn (Text.Rune(cp).ToString())
            else
                fail (sprintf "`\\u{%s}` is not a Unicode code point" hex)

    let escape =
        pchar '\\'
        >>. ((unicode
              <|> (anyOf "\\\"nrt{}"
                   |>> function
                       | 'n' -> "\n"
                       | 'r' -> "\r"
                       | 't' -> "\t"
                       | c -> string c))
             <?> "an escape: \\n, \\r, \\t, \\\", \\\\, \\{, \\} or \\u{hex}")

    many1Satisfy (fun c -> c <> '"' && c <> '\\' && c <> '{' && c <> '\n') <|> escape

let private stringChars: P<string> = manyStrings stringPiece

let private qualifiedUpper: P<Name> =
    (withSpan (lexeme (attempt (upperRaw .>>. (pchar '.' >>. upperRaw))))
     |>> fun ((m, n), sp) -> { Text = m + "." + n; Span = sp })
    <|> upperIdent

let private patAtom: P<Pattern> =
    let listPattern =
        getPosition
        >>= fun start ->
            let item =
                (sym "..." >>. pattern |>> fun p -> Choice2Of2 p) <|> (pattern |>> Choice1Of2)

            sym "[" >>. sepBy item comma .>> sym "]" >>= fun items ->
                spanFrom start >>= fun sp ->
                    let rec split acc =
                        function
                        | [] -> preturn (List.rev acc, None)
                        | [ Choice2Of2 rest ] -> preturn (List.rev acc, Some rest)
                        | Choice2Of2 _ :: _ -> fail "`...rest` must be the last element of a list pattern"
                        | Choice1Of2 p :: tl -> split (p :: acc) tl

                    split [] items |>> fun (ps, rest) -> PList(ps, rest, sp)

    choice
        [ intLiteral |>> PInt
          withSpan (lexeme (pchar '"' >>. stringChars .>> pchar '"')) |>> PString
          lowerIdent |>> (fun n -> if n.Text = "_" then PWild n.Span else PVar n)
          qualifiedUpper |>> (fun n -> PCon(n, [], n.Span))
          listPattern
          sym "(" >>. pattern .>> sym ")" ]
    <?> "a pattern"

do
    patternRef.Value <-
        (getPosition
         >>= fun start ->
             attempt (qualifiedUpper .>>. many1 patAtom) >>= fun (n, args) ->
                 spanFrom start |>> fun sp -> PCon(n, args, sp))
        <|> patAtom

let private expr, exprRef = createParserForwardedToRef<Expr, State> ()

let private exprNoList, exprNoListRef = createParserForwardedToRef<Expr, State> ()

let private decl, declRef = createParserForwardedToRef<Decl, State> ()

let private numberLiteral: P<Expr> =
    withSpan (lexeme (numberLiteral (NumberLiteralOptions.AllowFraction ||| NumberLiteralOptions.AllowExponent) "a number"))
    |>> fun (n, sp) ->
        if n.IsInteger then
            EInt(BigInteger.Parse n.String, sp)
        else
            EFloat(Double.Parse(n.String, Globalization.CultureInfo.InvariantCulture), sp)

let private stringLiteral: P<Expr> =
    let part =
        (many1Strings stringPiece |>> Lit)
        <|> ((pchar '{' >>. ws >>. expr .>> (pchar '}' <?> "`}` to end the interpolation") |>> Interp)
             <??> "an interpolation `{...}` in a string")

    let merge parts =
        parts
        |> List.filter (function
            | Lit "" -> false
            | _ -> true)
        |> List.fold
            (fun acc p ->
                match acc, p with
                | Lit a :: rest, Lit b -> Lit(a + b) :: rest
                | _ -> p :: acc)
            []
        |> List.rev

    withSpan (lexeme (pchar '"' >>. many part .>> (pchar '"' <?> "a closing `\"`")))
    |>> fun (parts, sp) -> EString(merge parts, sp)
    <?> "a string"

let private qualifiedVar: P<Expr> =
    withSpan (lexeme (attempt (upperRaw .>>. (pchar '.' >>. (lowerRaw <|> upperRaw)))))
    |>> fun ((m, n), sp) -> EVar { Text = m + "." + n; Span = sp }

let private recordField: P<Name * Expr> = lowerIdent .>> equals .>>. expr

let private braces: P<Expr> =
    getPosition
    >>= fun start ->
        sym "{"
        >>. ((attempt (expr .>> sym "}") |>> Choice3Of3)
             <|> (((attempt (expr .>> symNot "|" "|>") .>>. sepBy1 recordField comma
                    |>> fun (r, fs) -> Choice1Of3(r, fs))
                   <|> (sepBy recordField comma |>> Choice2Of3))
                  .>> sym "}"))
        >>= fun body ->
            spanFrom start
            |>> fun sp ->
                match body with
                | Choice1Of3(r, fs) -> EUpdate(r, fs, sp)
                | Choice2Of3 fs -> ERecord(fs, sp)
                | Choice3Of3 m -> EImplicitArg(m, sp)

let private parens: P<Expr> =
    getPosition
    >>= fun start ->
        sym "(" >>. expr .>>. opt (colons >>. typeExpr) .>> sym ")" >>= fun (e, t) ->
            match t with
            | None -> preturn e
            | Some t -> spanFrom start |>> fun sp -> EAnnot(e, t, sp)

let private listLiteral: P<Expr> =
    withSpan (sym "[" >>. sepBy expr comma .>> sym "]") |>> EList

let private atom (allowList: bool) : P<Expr> =
    choice
        [ numberLiteral
          stringLiteral
          qualifiedVar
          lowerIdent |>> EVar
          upperIdent |>> ECon
          parens
          braces
          (if allowList then listLiteral else pzero) ]
    <?> "an expression"

let private postfixed (allowList: bool) : P<Expr> =
    let field =
        lexeme (pchar '.') >>. lowerIdent
        |>> fun f -> fun (acc: Expr) -> EField(acc, f, Span.Union(acc.Span, f.Span))

    let bang =
        withSpan (attempt (pchar '!' >>. notFollowedBy (pchar '=') >>. markEnd >>. ws))
        |>> fun (_, s) -> fun (acc: Expr) -> EForce(acc, Span.Union(acc.Span, s))

    let question =
        withSpan (lexeme (pchar '?'))
        |>> fun (_, s) -> fun (acc: Expr) -> EQuestion(acc, Span.Union(acc.Span, s))

    atom allowList .>>. many (field <|> bang <|> question)
    |>> fun (a, suffixes) -> suffixes |> List.fold (fun acc f -> f acc) a

let private application (allowList: bool) : P<Expr> =
    postfixed allowList .>>. many (postfixed allowList)
    |>> fun (f, args) -> args |> List.fold (fun acc a -> EApp(acc, a, Span.Union(acc.Span, a.Span))) f

let private operatorTable =
    [ "also", 1, false
      "|>", 2, false
      ">>", 3, false
      "||", 4, true
      "&&", 5, true
      "==", 6, false
      "!=", 6, false
      "<", 6, false
      "<=", 6, false
      ">", 6, false
      ">=", 6, false
      "++", 7, true
      "+", 8, false
      "-", 8, false
      "*", 9, false
      "/", 9, false
      "%", 9, false ]

let private precedence op =
    operatorTable |> List.find (fun (s, _, _) -> s = op) |> fun (_, p, r) -> p, r

let private operator: P<Name> =
    let ops =
        [ "|>"; ">>"; "++"; "&&"; "||"; "=="; "!="; "<="; ">=" ]
        |> List.map (fun s -> attempt (pstring s))

    let single =
        [ attempt (pstring "-" .>> notFollowedBy (pchar '>'))
          attempt (pstring "also" .>> notFollowedBy (satisfy identChar))
          pstring "<"
          pstring ">"
          pstring "+"
          pstring "*"
          pstring "/"
          pstring "%" ]

    withSpan (lexeme (choice (ops @ single))) |>> (fun (t, sp) -> { Text = t; Span = sp })
    <?> "an operator"

let private operand (allowList: bool) : P<Expr> =
    (getPosition
     >>= fun start ->
         attempt (lexeme (pchar '-' .>> notFollowedBy (pchar '>'))) >>. application allowList
         >>= fun e -> spanFrom start |>> fun sp -> ENeg(e, sp))
    <|> application allowList

let private buildOps (first: Expr) (rest: (Name * Expr) list) =
    let mutable input = rest

    let rec climb (lhs: Expr) (minPrec: int) =
        let mutable lhs = lhs
        let mutable go = true

        while go do
            match input with
            | (op, rhs) :: tail when fst (precedence op.Text) >= minPrec ->
                let prec, _ = precedence op.Text
                input <- tail
                let mutable rhs = rhs
                let mutable inner = true

                while inner do
                    match input with
                    | (op2, _) :: _ ->
                        let p2, right2 = precedence op2.Text

                        if p2 > prec || (p2 = prec && right2) then
                            rhs <- climb rhs (if p2 > prec then prec + 1 else prec)
                        else
                            inner <- false
                    | [] -> inner <- false

                lhs <- EBinOp(op, lhs, rhs, Span.Union(lhs.Span, rhs.Span))
            | _ -> go <- false

        lhs

    climb first 0

let private binaryExpr (allowList: bool) : P<Expr> =
    operand allowList .>>. many (operator .>>. operand allowList)
    |>> fun (first, rest) -> buildOps first rest

let private waitWord: P<Name> =
    withSpan (lexeme (attempt (pstring "wait" .>> notFollowedBy (satisfy identChar))))
    |>> (fun (t, sp) -> { Text = t; Span = sp })
    <?> "an operator"

let private waiting (left: Expr) (word: Name) (right: Expr option) =
    match right with
    | Some r -> EBinOp(word, left, r, Span.Union(left.Span, r.Span))
    | None -> EBarrier(left, Span.Union(left.Span, word.Span))

let rec private opExpr (allowList: bool) : P<Expr> =
    binaryExpr allowList
    >>= fun left ->
        opt waitWord
        >>= function
            | None -> preturn left
            | Some word -> opt (opExpr allowList) |>> waiting left word

let private param: P<Param> =
    (attempt (sym "{" >>. upperIdent .>> colons) .>>. typeExpr .>> sym "}"
     |>> fun (n, t) -> { Name = n; Type = Some t; Implicit = true })
    <|> (lowerIdent .>>. opt (attempt colons >>. typeAtom)
         |>> fun (n, t) -> { Name = n; Type = t; Implicit = false })

let private lambda: P<Expr> =
    getPosition
    >>= fun start ->
        attempt (many1 param .>> arrow) .>>. expr >>= fun (ps, body) ->
            spanFrom start |>> fun sp -> ELam(ps, body, sp)

let private ifExpr: P<Expr> =
    getPosition
    >>= fun start ->
        keyword "if" >>. expr .>> keyword "then" .>>. expr .>> keyword "else" .>>. expr
        >>= fun ((c, t), e) -> spanFrom start |>> fun sp -> EIf(c, t, e, sp)
    <??> "an `if` expression"

let private matchExpr: P<Expr> =
    getPosition
    >>= fun start ->
        let arm = pattern .>> arrow .>>. expr |>> fun (p, b) -> { Pattern = p; Body = b }

        keyword "match" >>. exprNoList .>>. (bracketBlock arm <??> "the branches of a `match`")
        >>= fun (e, arms) -> spanFrom start |>> fun sp -> EMatch(e, arms, sp)

let private moduleExpr: P<Expr> =
    withSpan (keyword "module" >>. keyword "where" >>. (bracketBlock decl <??> "the definitions of a module"))
    |>> EModule

let private whereBlock: P<Decl list> =
    keyword "where" >>. bracketBlock decl <??> "a `where` block"

let private valueDeclAfterName (isPrivate: bool) (isImplicit: bool) (start: Position) (name: Name) : P<ValueDecl> =
    many param .>> equals .>>. expr .>>. opt (colons >>. typeExpr) .>>. opt whereBlock
    >>= fun (((ps, body), annotation), wh) ->
        spanFrom start
        |>> fun sp ->
            let body =
                match annotation with
                | Some t -> EAnnot(body, t, Span.Union(body.Span, t.Span))
                | None -> body

            { Name = name
              Params = ps
              Body = body
              Where = defaultArg wh []
              Private = isPrivate
              Implicit = isImplicit
              Span = sp }

let private letExpr: P<Expr> =
    getPosition
    >>= fun start ->
        keyword "let" >>. getPosition >>= fun declStart ->
            lowerIdent >>= fun name ->
                valueDeclAfterName false false declStart name .>> keyword "in" .>>. expr >>= fun (d, body) ->
                    spanFrom start |>> fun sp -> ELet(d, body, sp)

let private tryExpr: P<Expr> =
    getPosition
    >>= fun start ->
        (keyword "try" >>. expr .>> keyword "catch" .>>. expr <??> "a `try` expression")
        >>= fun (body, handler) -> spanFrom start |>> fun sp -> ETry(body, handler, sp)

do exprRef.Value <- choice [ lambda; ifExpr; matchExpr; letExpr; tryExpr; moduleExpr; opExpr true ]
do exprNoListRef.Value <- opExpr false

let private typeDecl: P<Decl> =
    getPosition
    >>= fun start ->
        let tparams = lexeme (pchar '<') >>. sepBy1 lowerIdent comma .>> lexeme (pchar '>')

        let ctorField =
            (attempt (lowerIdent .>> colons) .>>. typeAtom |>> fun (l, t) -> { Label = Some l; Type = t })
            <|> (typeAtom |>> fun t -> { Label = None; Type = t })

        let ctor = opt (keyword "private") >>. upperIdent .>>. many ctorField |>> fun (n, fs) -> { Name = n; Fields = fs }
        let sum = many1 (sym "|" >>. ctor) |>> Sum

        let record =
            sepBy1 (lowerIdent .>> colons .>>. typeExpr) comma |>> Record <?> "a record field like `name::String`"

        attempt (upperIdent .>>. opt tparams .>> equals .>> keyword "type") >>= fun (name, tps) ->
            ((sum <|> attempt record <|> (typeExpr |>> Alias)) <??> sprintf "the type `%s`" name.Text) >>= fun body ->
                spanFrom start
                |>> fun sp ->
                    DType
                        { Name = name
                          TParams = defaultArg tps []
                          Body = body
                          Span = sp }

let private testDecl: P<Decl> =
    getPosition
    >>= fun start ->
        keyword "test" >>. withSpan (lexeme (pchar '"' >>. stringChars .>> pchar '"')) <?> "a test name in quotes"
        >>= fun (name, nameSpan) ->
            (equals >>. expr <??> sprintf "the test \"%s\"" name) >>= fun body ->
                spanFrom start |>> fun sp -> DTest(name, nameSpan, body, sp)

let private sigDecl: P<Decl> =
    getPosition
    >>= fun start ->
        let tparams = lexeme (pchar '<') >>. sepBy1 lowerIdent comma .>> lexeme (pchar '>')
        let memberDecl =
            (attempt (upperIdent .>> colons .>> keyword "type") |>> Choice2Of2)
            <|> (lowerIdent .>> colons .>>. typeExpr |>> Choice1Of2)
            <?> "a member like `show :: a -> String` or `T :: type`"

        attempt (upperIdent .>>. opt tparams .>> equals .>> keyword "sig") >>= fun (name, tps) ->
            (keyword "where" >>. bracketBlock memberDecl <??> sprintf "the signature `%s`" name.Text) >>= fun members ->
                spanFrom start
                |>> fun sp ->
                    DSigDecl
                        { Name = name
                          TParams = defaultArg tps []
                          Members =
                            members
                            |> List.choose (function
                                | Choice1Of2 m -> Some m
                                | _ -> None)
                          Abstract =
                            members
                            |> List.choose (function
                                | Choice2Of2 t -> Some t
                                | _ -> None)
                          Span = sp }

let private importDecl: P<Decl> =
    getPosition
    >>= fun start ->
        let quoted label = lexeme (pchar '"' >>. stringChars .>> pchar '"') <?> label

        let entry =
            getPosition
            >>= fun entryStart ->
                let qualified = withSpan (lexeme (upperRaw .>>. (pchar '.' >>. (upperRaw <|> lowerRaw)))) |>> fun ((t, m), sp) -> t + "." + m, sp
                let plain = attempt (withSpan (lexeme (lowerRaw >>= notKeyword)))

                opt (keyword "pure") .>>. (qualified <|> plain)
                .>>. opt (colons >>. typeExpr)
                >>= fun ((isPure, (text, sp)), ty) ->
                    spanFrom entryStart
                    |>> fun esp ->
                        { Pure = isPure.IsSome
                          Name = { Text = text; Span = sp }
                          Type = ty
                          Span = esp }
            <?> "an imported member like `Math.Sqrt` or `pure Math.Sqrt :: Float -> Float`"

        let dotnetImport =
            attempt (lexeme (pstring "dotnet") .>> notFollowedBy (pchar '.'))
            >>. (lexeme (pchar '"' >>. stringChars .>> pchar '"') <?> "a namespace in quotes, like \"System\"")
            >>= fun ns ->
                (keyword "where" >>. bracketBlock entry <??> sprintf "the import of \"%s\"" ns) >>= fun entries ->
                    spanFrom start
                    |>> fun sp ->
                        DImport
                            { Kind = "dotnet"
                              Namespace = ns
                              Alias = None
                              From = None
                              Entries = entries
                              Span = sp }

        let jsImport =
            attempt (lexeme (pstring "js") .>> notFollowedBy (pchar '.'))
            >>. (lexeme (pchar '"' >>. stringChars .>> pchar '"') <?> "a module in quotes, like \"node:http\"")
            >>= fun spec ->
                (keyword "as" >>. upperIdent <?> sprintf "`as` and a name for \"%s\", like `as NodeHttp`" spec) >>= fun alias ->
                    (keyword "where" >>. bracketBlock entry <??> sprintf "the import of \"%s\"" spec) >>= fun entries ->
                        spanFrom start
                        |>> fun sp ->
                            DImport
                                { Kind = "js"
                                  Namespace = spec
                                  Alias = Some alias
                                  From = None
                                  Entries = entries
                                  Span = sp }

        let witImport =
            attempt (lexeme (pstring "wit") .>> notFollowedBy (pchar '.'))
            >>. quoted "a WIT interface in quotes, like \"wasi:cli/environment\""
            .>>. (keyword "from" >>. quoted "the path of a .wit file or folder in quotes" <?> "`from \"file.wit\"`")
            >>= fun (ns, path) ->
                (keyword "where" >>. bracketBlock entry <??> sprintf "the import of \"%s\"" ns) >>= fun entries ->
                    spanFrom start
                    |>> fun sp ->
                        DImport
                            { Kind = "wit"
                              Namespace = ns
                              Alias = None
                              From = Some path
                              Entries = entries
                              Span = sp }

        let exposed = (lowerIdent <|> upperIdent) <?> "a name to expose"

        let moduleImport =
            sepBy1 upperIdent (pchar '.') .>>. opt (keyword "exposing" >>. bracketBlock exposed)
            >>= fun (path, exposing) ->
                spanFrom start
                |>> fun sp ->
                    DModuleImport
                        { Path = path
                          Exposing = defaultArg exposing []
                          Span = sp }

        keyword "import" >>. (dotnetImport <|> jsImport <|> witImport <|> moduleImport <?> "a module name like `Shapes`, `dotnet`, `js` or `wit`")

do
    declRef.Value <-
        typeDecl
        <|> sigDecl
        <|> importDecl
        <|> testDecl
        <|> (getPosition
             >>= fun start ->
                 opt (keyword "private") .>>. opt (keyword "implicit") .>>. (lowerIdent <|> upperIdent)
                 >>= fun ((priv, impl), name) ->
                     ((colons >>. typeExpr >>= fun t -> spanFrom start |>> fun sp -> DSig(name, t, sp))
                      <|> (valueDeclAfterName priv.IsSome impl.IsSome start name |>> DValue))
                     <??> sprintf "the definition of `%s`" name.Text)
        <?> "a definition"

let private moduleParser: P<Module> =
    let signature = opt (colons >>. (upperIdent <?> "the name of the signature to export")) <?> "`:: Signature`"

    ws >>. upperIdent .>> equals .>>. opt (withSpan (keyword "export")) .>> keyword "module" .>> keyword "where" .>>. bracketBlock decl
    >>= fun ((n, export), ds) ->
        match export with
        | None -> eof >>% { Name = n; Decls = ds }
        | Some((), sp) -> signature .>> eof |>> fun s -> { Name = n; Decls = ds @ [ DExport(s, sp) ] }

type private Expectation =
    { Expected: string list
      Messages: string list
      Context: string list
      Position: Position option }

let rec private collect (messages: ErrorMessageList) : Expectation =
    let msgs = if isNull messages then [||] else ErrorMessageList.ToSortedArray messages
    let mutable expected = []
    let mutable others = []
    let mutable context = []
    let mutable position = None

    let nested (pos: Position) (inner: Expectation) =
        expected <- inner.Expected @ expected
        others <- inner.Messages @ others
        position <- Some(defaultArg inner.Position pos)

    for m in msgs do
        match m with
        | :? ErrorMessage.Expected as e -> expected <- e.Label :: expected
        | :? ErrorMessage.ExpectedString as e -> expected <- sprintf "`%s`" e.String :: expected
        | :? ErrorMessage.CompoundError as c ->
            let inner = collect c.NestedErrorMessages
            context <- c.LabelOfCompound :: inner.Context
            nested c.NestedErrorPosition inner
        | :? ErrorMessage.NestedError as n ->
            let inner = collect n.Messages
            context <- inner.Context @ context
            nested n.Position inner
        | :? ErrorMessage.Message as msg -> others <- msg.String :: others
        | _ -> ()

    { Expected = expected |> List.distinct
      Messages = others |> List.distinct
      Context = context
      Position = position }

let private structural =
    set [ "`;`"; "`]`"; "`)`"; "`}`"; "`then`"; "`else`"; "`in`"; "`->`"; "`=`"; "`,`"; "`>`"; "`where`" ]

let private orList (items: string list) =
    match items with
    | [] -> ""
    | [ a ] -> a
    | _ ->
        let init = items |> List.take (items.Length - 1)
        String.Join(", ", init) + " or " + List.last items

let private describe (label: string) =
    if label.StartsWith "`" then "a " + label else label

let private looksLikeDefinition (line: string) =
    Text.RegularExpressions.Regex.IsMatch(line, @"^\s*(private\s+)?[A-Za-z_][\w']*[^=]*?(::|(?<![=!<>])=(?!=))")

let private toDiagnostic (file: string) (source: string) (err: ParserError) : Diagnostic =
    let e = collect err.Messages
    let pos = toPos (defaultArg e.Position err.Position)
    let lines = source.Replace("\r\n", "\n").Split('\n')

    let lineText n =
        if n >= 1 && n <= lines.Length then lines[n - 1] else ""

    let currentChar =
        let l = lineText pos.Line
        if pos.Col >= 1 && pos.Col - 1 < l.Length then Some l[pos.Col - 1] else None

    let structuralExpected = e.Expected |> List.filter structural.Contains

    let expected =
        if not structuralExpected.IsEmpty then structuralExpected
        else e.Expected |> List.filter (fun l -> l <> "`'#'`" && l <> "`#`" && l <> "")

    let context =
        match e.Context with
        | [] -> None
        | cs -> Some(List.last cs)

    let intro =
        match context with
        | Some c -> sprintf "I got stuck while parsing %s:" c
        | None -> "I got stuck while parsing this file:"

    let previousLine =
        let mutable n = pos.Line - 1
        while n >= 1 && (lineText n).Trim() = "" do
            n <- n - 1
        n

    if expected |> List.contains "`;`" && previousLine >= 1 && looksLikeDefinition (lineText pos.Line) && pos.Line > 1 then
        let prev = lineText previousLine
        let endCol = prev.TrimEnd().Length + 1

        { Severity = Error
          Title = "MISSING SEMICOLON"
          Span = Span.Point(file, { Line = previousLine; Col = endCol })
          Intro = "It looks like this definition is missing a `;` at the end:"
          Details =
            [ Text "Definitions inside `[ ]` are separated by `;`, so without it I read the next line as part of this definition." ]
          Hint = Some "Add a `;` at the end of this line." }
    else
        let title, details, hint =
            match e.Messages with
            | m :: _ when m.Contains "...rest" -> "PARSE ERROR", [ Text m ], None
            | _ ->
                let expectation =
                    if expected.IsEmpty then
                        "I am not sure what to expect here."
                    else
                        sprintf "I was expecting to see %s here." (expected |> List.map describe |> orList)

                let keywordHere =
                    let l = lineText pos.Line
                    let from = pos.Col - 1

                    if from >= 0 && from < l.Length then
                        let word = String(l.Substring(from) |> Seq.takeWhile (fun c -> Char.IsLetterOrDigit c || c = '_') |> Array.ofSeq)
                        if keywords.Contains word then Some word else None
                    else
                        None

                let inInterpolation = e.Context |> List.exists (fun c -> c.StartsWith "an interpolation")

                let hint =
                    if inInterpolation then
                        Some "In a string, `{` starts an interpolation like \"{name}\". Write `\\{` for a `{` that is just text."
                    elif keywordHere.IsSome then
                        Some(sprintf "`%s` is a keyword, so it cannot be used as a name. Choose another name." keywordHere.Value)
                    elif currentChar = Some '=' then
                        Some "To compare two values, use `==`. A single `=` is only used in definitions."
                    elif currentChar = Some '\t' then
                        Some "Tabs are not allowed. Use spaces instead."
                    elif expected |> List.contains "`]`" && currentChar = None then
                        Some "Is a closing `]` missing somewhere above?"
                    else
                        None

                let title =
                    if currentChar = None && pos.Line >= lines.Length - 1 then "UNFINISHED CODE"
                    else "PARSE ERROR"

                title, [ Text expectation ], hint

        { Severity = Error
          Title = title
          Span = Span.Point(file, pos)
          Intro = intro
          Details = details
          Hint = hint }

let parseModule (file: string) (source: string) : Result<Module, Diagnostic> =
    let start = Position(file, 0L, 1L, 1L)

    match runParserOnString moduleParser { File = file; LastEnd = start } file source with
    | Success(m, _, _) -> Result.Ok m
    | Failure(_, err, _) -> Result.Error(toDiagnostic file source err)

let parseDecls (file: string) (source: string) : Decl list =
    let start = Position(file, 0L, 1L, 1L)

    match runParserOnString (ws >>. sepEndBy decl semi .>> eof) { File = file; LastEnd = start } file source with
    | Success(ds, _, _) -> ds
    | Failure(msg, _, _) -> failwithf "Bad prelude: %s" msg

let parseType (text: string) : TypeExpr =
    let start = Position("<prelude>", 0L, 1L, 1L)

    match runParserOnString (ws >>. typeExpr .>> eof) { File = "<prelude>"; LastEnd = start } "<prelude>" text with
    | Success(t, _, _) -> t
    | Failure(msg, _, _) -> failwithf "Bad prelude type %s: %s" text msg
