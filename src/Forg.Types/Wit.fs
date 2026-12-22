module Forg.Wit

open System
open System.IO
open System.Text
open Forg.Types

type WType =
    | WBool
    | WS8
    | WU8
    | WS16
    | WU16
    | WS32
    | WU32
    | WS64
    | WU64
    | WF32
    | WF64
    | WChar
    | WString
    | WList of WType
    | WTuple of WType list
    | WOption of WType
    | WResult of ok: WType option * err: WType option
    | WRecord of name: string * fields: (string * WType) list
    | WVariant of name: string * cases: (string * WType option) list
    | WEnum of name: string * cases: string list
    | WFlags of name: string * flags: string list
    | WOwn of resource: string
    | WBorrow of resource: string

type WFunc =
    { Name: string
      Params: (string * WType) list
      Result: WType option }

type WInterface =
    { FullName: string
      Name: string
      Funcs: WFunc list
      Types: (string * WType) list
      Resources: string list }

type Imported =
    { ForgName: string
      Interface: WInterface
      Func: WFunc
      Pure: bool }

type Exported =
    { ForgName: string
      Func: WFunc
      Effect: bool }

type Usage =
    { Imports: Imported list
      ExportInterface: string
      Exports: Exported list }

    static member Empty = { Imports = []; ExportInterface = ""; Exports = [] }

let camel (kebab: string) =
    let parts = kebab.TrimStart('%').Split('-')
    parts[0] + (parts |> Array.skip 1 |> Array.map (fun p -> if p = "" then p else string (Char.ToUpperInvariant p[0]) + p.Substring 1) |> String.concat "")

let pascal (kebab: string) =
    let c = camel kebab
    if c = "" then c else string (Char.ToUpperInvariant c[0]) + c.Substring 1

let private witKeywords =
    set
        [ "as"; "async"; "bool"; "borrow"; "char"; "constructor"; "enum"; "export"; "f32"; "f64"; "flags"; "from"; "func"
          "future"; "import"; "include"; "interface"; "list"; "option"; "own"; "package"; "record"; "resource"; "result"
          "s16"; "s32"; "s64"; "s8"; "static"; "stream"; "string"; "tuple"; "type"; "u16"; "u32"; "u64"; "u8"; "use"
          "variant"; "with"; "world"; "error-context"; "char" ]

let kebab (name: string) =
    let sb = StringBuilder()

    name
    |> Seq.iteri (fun i c ->
        if Char.IsUpper c then
            if i > 0 && (Char.IsLower name[i - 1] || Char.IsDigit name[i - 1]) then sb.Append '-' |> ignore
            sb.Append(Char.ToLowerInvariant c) |> ignore
        elif c = '_' || c = '\'' then
            if sb.Length > 0 && sb[sb.Length - 1] <> '-' then sb.Append '-' |> ignore
        else
            sb.Append c |> ignore)

    let s = sb.ToString().Trim('-')
    if witKeywords.Contains s then "%" + s else s

exception WitError of string * line: int

type private Tok =
    | Id of string
    | Punct of string
    | Str of string
    | End

type private Lexer(text: string) =
    let tokens = Collections.Generic.List<Tok * int>()

    do
        let mutable i = 0
        let mutable line = 1
        let n = text.Length

        let isIdChar c = Char.IsLetterOrDigit c || c = '-' || c = '%' || c = '_'

        while i < n do
            let c = text[i]

            if c = '\n' then
                line <- line + 1
                i <- i + 1
            elif Char.IsWhiteSpace c then
                i <- i + 1
            elif c = '/' && i + 1 < n && text[i + 1] = '/' then
                while i < n && text[i] <> '\n' do
                    i <- i + 1
            elif c = '/' && i + 1 < n && text[i + 1] = '*' then
                i <- i + 2

                while i + 1 < n && not (text[i] = '*' && text[i + 1] = '/') do
                    if text[i] = '\n' then line <- line + 1
                    i <- i + 1

                i <- i + 2
            elif c = '"' then
                let start = i + 1
                i <- i + 1

                while i < n && text[i] <> '"' do
                    i <- i + 1

                tokens.Add(Str(text.Substring(start, i - start)), line)
                i <- i + 1
            elif c = '-' && i + 1 < n && text[i + 1] = '>' then
                tokens.Add(Punct "->", line)
                i <- i + 2
            elif isIdChar c then
                let start = i

                while i < n && (isIdChar text[i] || (text[i] = '.' && i + 1 < n && Char.IsDigit text[i + 1] && Char.IsDigit text[i - 1])) do
                    i <- i + 1

                tokens.Add(Id(text.Substring(start, i - start)), line)
            else
                tokens.Add(Punct(string c), line)
                i <- i + 1

        tokens.Add(End, line)

    let mutable pos = 0

    member _.Peek = fst tokens[pos]
    member _.PeekAt k = fst tokens[min (pos + k) (tokens.Count - 1)]
    member _.Line = snd tokens[pos]

    member l.Next() =
        let t = l.Peek
        if pos < tokens.Count - 1 then pos <- pos + 1
        t

    member l.Fail(what: string) =
        let found =
            match l.Peek with
            | Id s -> sprintf "`%s`" s
            | Punct s -> sprintf "`%s`" s
            | Str s -> sprintf "\"%s\"" s
            | End -> "the end of the file"

        raise (WitError(sprintf "expected %s, but found %s" what found, l.Line))

    member l.Expect(p: string) =
        match l.Peek with
        | Punct q
        | Id q when q = p -> l.Next() |> ignore
        | _ -> l.Fail(sprintf "`%s`" p)

    member l.Accept(p: string) =
        match l.Peek with
        | Punct q
        | Id q when q = p ->
            l.Next() |> ignore
            true
        | _ -> false

    member l.Ident() =
        match l.Peek with
        | Id s ->
            l.Next() |> ignore
            s.TrimStart '%'
        | _ -> l.Fail "a name"

type private TRef =
    | RPrim of WType
    | RNamed of string
    | RList of TRef
    | RTuple of TRef list
    | ROption of TRef
    | RResult of TRef option * TRef option
    | ROwn of string
    | RBorrow of string

type private TDef =
    | DRecord of (string * TRef) list
    | DVariant of (string * TRef option) list
    | DEnum of string list
    | DFlags of string list
    | DAlias of TRef
    | DResource

type private RFunc = { Name: string; Params: (string * TRef) list; Result: TRef option }

type private RInterface =
    { Name: string
      Defs: Collections.Generic.List<string * TDef>
      Funcs: Collections.Generic.List<RFunc>
      Uses: Collections.Generic.List<string * (string * string)> }

let private prims =
    Map.ofList
        [ "bool", WBool; "s8", WS8; "u8", WU8; "s16", WS16; "u16", WU16; "s32", WS32; "u32", WU32; "s64", WS64
          "u64", WU64; "f32", WF32; "f64", WF64; "float32", WF32; "float64", WF64; "char", WChar; "string", WString ]

let rec private typeRef (l: Lexer) : TRef =
    let name = l.Ident()

    let one () =
        l.Expect "<"
        let t = typeRef l
        l.Expect ">"
        t

    match name with
    | "list" -> RList(one ())
    | "option" -> ROption(one ())
    | "own" ->
        l.Expect "<"
        let r = l.Ident()
        l.Expect ">"
        ROwn r
    | "borrow" ->
        l.Expect "<"
        let r = l.Ident()
        l.Expect ">"
        RBorrow r
    | "tuple" ->
        l.Expect "<"
        let ts = Collections.Generic.List<TRef>()
        ts.Add(typeRef l)

        while l.Accept "," do
            if l.Peek <> Punct ">" then ts.Add(typeRef l)

        l.Expect ">"
        RTuple(List.ofSeq ts)
    | "result" ->
        if l.Accept "<" then
            let ok = if l.Accept "_" then None else Some(typeRef l)
            let err = if l.Accept "," then Some(typeRef l) else None
            l.Expect ">"
            RResult(ok, err)
        else
            RResult(None, None)
    | p when prims.ContainsKey p -> RPrim prims[p]
    | n -> RNamed n

let private skipAttributes (l: Lexer) =
    while l.Peek = Punct "@" do
        l.Next() |> ignore
        l.Ident() |> ignore

        if l.Accept "(" then
            let mutable depth = 1

            while depth > 0 do
                match l.Next() with
                | Punct "(" -> depth <- depth + 1
                | Punct ")" -> depth <- depth - 1
                | End -> l.Fail "`)`"
                | _ -> ()

let private skipBlock (l: Lexer) =
    l.Expect "{"
    let mutable depth = 1

    while depth > 0 do
        match l.Next() with
        | Punct "{" -> depth <- depth + 1
        | Punct "}" -> depth <- depth - 1
        | End -> l.Fail "`}`"
        | _ -> ()

let private paramList (l: Lexer) =
    l.Expect "("
    let ps = Collections.Generic.List<string * TRef>()

    while l.Peek <> Punct ")" do
        let n = l.Ident()
        l.Expect ":"
        ps.Add(n, typeRef l)
        if not (l.Accept ",") && l.Peek <> Punct ")" then l.Fail "`,` or `)`"

    l.Expect ")"
    List.ofSeq ps

let private funcType (l: Lexer) name =
    l.Accept "async" |> ignore
    l.Expect "func"
    let ps = paramList l
    let result = if l.Accept "->" then Some(typeRef l) else None
    { Name = name; Params = ps; Result = result }

let private interfaceBody (l: Lexer) (i: RInterface) =
    l.Expect "{"

    while not (l.Accept "}") do
        skipAttributes l

        match l.Peek with
        | Id "use" ->
            l.Next() |> ignore
            let mutable from = l.Ident()

            while l.Accept "." do
                if l.Peek <> Punct "{" then from <- l.Ident()

            l.Expect "{"

            while not (l.Accept "}") do
                let n = l.Ident()
                let local = if l.Accept "as" then l.Ident() else n
                i.Uses.Add(local, (from, n))
                l.Accept "," |> ignore

            l.Expect ";"
        | Id "type" ->
            l.Next() |> ignore
            let n = l.Ident()
            l.Expect "="
            i.Defs.Add(n, DAlias(typeRef l))
            l.Expect ";"
        | Id "record" ->
            l.Next() |> ignore
            let n = l.Ident()
            l.Expect "{"
            let fields = Collections.Generic.List<string * TRef>()

            while not (l.Accept "}") do
                let f = l.Ident()
                l.Expect ":"
                fields.Add(f, typeRef l)
                l.Accept "," |> ignore

            i.Defs.Add(n, DRecord(List.ofSeq fields))
        | Id "variant" ->
            l.Next() |> ignore
            let n = l.Ident()
            l.Expect "{"
            let cases = Collections.Generic.List<string * TRef option>()

            while not (l.Accept "}") do
                let c = l.Ident()

                let payload =
                    if l.Accept "(" then
                        let t = typeRef l
                        l.Expect ")"
                        Some t
                    else
                        None

                cases.Add(c, payload)
                l.Accept "," |> ignore

            i.Defs.Add(n, DVariant(List.ofSeq cases))
        | Id("enum" | "flags" as kind) ->
            l.Next() |> ignore
            let n = l.Ident()
            l.Expect "{"
            let cases = Collections.Generic.List<string>()

            while not (l.Accept "}") do
                cases.Add(l.Ident())
                l.Accept "," |> ignore

            i.Defs.Add(n, (if kind = "enum" then DEnum(List.ofSeq cases) else DFlags(List.ofSeq cases)))
        | Id "resource" ->
            l.Next() |> ignore
            let r = l.Ident()
            i.Defs.Add(r, DResource)

            if l.Accept "{" then
                while not (l.Accept "}") do
                    skipAttributes l

                    if l.Accept "constructor" then
                        let ps = paramList l
                        i.Funcs.Add { Name = sprintf "[constructor]%s" r; Params = ps; Result = Some(ROwn r) }
                    else
                        let m = l.Ident()
                        l.Expect ":"
                        let isStatic = l.Accept "static"
                        let f = funcType l m

                        if isStatic then
                            i.Funcs.Add { f with Name = sprintf "[static]%s.%s" r m }
                        else
                            i.Funcs.Add { f with Name = sprintf "[method]%s.%s" r m; Params = ("self", RBorrow r) :: f.Params }

                    l.Expect ";"
            else
                l.Expect ";"
        | Id _ ->
            let n = l.Ident()
            l.Expect ":"
            i.Funcs.Add(funcType l n)
            l.Expect ";"
        | _ -> l.Fail "a type or function definition"

let private parseFile (text: string) : string option * RInterface list =
    let l = Lexer(text)
    let mutable package = None
    let interfaces = Collections.Generic.List<RInterface>()

    while l.Peek <> End do
        skipAttributes l

        match l.Peek with
        | Id "package" ->
            l.Next() |> ignore
            let sb = StringBuilder()

            while l.Peek <> Punct ";" && l.Peek <> Punct "{" && l.Peek <> End do
                match l.Next() with
                | Id s
                | Punct s -> sb.Append s |> ignore
                | _ -> ()

            package <- Some(sb.ToString())
            l.Accept ";" |> ignore
        | Id "interface" ->
            l.Next() |> ignore

            let i =
                { Name = l.Ident()
                  Defs = Collections.Generic.List()
                  Funcs = Collections.Generic.List()
                  Uses = Collections.Generic.List() }

            interfaceBody l i
            interfaces.Add i
        | Id "world" ->
            l.Next() |> ignore
            l.Ident() |> ignore
            skipBlock l
        | Id "use" ->
            while not (l.Accept ";") do
                if l.Next() = End then l.Fail "`;`"
        | _ -> l.Fail "`package`, `interface` or `world`"

    package, List.ofSeq interfaces

let private splitVersion (package: string) =
    match package.IndexOf '@' with
    | -1 -> package, ""
    | i -> package.Substring(0, i), package.Substring i

let load (path: string) (wanted: string) : Result<WInterface, string> =
    let files =
        if Directory.Exists path then Directory.GetFiles(path, "*.wit") |> Array.sort
        elif File.Exists path then [| path |]
        else [||]

    if files.Length = 0 then
        Error(sprintf "I cannot find the WIT file or folder \"%s\"." path)
    else
        try
            let parsed =
                files
                |> Array.map (fun f ->
                    try
                        parseFile (File.ReadAllText f)
                    with WitError(msg, line) ->
                        raise (WitError(sprintf "%s:%d: %s" (Path.GetFileName f) line msg, line)))

            let package = parsed |> Array.tryPick fst |> Option.defaultValue ""
            let all = parsed |> Array.collect (snd >> Array.ofList)
            let pkgName, version = splitVersion package
            let wantedPkg, wantedIface =
                match wanted.LastIndexOf '/' with
                | -1 -> "", wanted
                | i -> wanted.Substring(0, i), wanted.Substring(i + 1)

            let wantedIface, wantedVersion =
                match wantedIface.IndexOf '@' with
                | -1 -> wantedIface, ""
                | i -> wantedIface.Substring(0, i), wantedIface.Substring i

            if wantedPkg <> "" && wantedPkg <> pkgName then
                Error(sprintf "The WIT package is \"%s\", not \"%s\"." package wantedPkg)
            elif wantedVersion <> "" && version <> "" && wantedVersion <> version then
                Error(sprintf "The WIT package \"%s\" has the version %s, not %s." pkgName (version.TrimStart '@') (wantedVersion.TrimStart '@'))
            else
                match all |> Array.tryFind (fun i -> i.Name = wantedIface) with
                | None ->
                    let names = all |> Array.map (fun i -> i.Name) |> String.concat ", "
                    Error(sprintf "The WIT package \"%s\" has no interface \"%s\". It has: %s." package wantedIface (if names = "" then "none" else names))
                | Some iface ->
                    let byName = all |> Array.map (fun i -> i.Name, i) |> Map.ofArray

                    let rec find (i: RInterface) (n: string) (depth: int) : RInterface * string * TDef =
                        if depth > 20 then raise (WitError(sprintf "the type `%s` refers to itself" n, 0))

                        match i.Defs |> Seq.tryFind (fun (m, _) -> m = n) with
                        | Some(_, d) -> i, n, d
                        | None ->
                            match i.Uses |> Seq.tryFind (fun (local, _) -> local = n) with
                            | Some(_, (other, theirs)) ->
                                match byName.TryFind other with
                                | Some o -> find o theirs (depth + 1)
                                | None -> raise (WitError(sprintf "`use %s` refers to an interface I cannot find in this package" other, 0))
                            | None -> raise (WitError(sprintf "the interface `%s` uses the type `%s`, which it does not define" i.Name n, 0))

                    let rec resolve (i: RInterface) (t: TRef) (depth: int) : WType =
                        if depth > 50 then raise (WitError("a type refers to itself", 0))
                        let go t = resolve i t (depth + 1)

                        match t with
                        | RPrim p -> p
                        | RList t -> WList(go t)
                        | RTuple ts -> WTuple(List.map go ts)
                        | ROption t -> WOption(go t)
                        | RResult(a, b) -> WResult(Option.map go a, Option.map go b)
                        | ROwn r -> let _, n, _ = find i r 0 in WOwn n
                        | RBorrow r -> let _, n, _ = find i r 0 in WBorrow n
                        | RNamed n ->
                            let owner, name, def = find i n 0
                            let go' t = resolve owner t (depth + 1)

                            match def with
                            | DRecord fs -> WRecord(name, fs |> List.map (fun (f, t) -> f, go' t))
                            | DVariant cs -> WVariant(name, cs |> List.map (fun (c, t) -> c, Option.map go' t))
                            | DEnum cs -> WEnum(name, cs)
                            | DFlags fs -> WFlags(name, fs)
                            | DAlias t -> go' t
                            | DResource -> WOwn name

                    let funcs =
                        iface.Funcs
                        |> Seq.map (fun (f: RFunc) ->
                            ({ Name = f.Name
                               Params = f.Params |> List.map (fun (n, t) -> n, resolve iface t 0)
                               Result = f.Result |> Option.map (fun t -> resolve iface t 0) }
                            : WFunc))
                        |> List.ofSeq

                    let types =
                        Seq.append (iface.Defs |> Seq.map fst) (iface.Uses |> Seq.map fst)
                        |> Seq.map (fun n -> n, resolve iface (RNamed n) 0)
                        |> List.ofSeq

                    let resources =
                        types
                        |> List.choose (function
                            | _, WOwn r -> Some r
                            | _ -> None)
                        |> List.distinct

                    Ok
                        { FullName = sprintf "%s/%s%s" pkgName iface.Name version
                          Name = iface.Name
                          Funcs = funcs
                          Types = types
                          Resources = resources }
        with WitError(msg, _) ->
            Error msg

let forgName (iface: WInterface) (f: WFunc) =
    let resourcePart (s: string) =
        match s.IndexOf '.' with
        | -1 -> s, None
        | i -> s.Substring(0, i), Some(s.Substring(i + 1))

    if f.Name.StartsWith "[constructor]" then
        pascal (f.Name.Substring 13) + ".new"
    elif f.Name.StartsWith "[method]" || f.Name.StartsWith "[static]" then
        let r, m = resourcePart (f.Name.Substring 8)
        pascal r + "." + camel (defaultArg m "")
    else
        pascal iface.Name + "." + camel f.Name

let rec unsupported (t: WType) : string option =
    match t with
    | WChar -> Some "`char`"
    | WTuple _ -> Some "tuples"
    | WFlags(n, _) -> Some(sprintf "`flags` (%s)" n)
    | WResult(None, _)
    | WResult(_, None) -> Some "a `result` without both an ok and an error type"
    | WList t
    | WOption t -> unsupported t
    | WResult(Some a, Some b) -> unsupported a |> Option.orElse (unsupported b)
    | WRecord(_, fs) -> fs |> List.tryPick (snd >> unsupported)
    | WVariant(_, cs) -> cs |> List.tryPick (snd >> Option.bind unsupported)
    | _ -> None

let rec toForg (t: WType) : Type =
    match t with
    | WBool -> tBool
    | WS8 | WU8 | WS16 | WU16 | WS32 | WU32 | WS64 | WU64 -> tInt
    | WF32 | WF64 -> tFloat
    | WChar | WString -> tString
    | WList t -> tList (toForg t)
    | WOption t -> tMaybe (toForg t)
    | WResult(a, b) -> tResult (a |> Option.map toForg |> Option.defaultValue tBool) (b |> Option.map toForg |> Option.defaultValue tString)
    | WTuple _ -> TCon("Tuple", [])
    | WRecord(n, _)
    | WVariant(n, _)
    | WEnum(n, _)
    | WFlags(n, _)
    | WOwn n
    | WBorrow n -> TCon(pascal n, [])

let rec namedTypes (t: WType) : WType list =
    let inner =
        match t with
        | WList t
        | WOption t -> namedTypes t
        | WTuple ts -> List.collect namedTypes ts
        | WResult(a, b) -> (Option.toList a @ Option.toList b) |> List.collect namedTypes
        | WRecord(_, fs) -> fs |> List.collect (snd >> namedTypes)
        | WVariant(_, cs) -> cs |> List.collect (snd >> Option.toList >> List.collect namedTypes)
        | _ -> []

    let self =
        match t with
        | WRecord _
        | WVariant _
        | WEnum _
        | WFlags _ -> [ t ]
        | WOwn r
        | WBorrow r -> [ WOwn r ]
        | _ -> []

    self @ inner |> List.distinct

let typeName (t: WType) =
    match t with
    | WRecord(n, _)
    | WVariant(n, _)
    | WEnum(n, _)
    | WFlags(n, _)
    | WOwn n
    | WBorrow n -> n
    | _ -> ""

let rec private print (t: WType) =
    match t with
    | WBool -> "bool"
    | WS8 -> "s8"
    | WU8 -> "u8"
    | WS16 -> "s16"
    | WU16 -> "u16"
    | WS32 -> "s32"
    | WU32 -> "u32"
    | WS64 -> "s64"
    | WU64 -> "u64"
    | WF32 -> "f32"
    | WF64 -> "f64"
    | WChar -> "char"
    | WString -> "string"
    | WList t -> sprintf "list<%s>" (print t)
    | WTuple ts -> sprintf "tuple<%s>" (ts |> List.map print |> String.concat ", ")
    | WOption t -> sprintf "option<%s>" (print t)
    | WResult(None, None) -> "result"
    | WResult(Some a, None) -> sprintf "result<%s>" (print a)
    | WResult(a, Some b) -> sprintf "result<%s, %s>" (a |> Option.map print |> Option.defaultValue "_") (print b)
    | WRecord(n, _)
    | WVariant(n, _)
    | WEnum(n, _)
    | WFlags(n, _) -> n
    | WOwn n -> n
    | WBorrow n -> sprintf "borrow<%s>" n

let typesOf (funcs: WFunc list) =
    let seen = Collections.Generic.HashSet<string>()
    let ordered = Collections.Generic.List<WType>()

    let rec visit (t: WType) =
        for n in namedTypes t do
            if seen.Add(typeName n) then
                for i in List.tail (namedTypes n) do
                    visit i

                ordered.Add n

    for f in funcs do
        for _, t in f.Params do visit t
        f.Result |> Option.iter visit

    List.ofSeq ordered

let printExports (interfaceName: string) (funcs: WFunc list) =
    let pkg, iface =
        match interfaceName.LastIndexOf '/' with
        | -1 -> "forg:" + interfaceName, interfaceName
        | i -> interfaceName.Substring(0, i), interfaceName.Substring(i + 1)

    let sb = StringBuilder()
    let line (s: string) = sb.Append(s).Append('\n') |> ignore
    line (sprintf "package %s;" pkg)
    line ""
    line (sprintf "interface %s {" iface)

    for t in typesOf funcs do
        match t with
        | WRecord(n, fs) -> line (sprintf "  record %s { %s }" n (fs |> List.map (fun (f, t) -> sprintf "%s: %s" f (print t)) |> String.concat ", "))
        | WVariant(n, cs) ->
            let case (c, t) =
                match t with
                | Some t -> sprintf "%s(%s)" c (print t)
                | None -> c

            line (sprintf "  variant %s { %s }" n (cs |> List.map case |> String.concat ", "))
        | WEnum(n, cs) -> line (sprintf "  enum %s { %s }" n (String.concat ", " cs))
        | WFlags(n, fs) -> line (sprintf "  flags %s { %s }" n (String.concat ", " fs))
        | WOwn n -> line (sprintf "  resource %s;" n)
        | _ -> ()

    for f in funcs do
        let ps = f.Params |> List.map (fun (n, t) -> sprintf "%s: %s" n (print t)) |> String.concat ", "
        let result = f.Result |> Option.map (fun t -> " -> " + print t) |> Option.defaultValue ""
        line (sprintf "  %s: func(%s)%s;" f.Name ps result)

    line "}"
    line ""
    line (sprintf "world %s-component {" iface)
    line (sprintf "  export %s;" iface)
    line "}"
    sb.ToString()
