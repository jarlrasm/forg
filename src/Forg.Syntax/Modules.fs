module Forg.Modules

open System
open System.IO
open System.Collections.Generic
open Forg.Diagnostics
open Forg.Ast

type Loaded =
    {
      Program: Module
      Files: string list }

let private code (s: string) = "`" + s + "`"

type private Exports =
    { Module: string
      File: string
      Values: Set<string>
      Types: Set<string>
      Ctors: Set<string>
      TypeCtors: Map<string, string list>
      Private: Set<string> }

let private exportsOf (file: string) (m: Module) : Exports =
    let values = HashSet<string>()
    let types = HashSet<string>()
    let ctors = HashSet<string>()
    let privates = HashSet<string>()
    let typeCtors = Dictionary<string, string list>()

    for d in m.Decls do
        match d with
        | DValue v ->
            values.Add v.Name.Text |> ignore
            if v.Private then privates.Add v.Name.Text |> ignore
        | DType t ->
            types.Add t.Name.Text |> ignore

            match t.Body with
            | Sum cs ->
                for c in cs do
                    ctors.Add c.Name.Text |> ignore

                typeCtors[t.Name.Text] <- cs |> List.map (fun c -> c.Name.Text)
            | _ -> ()
        | DSigDecl s -> types.Add s.Name.Text |> ignore
        | _ -> ()

    { Module = m.Name.Text
      File = file
      Values = Set.ofSeq values
      Types = Set.ofSeq types
      Ctors = Set.ofSeq ctors
      TypeCtors = typeCtors |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq
      Private = Set.ofSeq privates }

type private Renamer(own: Exports, prefix: string, imported: Map<string, Exports>, exposedValues: Map<string, string>,
                     exposedTypes: Map<string, string>, exposedCtors: Map<string, string>, diagnostics: List<Diagnostic>) =

    let checkQualified (n: Name) =
        let dot = n.Text.IndexOf '.'

        if dot > 0 then
            let m = n.Text.Substring(0, dot)
            let x = n.Text.Substring(dot + 1)

            match imported.TryFind m with
            | Some e when e.Private.Contains x ->
                diagnostics.Add(
                    error "PRIVATE NAME" n.Span (sprintf "%s is private to the %s module:" (code x) (code m))
                        [ Text(sprintf "Only code in %s can use it." e.File) ]
                        (Some(sprintf "Remove `private` from its definition in %s if other modules should use it." e.File))
                )
            | _ -> ()

    member _.Value (locals: Set<string>) (n: Name) : Name =
        if n.Text.Contains '.' then
            checkQualified n
            n
        elif locals.Contains n.Text then n
        elif own.Values.Contains n.Text || own.Ctors.Contains n.Text then { n with Text = prefix + n.Text }
        else
            match exposedValues.TryFind n.Text |> Option.orElse (exposedCtors.TryFind n.Text) with
            | Some q -> { n with Text = q }
            | None -> n

    member _.Ctor (n: Name) : Name =
        if n.Text.Contains '.' then
            checkQualified n
            n
        elif own.Ctors.Contains n.Text then { n with Text = prefix + n.Text }
        else
            match exposedCtors.TryFind n.Text with
            | Some q -> { n with Text = q }
            | None -> n

    member this.Type (localTypes: Set<string>) (t: TypeExpr) : TypeExpr =
        match t with
        | TName(n, args, sp) ->
            let n' =
                if n.Text.Contains '.' || localTypes.Contains n.Text then n
                elif own.Types.Contains n.Text then { n with Text = prefix + n.Text }
                else
                    match exposedTypes.TryFind n.Text with
                    | Some q -> { n with Text = q }
                    | None -> n

            TName(n', args |> List.map (this.Type localTypes), sp)
        | TVar _ -> t
        | TFun(a, b, sp) -> TFun(this.Type localTypes a, this.Type localTypes b, sp)

    member this.Pattern (p: Pattern) : Pattern * Set<string> =
        match p with
        | PWild _
        | PInt _
        | PString _ -> p, Set.empty
        | PVar n -> p, Set.singleton n.Text
        | PCon(n, args, sp) ->
            let args' = args |> List.map this.Pattern
            PCon(this.Ctor n, List.map fst args', sp), args' |> List.map snd |> Set.unionMany
        | PList(items, rest, sp) ->
            let items' = items |> List.map this.Pattern
            let rest' = rest |> Option.map this.Pattern

            PList(List.map fst items', Option.map fst rest', sp),
            Set.unionMany ((items' |> List.map snd) @ (rest' |> Option.map snd |> Option.toList))

    member this.Expr (locals: Set<string>) (types: Set<string>) (e: Expr) : Expr =
        let go = this.Expr locals types

        match e with
        | EVar n -> EVar(this.Value locals n)
        | ECon n -> ECon(this.Value locals n)
        | EInt _
        | EFloat _ -> e
        | EString(parts, sp) ->
            EString(
                parts
                |> List.map (function
                    | Interp x -> Interp(go x)
                    | p -> p),
                sp
            )
        | EApp(a, b, sp) -> EApp(go a, go b, sp)
        | ELam(ps, body, sp) ->
            let locals' = ps |> List.fold (fun acc p -> Set.add p.Name.Text acc) locals
            ELam(ps |> List.map (this.Param types), this.Expr locals' types body, sp)
        | EIf(a, b, c, sp) -> EIf(go a, go b, go c, sp)
        | EMatch(s, arms, sp) ->
            EMatch(
                go s,
                arms
                |> List.map (fun arm ->
                    let p, bound = this.Pattern arm.Pattern
                    { Pattern = p; Body = this.Expr (Set.union locals bound) types arm.Body }),
                sp
            )
        | ELet(d, body, sp) ->
            let locals' = Set.add d.Name.Text locals
            ELet(this.ValueDecl locals' types false d, this.Expr locals' types body, sp)
        | EBinOp(op, a, b, sp) -> EBinOp(op, go a, go b, sp)
        | EBarrier(a, sp) -> EBarrier(go a, sp)
        | EForce(a, sp) -> EForce(go a, sp)
        | ENeg(a, sp) -> ENeg(go a, sp)
        | EField(a, f, sp) -> EField(go a, f, sp)
        | ERecord(fs, sp) -> ERecord(fs |> List.map (fun (n, v) -> n, go v), sp)
        | EUpdate(r, fs, sp) -> EUpdate(go r, fs |> List.map (fun (n, v) -> n, go v), sp)
        | EList(xs, sp) -> EList(List.map go xs, sp)
        | EAnnot(x, t, sp) -> EAnnot(go x, this.Type types t, sp)
        | ETry(a, b, sp) -> ETry(go a, go b, sp)
        | EQuestion(a, sp) -> EQuestion(go a, sp)
        | EImplicitArg(a, sp) -> EImplicitArg(go a, sp)
        | EModule(ds, sp) ->
            let locals' = this.Bound locals ds
            let types' = ds |> List.fold (fun acc d -> match d with | DType t -> Set.add t.Name.Text acc | _ -> acc) types
            EModule(this.Decls locals' types' false ds, sp)

    member this.Param (types: Set<string>) (p: Param) = { p with Type = p.Type |> Option.map (this.Type types) }

    member _.Bound (locals: Set<string>) (ds: Decl list) =
        ds
        |> List.fold
            (fun acc d ->
                match d with
                | DValue v -> Set.add v.Name.Text acc
                | _ -> acc)
            locals

    member this.ValueDecl (locals: Set<string>) (types: Set<string>) (topLevel: bool) (d: ValueDecl) : ValueDecl =
        let paramNames = d.Params |> List.fold (fun acc p -> Set.add p.Name.Text acc) locals
        let inner = this.Bound paramNames d.Where

        { d with
            Name = if topLevel then { d.Name with Text = prefix + d.Name.Text } else d.Name
            Params = d.Params |> List.map (this.Param types)
            Where = this.Decls inner types false d.Where
            Body = this.Expr inner types d.Body }

    member this.Decls (locals: Set<string>) (types: Set<string>) (topLevel: bool) (ds: Decl list) : Decl list =
        let top (n: Name) = if topLevel then { n with Text = prefix + n.Text } else n

        ds
        |> List.choose (fun d ->
            match d with
            | DValue v -> Some(DValue(this.ValueDecl locals types topLevel v))
            | DSig(n, t, sp) -> Some(DSig(top n, this.Type types t, sp))
            | DType t ->
                Some(
                    DType
                        { t with
                            Name = top t.Name
                            Body =
                                match t.Body with
                                | Record fs -> Record(fs |> List.map (fun (n, ft) -> n, this.Type types ft))
                                | Sum cs ->
                                    Sum(
                                        cs
                                        |> List.map (fun c ->
                                            { Name = top c.Name
                                              Fields = c.Fields |> List.map (fun f -> { f with Type = this.Type types f.Type }) })
                                    )
                                | Alias target -> Alias(this.Type types target) }
                )
            | DSigDecl s ->
                Some(DSigDecl { s with Name = top s.Name; Members = s.Members |> List.map (fun (n, t) -> n, this.Type types t) })
            | DTest(name, nsp, body, sp) -> Some(DTest(name, nsp, this.Expr locals types body, sp))
            | DImport _ -> Some d
            | DExport _ -> if topLevel && prefix = "" then Some d else None
            | DModuleImport _ -> None)

let preludePrefix = "<prelude>/"

type Platform =
    { Target: string
      Host: string option }

    member p.Describe =
        match p.Host with
        | Some h -> p.Target + " on " + h
        | None -> p.Target

let targetNames = [ "dotnet"; "wasi"; "browser"; "llvm" ]

let concretePlatforms =
    [ { Target = "dotnet"; Host = None }
      { Target = "wasi"; Host = Some "wasmtime" }
      { Target = "wasi"; Host = Some "node" }
      { Target = "browser"; Host = None }
      { Target = "llvm"; Host = None } ]

let describePlatforms (ps: Platform list) =
    let wasiHosts = ps |> List.filter (fun p -> p.Target = "wasi")

    let names =
        ps
        |> List.choose (fun p ->
            if p.Target = "wasi" then
                if wasiHosts.Length = 2 then
                    if p.Host = Some "wasmtime" then Some "wasi" else None
                else
                    Some p.Describe
            else
                Some p.Target)

    match names with
    | [] -> "nothing"
    | [ one ] -> one
    | _ -> String.Join(", ", List.take (names.Length - 1) names) + ", and " + List.last names

type Location =
    | SingleFile of string
    | Folder of string

    member l.Key =
        match l with
        | SingleFile f -> f
        | Folder d -> Path.Combine(d, "module.forg")

let targetFiles (folder: string) =
    if Directory.Exists folder then
        Directory.GetFiles(folder, "*.forg")
        |> Array.map Path.GetFileName
        |> Array.filter (fun f -> List.contains (f.Split('.').[0]) targetNames)
        |> Array.sort
        |> List.ofArray
    else
        []

let chooseTargetFile (folder: string) (p: Platform) : string option option =
    match targetFiles folder with
    | [] -> Some None
    | files ->
        let specific = p.Host |> Option.map (fun h -> p.Target + "." + h + ".forg")
        let general = p.Target + ".forg"

        match specific with
        | Some f when List.contains f files -> Some(Some(Path.Combine(folder, f)))
        | _ when List.contains general files -> Some(Some(Path.Combine(folder, general)))
        | _ -> None

let rec typeText (t: TypeExpr) =
    match t with
    | TName(n, [], _) -> n.Text
    | TName(n, args, _) -> n.Text + "<" + String.Join(", ", args |> List.map typeText) + ">"
    | TVar n -> n.Text
    | TFun((TFun _ as a), b, _) -> "(" + typeText a + ") -> " + typeText b
    | TFun(a, b, _) -> typeText a + " -> " + typeText b

let checkSignature (m: Module) (span: Span) (memberFile: string) : Decl list * Diagnostic list =
    let sigName = m.Name.Text + "Sig"

    let signature =
        m.Decls
        |> List.tryPick (function
            | DSigDecl s when s.Name.Text = sigName -> Some s
            | _ -> None)

    match signature with
    | None -> m.Decls, []
    | Some s ->
        let defined =
            m.Decls
            |> List.choose (function
                | DValue v -> Some v.Name.Text
                | _ -> None)
            |> Set.ofList

        let annotated =
            m.Decls
            |> List.choose (function
                | DSig(n, _, _) -> Some n.Text
                | _ -> None)
            |> Set.ofList

        let types =
            m.Decls
            |> List.choose (function
                | DType t -> Some t.Name.Text
                | _ -> None)
            |> Set.ofList

        let missingTypes = s.Abstract |> List.filter (fun n -> not (types.Contains n.Text)) |> List.map (fun n -> n.Text + " :: type")

        let missing =
            missingTypes
            @ (s.Members |> List.filter (fun (n, _) -> not (defined.Contains n.Text)) |> List.map (fun (n, t) -> n.Text + " :: " + typeText t))

        let problems =
            match missing with
            | [] -> []
            | _ ->
                [ error "MISSING MEMBERS" span
                      (sprintf "The %s module does not have everything the %s signature needs:" (code m.Name.Text) (code sigName))
                      [ Text "These members are missing:"
                        Block(String.Join("\n", missing)) ]
                      (Some(sprintf "Add a definition for each of them in %s." memberFile)) ]

        let injected =
            s.Members
            |> List.filter (fun (n, _) -> defined.Contains n.Text && not (annotated.Contains n.Text))
            |> List.map (fun (n, t) -> DSig(n, t, n.Span))

        m.Decls @ injected, problems

let private importRelative (imp: ModuleImport) = String.Join("/", imp.Path |> List.map (fun n -> n.Text))

let private candidateBases (libraryDirs: string list) (from: string) (imp: ModuleImport) =
    let dir = Path.GetDirectoryName from
    let relative = importRelative imp
    let local = if String.IsNullOrEmpty dir then relative else Path.Combine(dir, relative)
    local :: (libraryDirs |> List.map (fun d -> Path.Combine(d, relative)))

let locate (exists: string -> bool) (libraryDirs: string list) (from: string) (imp: ModuleImport) : Location option =
    candidateBases libraryDirs from imp
    |> List.tryPick (fun b ->
        if exists (b + ".forg") then Some(SingleFile(b + ".forg"))
        elif File.Exists(Path.Combine(b, "module.forg")) then Some(Folder b)
        else None)

type Support(parse: string -> string -> Result<Module, Diagnostic>, exists: string -> bool, read: string -> string option, libraryDirs: string list) =
    let imports = Dictionary<string, (string * ModuleImport) list>()
    let known = Dictionary<string * Platform, bool>()

    let importsOf (file: string) =
        match imports.TryGetValue file with
        | true, xs -> xs
        | _ ->
            let xs =
                match read file |> Option.map (parse file) with
                | Some(Result.Ok m) ->
                    m.Decls
                    |> List.choose (function
                        | DModuleImport i -> Some(file, i)
                        | _ -> None)
                | _ -> []

            imports[file] <- xs
            xs

    member this.Works (location: Location) (p: Platform) : bool =
        let key = location.Key, p

        match known.TryGetValue key with
        | true, b -> b
        | _ ->
            known[key] <- true

            let files =
                match location with
                | SingleFile f -> Some [ f ]
                | Folder d ->
                    chooseTargetFile d p
                    |> Option.map (fun tf -> location.Key :: Option.toList tf)

            let result =
                match files with
                | None -> false
                | Some fs ->
                    fs
                    |> List.collect importsOf
                    |> List.forall (fun (from, imp) ->
                        match locate exists libraryDirs from imp with
                        | Some l -> this.Works l p
                        | None -> true)

            known[key] <- result
            result

    member this.Supported(location: Location) =
        concretePlatforms |> List.filter (this.Works location)

let load (prelude: (string * string) list) (libraryDirs: string list) (platform: Platform) (rootFile: string) (rootSource: string) (parse: string -> string -> Result<Module, Diagnostic>) : Result<Loaded, Diagnostic list> =
    let diagnostics = List<Diagnostic>()
    let virtualFiles = prelude |> List.map (fun (name, source) -> preludePrefix + name + ".forg", source) |> Map.ofList
    let modules = Dictionary<string, string * Module>()
    let order = List<string>()
    let byName = Dictionary<string, string>()
    let exists (p: string) = virtualFiles.ContainsKey p || modules.ContainsKey p || File.Exists p
    let readFile (p: string) = match virtualFiles.TryFind p with | Some s -> Some s | None -> if File.Exists p then Some(File.ReadAllText p) else None
    let support = Support(parse, exists, readFile, libraryDirs)

    let parseNamed (name: string) (path: string) (k: Module -> unit) =
        match readFile path with
        | None -> ()
        | Some source ->
            match parse path source with
            | Result.Error d -> diagnostics.Add d
            | Result.Ok m ->
                if m.Name.Text <> name then
                    diagnostics.Add(
                        error "MODULE NAME MISMATCH" m.Name.Span
                            (sprintf "This file is imported as %s, but the module in it is called %s:" (code name) (code m.Name.Text))
                            [ Text "The name of the module has to match the name of its file." ]
                            (Some(sprintf "Rename the module to %s, or the file to %s.forg." name m.Name.Text))
                    )
                else
                    k m

    let rec visit (file: string) (m: Module) (stack: string list) =
        modules[file] <- (file, m)

        for d in m.Decls do
            match d with
            | DModuleImport imp ->
                let candidates = candidateBases libraryDirs file imp |> List.map (fun b -> b + ".forg")
                let location = locate exists libraryDirs file imp
                let path = location |> Option.map (fun l -> l.Key) |> Option.defaultValue candidates.Head

                if List.contains path stack then
                    let cycle = (List.rev stack |> List.skipWhile (fun f -> f <> path)) @ [ path ]

                    diagnostics.Add(
                        error "IMPORT CYCLE" imp.Span "These modules import each other in a circle:"
                            [ Block(String.Join("\n  -> ", cycle)) ]
                            (Some "Modules cannot import each other. Move what they share into a module that both import.")
                    )
                elif not (modules.ContainsKey path) then
                    match location with
                    | None ->
                        let available =
                            let d = if String.IsNullOrEmpty(Path.GetDirectoryName path) then "." else Path.GetDirectoryName path
                            if Directory.Exists d then Directory.GetFiles(d, "*.forg") |> Array.map Path.GetFileNameWithoutExtension |> Array.sort else [||]

                        let close = suggestions imp.ModuleName available

                        diagnostics.Add(
                            error "MODULE NOT FOUND" imp.Span
                                (sprintf "I cannot find the module %s. I looked for %s:" (code imp.ModuleName) (if candidates.Length = 1 then "this file" else "these files"))
                                ([ Block(String.Join("\n", candidates)) ]
                                 @ (match close with
                                    | [] -> []
                                    | xs -> [ Text "These modules are in that folder:"; Block(String.Join("\n", xs)) ]))
                                (Some "Imports are relative to the file that imports them (`import Compiler.Lexer;` reads Compiler/Lexer.forg), or to a library folder given with `-I folder` or FORG_PATH.")
                        )
                    | Some l when not (support.Works l platform) ->
                        let supported = support.Supported l
                        let hostless = platform.Host.IsNone && supported |> List.exists (fun p -> p.Target = platform.Target)

                        diagnostics.Add(
                            error "NOT ON THIS TARGET" imp.Span
                                (sprintf "The library %s has no implementation for %s:" (code imp.ModuleName) platform.Describe)
                                [ Text(sprintf "It supports: %s." (describePlatforms supported)) ]
                                (Some(
                                    if hostless then
                                        sprintf "It only works on some %s hosts, so say which one with `--host`." platform.Target
                                    else
                                        sprintf "Build for a target it supports, or leave %s out of code meant for %s." imp.ModuleName platform.Describe
                                ))
                        )
                    | Some l ->
                        let accept (imported: Module) =
                            match byName.TryGetValue imp.ModuleName with
                            | true, other when other.StartsWith preludePrefix ->
                                diagnostics.Add(
                                    error "RESERVED MODULE NAME" imported.Name.Span
                                        (sprintf "%s is the name of a module that every program already has:" (code imp.ModuleName))
                                        [ Text(sprintf "The built-in %s module is always imported, so another module cannot have that name." (code imp.ModuleName)) ]
                                        (Some(sprintf "Rename this module (and its file), for example to `My%s`." imp.ModuleName))
                                )
                            | true, other when other <> path ->
                                diagnostics.Add(
                                    error "DUPLICATE MODULE NAME" imp.Span (sprintf "Two different files define a module called %s:" (code imp.ModuleName))
                                        [ Block(other + "\n" + path) ]
                                        (Some "Modules are used by their name, so the names have to be different within one program.")
                                )
                            | _ ->
                                byName[imp.ModuleName] <- path
                                visit path imported (path :: stack)
                                order.Add path

                        parseNamed imp.ModuleName path (fun common ->
                            match l with
                            | SingleFile _ -> accept common
                            | Folder d ->
                                match chooseTargetFile d platform with
                                | Some(Some targetFile) ->
                                    parseNamed imp.ModuleName targetFile (fun specific ->
                                        let merged = { common with Decls = common.Decls @ specific.Decls }
                                        let decls, problems = checkSignature merged specific.Name.Span targetFile
                                        diagnostics.AddRange problems
                                        accept { merged with Decls = decls })
                                | _ ->
                                    let decls, problems = checkSignature common common.Name.Span path
                                    diagnostics.AddRange problems
                                    accept { common with Decls = decls })
            | _ -> ()
    for name, source in prelude do
        let path = preludePrefix + name + ".forg"

        if not (modules.ContainsKey path) then
            match parse path source with
            | Result.Error d -> diagnostics.Add d
            | Result.Ok m ->
                byName[name] <- path
                visit path m [ path ]
                order.Add path

    match parse rootFile rootSource with
    | Result.Error d -> Result.Error [ d ]
    | Result.Ok root ->
        visit rootFile root [ rootFile ]

        if diagnostics.Count > 0 then
            Result.Error(List.ofSeq diagnostics)
        else
            let exports = modules.Values |> Seq.map (fun (f, m) -> m.Name.Text, exportsOf f m) |> Map.ofSeq

            let renamed (file: string) (m: Module) (prefix: string) =
                let imports =
                    m.Decls
                    |> List.choose (function
                        | DModuleImport i -> Some i
                        | _ -> None)

                let isPrelude = file.StartsWith preludePrefix
                let preludeNames = if isPrelude then [] else prelude |> List.map fst

                let importedHere =
                    (preludeNames @ (imports |> List.map (fun i -> i.ModuleName)))
                    |> List.map (fun n -> n, exports[n])
                    |> Map.ofList

                let exposedValues = Dictionary<string, string>()
                let exposedTypes = Dictionary<string, string>()
                let exposedCtors = Dictionary<string, string>()

                for n in preludeNames do
                    if exports[n].Types.Contains n then exposedTypes[n] <- n + "." + n

                for i in imports do
                    let e = exports[i.ModuleName]

                    for n in i.Exposing do
                        let q = i.ModuleName + "." + n.Text

                        if e.Private.Contains n.Text then
                            diagnostics.Add(
                                error "PRIVATE NAME" n.Span (sprintf "%s is private to the %s module:" (code n.Text) (code i.ModuleName))
                                    [ Text(sprintf "Only code in %s can use it." e.File) ]
                                    None
                            )
                        elif e.Values.Contains n.Text then exposedValues[n.Text] <- q
                        elif e.Types.Contains n.Text then
                            exposedTypes[n.Text] <- q

                            for c in e.TypeCtors.TryFind n.Text |> Option.defaultValue [] do
                                exposedCtors[c] <- i.ModuleName + "." + c
                        elif e.Ctors.Contains n.Text then exposedCtors[n.Text] <- q
                        else
                            let close = suggestions n.Text (Seq.concat [ e.Values; e.Types ] |> Seq.filter (fun x -> not (e.Private.Contains x)))

                            diagnostics.Add(
                                error "UNKNOWN EXPOSED NAME" n.Span (sprintf "The %s module does not have anything called %s:" (code i.ModuleName) (code n.Text))
                                    (match close with
                                     | [] -> []
                                     | xs -> [ Text "These names seem close though:"; Block(String.Join("\n", xs)) ])
                                    None
                            )

                let r =
                    Renamer(
                        exports[m.Name.Text],
                        prefix,
                        importedHere,
                        exposedValues |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq,
                        exposedTypes |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq,
                        exposedCtors |> Seq.map (fun kv -> kv.Key, kv.Value) |> Map.ofSeq,
                        diagnostics
                    )

                r.Decls Set.empty Set.empty true m.Decls

            let rootDecls = renamed rootFile root ""

            let importedDecls =
                order
                |> Seq.collect (fun file ->
                    let _, m = modules[file]
                    renamed file m (m.Name.Text + "."))
                |> List.ofSeq

            if diagnostics.Count > 0 then
                Result.Error(List.ofSeq diagnostics)
            else
                Result.Ok
                    { Program = { root with Decls = rootDecls @ importedDecls }
                      Files = rootFile :: List.ofSeq order }
