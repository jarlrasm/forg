module Forg.DotNet

open System
open System.Collections.Generic
open System.Numerics
open System.Reflection
open System.Threading.Tasks
open Forg.Types

type Candidate =
    { Kind: char
      Member: MemberInfo
      DeclaringType: System.Type
      Owner: System.Type
      Instance: bool
      Parameters: System.Type list
      ParamTypes: Type list
      Result: Type option
      Maybe: bool }

    member c.Plain =
        let result = defaultArg c.Result (TCon("World", []))
        List.foldBack (fun p acc -> TFn(p, acc)) c.ParamTypes result

let private integers =
    HashSet<System.Type> [ typeof<int>; typeof<int64>; typeof<int16>; typeof<byte>; typeof<sbyte>; typeof<uint32>; typeof<uint16>; typeof<uint64>; typeof<BigInteger> ]

let private floats = HashSet<System.Type> [ typeof<float>; typeof<float32>; typeof<decimal> ]

let private listLike =
    HashSet<System.Type> [ typedefof<List<_>>; typedefof<IEnumerable<_>>; typedefof<IReadOnlyList<_>>; typedefof<IList<_>>; typedefof<ICollection<_>>; typedefof<IReadOnlyCollection<_>> ]

let taskResult (t: System.Type) : System.Type option option =
    if t = typeof<Task> then Some None
    elif t.IsGenericType && t.GetGenericTypeDefinition() = typedefof<Task<_>> then Some(Some(t.GetGenericArguments()[0]))
    else None

let isCallback (t: System.Type) =
    typeof<Delegate>.IsAssignableFrom t && t <> typeof<Delegate> && t <> typeof<MulticastDelegate>

let private nullability = NullabilityInfoContext()

let private declaredGeneric (p: ParameterInfo) =
    match p.Member with
    | :? MethodInfo as m when m.DeclaringType.IsConstructedGenericType ->
        let definition = m.DeclaringType.GetGenericTypeDefinition().GetMethod(m.Name)
        not (isNull definition) && definition.GetParameters().[p.Position].ParameterType.IsGenericParameter
    | _ -> false

let isNullableParameter (p: ParameterInfo) =
    not (isNull (Nullable.GetUnderlyingType p.ParameterType))
    || (not p.ParameterType.IsValueType
        && not (declaredGeneric p)
        && (try
                nullability.Create(p).ReadState = NullabilityState.Nullable
            with _ ->
                false))

let rec private mapDirected (toNet: bool) (opaque: System.Type -> Type) (t: System.Type) : Type option =
    let t = Option.ofObj (Nullable.GetUnderlyingType t) |> Option.defaultValue t

    if isCallback t then (if toNet then callbackType opaque t else None)
    elif integers.Contains t then Some tInt
    elif floats.Contains t then Some tFloat
    elif t = typeof<string> || t = typeof<char> then Some tString
    elif t = typeof<bool> then Some tBool
    elif t.IsArray && t.GetArrayRank() = 1 then mapDirected toNet opaque (t.GetElementType()) |> Option.map tList
    elif t.IsGenericType && listLike.Contains(t.GetGenericTypeDefinition()) then
        mapDirected toNet opaque (t.GetGenericArguments()[0]) |> Option.map tList
    elif t.IsGenericType || t.IsGenericParameter || t.IsPointer || t.IsByRef || t = typeof<Void> || t = typeof<obj> then None
    elif typeof<Task>.IsAssignableFrom t then None
    else Some(opaque t)

and private callbackType (opaque: System.Type -> Type) (t: System.Type) : Type option =
    let invoke = t.GetMethod "Invoke"

    let parameters =
        invoke.GetParameters()
        |> Array.map (fun p ->
            if p.ParameterType.IsByRef then None
            else
                mapDirected false opaque p.ParameterType
                |> Option.map (fun ft -> if isNullableParameter p then tMaybe ft else ft))

    if parameters |> Array.exists Option.isNone then
        None
    else
        let args = parameters |> Array.map Option.get |> List.ofArray

        let result =
            match taskResult invoke.ReturnType with
            | _ when invoke.ReturnType = typeof<Void> -> Some tEffect
            | Some None -> Some tEffect
            | Some(Some r) -> mapDirected true opaque r |> Option.map (fun b -> TFn(TFn(b, tEffect), tEffect))
            | None -> None

        result |> Option.map (fun r -> List.foldBack (fun a acc -> TFn(a, acc)) args r)

let mapType (opaque: System.Type -> Type) (t: System.Type) : Type option = mapDirected false opaque t

let mapParameterType (opaque: System.Type -> Type) (t: System.Type) : Type option = mapDirected true opaque t

let private frameworkTypes =
    lazy
        (let index = Dictionary<string, string>()

         let paths =
             match AppContext.GetData "TRUSTED_PLATFORM_ASSEMBLIES" with
             | :? string as s -> s.Split(IO.Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries)
             | _ -> [||]

         for path in paths do
             try
                 use stream = IO.File.OpenRead path
                 use pe = new System.Reflection.PortableExecutable.PEReader(stream)

                 if pe.HasMetadata then
                     let md = System.Reflection.Metadata.PEReaderExtensions.GetMetadataReader pe
                     let assemblyName = md.GetString(md.GetAssemblyDefinition().Name)

                     for h in md.TypeDefinitions do
                         let td = md.GetTypeDefinition h

                         if td.Attributes.HasFlag TypeAttributes.Public then
                             let full = md.GetString td.Namespace + "." + md.GetString td.Name

                             if not (index.ContainsKey full) then
                                 index[full] <- assemblyName
             with _ ->
                 ()

         index)

let findType (ns: string) (name: string) : System.Type option =
    let full = ns + "." + name

    let tryLoad (asm: string) =
        try
            Some(Assembly.Load(AssemblyName asm))
        with _ ->
            None

    let assemblies =
        Seq.concat
            [ AppDomain.CurrentDomain.GetAssemblies() :> seq<_>
              [ ns; "System.Runtime"; "System.Console"; "System.Collections"; "System.Net.Http"; "System.Text.Json" ]
              |> Seq.choose tryLoad
              Seq.delay (fun () ->
                  match frameworkTypes.Force().TryGetValue full with
                  | true, asm -> Option.toList (tryLoad asm) |> Seq.ofList
                  | _ -> Seq.empty) ]

    assemblies
    |> Seq.tryPick (fun a ->
        try
            Option.ofObj (a.GetType full)
        with _ ->
            None)

let candidates (opaque: System.Type -> Type) (t: System.Type) (name: string) : Candidate list =
    let returnInfo (declared: System.Type) (nullInfo: unit -> NullabilityInfo) =
        let inner =
            if declared = typeof<Void> || declared = typeof<Task> then None
            elif declared.IsGenericType && declared.GetGenericTypeDefinition() = typedefof<Task<_>> then Some(declared.GetGenericArguments()[0])
            else Some declared

        match inner with
        | None -> Some(None, false)
        | Some r ->
            match mapType opaque r with
            | None -> None
            | Some ft ->
                let maybe =
                    not r.IsValueType
                    && not declared.IsGenericType
                    && (try
                            nullInfo().ReadState = NullabilityState.Nullable
                        with _ ->
                            false)

                Some(Some(if maybe then tMaybe ft else ft), maybe)

    let fromParameters kind (m: MemberInfo) (owner: System.Type) (instance: bool) (ps: ParameterInfo[]) (ret: (Type option * bool) option) =
        let mapped = ps |> Array.map (fun p -> if p.ParameterType.IsByRef || p.IsOut then None else mapParameterType opaque p.ParameterType)

        match ret with
        | Some(result, maybe) when mapped |> Array.forall Option.isSome ->
            let self = if instance then [ opaque t ] else []

            Some
                { Kind = kind
                  Member = m
                  DeclaringType = t
                  Owner = owner
                  Instance = instance
                  Parameters = ps |> Array.map (fun p -> p.ParameterType) |> List.ofArray
                  ParamTypes = self @ (mapped |> Array.map Option.get |> List.ofArray)
                  Result = result
                  Maybe = maybe }
        | _ -> None

    let flags = BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.Instance

    let accessor = name.StartsWith "get_" || name.StartsWith "set_"
    let owners = if t.IsInterface then t :: List.ofArray (t.GetInterfaces()) else [ t ]

    if name = "new" then
        t.GetConstructors()
        |> Array.choose (fun c -> fromParameters 'C' c t false (c.GetParameters()) (Some(Some(opaque t), false)))
        |> List.ofArray
    else
        let methods =
            owners
            |> Seq.collect (fun o -> o.GetMethods(flags) |> Seq.map (fun m -> o, m))
            |> Seq.filter (fun (_, m) -> m.Name = name && not m.IsGenericMethodDefinition && (accessor || not m.IsSpecialName))
            |> Seq.choose (fun (o, m) ->
                fromParameters 'M' m o (not m.IsStatic) (m.GetParameters()) (returnInfo m.ReturnType (fun () -> nullability.Create(m.ReturnParameter))))
            |> Array.ofSeq

        let fields =
            t.GetFields(flags)
            |> Array.filter (fun f -> f.Name = name)
            |> Array.choose (fun f -> fromParameters 'F' f t (not f.IsStatic) [||] (returnInfo f.FieldType (fun () -> nullability.Create f)))

        let properties =
            owners
            |> Seq.collect (fun o -> o.GetProperties(flags) |> Seq.map (fun p -> o, p))
            |> Seq.filter (fun (_, p) -> p.Name = name && p.GetIndexParameters().Length = 0 && p.CanRead)
            |> Seq.choose (fun (o, p) ->
                let isStatic = p.GetGetMethod().IsStatic
                fromParameters 'P' p o (not isStatic) [||] (returnInfo p.PropertyType (fun () -> nullability.Create p)))
            |> Array.ofSeq

        let rank (t: System.Type) =
            if t = typeof<BigInteger> || t = typeof<int64> || t = typeof<float> then 0
            elif t = typeof<int> then 1
            elif t = typeof<uint64> || t = typeof<float32> then 2
            elif t = typeof<decimal> then 3
            elif integers.Contains t then 4
            elif t = typeof<char> then 5
            elif isCallback t && t.GetMethod("Invoke").ReturnType = typeof<Void> then 6
            else 0

        Array.concat [ methods; fields; properties ]
        |> Array.sortBy (fun c -> c.Parameters |> List.sumBy rank)
        |> List.ofArray

let memberNames (t: System.Type) =
    t.GetMembers(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.Instance)
    |> Array.map (fun m -> if m.MemberType = MemberTypes.Constructor then "new" else m.Name)
    |> Array.filter (fun n -> not (n.StartsWith "get_" || n.StartsWith "set_" || n.StartsWith "op_" || n.StartsWith "add_" || n.StartsWith "remove_"))
    |> Array.distinct
    |> List.ofArray

let spec (c: Candidate) (isPure: bool) (wrapResult: bool) =
    let flags =
        [ if isPure then "p"
          if c.Instance then "i"
          if c.Maybe then "m"
          if wrapResult then "r"
          if c.Instance && not c.DeclaringType.IsValueType && c.DeclaringType <> typeof<string> then "s" ]
        |> String.concat ""

    let ps = c.Parameters |> List.map (fun p -> p.AssemblyQualifiedName) |> String.concat "|"
    sprintf "%c;%s;%s;%s;%s" c.Kind c.Owner.AssemblyQualifiedName c.Member.Name ps flags
