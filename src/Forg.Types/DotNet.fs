/// Reading .NET metadata for `import dotnet`: finding members and giving them forg types.
/// The conversions at run time (Forg.Runtime/Interop.cs) follow the same rules.
module Forg.DotNet

open System
open System.Collections.Generic
open System.Numerics
open System.Reflection
open System.Threading.Tasks
open Forg.Types

/// A .NET member that can be imported, with its plain forg signature (parameters and result, before
/// effects or Results are added).
type Candidate =
    { Kind: char
      Member: MemberInfo
      DeclaringType: System.Type
      Instance: bool
      Parameters: System.Type list
      /// The forg types of the parameters (including `this` for instance members).
      ParamTypes: Type list
      /// The forg type of the result; None for void (or Task).
      Result: Type option
      /// The result may be null, so it is a Maybe.
      Maybe: bool }

    /// `p1 -> ... -> pn -> result`, as written in an import annotation.
    member c.Plain =
        let result = defaultArg c.Result (TCon("World", []))
        List.foldBack (fun p acc -> TFn(p, acc)) c.ParamTypes result

let private integers =
    HashSet<System.Type> [ typeof<int>; typeof<int64>; typeof<int16>; typeof<byte>; typeof<sbyte>; typeof<uint32>; typeof<uint16>; typeof<uint64>; typeof<BigInteger> ]

let private floats = HashSet<System.Type> [ typeof<float>; typeof<float32>; typeof<decimal> ]

let private listLike =
    HashSet<System.Type> [ typedefof<List<_>>; typedefof<IEnumerable<_>>; typedefof<IReadOnlyList<_>>; typedefof<IList<_>>; typedefof<ICollection<_>>; typedefof<IReadOnlyCollection<_>> ]

/// The forg type of a .NET type. Other classes and structs become opaque types (via `opaque`).
let rec mapType (opaque: System.Type -> Type) (t: System.Type) : Type option =
    let t = Option.ofObj (Nullable.GetUnderlyingType t) |> Option.defaultValue t

    if integers.Contains t then Some tInt
    elif floats.Contains t then Some tFloat
    elif t = typeof<string> || t = typeof<char> then Some tString
    elif t = typeof<bool> then Some tBool
    elif t.IsArray && t.GetArrayRank() = 1 then mapType opaque (t.GetElementType()) |> Option.map tList
    elif t.IsGenericType && listLike.Contains(t.GetGenericTypeDefinition()) then
        mapType opaque (t.GetGenericArguments()[0]) |> Option.map tList
    elif t.IsGenericType || t.IsGenericParameter || t.IsPointer || t.IsByRef || t = typeof<Void> || t = typeof<obj> then None
    elif typeof<Task>.IsAssignableFrom t then None
    else Some(opaque t)

let private nullability = NullabilityInfoContext()

/// Find a .NET type by namespace and name in the loaded framework assemblies.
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
              |> Seq.choose tryLoad ]

    assemblies
    |> Seq.tryPick (fun a ->
        try
            Option.ofObj (a.GetType full)
        with _ ->
            None)

/// The importable members of a type with this name (`new` for constructors).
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

    let fromParameters kind (m: MemberInfo) (instance: bool) (ps: ParameterInfo[]) (ret: (Type option * bool) option) =
        let mapped = ps |> Array.map (fun p -> if p.ParameterType.IsByRef || p.IsOut then None else mapType opaque p.ParameterType)

        match ret with
        | Some(result, maybe) when mapped |> Array.forall Option.isSome ->
            let self = if instance then [ opaque t ] else []

            Some
                { Kind = kind
                  Member = m
                  DeclaringType = t
                  Instance = instance
                  Parameters = ps |> Array.map (fun p -> p.ParameterType) |> List.ofArray
                  ParamTypes = self @ (mapped |> Array.map Option.get |> List.ofArray)
                  Result = result
                  Maybe = maybe }
        | _ -> None

    let flags = BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.Instance

    if name = "new" then
        t.GetConstructors()
        |> Array.choose (fun c -> fromParameters 'C' c false (c.GetParameters()) (Some(Some(opaque t), false)))
        |> List.ofArray
    else
        let methods =
            t.GetMethods(flags)
            |> Array.filter (fun m -> m.Name = name && not m.IsGenericMethodDefinition && not m.IsSpecialName)
            |> Array.choose (fun m ->
                fromParameters 'M' m (not m.IsStatic) (m.GetParameters()) (returnInfo m.ReturnType (fun () -> nullability.Create(m.ReturnParameter))))

        let fields =
            t.GetFields(flags)
            |> Array.filter (fun f -> f.Name = name)
            |> Array.choose (fun f -> fromParameters 'F' f (not f.IsStatic) [||] (returnInfo f.FieldType (fun () -> nullability.Create f)))

        let properties =
            t.GetProperties(flags)
            |> Array.filter (fun p -> p.Name = name && p.GetIndexParameters().Length = 0 && p.CanRead)
            |> Array.choose (fun p ->
                let isStatic = p.GetGetMethod().IsStatic
                fromParameters 'P' p (not isStatic) [||] (returnInfo p.PropertyType (fun () -> nullability.Create p)))

        // Prefer the widest numeric types, so `Int -> Int` picks the `long` overload over `short`.
        let rank (t: System.Type) =
            if t = typeof<BigInteger> || t = typeof<int64> || t = typeof<float> then 0
            elif t = typeof<int> then 1
            elif t = typeof<uint64> || t = typeof<float32> then 2
            elif t = typeof<decimal> then 3
            elif integers.Contains t then 4
            else 0

        Array.concat [ methods; fields; properties ]
        |> Array.sortBy (fun c -> c.Parameters |> List.sumBy rank)
        |> List.ofArray

/// The names of the public members of a type, for suggestions.
let memberNames (t: System.Type) =
    t.GetMembers(BindingFlags.Public ||| BindingFlags.Static ||| BindingFlags.Instance)
    |> Array.map (fun m -> if m.MemberType = MemberTypes.Constructor then "new" else m.Name)
    |> Array.filter (fun n -> not (n.StartsWith "get_" || n.StartsWith "set_" || n.StartsWith "op_" || n.StartsWith "add_" || n.StartsWith "remove_"))
    |> Array.distinct
    |> List.ofArray

/// The spec string the runtime uses to find and call the member (see Forg.Runtime/Interop.cs).
let spec (c: Candidate) (isPure: bool) (wrapResult: bool) =
    let flags =
        [ if isPure then "p"
          if c.Instance then "i"
          if c.Maybe then "m"
          if wrapResult then "r"
          if c.Instance && not c.DeclaringType.IsValueType && c.DeclaringType <> typeof<string> then "s" ]
        |> String.concat ""

    let ps = c.Parameters |> List.map (fun p -> p.AssemblyQualifiedName) |> String.concat "|"
    sprintf "%c;%s;%s;%s;%s" c.Kind c.DeclaringType.AssemblyQualifiedName c.Member.Name ps flags
