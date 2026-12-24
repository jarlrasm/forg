module Forg.Prelude

type Target =
    | DotNet
    | Wasi
    | Browser
    | Llvm

    member t.Name =
        match t with
        | DotNet -> "dotnet"
        | Wasi -> "wasi"
        | Browser -> "browser"
        | Llvm -> "llvm"

    static member All = [ DotNet; Wasi; Browser; Llvm ]

    static member Parse(name: string) =
        if name = "wasm" then Some Wasi else Target.All |> List.tryFind (fun t -> t.Name = name)

let core =
    [
      "Console.print", "String -> World -> World"
      "Console.printError", "String -> World -> World"
      "Time.sleep", "Int -> World -> World"
      "Time.now", "(Int -> World -> World) -> World -> World"
      "Time.monotonic", "(Int -> World -> World) -> World -> World"
      "Ref.new", "a -> (Ref<a> -> World -> World) -> World -> World"
      "Ref.read", "Ref<a> -> (a -> World -> World) -> World -> World"
      "Ref.write", "Ref<a> -> a -> World -> World"
      "Ref.modify", "Ref<a> -> (a -> a) -> (a -> World -> World) -> World -> World"
      "Call.current", "(Call -> World -> World) -> World -> World"
      "Call.cancel", "Call -> World -> World"
      "Call.timeout", "Int -> World -> World"
      "Call.onCancel", "(World -> World) -> World -> World"
      "Call.label", "String -> World -> World"
      "simulate", "List<String> -> (World -> World) -> List<Event>"
      "simulateValue", "List<String> -> ((a -> World -> World) -> World -> World) -> Maybe<a>"
      "show", "a -> String"
      "compare", "a -> a -> Int"
      "String.length", "String -> Int"
      "String.trim", "String -> String"
      "String.toUpper", "String -> String"
      "String.toLower", "String -> String"
      "String.join", "String -> List<String> -> String"
      "String.split", "String -> String -> List<String>"
      "String.toInt", "String -> Maybe<Int>"
      "String.fromInt", "Int -> String"
      "String.codePoints", "String -> List<Int>"
      "String.fromCodePoints", "List<Int> -> String"
      "String.chars", "String -> List<String>"
      "String.slice", "Int -> Int -> String -> String"
      "String.contains", "String -> String -> Bool"
      "String.startsWith", "String -> String -> Bool"
      "String.endsWith", "String -> String -> Bool"
      "String.indexOf", "String -> String -> Maybe<Int>"
      "String.replace", "String -> String -> String -> String"
      "String.repeat", "Int -> String -> String"
      "String.toFloat", "String -> Maybe<Float>"
      "Bytes.length", "Bytes -> Int"
      "Bytes.get", "Int -> Bytes -> Int"
      "Bytes.toList", "Bytes -> List<Int>"
      "Bytes.fromList", "List<Int> -> Bytes"
      "Bytes.slice", "Int -> Int -> Bytes -> Bytes"
      "Bytes.concat", "List<Bytes> -> Bytes"
      "Bytes.fromString", "String -> Bytes"
      "Bytes.toString", "Bytes -> Maybe<String>"
      "Bytes.toStringLossy", "Bytes -> String"
      "Float.toBytes", "Float -> List<Int>"
      "Char.isDigit", "Int -> Bool"
      "Char.isAlpha", "Int -> Bool"
      "Char.isAlphaNum", "Int -> Bool"
      "Char.isSpace", "Int -> Bool"
      "Char.isUpper", "Int -> Bool"
      "Char.isLower", "Int -> Bool"
      "Int.toFloat", "Int -> Float"
      "Float.round", "Float -> Int"
      "List.length", "List<a> -> Int"
      "List.head", "List<a> -> Maybe<a>"
      "List.map", "(a -> b) -> List<a> -> List<b>"
      "List.filter", "(a -> Bool) -> List<a> -> List<a>"
      "List.foldl", "(a -> b -> b) -> b -> List<a> -> b"
      "List.range", "Int -> Int -> List<Int>"
      "List.repeat", "Int -> a -> List<a>"
      "List.reverse", "List<a> -> List<a>"
      "List.take", "Int -> List<a> -> List<a>"
      "List.sum", "List<Int> -> Int"
      "List.cons", "a -> List<a> -> List<a>"
      "List.scan", "(a -> b -> b) -> b -> List<a> -> List<b>" ]

let htmlElements =
    [ "div"; "span"; "p"; "h1"; "h2"; "h3"; "button"; "input"; "label"; "ul"; "ol"; "li"; "a"; "section"
      "header"; "footer"; "form"; "strong"; "em" ]

let targetOnly =
    let stdin = [ DotNet; Wasi; Llvm ]
    let files = [ DotNet; Wasi; Llvm ]
    let processes = [ DotNet; Wasi; Llvm ]
    let spawn = [ DotNet; Llvm ]
    let streams = [ DotNet; Wasi ]
    let dom = [ Browser ]
    let served = [ Wasi ]

    [ "Console.readLine", "(String -> World -> World) -> World -> World", stdin
      "Console.lines", "(List<String> -> World -> World) -> World -> World", stdin
      "Console.readBytes", "Int -> (Bytes -> World -> World) -> World -> World", streams
      "Console.write", "String -> World -> World", streams
      "File.readText", "String -> (Result<String, String> -> World -> World) -> World -> World", files
      "Compiled.call", "List<Int> -> String -> String -> Int -> (Result<String, String> -> World -> World) -> World -> World", [ DotNet ]
      "File.readBytes", "String -> (Result<Bytes, String> -> World -> World) -> World -> World", files
      "File.writeText", "String -> String -> World -> World", files
      "File.writeBytes", "String -> List<Int> -> World -> World", files
      "File.write", "String -> Bytes -> World -> World", files
      "File.createFolder", "String -> World -> World", files
      "File.list", "String -> (Result<List<String>, String> -> World -> World) -> World -> World", files
      "Process.args", "(List<String> -> World -> World) -> World -> World", processes
      "Process.exit", "Int -> World -> World", processes
      "Process.run", "String -> List<String> -> (Result<Int, String> -> World -> World) -> World -> World", spawn
      "Serve.requests", "(Int -> String -> String -> List<String> -> World -> World) -> World -> World", served
      "Serve.body", "Int -> (Result<Bytes, String> -> World -> World) -> World -> World", served
      "Serve.start", "Int -> Int -> List<String> -> World -> World", served
      "Serve.write", "Int -> Bytes -> World -> World", served
      "Serve.finish", "Int -> World -> World", served
      "Serve.token", "(String -> World -> World) -> World -> World", served
      "Serve.stat", "String -> (Maybe<List<Int>> -> World -> World) -> World -> World", served
      "Serve.send", "List<String> -> Bytes -> (Result<List<Bytes>, String> -> World -> World) -> World -> World", served
      "Dom.app", "String -> (List<msg> -> App<msg>) -> World -> World", dom
      "Dom.appWith", "String -> (List<msg> -> App<msg>) -> (msg -> (msg -> World -> World) -> World -> World) -> World -> World", dom
      "Dom.render", "List<Html<msg>> -> App<msg>", dom
      "Dom.query", "String -> (Maybe<Node> -> World -> World) -> World -> World", dom
      "Node.setAttribute", "Node -> String -> String -> World -> World", dom
      "Html.text", "String -> Html<msg>", dom
      "Html.node", "String -> List<Attr<msg>> -> List<Html<msg>> -> Html<msg>", dom
      "Html.attr", "String -> String -> Attr<msg>", dom
      "Html.id", "String -> Attr<msg>", dom
      "Html.class", "String -> Attr<msg>", dom
      "Html.onClick", "msg -> Attr<msg>", dom
      "Html.onInput", "(String -> msg) -> Attr<msg>", dom
      "Html.onChange", "(String -> msg) -> Attr<msg>", dom
      "Html.onSubmit", "msg -> Attr<msg>", dom
      "Html.onKeyDown", "(String -> msg) -> Attr<msg>", dom
      "Html.onFocus", "msg -> Attr<msg>", dom
      "Html.onBlur", "msg -> Attr<msg>", dom
      "Html.onCheck", "(Bool -> msg) -> Attr<msg>", dom
      "Html.key", "String -> Attr<msg>", dom ]
    @ [ for e in htmlElements -> "Html." + e, "List<Attr<msg>> -> List<Html<msg>> -> Html<msg>", dom ]

let builtinTypes =
    [ "Int", 0
      "Float", 0
      "String", 0
      "Bool", 0
      "World", 0
      "List", 1
      "Maybe", 1
      "Result", 2
      "Event", 0
      "Ref", 1
      "Bytes", 0
      "Html", 1
      "Attr", 1
      "App", 1
      "Node", 0
      "Call", 0 ]

let source =
    """
Num<a> = sig where [
  add :: a -> a -> a;
  sub :: a -> a -> a;
  mul :: a -> a -> a;
  negate :: a -> a
];
Ord<a> = sig where [ compare :: a -> a -> Int ];
Append<a> = sig where [ append :: a -> a -> a ];

implicit NumInt = module where [
  add a b = a + b; sub a b = a - b; mul a b = a * b; negate a = -a
] :: Num<Int>;
implicit NumFloat = module where [
  add a b = a + b; sub a b = a - b; mul a b = a * b; negate a = -a
] :: Num<Float>;
implicit OrdInt = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<Int>;
implicit OrdFloat = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<Float>;
implicit OrdString = module where [ compare a b = if a < b then -1 else if a > b then 1 else 0 ] :: Ord<String>;
implicit AppendString = module where [ append a b = a ++ b ] :: Append<String>;
implicit AppendList = module where [ append a b = a ++ b ] :: Append<List<a>>
"""

let operatorMembers =
    [ "+", ("Num", "add")
      "-", ("Num", "sub")
      "*", ("Num", "mul")
      "<", ("Ord", "compare")
      "<=", ("Ord", "compare")
      ">", ("Ord", "compare")
      ">=", ("Ord", "compare")
      "++", ("Append", "append") ]
    |> Map.ofList

let modules =
    [ "Map",
      """Map = module where [
  Map<k, v> = type | MapEmpty | MapNode Map<k, v> k v Map<k, v> Int;
  Entry<k, v> = type key::k, value::v;

  empty = MapEmpty;

  singleton key value = MapNode MapEmpty key value MapEmpty 1;

  private height m = match m [ MapEmpty -> 0; MapNode _ _ _ _ h -> h ];

  private node l k v r =
    let hl = height l in
    let hr = height r in
    MapNode l k v r (if hl > hr then hl + 1 else hr + 1);

  private balance l k v r =
    let hl = height l in
    let hr = height r in
    if hl > hr + 1 then
      match l [
        MapNode ll lk lv lr _ ->
          if height ll >= height lr then node ll lk lv (node lr k v r)
          else
            match lr [
              MapNode lrl lrk lrv lrr _ -> node (node ll lk lv lrl) lrk lrv (node lrr k v r);
              MapEmpty -> node l k v r
            ];
        MapEmpty -> node l k v r
      ]
    else if hr > hl + 1 then
      match r [
        MapNode rl rk rv rr _ ->
          if height rr >= height rl then node (node l k v rl) rk rv rr
          else
            match rl [
              MapNode rll rlk rlv rlr _ -> node (node l k v rll) rlk rlv (node rlr rk rv rr);
              MapEmpty -> node l k v r
            ];
        MapEmpty -> node l k v r
      ]
    else node l k v r;

  insert key value m =
    match m [
      MapEmpty -> singleton key value;
      MapNode l k v r h ->
        let c = compare key k in
        if c < 0 then balance (insert key value l) k v r
        else if c > 0 then balance l k v (insert key value r)
        else MapNode l key value r h
    ];

  get key m =
    match m [
      MapEmpty -> Nothing;
      MapNode l k v r _ ->
        let c = compare key k in
        if c < 0 then get key l else if c > 0 then get key r else Just v
    ];

  member key m = match get key m [ Just _ -> True; Nothing -> False ];

  private removeMin m =
    match m [
      MapNode MapEmpty _ _ r _ -> r;
      MapNode l k v r _ -> balance (removeMin l) k v r;
      MapEmpty -> MapEmpty
    ];

  private leftmost m =
    match m [
      MapNode MapEmpty _ _ _ _ -> m;
      MapNode l _ _ _ _ -> leftmost l;
      MapEmpty -> m
    ];

  private join l r =
    match leftmost r [
      MapNode _ k v _ _ -> balance l k v (removeMin r);
      MapEmpty -> l
    ];

  remove key m =
    match m [
      MapEmpty -> MapEmpty;
      MapNode l k v r _ ->
        let c = compare key k in
        if c < 0 then balance (remove key l) k v r
        else if c > 0 then balance l k v (remove key r)
        else join l r
    ];

  update key f m = match f (get key m) [ Just v -> insert key v m; Nothing -> remove key m ];

  foldl f acc m = match m [ MapEmpty -> acc; MapNode l k v r _ -> foldl f (f k v (foldl f acc l)) r ];
  foldr f acc m = match m [ MapEmpty -> acc; MapNode l k v r _ -> foldr f (f k v (foldr f acc r)) l ];

  size m = foldl (k v n -> n + 1) 0 m;
  isEmpty m = match m [ MapEmpty -> True; MapNode _ _ _ _ _ -> False ];
  toList m = foldr (k v rest -> List.cons { key = k, value = v } rest) [] m;
  fromList entries = List.foldl (e::Entry<k, v> m -> insert e.key e.value m) empty entries;
  keys m = foldr (k v rest -> List.cons k rest) [] m;
  values m = foldr (k v rest -> List.cons v rest) [] m;
  map f m = match m [ MapEmpty -> MapEmpty; MapNode l k v r h -> MapNode (map f l) k (f v) (map f r) h ];
  filter p m = foldl (k v acc -> if p k v then insert k v acc else acc) empty m;
  union a b = foldl (k v acc -> insert k v acc) b a
]"""
      "Set",
      """Set = module where [
  import Map exposing [ Map ];

  Set<a> = type | SetOf Map<a, Bool>;

  empty = SetOf Map.empty;
  singleton x = SetOf (Map.singleton x True);

  private items s = match s [ SetOf m -> m ];

  insert x s = SetOf (Map.insert x True (items s));
  remove x s = SetOf (Map.remove x (items s));
  member x s = Map.member x (items s);
  size s = Map.size (items s);
  isEmpty s = Map.isEmpty (items s);
  toList s = Map.keys (items s);
  fromList xs = List.foldl insert empty xs;
  union a b = SetOf (Map.union (items a) (items b));
  intersect a b = SetOf (Map.filter (k v -> member k b) (items a));
  diff a b = SetOf (Map.filter (k v -> member k b == False) (items a));
  filter p s = SetOf (Map.filter (k v -> p k) (items s));
  map f s = fromList (List.map f (toList s));
  foldl f acc s = List.foldl f acc (toList s)
]"""
      "Vector",
      """Vector = module where [
  Vector<a> = type | VecEmpty | VecNode Vector<a> a Vector<a> Int Int;

  empty = VecEmpty;

  length v = match v [ VecEmpty -> 0; VecNode _ _ _ n _ -> n ];

  private height v = match v [ VecEmpty -> 0; VecNode _ _ _ _ h -> h ];

  private node l x r =
    let hl = height l in
    let hr = height r in
    VecNode l x r (length l + length r + 1) (if hl > hr then hl + 1 else hr + 1);

  private balance l x r =
    let hl = height l in
    let hr = height r in
    if hl > hr + 1 then
      match l [
        VecNode ll lx lr _ _ ->
          if height ll >= height lr then node ll lx (node lr x r)
          else
            match lr [
              VecNode lrl lrx lrr _ _ -> node (node ll lx lrl) lrx (node lrr x r);
              VecEmpty -> node l x r
            ];
        VecEmpty -> node l x r
      ]
    else if hr > hl + 1 then
      match r [
        VecNode rl rx rr _ _ ->
          if height rr >= height rl then node (node l x rl) rx rr
          else
            match rl [
              VecNode rll rlx rlr _ _ -> node (node l x rll) rlx (node rlr rx rr);
              VecEmpty -> node l x r
            ];
        VecEmpty -> node l x r
      ]
    else node l x r;

  get i v =
    match v [
      VecEmpty -> Nothing;
      VecNode l x r _ _ ->
        let n = length l in
        if i < n then get i l else if i == n then Just x else get (i - n - 1) r
    ];

  set i y v =
    match v [
      VecEmpty -> VecEmpty;
      VecNode l x r n h ->
        let k = length l in
        if i < k then VecNode (set i y l) x r n h
        else if i == k then VecNode l y r n h
        else VecNode l x (set (i - k - 1) y r) n h
    ];

  push y v =
    match v [
      VecEmpty -> VecNode VecEmpty y VecEmpty 1 1;
      VecNode l x r _ _ -> balance l x (push y r)
    ];

  foldl f acc v = match v [ VecEmpty -> acc; VecNode l x r _ _ -> foldl f (f x (foldl f acc l)) r ];
  foldr f acc v = match v [ VecEmpty -> acc; VecNode l x r _ _ -> foldr f (f x (foldr f acc r)) l ];

  fromList xs = List.foldl push empty xs;
  toList v = foldr List.cons [] v;
  isEmpty v = length v == 0;
  map f v = match v [ VecEmpty -> VecEmpty; VecNode l x r n h -> VecNode (map f l) (f x) (map f r) n h ]
]""" ]
