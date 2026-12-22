# Json

> Status: works. Pure forg (`lib/Json/module.forg`, no target files) on `lib/Combinators.forg`, tested on .NET, wasmtime and
> Node (`tests/programs/jsonlib.forg`). Additions to the API below are listed in SPEC §15.

Reading and writing JSON. The module knows nothing about Http and works just as well for files, config and `fetch`.

| Target | Implementation |
|---|---|
| all | `module.forg` (pure forg, no target files) |

## API

```
Value = type | JNull | JBool Bool | JNumber Float | JString String
             | JArray (List<Value>) | JObject (List<Field>);
Field = type name::String, value::Value;

parse  :: String -> Result<Value, JsonError>;
render :: Value -> String;

ToJson<a>   = sig where [ toJson   :: a -> Value ];
FromJson<a> = sig where [ fromJson :: Value -> Result<a, JsonError> ];

encode {T::ToJson<a>}   x::a      = render (T.toJson x);
decode {F::FromJson<a>} s::String = parse s |> andThen F.fromJson;

JsonError = type | SyntaxError String | Expected String Value | MissingField String;
describe :: JsonError -> String;

pair   :: String -> Value -> Field;                        # a field without a record literal
field  :: String -> Value -> Result<Value, JsonError>;     # helpers for FromJson instances
string :: Value -> Result<String, JsonError>;              # also float, int, bool
list   :: (Value -> Result<a, JsonError>) -> Value -> Result<List<a>, JsonError>;
andThen, map                                               # for Result
toValue {T::ToJson<a>} x::a; fromValue {F::FromJson<a>} v::Value;
```

## Example

```
import Json;

Person = type name::String, age::Int;

implicit PersonJson = module where [
  toJson p = Json.JObject [
    { name = "name", value = Json.JString p.name };
    { name = "age",  value = Json.JNumber (Int.toFloat p.age) }
  ]
] :: Json.ToJson<Person>;

test "person to json" =
  Json.encode { name = "Ola", age = 40 } == "\{\"name\":\"Ola\",\"age\":40}";
```

- Instances are `implicit` modules (SPEC §4.3). Automatic derivation for records and sum types may come later.
- The partial evaluator computes constant JSON values and the tests at compile time.

## The Http bridge (`lib/HttpJson.forg`)

`Http` and `Json` do not know about each other. The bridge is a small separate library that depends on both. It
therefore supports the intersection of their targets (`dotnet` and `wasi` on Node). It is named `HttpJson` and not
`Http.Json`, because the module name is the last segment (§4.1b), and that would collide with `Json`.

```
HttpJson.ok   :: {T::ToJson<a>} Int -> a -> Response;    # Content-Type application/json
HttpJson.read :: {F::FromJson<a>} Request -> (Result<a, HttpError> -> World -> World) -> World -> World;
```

## Performance

A pure forg parser is enough to start with. If needed, `Json` gets the target files `dotnet.forg` (System.Text.Json)
and `wasi.node.forg` (`JSON.parse`) as fast implementations of the same signature. The API does not change, and
other targets still use pure forg.

## Open questions

- `JNumber Float` loses precision for large integers. The alternative is to store the number as text and let
  `fromJson` choose `Int` or `Float`.
- Order and duplicates in `JObject`: a list keeps both, a `Map` does not.
