# Json

> Status: virker. Ren forg (`lib/Json/module.forg`, ingen målfiler) på `lib/Parsec.forg`, testet på .NET, wasmtime og
> Node (`tests/programs/jsonlib.forg`). Tillegg til API-et under står i SPEC §14.

Lesing og skriving av JSON. Modulen vet ingenting om Http og brukes like gjerne til filer, konfig og `fetch`.

| Mål | Implementasjon |
|---|---|
| alle | `module.forg` (ren forg, ingen målfiler) |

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

pair   :: String -> Value -> Field;                        # et felt uten record-literal
field  :: String -> Value -> Result<Value, JsonError>;     # hjelpere for FromJson-instanser
string :: Value -> Result<String, JsonError>;              # også float, int, bool
list   :: (Value -> Result<a, JsonError>) -> Value -> Result<List<a>, JsonError>;
andThen, map                                               # for Result
toValue {T::ToJson<a>} x::a; fromValue {F::FromJson<a>} v::Value;
```

## Eksempel

```
import Json;

Person = type name::String, age::Int;

implicit PersonJson = module where [
  toJson p = Json.JObject [
    { name = "name", value = Json.JString p.name };
    { name = "age",  value = Json.JNumber (Int.toFloat p.age) }
  ]
] :: Json.ToJson<Person>;

test "person til json" =
  Json.encode { name = "Ola", age = 40 } == "\{\"name\":\"Ola\",\"age\":40}";
```

- Instanser er `implicit`-moduler (SPEC §4.3). Automatisk avledning for records og sumtyper kan komme senere.
- Konstante JSON-verdier og testene regnes ut ved kompilering av den partielle evaluatoren.

## Http-broen (`lib/HttpJson.forg`)

`Http` og `Json` kjenner ikke hverandre. Broen er et lite eget bibliotek som avhenger av begge. Det støtter derfor
snittet av målene deres (`dotnet` og `wasi` på Node). Det heter `HttpJson` og ikke `Http.Json`, fordi modulnavnet
er det siste leddet (§4.1b), og det ville kollidert med `Json`.

```
HttpJson.ok   :: {T::ToJson<a>} Int -> a -> Response;    # Content-Type application/json
HttpJson.read :: {F::FromJson<a>} Request -> (Result<a, HttpError> -> World -> World) -> World -> World;
```

## Ytelse

En ren forg-parser er nok til å begynne med. Ved behov får `Json` målfilene `dotnet.forg` (System.Text.Json)
og `wasi.node.forg` (`JSON.parse`) som raske implementasjoner av samme signatur. API-et endres ikke, og andre mål
bruker fortsatt ren forg.

## Åpne spørsmål

- `JNumber Float` mister presisjon for store heltall. Alternativet er å lagre tallet som tekst og la `fromJson`
  velge `Int` eller `Float`.
- Rekkefølge og duplikater i `JObject`: en liste bevarer begge, en `Map` gjør det ikke.
