# Http

> Status: `module.forg`, `dotnet.forg` (ASP.NET Core) og `wasi.node.forg` (`node:http`) virker, med samme tester på
> begge. Avvik fra skissene under står i SPEC §14 («Avvik fra designet for Http og Json» og «JS-import, JSPI og Http på
> Node»).

Http-tjenester med **samme API på ASP.NET Core og Node**. Biblioteket er skrevet i forg. Det eneste som trengs
fra runtime, er den generelle callback-regelen i SPEC §9.2.

Biblioteket **har erstattet de innebygde** `Http.serve`, `Http.method`, `Http.path`, `Http.body` og `Http.respond`.

| Mål | Implementasjon |
|---|---|
| `dotnet` | `dotnet.forg`, ASP.NET Core (Kestrel) |
| `wasi` på Node | `wasi.node.forg`, `node:http` |
| `wasi` på wasmtime | – (WASI preview 1 har ikke sockets, se åpne spørsmål) |
| `browser` | – (ingen server i nettleseren) |

## Eksempel

```
import Http;

Api = module where [
  handle req::Http.Request respond =
    match List.cons req.method req.path [
      ["GET"]              -> respond (Http.text 200 "Hei fra forg");
      ["GET", "users", id] -> getUser id respond;
      ["POST", "echo"]     -> Http.readText req (r ->
                                try respond (Http.text 200 r?)
                                catch (e -> respond (Http.text 400 "{e}")));
      _                    -> respond Http.notFound
    ];

  getUser id respond =
    File.readText "users/{id}.json" (r ->
      try respond (Http.text 200 r? |> Http.withContentType "application/json")
      catch (e -> respond Http.notFound))
];

test "rot svarer"      = (Http.simulate [] Api.handle (Http.get "/")).status == 200;
test "ukjent gir 404"  = (Http.simulate [] Api.handle (Http.get "/finnes/ikke")).status == 404;

main world::World = Http.serve 8080 Api.handle world;
```

Ruting er mønstermatching på `List.cons req.method req.path`. Det finnes ingen ruting-DSL.

## API (`module.forg`)

```
Header     = type name::String, value::String;
Request    = type method::String, path::List<String>, query::List<Header>, headers::List<Header>,
                  readBody::((Result<String, HttpError> -> World -> World) -> World -> World);
Body       = type | Empty | Text String;
Response   = type status::Int, headers::List<Header>, body::Body;
Handler    = Request -> (Response -> World -> World) -> World -> World;   # en Eff<Response>
Middleware = Handler -> Handler;
Config     = type port::Int, address::String;
HttpError  = type | ReadError String | InvalidBody String;

serve           :: Int -> Handler -> World -> World;     # serveWith { defaults | port = … }
serveWith       :: Config -> Handler -> World -> World;
defaults        :: Config;

readText        :: Request -> (Result<String, HttpError> -> World -> World) -> World -> World;

text            :: Int -> String -> Response;
withContentType :: String -> Response -> Response;
withHeader      :: String -> String -> Response -> Response;
notFound        :: Response;
header          :: String -> Request -> Maybe<String>;
pureHandler     :: (Request -> Response) -> Handler;

simulate        :: List<String> -> Handler -> Request -> Response;
get             :: String -> Request;                    # "/users/42?x=1"
post            :: String -> String -> Request;          # sti, kropp
```

- `path` er delt på `/` og URL-dekodet: `/users/42` → `["users", "42"]`.
- **Kroppen er en effekt** (`readText`) og ikke et felt. Den leses bare når den trengs, og grenser og strømming
  kan legges til uten å endre API-et.
- `serve` kjører til prosessen stoppes. Hver forespørsel er en egen World-gren, så forespørsler kjører parallelt.
- `simulate` er ren forg og felles for alle mål. Den kaller handleren mot en simulert World (som `simulate` i
  SPEC §8.2) og returnerer svaret. Listen er input til `Console.readLine`.

### Regler

- `respond` skal kalles én gang. Kalles den aldri, svarer serveren med 500 når grenen er ferdig.
- En feil i en handler gir 500. Serveren kjører videre.
- Effekter etter `respond` kjører fortsatt (SPEC §5.6). Svaret sendes uten å vente på dem.

## Implementasjon

### `dotnet.forg` (skisse)

```
import dotnet "Microsoft.AspNetCore";

Http = module where [
  serveWith cfg handler world =
    WebApplication.CreateSlimBuilder (b ->
    try WebApplicationBuilder.Build b? (app ->
          WebApplication.Run app? (ctx -> onRequest handler ctx) !
          WebApplication.RunAsync app? "http://0.0.0.0:{cfg.port}")
    catch (e -> Console.print "Http.serve: {e}")) world;

  private onRequest handler ctx =
    try handler (toRequest ctx)? (resp -> writeResponse ctx resp)
    catch (e -> writeResponse ctx (text 500 "{e}"));

  private toRequest ctx = …;           # Method, Path, Query, Headers
  private writeResponse ctx resp = …;  # StatusCode, Headers, WriteAsync
  …
] :: HttpSig;
```

- `ctx -> onRequest handler ctx` sendes der ASP.NET venter en `RequestDelegate`. Callback-regelen (SPEC §9.2)
  gjør den om til `Func<HttpContext, Task>`.
- Effekter på samme `ctx` kjøres i rekkefølge, fordi `ctx` er et muterbart fremmed objekt (SPEC §9.3). Status,
  headere og kropp skrives derfor i riktig rekkefølge uten `!`.
- `Microsoft.AspNetCore.App` kommer bare inn i `runtimeconfig.json` når modulen importeres.

### `wasi.node.forg`

```
Http = module where [
  import js "node:http" as NodeHttp where [
    NodeHttp.createServer :: (IncomingMessage -> ServerResponse -> World -> World) -> Server;
    Server.listen :: Server -> Int -> String -> World;
    pure IncomingMessage.get_url :: IncomingMessage -> String;
    ServerResponse.end :: ServerResponse -> String -> World;
    …
  ];
  import js "node:stream/consumers" as NodeConsumers where [
    NodeConsumers.text :: IncomingMessage -> String
  ];

  serveWith cfg handler world =
    NodeEvents.set_captureRejections True world
      ! NodeHttp.createServer (req res -> onRequest handler req res) (orFail (server ->
        Server.on server "error" (e -> Console.printError "Http.serve: {e}" ! Process.exit 1)
          ! Server.listen server cfg.port cfg.address
          ! NodeEvents.once server "close"));
  …
]
```

- `(req, res) => …` er en JS-callback etter callback-regelen i SPEC §9.2. Hver forespørsel får sin egen World-gren,
  og `Promise`-en som callbacken gir tilbake, er ferdig når grenen er ferdig.
- `NodeConsumers.text` gir et `Promise<string>`. Effekten venter på det med JSPI uten å blokkere, så andre
  forespørsler kjører mens kroppen leses.
- `NodeEvents.once server "close"` er et løfte som først blir ferdig når serveren stopper. `main` venter på det, som
  `RunAsync` på .NET.
- **500 ved krasj:** `EventEmitter.captureRejections` gjør at `node:http` svarer 500 når callbacken feiler, slik
  ASP.NET gjør når `RequestDelegate`-en feiler. En handler som aldri svarer, gir 500 med samme tekst som på .NET.
- **Stier:** Node gir den rå stien. Biblioteket dekoder `%25` før resten, så `req.path` blir det samme som på Kestrel.
- **Port i bruk:** Serveren skriver `Http.serve: Error: listen EADDRINUSE …` og avslutter med kode 1.

### Lik oppførsel på begge mål

- Typesjekkeren sjekker `dotnet.forg` og `wasi.node.forg` mot `HttpSig`.
- `tests/servers/http.forg` sender ekte forespørsler: oppstart, ruting, 404, 500, `respond` som aldri kalles, en handler
  som krasjer, headere, query, UTF-8 i kroppen, JSON (`HttpJson`) og en port som er i bruk. Den samme testen kjøres på
  .NET og på Node (`Servers` i testene).

## Veikart mot produksjon

Minimal-API-et over er laget slik at alt under kan legges til uten å bryte eksisterende kode.

### Tre lag

| Lag | Hva | Hvordan | Mål |
|---|---|---|---|
| **1. Portabel middleware** | logikk på forespørsler og svar | `Middleware = Handler -> Handler` i forg | alle mål modulen og avhengighetene støtter |
| **2. Vertskonfig** | det verten gjør best: TLS, HTTP/2, komprimering, grenser, timeouts, nedstenging | felt i `Config`, implementert i hver `<mål>.forg` | alle mål Http støtter |
| **3. Nødutgang** | ting bare én vert har (ASP.NET-middleware fra NuGet, Node-plugins) | `Http.Dotnet.configure` i `dotnet.forg`, `Http.Node.configure` i `wasi.node.forg` | bare den ene verten |

Regel: Kan det skrives som ren `Handler -> Handler`, havner det i lag 1. Krever det sockets, TLS eller ytelse fra
verten, havner det i lag 2. Finnes det bare på én vert, havner det i lag 3. Lag 1 kan testes med `simulate` ved
kompilering. Standardbiblioteket bygger aldri på lag 3.

```
import Http.Log;
import Http.Cors;

app = Api.handle |> Log.requests |> Cors.allow ["https://example.com"];   # lag 1, ytterst sist

main world::World =
  Http.serveWith { Http.defaults | port = 443, tls = Http.certFile "cert.pem" "key.pem",
                   maxBodyBytes = 1000000, compression = True } app world;      # lag 2
```

### Kontekst sendes som argumenter

Middleware som finner noe, som innlogget bruker, sesjon eller request-id, gir det videre som et **typet
argument**. Det finnes ingen `HttpContext.Items`:

```
Auth.bearer  :: (String -> Eff<Result<User, AuthError>>) -> (User -> Handler) -> Handler;   # import Http.Auth
Auth.require :: Role -> (User -> Handler) -> (User -> Handler);
Sessions.use :: Store -> (Session -> Handler) -> Handler;                                  # import Http.Sessions

routes req respond = match [req.method, ...req.path] [
  ["GET", "me"] -> Auth.bearer verify (user -> Http.pure (r -> HttpJson.ok 200 user)) req respond;
  …
];
```

Hele kjeden sjekkes av HM. En rute som bruker `user` uten å gå gjennom auth, gir en typefeil.

### Hvor ting havner

| Funksjon | Lag | Modul / felt | Merknad |
|---|---|---|---|
| CORS, sikkerhetsheadere, request-id, feilsider | 1 | `Http.Cors`, `Http.Secure` | ren forg |
| Logging og tilgangslogg | 1 | `Http.Log` | strukturert logging er en egen modul (`Log`) |
| Bearer/JWT, API-nøkler, Basic | 1 | `Http.Auth` | trenger `Crypto` for signaturer |
| Cookies og sesjoner | 1 | `Http.Cookies`, `Http.Sessions` | lager via `Ref` eller ekstern lagring |
| OIDC/OAuth-innlogging | 1 | `Http.Oidc` | redirect-flyt i forg, nøkler via `Crypto` |
| Rate limiting | 1 | `Http.RateLimit` | `Ref`-teller per nøkkel. Distribuert variant senere |
| Ruting med parametre, 405, HEAD | 1 | `Http.Route` | valgfritt. Mønstermatching er hovedmåten |
| JSON | – | `Json` + broen `HttpJson` | [Json](../Json/README.md) vet ingenting om Http |
| Skjema, form og multipart | 1 | `Http.Form` | |
| Helsesjekker | 1 | vanlige ruter | ingen egen modul |
| OpenAPI | 1 | `Http.OpenApi` | kan avledes fra typer ved kompilering, senere |
| TLS, HTTP/2, HTTP/3 | 2 | `Config.tls`, `Config.protocols` | Kestrel eller `node:https`/`node:http2` |
| Komprimering | 2 | `Config.compression` | vertens egen, for ytelse |
| Grenser og timeouts | 2 | `Config.maxBodyBytes`, `Config.requestTimeout` | håndheves av verten og `readText` |
| Statiske filer | 2 | `Http.Static.files :: Path -> Middleware` | portabelt API, implementasjon per mål (sendfile, ETag) |
| Pen nedstenging | 2 | `Config.shutdownTimeout`, `Http.onShutdown :: Effect -> Config -> Config` | `serve` returnerer når grenene er ferdige |
| Strømming og SSE | kjerne | `Body = … \| Stream (List<Bytes>)` | en lazy liste er en strøm (SPEC §7.1) |
| Binære kropper | kjerne | `Body = … \| Bytes Bytes`, `Http.readBytes` | krever en `Bytes`-type i kjernen |
| WebSockets | kjerne | `Http.webSocket :: (List<Message> -> (Message -> Effect) -> Effect) -> Handler` | innkommende meldinger som lazy liste |
| Konfig og hemmeligheter | – | `Env.get` | generelt standardbibliotek, ikke Http |
| Metrikker og tracing | 3, senere 1 | `Http.Dotnet.configure` (OpenTelemetry) | portabel `Telemetry`-modul når behovet kommer |

**Med vilje utelatt:**
- **ASP.NET-DI** (`IServiceCollection`). I forg sendes avhengigheter som argumenter eller moduler, og funktorer og
  implicits brukes for å bytte dem ut i tester. En DI-container gjør ingenting her som språket ikke allerede gjør.
- **ASP.NET Identity**, et ferdig brukersystem på EF Core. Det binder appen til .NET og et bestemt databaseoppsett.
  Brukere og passord bygges heller av `Http.Auth`, `Crypto` (passord-hashing) og appens egen lagring.

### Regler som holder API-et stabilt

- **Ingen record-literaler for `Request`, `Response` eller `Config` i brukerkode.** Bruk hjelpere (`text`,
  `withHeader`, `{ Http.defaults | … }`), så kan nye felt legges til uten å bryte noe. Når abstrakte typer kommer,
  blir typene abstrakte i `HttpSig`, og kompilatoren håndhever regelen.
- **`Body` og `Config` utvides bare** med nye konstruktører og felt. Eksisterende endres ikke.
- **Hvert nytt felt i lag 2** må ha en implementasjon i alle målfiler og en test i `tests.forg` før det slippes.
  Det er dette som holder `dotnet` og `node` like.

## Åpne spørsmål

- Om `Http.requests` som lazy liste (SPEC §7.1) skal finnes ved siden av `serve`.
- Syntaksen `import js "…" as Navn`.
- Om `wasi.forg` skal komme via `wasi:http` (WASI 0.3), slik at Http også virker på wasmtime.
