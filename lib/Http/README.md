# Http

> Status: `module.forg`, `dotnet.forg` (ASP.NET Core) and `wasi.node.forg` (`node:http`) work, with the same tests on
> both, from the F# compiler and from forgc. The middleware modules and `maxBodyBytes` are described under
> "Middleware and limits". Deviations from the sketches below are listed in SPEC §15 ("Deviations from the design for Http and Json" and
> "JS import, JSPI and Http on Node").

Http services with **the same API on ASP.NET Core and Node**. The library is written in forg. The only thing it
needs from the runtime is the general callback rule in SPEC §9.2.

The library **has replaced the built-in** `Http.serve`, `Http.method`, `Http.path`, `Http.body` and `Http.respond`.

| Target | Implementation |
|---|---|
| `dotnet` | `dotnet.forg`, ASP.NET Core (Kestrel) |
| `wasi` on Node | `wasi.node.forg`, `node:http` |
| `wasi` on wasmtime | `wasi.forg`, `wasi:http` (WASI 0.3) under `wasmtime serve`; see "On wasmtime" |
| `browser` | `browser.forg`: the types, the pure functions and `Http.Client`, but no server |

## Example

```
import Http;

Api = module where [
  handle req::Http.Request respond =
    match List.cons req.method req.path [
      ["GET"]              -> respond (Http.text 200 "Hello from forg");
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

test "root responds"       = (Http.simulate [] Api.handle (Http.get "/")).status == 200;
test "unknown gives 404"   = (Http.simulate [] Api.handle (Http.get "/does/not/exist")).status == 404;

main world::World = Http.serve 8080 Api.handle world;
```

Routing is pattern matching on `List.cons req.method req.path`. There is no routing DSL.

## API (`module.forg`)

```
Header     = type name::String, value::String;
Request    = type method::String, path::List<String>, query::List<Header>, headers::List<Header>,
                  readBody::(…), readBodyBytes::(…);
Body       = type | Empty | Text String | Bytes Bytes | FromFile String | FilePart String Int Int | Stream (…) | Upgrade (…);
Response   = type status::Int, headers::List<Header>, body::Body;
Handler    = Request -> (Response -> World -> World) -> World -> World;   # an Eff<Response>
Middleware = Handler -> Handler;
Config     = type port::Int, address::String, timeout::Int, shutdownTimeout::Int, maxBodyBytes::Int, tls::Tls,
                  compression::Bool, compressionOverTls::Bool;
Tls        = type | NoTls | CertFile String String;     # Http.certFile "cert.pem" "key.pem"
HttpError  = type | ReadError String | InvalidBody String;

serve           :: Int -> Handler -> World -> World;     # serveWith { defaults | port = … }
serveWith       :: Config -> Handler -> World -> World;
defaults        :: Config;

readText        :: Request -> (Result<String, HttpError> -> World -> World) -> World -> World;
readBytes       :: Request -> (Result<Bytes, HttpError> -> World -> World) -> World -> World;

text            :: Int -> String -> Response;
bytes           :: Int -> Bytes -> Response;             # application/octet-stream
withContentType :: String -> Response -> Response;
withHeader      :: String -> String -> Response -> Response;
notFound        :: Response;
header          :: String -> Request -> Maybe<String>;
pureHandler     :: (Request -> Response) -> Handler;

simulate        :: List<String> -> Handler -> Request -> Response;
get             :: String -> Request;                    # "/users/42?x=1"
post            :: String -> String -> Request;          # path, body
postBytes       :: String -> Bytes -> Request;
```

- `path` is split on `/` and URL-decoded: `/users/42` → `["users", "42"]`.
- **The body is an effect** (`readText`), not a field. It is read only when needed, and limits and streaming can
  be added without changing the API.
- `serve` runs until the server is stopped. Each request is its own call with its own World (SPEC §5.8), so requests
  run in parallel.
- `simulate` is pure forg and shared by all targets. It calls the handler against a simulated World (like `simulate`
  in SPEC §8.2) and returns the response. The list is the input to `Console.readLine`.

### Rules

- `respond` must be called once. If it is never called, the server responds with 500 when the request's call has
  ended.
- An error in a handler gives 500. The server keeps running.
- Effects after `respond` still run (SPEC §5.6), in the same call. The response is sent without waiting for them.

### Timeouts, cancellation and shutdown

```
main world::World =
  Http.serveWith { Http.defaults | port = 8080, timeout = 10000, shutdownTimeout = 5000 } handle world
    wait Console.print "stopped";
```

- **`timeout`** (milliseconds, 0 for none, the default): a request that is still running after this long is
  cancelled (`Call.timeout`, SPEC §5.8). The effects it has not started are skipped, and if nothing was answered yet,
  the client gets 503.
- **A client that disconnects** before it gets an answer cancels its request in the same way.
- **Shutdown:** On SIGTERM or SIGINT the server stops taking new requests and waits for the ones that are running.
  After `shutdownTimeout` (30000 by default) the remaining connections are closed and their requests are cancelled.
  Then `serve` is done, so effects after it run, like printing "stopped" above.
- A handler can add its own cleanup with `Call.onCancel`, for example to release something it holds.

## Implementation

### `dotnet.forg` (sketch)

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

- `ctx -> onRequest handler ctx` is passed where ASP.NET expects a `RequestDelegate`. The callback rule (SPEC §9.2)
  turns it into a `Func<HttpContext, Task>`.
- Effects on the same `ctx` run in order, because `ctx` is a mutable foreign object (SPEC §9.3). Status, headers
  and body are therefore written in the right order without `wait`.
- `Microsoft.AspNetCore.App` only goes into `runtimeconfig.json` when the module is imported.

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
      wait NodeHttp.createServer (req res -> onRequest handler req res) (orFail (server ->
        Server.on server "error" (e -> Console.printError "Http.serve: {e}" wait Process.exit 1)
          wait Server.listen server cfg.port cfg.address
          wait NodeEvents.once server "close"));
  …
]
```

- `(req, res) => …` is a JS callback under the callback rule in SPEC §9.2. Each request is its own call, and the
  `Promise` the callback returns is done when the call has ended.
- `NodeConsumers.text` gives a `Promise<string>`. The effect waits for it with JSPI without blocking, so other
  requests run while the body is read.
- `NodeEvents.once server "close"` is a promise that is only done when the server stops. `main` waits for it, like
  `RunAsync` on .NET.
- **500 on a crash:** `EventEmitter.captureRejections` makes `node:http` answer 500 when the callback fails, as
  ASP.NET does when the `RequestDelegate` fails. A handler that never responds gives 500 with the same text as on .NET.
- **Paths:** Node gives the raw path. The library decodes `%25` before the rest, so `req.path` is the same as on Kestrel.
- **Port in use:** The server prints `Http.serve: Error: listen EADDRINUSE …` and exits with code 1.

### Same behaviour on both targets

- The type checker checks `dotnet.forg` and `wasi.node.forg` against `HttpSig`.
- `tests/servers/http.forg` sends real requests: startup, routing, 404, 500, `respond` that is never called, a handler
  that crashes, headers, query, UTF-8 in the body, JSON (`HttpJson`), sessions, binary bodies, static files, a port
  that is in use, and HTTPS with HTTP/2 and HTTP/1.1 on a second port (18767) with a certificate the test makes. The
  same test runs on .NET and on Node, built by forgc (`ForgcServers`). The F# compiler no longer builds `lib/Http`:
  it maps `byte[]` to `List<Int>`, and its wasm backend has no `Bytes`.

## Middleware and limits

These parts of the roadmap below are done. Each module is pure forg, works on every target Http supports, and has
compile-time tests with `Http.simulate`:

| Module | What |
|---|---|
| `Http.Cors` | `Cors.allow origins` adds `Access-Control-Allow-Origin` for listed origins (`"*"` for all) and answers preflight `OPTIONS` requests |
| `Http.Secure` | `Secure.headers` adds `X-Content-Type-Options`, `X-Frame-Options`, `Referrer-Policy` and `Cross-Origin-Opener-Policy`, unless the handler set them |
| `Http.Log` | `Log.requests` prints `GET /path 200` for each request |
| `Http.RequestId` | `RequestId.use (id -> handler)` keeps an incoming `X-Request-Id` (1 to 128 visible ASCII characters) or makes one with `Http.randomToken`, passes it on as a typed argument and sets it on the response |
| `Http.Errors` | `Errors.pages page next` replaces the body of a 4xx or 5xx response that is empty or plain text with `page status` (a `Maybe<Response>`), and keeps the status and the headers other than `Content-Type` and `Content-Length`. JSON and other bodies are left alone |
| `Http.Cookies` | `Cookies.get name req`, `Cookies.set name value resp` (`Path=/; HttpOnly; SameSite=Lax`), `Cookies.setWith` and `Cookies.clear` |
| `Http.Auth` | `Auth.bearer verify next`, `Auth.basic verify next` (base64 and UTF-8) and `Auth.allow check next`. `verify` is an effect that gives `Result<user, AuthError>`, and `next` gets the user as a typed argument. Missing or invalid credentials give 401 with `WWW-Authenticate`, a failed `allow` gives 403. `Auth.jwt checks keys` is a `verify` for `Auth.bearer` that checks a JWT with `lib/Jwt.forg` against the clock (`Time.now`) and passes on its `Jwt.Claims` |
| `Http.RateLimit` | `RateLimit.start limit windowMs keyOf k` gives a middleware that answers 429 after `limit` requests per key in a window. `RateLimit.byHeader` is a key function. The counting is a `Store` (`countHit key k`): `RateLimit.memoryStore window` is the one `start` uses, and `RateLimit.limitWith store limit keyOf` takes any other, such as a shared store for several servers |
| `Http.Route` | `Route.routes [Route.get "/users/:id" h, Route.delete "/users/:id" h2, Route.get "/files/*rest" h3]` is an optional router. `h` gets the captured parameters (`Route.param "id" params`) before the request. A path that matches with another method gives 405 with `Allow`, `HEAD` runs the `GET` route without a body, `OPTIONS` gives 204 with `Allow`, and an unknown path gives 404. Pattern matching on `List.cons req.method req.path` stays the main way to route |
| `Http.Form` | `Form.read req k` gives the fields of an `application/x-www-form-urlencoded` body as `Result<List<Header>, HttpError>`, with `Form.field name` and `Form.values name`. `Form.readMultipart req k` gives the parts of a `multipart/form-data` body (`Part` has `name`, `filename`, `contentType` and `content`), and `Form.fieldsOf` the parts that are not files. `Form.encode` writes a form. Another content type gives `InvalidBody`. `Form.readMultipart` reads parts as UTF-8 text; `Form.readMultipartBytes` keeps each part as `Bytes` (`BinaryPart` has `partName`, `partFilename`, `partType` and `partData`, found with `Form.binaryPart`), for binary uploads |
| `Http.Sessions` | `Sessions.start Http.randomToken empty maxAge (store -> …)` makes a session store in a `Ref`. `Sessions.use store (session -> handler)` finds the session from the `session` cookie or makes a new one with `empty` as its value, and passes it on as a typed argument (`Session<a>` has `id`, `value` and `isNew`). `Sessions.save store session value` stores it, and only then does a new session get its cookie (`HttpOnly; SameSite=Lax`). `Sessions.end` removes it and clears the cookie. A session that is not used for `maxAge` ms (0 for never) is removed within `2 * maxAge`. The sweep runs until the program stops, so a program that should end after `serve` ends with `Process.exit` |
| `Http.Static` | `Static.files root next` serves files under the folder `root` for `GET` and `HEAD`, and `Static.filesAt "/assets" root next` only under a path prefix. Everything else goes to `next`. A folder gives its `index.html`. The response has `Content-Type` from the extension, `Content-Length`, an `ETag` from the size and time of change, `Last-Modified` and `Accept-Ranges: bytes`. A matching `If-None-Match` gives 304, and without `If-None-Match` so does an `If-Modified-Since` that is not older than the file. `Range: bytes=a-b`, `a-` or `-n` gives 206 with `Content-Range` and the body `FilePart path start length`, and a range past the end gives 416 with `Content-Range: bytes */size`. Only one range is served: several ranges, another unit or a broken range give the whole file as 200. An `If-Range` with another ETag or date also gives the whole file. `HEAD` gets the same headers without a body. Segments that start with `.` (so also `..`) or that contain `/`, `\` or NUL after decoding are never served. The body is `FromFile path` or `FilePart path start length`, which the host sends itself (`SendFileAsync` with offset and count on ASP.NET Core, `createReadStream` with `start` and `end` on Node), and neither a part nor a 206 is compressed |

```
import Http.Cors;
import Http.Secure;
import Http.Log;

main world::World =
  Http.serveWith { Http.defaults | port = 8080, maxBodyBytes = 1000000 }
    (Api.handle |> Cors.allow ["https://example.com"] |> Secure.headers |> Log.requests) world;
```

**Limits:** `Config.maxBodyBytes` (0, the default, means no limit) makes `Http.readText` give `Err (TooLarge n)` when
`Content-Length` or the body itself is larger, on both hosts. `Http.problem` turns an `HttpError` into a response: 413
for `TooLarge`, 400 for the others. `Http.withRequestHeader` adds a header to a simulated request, and
`Http.encodeComponent` percent-encodes a string as UTF-8. `Http.randomToken` gives 32 random hex digits from the
host's cryptographic random generator (`RandomNumberGenerator` on .NET, `crypto.randomBytes` on Node).

**Binary bodies:** `Http.readBytes` reads the body as `Bytes`, and `Http.bytes status data` answers with a `Bytes`
body. Both count against `maxBodyBytes`. At the host boundary `Bytes` becomes a `byte[]` (.NET) or a `Uint8Array`
(Node) with one copy (SPEC §9.2).

**Files:** `Http.fileStat path k` gives `Just { size, modified }` for a file and `Nothing` for a folder or a missing
file, on .NET, Node and wasmtime. `modified` is in Unix milliseconds. A response with the body `FromFile path`, or `FilePart path
start length` for a part, is sent by the host without reading the file into forg. `Http.httpDate ms` writes an HTTP
date (`Sun, 06 Nov 1994 08:49:37 GMT`), and `Http.parseHttpDate` reads one back as `Maybe<Int>`.

**TLS and HTTP/2:** `{ Http.defaults | port = 443, tls = Http.certFile "cert.pem" "key.pem" }` serves HTTPS with
the certificate and private key in PEM files. HTTP/2 is negotiated with ALPN, and HTTP/1.1 still works. On ASP.NET
Core, Kestrel gets the files as its default certificate (`Kestrel:Certificates:Default`, with
`UseKestrelHttpsConfiguration`, which the slim builder needs). On Node the server is `http2.createSecureServer` with
`allowHTTP1`, whose compatibility API has the same requests and responses as `node:http`. The HTTP/2 server has no
`closeAllConnections`, so `serve` keeps the open TLS sockets (from `secureConnection` until their `close`) in a `Ref`
and destroys each one after `shutdownTimeout`. That closes HTTP/2 sessions and HTTP/1.1 connections alike. HTTP/2 without
TLS (h2c) and HTTP/3 are left out: browsers only use HTTP/2 over TLS, and HTTP/3 needs `libmsquic` for Kestrel and has
no stable server in Node.

**Compression:** `compression = True` compresses responses with brotli or gzip, whichever the client's
`Accept-Encoding` allows (brotli first, `q=0` refuses). Only `text/plain`, `text/css`, `text/html`, `text/javascript`,
`application/javascript`, `application/json`, `text/json`, `application/xml`, `text/xml` and `application/wasm` are
compressed, the default list of ASP.NET Core, and those responses get `Vary: Accept-Encoding`. ASP.NET Core uses its
`ResponseCompression` middleware. Node uses `node:zlib`, in one go for `Text` and `Bytes` bodies and as a stream for
files. Over TLS nothing is compressed on either host unless `compressionOverTls = True` is set too, which is
ASP.NET Core's default (`EnableForHttps = false`). On ASP.NET Core the field sets `EnableForHttps` through
`ResponseCompressionSetup` in `Forg.Runtime`, and on Node `encodingFor` follows it.

> **BREACH warning:** compressing over TLS lets an attacker who can put text into a response and watch its size guess
> secrets in the same response (CSRF tokens, session ids) byte by byte. Only turn on `compressionOverTls` for responses
> that hold no secrets next to text an attacker controls, like static sites and public APIs.

`Http.chooseEncoding` and `Http.encodingFor` are the shared rules.

**Streaming:** `Http.stream status contentType (write -> …)` answers with a body that is written while the
effect runs. `write` takes `Bytes` (`Http.writeText write text` for text), each chunk is flushed at once, and the
response ends when the effect is done. `Http.sse (send -> …)` is a `text/event-stream` with `Cache-Control:
no-cache`, and `send` takes an `Event` (`Http.event data`, with optional `event` and `id`; a `data` with newlines
becomes several `data:` lines). A stream is a request like any other, so `Config.timeout` and a client that
disconnects cancel it; a server with long-lived streams uses `timeout = 0`. A compressible stream type is compressed
and flushed per chunk on both hosts. `Http.chunks resp k` and `Http.chunkTexts` run a body in a simulation and give
what it wrote, for tests.

```
["GET", "ticks"] -> respond (Http.sse (send -> tick send 1));

tick send n::Int = send (Http.event "{n}") wait Time.sleep 1000 wait tick send (n + 1);
```

The README first sketched streams as lazy lists (`Stream (List<Bytes>)`). A lazy list can only be filled by pure code,
or by a built-in that blocks inside pure code (like `Console.lines`), and events such as timers and `Ref` changes are
effects. So the body is an effect that gets `write`, which needs nothing new in the core.

**WebSockets:** `Http.webSocket (socket -> …)` is a handler that upgrades the request, and the session runs as an
effect with the socket. `import Http.WebSocket` has `WebSocket.receive socket k` (`Just message`, or `Nothing` when
the socket is closed), `WebSocket.send`, `WebSocket.sendText`, `WebSocket.close` and `WebSocket.each socket
onMessage`, which receives until the socket closes. `Message` is `TextMessage String | BinaryMessage Bytes`. The
socket is closed when the session effect is done. A request that is not an upgrade gets 426.
`WebSocket.simulate incoming handler req` runs a session against a list of messages and gives what it sent.

```
["GET", "chat"] -> Http.webSocket (socket ->
  WebSocket.each socket (m -> match m [
    Http.TextMessage t -> WebSocket.sendText socket "you said {t}";
    _ -> w -> w
  ])) req respond;
```

- `maxBodyBytes` also limits a message (close code 1009). `Config.timeout` and shutdown cancel a session like any
  request, so a server with long sessions uses `timeout = 0`.
- **ASP.NET Core:** `UseWebSockets` and `AcceptWebSocketAsync`. Receiving and sending go through
  `WebSocketReceiver` and `WebSocketSender` in `Forg.Runtime`. `WebSocket.ReceiveAsync` fills a buffer that the
  caller owns, and forg copies a `byte[]` argument, so it cannot be called from forg. They are two objects, so a
  `receive` that waits does not hold up a `send` (§9.3 serializes effects per object), and sends still go one at a
  time.
- **Node:** core has no WebSocket server. The library listens for `upgrade`, answers the handshake
  (`Sec-WebSocket-Accept` with `crypto.createHash`) and reads the socket as an async iterator. The framing (RFC 6455)
  is pure forg in `module.forg` (`Http.framed`, `parseFrame`, `encodeFrame`), with compile-time tests: masking,
  lengths of 7, 16 and 64 bits, fragments, ping and pong, close, and close codes 1002 and 1009. It works over TLS
  too, with HTTP/1.1.
- HTTP/2 WebSockets (RFC 8441) are left out on Node; Kestrel accepts them by itself.

The README first sketched incoming messages as a lazy list. That needs a lazy list that effects fill (see
"Streaming"), so `receive` is an effect, like `Console.readLine`.

**HTTP client:** `import Http.Client` sends requests from forg on .NET, on Node, on wasmtime and in the browser, with the same
`Header`, `Body` and `Response` as the server.

```
Client.start Client.defaults (client ->
  Client.send client (Client.get "https://example.com/users/1" |> Client.withHeader "Accept" "application/json") (r ->
    match r [
      Ok resp -> Console.print "{resp.status}: {Client.readText resp}";
      Err e -> Console.printError (Client.describe e)
    ]))
```

| Target | Host |
|---|---|
| `dotnet` | one `System.Net.Http.HttpClient` per `Client.start`, from a `Forg.Runtime` helper (`HttpExchange`) |
| `wasi` on Node | Node's `fetch` |
| `wasi` on wasmtime | `wasi:http`'s client (WASI 0.3); see "On wasmtime" |
| `browser` | the page's `fetch`; redirects are always followed, because a page cannot see a 3xx |

- `Client.start config k` makes one client. `Client.defaults` has `maxBytes = 0` (no limit) and
  `followRedirects = False`, so a 3xx comes back as it is on .NET and Node.
- `Client.get`, `Client.post` (text), `Client.request method url text`, `Client.postBytes`, `Client.postForm`,
  `Client.withHeader` and `Client.withMethod` make a `ClientRequest`. A request with a body and no `Content-Type`
  is sent with `text/plain; charset=utf-8`.
- URLs start with `http://`, `https://` or `/`. A path that starts with `/` is for pages, which fetch from their own
  server; on .NET and Node it fails with `ConnectError`.
- `Client.send` gives `Result<Http.Response, ClientError>` for every status, also 404 and 500. The body of the
  response is `Bytes`; `Client.readText` decodes it as UTF-8 and `Client.header` finds a header.
- `Client.expectText client request k` gives the body as text, or `BadStatus status body` when the status is not
  2xx. `Client.getText client url k` is `expectText client (get url) k`.
- `ClientError` is `ConnectError String`, `TooLarge Int`, `InvalidUrl String`, `BadStatus Int String` or
  `InvalidBody String` (from `Http.ClientJson`). `Client.describe` turns one into a sentence.
- Whole bodies only. Streaming responses and cancelling a request on the wire when its call is cancelled are left
  for later.

**Testing code that sends requests:** pass the client in, so a test can give another one.

- `Client.fake (req -> resp)` answers with a pure function from `Http.Request` to `Http.Response`.
- `Client.fromHandler handler` calls an `Http.Handler` directly, so a page or a program can be tested against the
  real handler of its server: `simulateValue [] (k -> Client.send (Client.fromHandler Server.api) request k)`.
- `Client.withLimit n` puts a `maxBytes` limit on any client.

```
main world::World = Client.start Client.defaults (client -> Dom.appWith "#root" app (effects client)) world;

test "a click loads through the client" =
  simulate ["click #load"] (Dom.appWith "#root" app (effects (Client.fake (req -> Http.text 200 "hi")))) == …;
```

**JSON in the client:** `import Http.ClientJson` joins `Http.Client` and [Json](../Json/README.md), as `HttpJson` does
for the server:

```
ClientJson.get client "/api/numbers" (r::Result<List<Int>, Client.ClientError> -> …);
ClientJson.post client "/api/double" [1, 2, 3] (r::Result<List<Int>, Client.ClientError> -> …);
```

`get` sends `Accept: application/json` and `post` sends `Content-Type: application/json`. An answer that is not the
JSON asked for is `InvalidBody`. The type of the result is written in the continuation, because implicits are chosen
before the type is known.

**In the browser:** `lib/Http/browser.forg` makes the pure part of `Http` (types, `text`, `simulate`, the middleware)
available in pages, for the client and for tests against a server's handler. `serveWith` prints an error there,
`randomToken` uses `crypto.randomUUID` and `fileStat` gives `Nothing`.

**OIDC:** `import Http.Oidc` logs users in with OpenID Connect: the authorization code flow with PKCE (S256),
`state` and `nonce`, and `client_secret_post`.

```
Client.start Client.defaults (client ->
  Oidc.start client (Oidc.config "https://login.example.com" "my-app" secret "https://app.example.com/callback") (r ->
    match r [
      Ok oidc -> Http.serve 8080 (req respond -> match req.path [
        ["callback"] -> Oidc.callback oidc req respond;
        ["logout"] -> Oidc.logout oidc req respond;
        _ -> Oidc.require oidc (claims::Jwt.Claims -> Api.handle claims) req respond
      ]);
      Err e -> Console.printError e
    ]))
```

- `Oidc.start` reads `/.well-known/openid-configuration` and the JWKS with `Http.Client`, and checks that the
  document's `issuer` is the configured one.
- `Oidc.require oidc next` passes the ID token's `Jwt.Claims` to `next` when the browser is signed in, and otherwise
  redirects to the provider with a new `state`, `nonce` and PKCE challenge, remembering the path to come back to.
  `Oidc.login` does the redirect on its own.
- `Oidc.callback` checks `state`, exchanges the code at the token endpoint, checks the ID token with `Jwt` (signature
  from the JWKS, `iss`, `aud` = client id, `exp`, `nbf`, then `nonce`) and redirects back. A token signed with a key
  that is not in the JWKS makes it fetch the JWKS again, at most once a minute.
- `Oidc.logout` forgets the login, clears the cookie and redirects to `end_session_endpoint` (when the provider has
  one) with `post_logout_redirect_uri`, or to `afterLogout`.
- The state of a login is kept in memory under the cookie `oidc` (`HttpOnly; SameSite=Lax`). `Oidc.email` and
  `Oidc.name` read those claims.
- `Oidc.startWith deps` takes the random values, the PKCE challenge and the token check as arguments, so the whole
  flow is tested at compile time against a fake provider through `Client.fromHandler`.
- Refresh tokens, userinfo and `client_secret_basic` are left for later.

## Roadmap to production

The minimal API above is designed so that everything below can be added without breaking existing code.

### Three layers

| Layer | What | How | Targets |
|---|---|---|---|
| **1. Portable middleware** | logic on requests and responses | `Middleware = Handler -> Handler` in forg | all targets the module and its dependencies support |
| **2. Host config** | what the host does best: TLS, HTTP/2, compression, limits, timeouts, shutdown | fields in `Config`, implemented in each `<target>.forg` | all targets Http supports |
| **3. Escape hatch** | things only one host has (ASP.NET middleware from NuGet, Node plugins) | `Http.serveOnDotnet` in `dotnet.forg`, `Http.serveOnNode` in `wasi.node.forg` | only that one host |

Rule: If it can be written as a pure `Handler -> Handler`, it goes in layer 1. If it needs sockets, TLS or
performance from the host, it goes in layer 2. If it exists on only one host, it goes in layer 3. Layer 1 can be
tested with `simulate` at compile time. The standard library never builds on layer 3.

```
import Http.Log;
import Http.Cors;

app = Api.handle |> Log.requests |> Cors.allow ["https://example.com"];   # layer 1, outermost last

main world::World =
  Http.serveWith { Http.defaults | port = 443, tls = Http.certFile "cert.pem" "key.pem",
                   maxBodyBytes = 1000000, compression = True } app world;      # layer 2
```

### Layer 3: host hooks

`Http.serveOnDotnet onBuilder onApp config handler` (only in `dotnet.forg`) is `serveWith` with two hooks:
`onBuilder :: WebApplicationBuilder -> World -> World` runs before `Build`, and `onApp :: IApplicationBuilder ->
World -> World` runs after forg's own middleware (compression, WebSockets) and before the handler. On Node,
`Http.serveOnNode onServer config handler` (only in `wasi.node.forg`) runs `onServer :: Server -> World -> World`
before `listen`. A program that uses one of them only builds for that host.

```
import dotnet "Microsoft.AspNetCore.Builder" where [ UsePathBaseExtensions.UsePathBase ];
import dotnet "Microsoft.AspNetCore.Http" where [ pure PathString.new :: String -> PathString ];

main world::World =
  Http.serveOnDotnet (b -> w -> w) (app -> UsePathBaseExtensions.UsePathBase app (PathString.new "/base") (_ -> w -> w))
    Http.defaults handler world;
```

- The hooks are plain effects, so anything that takes values works: middleware, config keys, services. ASP.NET
  APIs that configure through an `Action<TOptions>` callback still do not, because a forg `Action` callback runs as
  its own call that the host does not wait for (SPEC §9.2). That needs synchronous callbacks, which are left for
  when a program needs them.
- HTTP/3 is not reachable this way yet. With the slim builder, Kestrel did not pick up `Kestrel:Limits:*` keys set
  in `onBuilder` (tried with `MaxRequestHeaderCount`), so `Kestrel:EndpointDefaults:Protocols` most likely needs
  `ConfigureKestrel`, an `Action<KestrelServerOptions>` callback, and so synchronous callbacks too. It also needs
  `libmsquic` and TLS. Until then HTTP/3 stays out, also because Node has no QUIC server.

### Context is passed as arguments

Middleware that finds something, such as the logged-in user, a session or a request id, passes it on as a **typed
argument**. There is no `HttpContext.Items`:

```
Auth.bearer  :: (String -> Eff<Result<User, AuthError>>) -> (User -> Handler) -> Handler;   # import Http.Auth
Auth.allow   :: (User -> Bool) -> (User -> Handler) -> (User -> Handler);
Sessions.use :: Store -> (Session -> Handler) -> Handler;                                  # import Http.Sessions

routes req respond = match [req.method, ...req.path] [
  ["GET", "me"] -> Auth.bearer verify (user -> Http.pure (r -> HttpJson.ok 200 user)) req respond;
  …
];
```

HM checks the whole chain. A route that uses `user` without going through auth gives a type error.

### Where things go

| Feature | Layer | Module / field | Note |
|---|---|---|---|
| CORS, security headers, request id, error pages | 1 | `Http.Cors`, `Http.Secure`, `Http.RequestId`, `Http.Errors` | pure forg |
| Logging and access log | 1 | `Http.Log` | structured logging is a separate module (`Log`) |
| Bearer/JWT, API keys, Basic | 1 | `Http.Auth`, `Jwt` | signatures through `Crypto` |
| Cookies and sessions | 1 | `Http.Cookies`, `Http.Sessions` | storage via `Ref` or external storage |
| OIDC/OAuth login | 1 | `Http.Oidc` | code flow with PKCE in forg, tokens via `Jwt` and `Crypto` |
| Rate limiting | 1 | `Http.RateLimit` | `Ref` counter per key behind a `Store`. A distributed store later |
| Routing with parameters, 405, HEAD | 1 | `Http.Route` | optional. Pattern matching is the main way |
| JSON | – | `Json` + the bridge `HttpJson` | [Json](../Json/README.md) knows nothing about Http |
| Forms and multipart | 1 | `Http.Form` | |
| Health checks | 1 | ordinary routes | no separate module |
| OpenAPI | 1 | `Http.OpenApi` | can be derived from types at compile time, later |
| TLS, HTTP/2 | 2 | `Config.tls` | Kestrel or `node:http2`. h2c and HTTP/3 are deferred (see "Left out on purpose") |
| Compression | 2 | `Config.compression` | the host's own, for performance |
| Limits | 2 | `Config.maxBodyBytes` | enforced by the host and `readText` |
| Static files | 2 | `Http.Static.files :: Path -> Middleware` | portable API, implementation per target (sendfile, ETag) |
| Streaming and SSE | core | `Body = … \| Stream ((Bytes -> Effect) -> Effect)`, `Http.sse` | the body gets a `write` effect, not a lazy list (see "Streaming") |
| Binary bodies | core | `Body = … \| Bytes Bytes`, `Http.readBytes` | needs a `Bytes` type in the core |
| WebSockets | core | `Http.webSocket :: (Socket -> Effect) -> Handler`, `Http.WebSocket` | `receive` is an effect, not a lazy list (see "WebSockets") |
| Config and secrets | – | `Env.get` | general standard library, not Http |
| Metrics and tracing | 3, later 1 | `Http.serveOnDotnet` hooks (OpenTelemetry) | a portable `Telemetry` module when the need arises |

**Left out on purpose:**
- **ASP.NET DI** (`IServiceCollection`). In forg, dependencies are passed as arguments or modules, and functors and
  implicits are used to swap them out in tests. A DI container does nothing here that the language does not already do.
- **ASP.NET Identity**, a ready-made user system on EF Core. It ties the app to .NET and a specific database setup.
  Users and passwords are instead built from `Http.Auth`, `Crypto` (password hashing) and the app's own storage.
- **`Http.requests` as a lazy list** (SPEC §7.1) next to `serve`. A lazy list cannot be filled by effects (see
  "Streaming"), and `serve` already gives each request its own call with its own World.
- **h2c and HTTP/3 for now.** Browsers only use HTTP/2 over TLS, so h2c is only for proxies and clients with prior
  knowledge, and it waits until a program needs it. HTTP/3 needs `libmsquic` for Kestrel, and Node 24 has no QUIC
  server, so a portable `Config` field would break the rule that every layer-2 field works on every host.
- **WebSockets over HTTP/2 on Node** (RFC 8441). Browsers open a separate HTTP/1.1 connection for a WebSocket when the
  server does not offer it, and that works over TLS today. Kestrel accepts them by itself.

### On wasmtime

`forgc build server.forg --target wasm --component --p3` gives a component that exports `wasi:http/handler`, and
`wasmtime serve -S p3,cli --dir . server.wasm` runs it. The host owns the listener, so this host is different from
the other two, and the rule that every layer-2 field works on every host has this exception:

- **`Config`:** `timeout` and `maxBodyBytes` work. `port`, `address`, `tls`, `shutdownTimeout`, `compression` and
  `compressionOverTls` are ignored; `wasmtime serve --addr` and whatever stands in front of it decide them.
- **State:** `main` runs once per instance, at its first request, and wasmtime keeps an instance for a limited number
  of requests (128 by default) and starts others when requests come at the same time. A `Ref` made in `main` is
  therefore shared by some requests, not by all. Keep state that has to last outside the program.
- **Bodies:** a request's body is read whole before the handler runs. A `Stream` and server-sent events go out
  chunk by chunk, but a write waits until the host has taken the chunk, so the request's timeout cannot fire while
  a slow client takes one. `FromFile` and `FilePart` read the file into memory.
- **Files:** `Http.Static` works for the folders wasmtime was given with `--dir`. A header the host forbids in a
  response (`Connection`, `Transfer-Encoding`, `Keep-Alive` and the like) is left out; the others are sent.
- **`Http.Client`** sends through `wasi:http`, also from a program that is not a server
  (`wasmtime run -S p3,http`). The url has to be absolute, redirects are not followed, and while a request is out
  nothing else of the incoming request runs, so its `timeout` cannot fire. A failure is a `ConnectError` with the
  host's name for it, such as `connection-refused` or `DNS-error`.
- **Not there:** WebSockets (`wasi:http` has no upgrade; `Http.webSocket` answers 426) and `Crypto`.

### Rules that keep the API stable

- **No record literals for `Request`, `Response` or `Config` in user code.** Use helpers (`text`,
  `withHeader`, `{ Http.defaults | … }`), so new fields can be added without breaking anything. When abstract types
  arrive, the types become abstract in `HttpSig`, and the compiler enforces the rule.
- **`Body` and `Config` are only extended** with new constructors and fields. Existing ones do not change.
- **Each new field in layer 2** must have an implementation in all target files and a test in `tests.forg` before it
  is released. This is what keeps `dotnet` and `node` the same.

## Open questions

- The syntax `import js "…" as Name`.
- On wasmtime: writes and outgoing requests that do not hold up a request's timers, and several requests at once
  in one instance.
