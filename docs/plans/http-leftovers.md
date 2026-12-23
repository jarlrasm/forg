# Http leftovers

Status: decided (see "Decisions" at the end). Sizes: **S** is one small commit, **M** is about one session, **L** is several
sessions. "Core" means a built-in in `compiler/Prelude.forg` together with its runtimes. "Runtime" means
`src/Forg.Runtime` (C#) or `compiler/WasmRuntime.forg` / `WasmHost.forg`. Only one forg session runs at a time
(memory), so the order is a sequence, not lanes.

## Facts the plan rests on

- `Bytes` is a `byte[]` wrapper on .NET (`src/Forg.Runtime/Values.cs:111`) and a GC i8 array in a `<bytes>` record on
  wasm (`compiler/WasmRuntime.forg:850`). The only builtins are `length`, `get`, `toList` and `fromList`
  (`compiler/Prelude.forg:46-49`). There is no `slice`, `concat` or UTF-8 conversion.
- Interop has no Bytes mapping. On .NET, `byte[]` maps to `MList MInt` (`compiler/DotNet.forg:394`) and is converted
  element by element in `Interop.cs` (`ToNet` :202, `FromNet` :239). On JS, `describeJs` (`compiler/Check.forg:1695`)
  has no Bytes descriptor, so `lib/Http/wasi.node.forg` goes through `Array.from` / `Buffer.from(list)`.
- `Interop.cs`'s `FromNetConverter` is chosen from the **.NET** type, and the F# compiler shares the same runtime. So
  `byte[] → Bytes` must be requested by a flag in the member spec, not decided from the runtime type, or F#-built
  programs would break.
- Callbacks (`src/Forg.Runtime/Callbacks.cs`): a `Task` return starts a call that is awaited, and `void` goes to
  `RunDetached` (fire and forget, :84). No callback form runs synchronously, and JS callbacks always return promises.
- There is no wall clock: only `Time.sleep` and `Call.timeout`. There are no hash or HMAC builtins. Crypto exists only
  as ad-hoc imports in the Http target files. No HTTP client exists anywhere in `lib/`.
- The Int type has no bitwise builtins, so SHA-256 or RSA in pure forg is not realistic. Crypto goes to the host.
- `FileStat.modified` is `DateTime.Ticks` on .NET (`dotnet.forg:126`) and Unix milliseconds on Node
  (`wasi.node.forg:129`). The units differ, which only matters for the ETag today but matters for `Last-Modified`.
- Node 24 (installed: v24.23) has no `node:quic` (`ERR_UNKNOWN_BUILTIN_MODULE`). Its `node:http2` supports
  `enableConnectProtocol` (RFC 8441).
- The add-builtin skill (`.claude/skills/add-builtin/SKILL.md`) still lists the types in `src/Forg.Types/Prelude.fs`,
  and `compiler/Prelude.forg` is regenerated from it (`GeneratedForg`). A new core builtin therefore still touches
  the F# type list even though new *features* go into forgc only. `BuiltinLists` checks that the lists agree.
- Http tests: compile-time `test`s in each `lib/Http/*.forg` module, plus `tests/servers/http.forg` run by
  `Servers` (F# build, .NET) and `ForgcServers` (forgc, .NET and Node) in `tests/Forg.Tests/Tests.fs`.

## Order at a glance

| # | Piece | Size | Needs | Compiler/runtime work |
|---|---|---|---|---|
| 1 | Static: ranges and `Last-Modified` | M | – | no (library only) |
| 2 | Node HTTP/2 shutdown closes sessions | S | – | no |
| 3 | Compression over TLS (opt-in) | S | – | `Forg.Runtime` helper |
| 4 | Close `Http.requests` and other doc-only items | S | – | no |
| 5 | Core `Bytes` basics | S–M | – | core builtins |
| 6 | `Bytes` ↔ `byte[]` / `Uint8Array` in interop (+ F# decision) | M | 5 helps | forgc + runtime |
| 7 | Core `Time.now` | S | – | core builtin |
| 8 | `Crypto` library | M | 5, 6 | `Forg.Runtime` helper |
| 9 | `Http.Client` | M–L | 6 | `Forg.Runtime` helper |
| 10 | `Jwt` and `Auth.bearer` with JWTs | S–M | 5, 7, 8 | no |
| 11 | `Http.Oidc` | L | 7, 8, 9, 10, Sessions | no |
| 12 | Layer 3: `Http.Dotnet` / `Http.Node` hooks | S–M | – | no (maybe later: synchronous callbacks) |
| 13 | `Config.protocols`: h2c | S | – | no |
| 14 | HTTP/3 | S (docs) | 12 | no; deferred as a portable field |
| 15 | HTTP/2 WebSockets on Node (RFC 8441) | M | – | no |
| 16 | Smaller middleware: `RequestId`, error pages, binary multipart parts, RateLimit store | S each | 5 for multipart | no |
| 17 | Deferred: `Http.OpenApi`, `Telemetry`, distributed `RateLimit` | L | 9, 7, 16 | OpenApi maybe |

Why this order: 1–4 are independent wins with no core changes. 5–7 are the core prerequisites, and they come before
8–11 so those libraries are written once against `Bytes` instead of `List<Int>`. 12–15 are host features that few
programs need. 17 waits for its prerequisites and for a real need.

Dependency graph: `5 → 8, 10, 16(multipart)`; `6 → 8, 9` (strongly recommended, otherwise they are rewritten);
`7 → 10 → 11`; `8 → 10 → 11`; `9 → 11, 17(Telemetry export)`; `12 → 14`.

---

## 1. `Http.Static`: range requests and `Last-Modified` — M, library only

**Decide now**
- Single range only? Recommended: yes. A multi-range request gets the whole file as 200, which RFC 9110 allows.
  `multipart/byteranges` is not worth it.
- New `Body` constructor name: `FilePart String Int Int` (path, start, length)? `Body` may only be extended, so
  `FromFile` stays.
- Is it acceptable that ETags on .NET change once (ticks → ms)? Recommended: yes.

**Approach**
- Unify `FileStat.modified` to Unix milliseconds. Node already uses ms. .NET uses
  `(ticks - 621355968000000000) / 10000` in `fileStat`.
- Add pure helpers in `module.forg`: `httpDate :: Int -> String` (IMF-fixdate from Unix ms, civil-from-days) and
  `parseHttpDate :: String -> Maybe<Int>`. Compare at second precision.
- `Static.fileResponse` adds `Last-Modified` and `Accept-Ranges: bytes`. A matching `If-Modified-Since` gives 304, but
  only when there is no `If-None-Match` (RFC 9110 precedence).
- `Range: bytes=a-b`, `a-` or `-n` gives 206 with `Content-Range: bytes a-b/size` and body `FilePart`. An
  unsatisfiable range gives 416 with `Content-Range: bytes */size`. `If-Range` (ETag or date) that does not match
  gives the full 200. HEAD gives the same headers with no body.
- Hosts write `FilePart`:
  - .NET: `SendFileAsync(response, path, offset, count, token)`, the overload with `long?` count. Check how `long?`
    maps (`Maybe<Int>` or `Int`).
  - Node: `fs.createReadStream(path, { start, end })`, with the options object from `JSON.parse` as for
    `brotliOptions`.
- Compression: `encodingFor` gives `Nothing` for `FilePart` and for status 206. Check that ASP.NET Core's
  `ResponseCompression` skips responses that have `Content-Range`. If it does not, the library has to switch it off
  for those responses.
- Every `match resp.body` must handle `FilePart`: `bodyLength`, `writeBody`, `simulate`, `chunks` and Log/Route HEAD
  handling. The exhaustiveness check finds them.

**Files:** `lib/Http/module.forg` (Body, `httpDate`, `encodingFor`), `lib/Http/Static.forg`, `lib/Http/dotnet.forg`,
`lib/Http/wasi.node.forg`, `lib/Http/README.md`, SPEC §15 Http deviations.

**Tests**
- Compile-time in `Static.forg`: 206 for each range form, 416, `If-Range` mismatch → 200, `If-Modified-Since` → 304,
  ETag beats the date, and multi-range → 200.
- Compile-time in `module.forg`: `httpDate` known values (epoch, 1994-11-06 08:49:37, a leap day) and that
  `parseHttpDate` gives back what `httpDate` writes.
- `tests/servers/http.forg` with `ForgcServers`: a 206 for `bytes=1-2` of a file in `tests/servers/public/`, with the
  right bytes and `Content-Range`, on .NET and Node. Also a 416.

## 2. Node HTTP/2 shutdown — S, library only

**Decide now:** none. This is a bug-level leftover: after `shutdownTimeout` the HTTP/2 server only cancels the call,
and open connections stay open.

**Approach:** in `wasi.node.forg`, listen for `session` on the secure server and keep the sessions in a `Ref` (removed
on `close`). In `closeAll`, for `CertFile`, call `session.destroy()` on each one, then `Call.cancel`.

**Done differently:** HTTP/1.1 connections on the TLS port (`allowHTTP1`) have no HTTP/2 session and stayed open too,
so the server keeps the TLS sockets from `secureConnection` instead and destroys those. The test holds one HTTP/2 and
one HTTP/1.1 request.

**Files:** `lib/Http/wasi.node.forg`, README (TLS paragraph).

**Tests:** a `ForgcServers` Node test that holds an HTTP/2 connection open across SIGTERM and checks that the process
exits within `shutdownTimeout` plus a margin.

## 3. Compression over TLS — S, `Forg.Runtime` helper

**Decide now**
- Support it at all? Recommended: yes, **opt-in, off by default**, with a BREACH warning in the README. It matters for
  servers that put no secrets next to attacker-controlled text (static sites, public APIs).
- The field: `Config.compressionOverTls :: Bool`, default `False`. `Config` may only be extended, so `compression`
  stays a `Bool`.

**Approach**
- Do **not** change the callback rule for this. A synchronous `Action<T>` would mean running a World graph to the end
  on the host's thread, with an error if it waits. That is a runtime design change (see 12) and is not needed here.
- Add a static C# helper in `Forg.Runtime` (for example `ResponseCompressionSetup.Add(IServiceCollection services,
  bool enableForHttps)`). It calls `AddResponseCompression(o => o.EnableForHttps = …)` itself. `dotnet.forg` calls it
  instead of `AddResponseCompression`.
- In `module.forg`, `encodingFor` uses `cfg.compression && (tls == NoTls || cfg.compressionOverTls)`, so Node follows
  automatically.

**Files:** `src/Forg.Runtime/` (new small file next to `WebSockets.cs`), `lib/Http/dotnet.forg`, `lib/Http/module.forg`,
README (Compression), SPEC §15 (the `Forg.Runtime` helper list).

**Tests**
- Compile-time `encodingFor` cases with TLS on and off.
- `tests/servers/http.forg` on the TLS port (18767): `Accept-Encoding: br` gives `Content-Encoding: br` only when the
  field is on. The test server has to turn it on for the TLS port.

## 4. Doc-only items — S

**Decide now**
- `Http.requests` as a lazy list (open question): recommended **no**. It has the same problem as streams. A lazy list
  cannot be fed by effects, and `serve` with a handler already gives each request its own call. The open question
  becomes a "left out on purpose" entry.
- The roadmap sketch `Auth.require :: Role -> …` differs from what exists (`Auth.allow check next`). Recommended: fix
  the sketch to `Auth.allow`.
- The roadmap row "TLS, HTTP/2, HTTP/3 → `Config.protocols`": rewrite it to point at 13 and 14.

**Files:** `lib/Http/README.md` (open questions, roadmap table, "left out on purpose").

**Tests:** none.

## 5. Core `Bytes` basics — S–M, core builtins

**Decide now**
- The set: `Bytes.empty`, `Bytes.slice :: Int -> Int -> Bytes -> Bytes`, `Bytes.concat :: List<Bytes> -> Bytes`,
  `Bytes.fromString :: String -> Bytes` (UTF-8) and `Bytes.toString :: Bytes -> Maybe<String>` (Nothing on invalid
  UTF-8)? Or should `toString` be lossy with U+FFFD, as Json does for lone surrogates? Recommended: `Maybe`, plus
  `Bytes.toStringLossy`.
- Should base64/base64url and hex also be core builtins (fast on hosts), or pure forg in a library? Recommended: pure
  forg in `lib/Crypto/module.forg` at first. `Auth.forg` already has a base64 decoder to move there. Make them
  builtins only if profiling asks for it.

**Approach:** follow the add-builtin skill. Add types in `src/Forg.Types/Prelude.fs` and regenerate
`compiler/Prelude.forg`. Implement them in `Builtins.cs` (.NET, shared by both compilers), in `compiler/Eval.forg`
(the evaluator, so compile-time tests work), and in `compiler/WasmRuntime.forg` (on the i8 array, `array.copy`).
Skip the F# wasm backend. Its exception goes into `BuiltinLists` (see 6/7 for the F# decision).

**Files:** `src/Forg.Types/Prelude.fs`, `compiler/Prelude.forg`, `src/Forg.Runtime/Builtins.cs`, `compiler/Eval.forg`,
`compiler/WasmRuntime.forg`, SPEC §9.1 and the milestone list, `tests/programs/bytes.forg` with `.out`.

**Tests:** compile-time `test`s (slice bounds, concat, a UTF-8 round trip with non-ASCII, invalid UTF-8 → `Nothing`).
A program test run on .NET and wasm. Then switch `Http.framed` / `encodeFrame` and `Form` to use `slice`/`concat`
where that is simpler, which the existing WebSocket and Form tests cover.

## 6. `Bytes` in interop — M, forgc + runtime

**Decide now**
- An unannotated `byte[]` maps to `Bytes` from now on, and an explicit `List<Int>` annotation keeps working for a
  while. Or is it a hard switch? Recommended: `Bytes` by default and accept both annotations. The annotation is
  checked against the mapping anyway, so allowing `List<Int>` is one extra case.
- Copying: copy at the boundary in both directions (`Array.Copy` / one `Uint8Array.set`). A .NET or JS callee may
  mutate an array (`Stream.ReadAsync`), and forg values are immutable. It is still a memcpy instead of a boxed list.
  Recommended: copy.
- **Item 7 of the request, the F# compiler:** is it fine that the F# wasm backend has no `Bytes` and that `Servers`
  only runs F#'s .NET build? Recommended: **yes**. Furthermore, when this piece switches `lib/Http`'s annotations to
  `Bytes`, the F# compiler cannot build `lib/Http` any more (its `byte[]` mapping is `List<Int>`). At that point the
  F# `Servers` class is retired, and `ForgcServers` covers .NET and Node. Teaching F# the mapping is work on a
  compiler that is being retired.

**Approach**
- .NET at compile time: add `MBytes` to `DotNet.Mapped` (`compiler/DotNet.forg:370`). In `mapDirected` (:394), map
  `SzArray System.Byte` to `MBytes` before the generic array rule. In `Check.forg` `netType` (:1748), map `MBytes`
  to `Bytes`. Also accept a `List<Int>` annotation.
- .NET spec: add a flag to the spec string (`DotNet.spec`, `DotNet.forg:716`) per position that is `Bytes`, for
  example `y<k>` or a per-position letter.
- .NET at run time: `Interop.cs` `ToNetConverter` (:167): a forg `Bytes` value going to `byte[]` gives a copy of
  `.Data`. This is unambiguous from the value, so F# programs are unaffected. `FromNetConverter` (:187): wrap a
  `byte[]` into `new Bytes(copy)` only when the spec flag says so. Without the flag the result stays a list, which
  keeps F#-built programs working. `Callbacks.cs` uses `FromNet`, so callback parameters need the same flag.
- JS: a `"y"` descriptor in `describeJs` (`Check.forg:1695`). In the glue (`WasmHost.forg:5`), `toJs('y')` copies
  the forg i8 array into the scratch area and returns `Uint8Array.from(view)`, which a Node `Buffer` accepts.
  `toForg('y')` writes `x` (any `ArrayBufferView`/`ArrayBuffer`) into scratch and calls a new export. The new exports
  in `WasmRuntime.forg` (next to `jsStrIn`/`jsStrOut`, :336 and :546) are `forg_bytes_in(n)` / `forg_bytes_out(v)`
  and make a `<bytes>` record from scratch, in the same way as strings. `forg_scratch` already grows the memory.
- Libraries:
  - `lib/Http/dotnet.forg`: `MemoryStream.ToArray :: … -> Bytes`, `Stream.WriteAsync :: Stream -> Bytes -> …`, and
    the WebSocket helper members.
  - `lib/Http/wasi.node.forg`: `Buffer` members become `Bytes` where a `Buffer` is only passed through. This removes
    `ArrayClass.from` and `BufferClass.from`.
- Optional, as its own commit: `File.writeBytes :: String -> Bytes -> …` and `Float.toBytes`. These are breaking
  builtin changes, so they need a separate decision.

**Files:** `compiler/DotNet.forg`, `compiler/Check.forg`, `compiler/WasmCodegen.forg` (spec parsing, if the spec
shape changes), `compiler/WasmHost.forg`, `compiler/WasmRuntime.forg`, `src/Forg.Runtime/Interop.cs`,
`src/Forg.Runtime/Callbacks.cs`, `lib/Http/dotnet.forg`, `lib/Http/wasi.node.forg`, `tests/Forg.Tests/Tests.fs` (retire
`Servers`), SPEC §9.2 (boundary types), §9.7 and §15. README: remove the "copied through a `List<Int>`" note.

**Tests**
- A new interop program for .NET: `Convert.ToBase64String(byte[])`, `Encoding.UTF8.GetBytes` and a `byte[]` callback
  parameter.
- The same for Node: `Buffer.from`, `crypto.createHash().update(bytes).digest()`, which can also extend
  `tests/node/jsimport.forg` and its golden file.
- An error test for an annotation that is neither `Bytes` nor `List<Int>`.
- The existing binary-body and WebSocket server tests on both hosts must pass unchanged.
- A rough timing check (not a test): posting 10 MB to `readBytes` before and after, noted in the commit message.

## 7. Core `Time.now` — S, core builtin

**Decide now**
- Signature: `Time.now :: (Int -> World -> World) -> World -> World`, Unix milliseconds. Should there also be a
  monotonic `Time.monotonic` for durations (Telemetry, Log)? Recommended: add both now. They are the same work.
- What does a simulation give? Recommended: a simulated clock that starts at 0 and that `Time.sleep` moves forward,
  so `Http.simulate` and `simulateValue` are deterministic. `exp`/`nbf` tests then use explicit `now` values anyway
  (see 10).

**Approach:** follow the add-builtin skill. .NET: `DateTimeOffset.UtcNow.ToUnixTimeMilliseconds` and `Stopwatch`.
Wasm: WASI `clock_time_get` with the realtime and monotonic clocks, which works on wasmtime and Node. Browser:
`Date.now()` / `performance.now()`. Add a new simulation `Event` in `Simulation.cs`, in the `events` list in `Check.fs`
and in `eventCtors` in `compiler/Check.forg`.

**Files:** `src/Forg.Types/Prelude.fs`, `compiler/Prelude.forg`, `src/Forg.Runtime/Builtins.cs`,
`src/Forg.Runtime/Simulation.cs`, `compiler/Eval.forg`, `compiler/WasmRuntime.forg`, `compiler/WasmDom.forg`
(browser), `compiler/Check.forg`, `src/Forg.Types/Check.fs`, SPEC §9.1 / §15.

**Tests**
- A program that prints whether `now > 1700000000000` and whether `monotonic` does not go down, on .NET, wasmtime and
  Node.
- A compile-time `test` that `simulateValue` gives 0 and then 0 plus the sleep.

## 8. `Crypto` library — M, `Forg.Runtime` helper

**Decide now**
- Where: `lib/Crypto/` (`module.forg` + `dotnet.forg` + `wasi.node.forg`, a `browser.forg` with SubtleCrypto later).
  It is separate from Http because JWTs, password hashing and signing are not only for Http. Recommended: yes.
- Effects or `pure` imports? Recommended: **effects** (`Eff<Bytes>`). The browser's SubtleCrypto is async only, and
  compile-time evaluation of host imports is not available in forgc. The pure parts (base64url, hex,
  `constantTimeEquals`, JWK field parsing) are pure forg in `module.forg`.
- Scope of the first version: SHA-256, HMAC-SHA256, random bytes, RS256 and ES256 verification from JWK fields,
  PBKDF2-SHA256 for passwords? Recommended: yes. Signing (RS256/ES256) and Argon2 are left out. Argon2 is in neither
  host's standard library, and signing is not needed for OIDC as a client.

**API (`CryptoSig`)**
```
Key       = type | RsaKey Bytes Bytes | EcKey String Bytes Bytes;
Algorithm = type | RS256 | ES256;
randomBytes   :: Int -> Eff<Bytes>;
sha256        :: Bytes -> Eff<Bytes>;
hmacSha256    :: Bytes -> Bytes -> Eff<Bytes>;
verify        :: Algorithm -> Key -> Bytes -> Bytes -> Eff<Bool>;
pbkdf2        :: Bytes -> Bytes -> Int -> Int -> Eff<Bytes>;
hashPassword  :: String -> Eff<String>;
checkPassword :: String -> String -> Eff<Bool>;
```
`RsaKey n e` and `EcKey crv x y` hold the JWK fields. `hmacSha256 key data`, `verify alg key data signature`,
`pbkdf2 password salt iterations length`. `hashPassword` gives a PHC-style string with the salt and iteration count.
Pure forg in `module.forg`: `base64Url`, `fromBase64Url`, `base64`, `fromBase64`, `hex` and `constantTimeEquals`.

**Approach**
- .NET: `SHA256.HashData`, `HMACSHA256.HashData`, `RandomNumberGenerator.GetBytes` and
  `Rfc2898DeriveBytes.Pbkdf2`. Verification goes through a small `Forg.Runtime` helper (`Signatures.VerifyRs256(n,
  e, data, sig)` and `VerifyEs256(crv, x, y, data, sig)`), because building `RSAParameters`/`ECParameters` structs
  through interop is awkward. ES256 uses `DSASignatureFormat.IeeeP1363FixedFieldConcatenation`, the JWS form.
- Node: `crypto.createHash`, `createHmac`, `randomBytes` and `crypto.createPublicKey({ key: jwk, format: "jwk" })`
  with the JWK made from the fields. Then `crypto.verify("sha256", data, { key, dsaEncoding: "ieee-p1363" }, sig)`.
  PBKDF2 uses `crypto.subtle.deriveBits` (a promise, not on the event loop) rather than `pbkdf2Sync`.
- Move the base64 decoder from `Http/Auth.forg` to `Crypto` and make `Auth` import it. `Http` then depends on `Crypto`,
  whose targets are a superset, so Http's targets do not change.

**Files:** `lib/Crypto/{module,dotnet,wasi.node}.forg`, `lib/Crypto/README.md`, `src/Forg.Runtime/Signatures.cs`,
`lib/Http/Auth.forg`, `lib/README.md` (library table), SPEC §15.

**Tests**
- Compile-time: base64url and hex vectors (RFC 4648), `constantTimeEquals`.
- A program `tests/programs/crypto.forg` (or a `lib/Crypto/tests.forg` run per target) on .NET and Node. It covers
  SHA-256 of "abc", HMAC RFC 4231 case 2, RS256 with the RFC 7515 A.2 key and signature, and ES256 with RFC 7515 A.3.
  It checks that a flipped byte gives `False`, PBKDF2 against RFC 7914 §11 (SHA-256 vectors), and a `hashPassword`
  round trip.

## 9. `Http.Client` — M–L, `Forg.Runtime` helper

**Decide now**
- Where: `lib/Http/Client/` reuses `Http.Header`, `Body` and `Response`, and only supports Http's targets (.NET,
  Node). The other option is a separate `lib/HttpClient` with its own types, which can get a browser `fetch` target.
  Recommended: `Http.Client` now. A browser target would first need `lib/Http/module.forg` to be importable on
  `browser`, which is a separate step.
- Whole bodies only in v1, or streaming response bodies too? Recommended: whole bodies plus `maxBytes`. Streaming
  comes later as an effect, like `Http.stream`.
- Redirects followed by default? Recommended: no for OIDC (the token endpoint must not redirect), with an option.

**API**
```
Client        = type send::(ClientRequest -> Eff<Result<Response, ClientError>>);
ClientRequest = type method::String, url::String, headers::List<Header>, body::Body;
ClientError   = type | ConnectError String | TooLarge Int | InvalidUrl String;
start       :: ClientConfig -> (Client -> World -> World) -> World -> World;
fromHandler :: Http.Handler -> Client;
```
`start` makes one shared host client, and `fromHandler` makes an in-process one for tests. Helpers: `get`, `post`,
`postForm`, `withHeader` and `readText`, plus `readJson` through `HttpJson`.

**Approach**
- `fromHandler` runs a `Handler` in the same way `Http.simulate` does. It turns `ClientRequest` into a
  `Request` (with `readBody` from the body) and gives the `Response`. This makes OIDC testable at compile time against a
  fake provider.
- .NET: one `HttpClient` per `start`. A `Forg.Runtime` helper `HttpExchange.SendAsync(client, method, url, names[],
  values[], body byte[] | null, maxBytes)` returns a flat `ClientResponse` (status `int`, header names and values as
  `string[]`, body `byte[]`). It puts `Content-Type` on the content and merges `Headers` and `Content.Headers`. This
  avoids mapping `HttpStatusCode`, `HttpHeaders` and `HttpContent` through interop.
- Node: `globalThis.fetch`, with the init object made by `Object.fromEntries`, body as `Bytes` (with 6). The answer
  is `status`, `Array.from(headers.entries())` and `new Uint8Array(await arrayBuffer())`. `redirect: "manual"` by
  default.
- Timeouts: `Call.timeout` already cancels the forg call. Cancelling the request on the wire (CancellationToken /
  AbortController) is a follow-up.

**Files:** `lib/Http/Client/{module,dotnet,wasi.node}.forg`, `src/Forg.Runtime/HttpExchange.cs`, `lib/Http/README.md`
(roadmap row "HTTP client"), SPEC §15.

**Tests**
- Compile-time with `fromHandler`: GET/POST round trip, headers, form encoding, status passed through, `TooLarge`.
- `tests/servers/http.forg` gets a route `/proxy` that calls the same server's `/echo` with `Http.Client` and
  answers with what it got. Run on .NET and Node with `ForgcServers`. Also a connection-refused case → `ConnectError`.

## 10. `Jwt` and JWTs in `Http.Auth` — S–M, library only

**Decide now**
- Where: `lib/Jwt.forg` (imports Crypto and Json, supports their intersection). Recommended: yes. JWTs are not
  Http-only.
- Allowed algorithms are always given by the caller, and `alg: none` is never accepted. Recommended: yes.
- Clock skew default of 60 s? Recommended: yes, configurable.

**Approach:** split the token, decode it with base64url and parse the header and claims with `Json`. Pick the key by
`kid` from a `List<Jwk>` and check the signature with `Crypto.verify` (RS256/ES256) or with HMAC plus
`constantTimeEquals` (HS256). Then check `exp`, `nbf`, `iss` and `aud` against `now` (passed in, from `Time.now`
in production). `Jwt.parseJwks :: String -> Result<List<Jwk>, JwtError>`. `Jwt.bearer keys checks` gives the
`verify` effect that `Auth.bearer` takes.

**Files:** `lib/Jwt.forg`, `lib/Http/Auth.forg` (only an example or a thin adapter), READMEs.

**Tests**
- Compile-time with an HS256 token whose HMAC is injected as a fake, and pure claim checks (expired, not yet valid,
  wrong audience, `alg: none`, unknown `kid`).
- The RFC 7515 RS256/ES256 tokens on .NET and Node in the program test from 8.

## 11. `Http.Oidc` — L, library only

**Decide now**
- Flow: authorization code with PKCE (S256), `state` and `nonce` kept in the session, and `client_secret_basic` or
  `client_secret_post`. Recommended: yes. Implicit and hybrid flows are left out.
- Refresh tokens, `end_session_endpoint` logout and userinfo in v1? Recommended: logout yes (small), refresh and
  userinfo later.
- What the handler gets: the ID-token claims as a record (`sub`, `email`, `name`, plus the raw claims as a `Json.Value`)
  as a typed argument, like `Auth`.

**Approach**
- `Oidc.start client crypto config k` fetches `/.well-known/openid-configuration` and the JWKS with `Http.Client`. It
  caches them in a `Ref` and fetches the JWKS again on an unknown `kid`, at most once per minute.
- `Oidc.login` stores the state, nonce, PKCE verifier and return path in the session (`Http.Sessions`) and redirects
  with 302 to `authorization_endpoint`.
- `Oidc.callback` checks `state`, posts the code to `token_endpoint` (`Form.encode`) and checks the `id_token` with
  `Jwt` (iss = issuer, aud = client id, exp/nbf with `Time.now`, nonce). It saves the user in the session and
  redirects back.
- `Oidc.require oidc (user -> handler)` redirects to login when there is no user.
- Dependencies are passed in (`Client`, the `verify` from `Crypto`/`Jwt`), so compile-time tests can use fakes.

**Files:** `lib/Http/Oidc.forg`, `lib/Http/README.md` (replace "Deferred: OIDC"), SPEC §15.

**Tests**
- Compile-time with `Client.fromHandler` and a fake provider handler: the redirect has the right parameters, a bad
  `state` gives 400, a token response with a wrong nonce or aud gives 401, and the happy path sets the session.
  Signature checks are faked here.
- End to end in `tests/Forg.Tests` (`ForgcServers`, .NET and Node): the C# test hosts a tiny provider (Kestrel on
  another port) that signs ID tokens with an RSA key it makes. A `tests/servers/oidc.forg` app is configured against
  it, and an `HttpClient` with a cookie container walks login → provider → callback → protected page.

## 12. Layer 3: `Http.Dotnet` and `Http.Node` hooks — S–M, library only (maybe runtime later)

**Decide now**
- The shape: `Http.Dotnet.serveWith :: Hooks -> Config -> Handler -> World -> World`, with
  `Hooks = type builder::(WebApplicationBuilder -> World -> World), app::(WebApplication -> World -> World)`, which
  run before `Build` and before `Run`. On Node, `Http.Node.serveWith` uses `server::(Server -> World -> World)` before
  `listen`. Recommended: yes. They are hooks, not a replacement for `serveWith`.
- Synchronous callbacks: many ASP.NET APIs configure through `Action<TOptions>` (`AddOpenTelemetry(b => …)`,
  `Configure<KestrelServerOptions>`), and those still do not work. Should the runtime get a synchronous callback form
  now, or only when a real program needs it? Recommended: **later**. The hooks cover config keys and middleware that
  take values. The synchronous form would run a World graph to the end on the calling thread and fail if it waits on
  a `Task`. It needs a SPEC §9.2 rule and changes in `Callbacks.cs` and forgc's `callbackType` (`DotNet.forg:436`).

**Approach:** move the bodies of `serveWith` in both target files into private functions with hooks. The public
`serveWith` passes hooks that do nothing. Each submodule (`Dotnet`, `Node`) lives in its target file, so a program
that uses it is locked to that host (SPEC §9.6).

**Files:** `lib/Http/dotnet.forg`, `lib/Http/wasi.node.forg`, README ("Three layers"), SPEC §15.

**Tests:** `tests/servers/` programs per host. On .NET an `app` hook with `UsePathBase "/base"` (`/base/x` reaches the
handler as `["x"]`). On Node a `server` hook that sets `server.headersTimeout` and is visible through a route that
reads it back, or prints on `connection`. Plus an error test that `Http.Dotnet` on Node gives `NOT ON THIS TARGET`.

## 13. `Config.protocols`: h2c — S, library only

**Decide now:** is h2c worth a field? It is only useful behind proxies or for gRPC-style clients with prior knowledge.
Browsers never use it. Recommended: **defer until something needs it**. If it is built:
`Protocols = type | Http1And2 | Http2Only`, default `Http1And2`.

**Approach**
- .NET: `Kestrel:EndpointDefaults:Protocols` = `Http2` through `ConfigurationManager.set_Item`, as TLS does.
- Node: `http2.createServer` without TLS. It has no HTTP/1.1 and no `upgrade` event, so WebSockets give 426, which is
  documented.
- With TLS, `Http2Only` sets `allowHTTP1 = false` / `Http2`.

**Files:** `lib/Http/module.forg`, both target files, README.

**Tests:** a server test with a .NET `HttpClient` using `HttpVersion.Version20` and
`HttpVersionPolicy.RequestVersionExact` over `http://` on both hosts.

## 14. HTTP/3 — deferred as a portable field; S as a .NET-only example

**Decide now:** keep it out of `Config` until Node has a stable QUIC server (not in Node 24, checked)? Recommended:
yes. The rule that every layer-2 field works on every host would otherwise break.

**Approach:** once 12 exists, add a README example. A builder hook sets `Kestrel:EndpointDefaults:Protocols =
Http1AndHttp2AndHttp3` with TLS. It needs `libmsquic` on Linux, and Kestrel adds `Alt-Svc` itself. Check this by
hand, because CI has no `libmsquic`.

**Files:** `lib/Http/README.md`.

**Tests:** none automatic. A manual check with `curl --http3` is noted in the commit.

## 15. HTTP/2 WebSockets on Node (RFC 8441) — M, library only

**Decide now:** worth doing? Browsers that find no `SETTINGS_ENABLE_CONNECT_PROTOCOL` open a separate HTTP/1.1
connection for the WebSocket, which already works over TLS. Recommended: **low priority**, and only on request.

**Approach**
- Create the secure server with `settings: { enableConnectProtocol: true }`. Handle `CONNECT` with
  `:protocol = websocket`. Check whether the compatibility API delivers it as a `request` with method `CONNECT` or
  only on `stream`.
- Answer `:status 200` with no `Sec-WebSocket-Accept`, then run the existing `framed` over the HTTP/2 stream (a
  duplex), using the same `readChunk` and write path as on a socket.

**Files:** `lib/Http/wasi.node.forg`, README (WebSockets).

**Tests:** a C# `ClientWebSocket` with `HttpVersion = 2.0` and `RequestVersionExact` against the Node TLS port (18767)
sends and receives text and binary. The same test against .NET already passes.

## 16. Smaller middleware — S each, library only

**Decide now:** which of these are wanted? All are roadmap rows or README notes that are not done.
- **`Http.RequestId`** (roadmap: "request id"): keeps an incoming `X-Request-Id` or makes one with `Http.randomToken`,
  sets it on the response and passes it on as a typed argument. Test: `Http.simulate`.
- **Error pages** (roadmap: "error pages"): `Http.Errors.pages (status -> Maybe<Response>)` replaces empty or plain
  bodies for 4xx/5xx. Test: `simulate`.
- **Binary multipart parts** (README: parts are read as UTF-8 text): `Form.readMultipartBytes` with
  `content::Bytes`, after 5. Test: compile-time with a part that has non-UTF-8 bytes.
- **`RateLimit` store signature**: `RateLimit.startWith store` with `Store = type hit::(String -> Int -> Eff<Int>)`.
  The `Ref` store is the default. This makes the distributed variant (17) a new store, not a new middleware.

**Files:** `lib/Http/RequestId.forg`, `lib/Http/Errors.forg`, `lib/Http/Form.forg`, `lib/Http/RateLimit.forg`, README
middleware table.

## 17. Deferred, with what they wait for

- **`Http.OpenApi`** (L): it needs the shape of record and sum types at compile time. `JsonRecord`'s custom syntax
  (SPEC §8.3) is the precedent, together with `Route` patterns. Open questions: how a route declares its request and
  response types, and whether the document is served (`/openapi.json`) or written at build time. Possibly compiler
  work, if custom syntax cannot see the types. Do it only when an API program needs it.
- **Portable `Telemetry`** (M then L): first `Http.Trace`, layer 1. It reads and writes W3C `traceparent` (pure) and
  times requests with `Time.monotonic` (7). Exporting (OTLP over HTTP/JSON) needs `Http.Client` (9). Until then,
  `Http.Dotnet` hooks (12) are the way to use OpenTelemetry on .NET. The options-callback limit applies there.
- **Distributed `RateLimit`** (L): a Redis or similar store behind the 16 store signature. It needs a client for
  that store, which belongs in a wrapper project (§13.3), not in `lib/Http`.
- **Out of scope here, noted:** `wasi:http` for wasmtime (open question, waits for WASI 0.3). Abstract `Request` /
  `Response` / `Config` in `HttpSig` ("rules that keep the API stable"): check whether forgc's sealing handles them
  now. SPEC says sealing works for types that are not generic, and these are not generic.

## Decisions (2026-12-23)

Every "Recommended" answer above is accepted. In short:

1. Static: single range only, `FilePart String Int Int` as the new body, and the one-time ETag change on .NET.
2. Compression over TLS: opt-in `Config.compressionOverTls`, off by default, with a BREACH warning.
3. `Http.requests` becomes "left out on purpose".
4. `Bytes` builtins: `empty`, `slice`, `concat`, `fromString`, `toString` (`Maybe`) and `toStringLossy`. base64 and
   hex stay pure forg in `Crypto`.
5. Interop: `byte[]` maps to `Bytes` by default, `List<Int>` is still accepted, and values are copied at the boundary.
6. F# compiler: no `Bytes` on its wasm backend. The F# `Servers` tests are retired when 6 lands.
7. `Time.now` and `Time.monotonic`, with a simulated clock.
8. `Crypto` is its own library of effects, with no signing and no Argon2 in v1.
9. `Http.Client` lives in `lib/Http`, whole bodies only, and does not follow redirects by default.
10. `Jwt` is `lib/Jwt.forg`. OIDC v1 is code + PKCE + logout, with no refresh and no userinfo.
11. Layer-3 hooks now, synchronous callbacks later.
12. h2c, HTTP/3 and RFC 8441 on Node are deferred.
13. All four of 16 are built: `RequestId`, error pages, binary multipart parts and the RateLimit store.

Each item is done in its own session, one at a time, starting with 1. Status: 1–12 and 16 done; 13–15 deferred as decided (recorded in the Http README under "Left out on purpose"); 17 stays deferred. Item 12 became `Http.serveOnDotnet` and `Http.serveOnNode` (see SPEC §15).
