# HttpClient

An HTTP client for pages and programs, with the same kind of values as [Http](../Http/README.md).

| Target | Host |
|---|---|
| `browser` | `fetch` through `import js "globalThis"` |
| `dotnet` | `System.Net.Http.HttpClient` through `import dotnet` |
| `wasi` on Node | Node's own `fetch`, the same code as in the browser |
| `wasi` on wasmtime | – |

The hosts send the same requests: a request with a body and no `Content-Type` gets
`text/plain; charset=utf-8`, and a `Content-Type` that is given is sent as it is. GET and HEAD have no body.

```
import HttpClient;

effects client::HttpClient.Client msg::Msg send =
  match msg [
    Load -> HttpClient.expectText client (HttpClient.get "/api/notes") (r -> send (Loaded r));
    Save text -> HttpClient.expectText client (HttpClient.post "/api/notes" text |> HttpClient.withHeader "X-Id" "7") (r -> send (Saved r));
    _ -> (w -> w)
  ];

main world::World = Dom.appWith "#root" app (effects HttpClient.send) world;
```

## The API

| Name | Type | |
|---|---|---|
| `Client` | `Request -> (Result<Response, ClientError> -> World -> World) -> World -> World` | something that answers requests |
| `send` | `Client` | sends the request on the host |
| `fake` | `(Request -> Response) -> Client` | answers with a pure function, for tests |
| `get`, `post`, `request` | `String -> Request`, `String -> String -> Request`, method, URL and body | |
| `withHeader` | `String -> String -> Request -> Request` | headers are kept in order |
| `expectText` | `Client -> Request -> (Result<String, ClientError> -> World -> World) -> World -> World` | the body, or `BadStatus` when the status is not 2xx |
| `text` | `String -> (Result<String, ClientError> -> World -> World) -> World -> World` | `expectText send (get url)` |
| `describe` | `ClientError -> String` | |

`ClientError` is `NetworkError String` (fetch failed or was rejected), `BadStatus Int String` (the status and the body)
or `InvalidBody String` (from `HttpClientJson`). `send` gives every answer as `Ok`, also 404 and 500. Only `expectText`
turns them into `BadStatus`.

## Testing pages: pass the client

`fetch` does not exist in `simulate`, so code that fetches takes a `Client` as its first argument. `main` passes
`HttpClient.send`, and a test passes `HttpClient.fake`:

```
server req::HttpClient.Request = ({ status = 200, body = "{req.method} {req.url}" } :: HttpClient.Response);

test "a click loads through the client" =
  simulate ["click #load"] (Dom.appWith "#root" app (effects (HttpClient.fake server))) == …;
```

## JSON: `HttpClientJson`

`lib/HttpClientJson.forg` joins HttpClient and [Json](../Json/README.md), like `HttpJson` does for servers:

```
HttpClientJson.get client "/api/numbers" (r::Result<List<Int>, HttpClient.ClientError> -> …);
HttpClientJson.post client "/api/double" [1, 2, 3] (r::Result<List<Int>, HttpClient.ClientError> -> …);
```

`get` sends `Accept: application/json` and `post` sends `Content-Type: application/json`. An answer that is not
the JSON asked for is `InvalidBody`. As with `HttpJson`, the type of the result is written in the continuation,
because implicits are chosen before the type is known.

## Still open

- One `System.Net.Http.HttpClient` for the whole program on .NET. Now `send` makes one for each request.
- The headers of the answer, and bodies that are not text.
- Aborting a request and timeouts (`AbortController`).
- A client that sends requests through `Http.simulate`, so a page can be tested against the real handler of its
  server. That needs the pure part of `Http` on the browser target.
