# Using the HTTP server

The HTTP implementation lives in `src/server.sml`. It is exposed as a functor
over a transport:

```sml
structure Server = ServerFn (Socket)
```

`ServerFn` is the ordinary TCP-socket wrapper. The resulting structure contains
everything needed to parse requests, build responses, and run a persistent
connection loop.

## Minimal server

```sml
structure Server = ServerFn (Socket)

val port = 8080
val address =
  INetSock.toAddr (Option.valOf (NetHostDB.fromString "0.0.0.0"), port)

val listener = INetSock.TCP.socket ()
val () = Socket.Ctl.setREUSEADDR (listener, true)
val () = Socket.bind (listener, address)
val () = Socket.listen (listener, 16)

fun handler (request: Server.request) =
  let
    val body = Byte.stringToBytes ("Hello from " ^ #target request ^ "\n")
  in
    Server.addResponseHeader "Content-Type" "text/plain; charset=utf-8"
      (Server.response200 body)
  end

fun serve () =
  let
    val (socket, _) = Socket.accept listener
    val state = Server.init socket
  in
    ( Server.handleConnection state handler
      handle e => print ("connection error: " ^ General.exnMessage e ^ "\n")
    ; Socket.close socket
    ; serve ()
    )
  end

val () = serve ()
```

A runnable copy of this example is in
[`examples/http-server.sml`](examples/http-server.sml).

Compile it with:

```sh
mlton -output http-server docs/examples/http-server.mlb
./http-server
```

Then try:

```sh
curl http://127.0.0.1:8080/hello
```

## Routing

`Router` is a radix-tree router. A route has a `Method.t`, a path pattern, and
a handler. Path parameters are written as `:name`, capture exactly one path
segment, and must occupy the whole segment; patterns such as `/:file.json` are
rejected with `Router.BadRoute`. A query string in the pattern is ignored when
matching; query values are read from the request target.

A child router is mounted at a path prefix without a method and contributes all
of its routes and methods. Handlers registered directly on the parent take
precedence over mounts at the same path, and multiple mounts at the same path
are tried in the order they were added.

```sml
structure Server = ServerFn (Socket)

val app : (Server.request, Server.response) Router.t = Router.create ()
val users : (Server.request, Server.response) Router.t = Router.create ()

val () = Router.addHandler users Method.GET "/:id/posts"
  (fn request => fn context =>
     let
       val id = Option.getOpt (Router.param context "id", "")
       val age = Option.getOpt (Router.query context "age", "0")
       val body = Byte.stringToBytes ("user " ^ id ^ ", age " ^ age ^ "\n")
     in
       Server.response200 body
     end)

val () = Router.addChild app "/users" users

val () = Router.addHandler app Method.GET "/health"
  (fn _ => fn _ => Server.response200 (Byte.stringToBytes "ok\n"))
```

A handler receives the request and a context. The context exposes path
parameters and query values separately:

```sml
Router.param context "id"       (* string option *)
Router.query context "age"      (* string option *)
Router.paramSpan context "id"   (* zero-copy {start, len} option *)
Router.querySpan context "age"  (* zero-copy {start, len} option *)
```

Use the router with the connection loop:

```sml
val state = Server.init socket
Server.handleConnectionRouter state app
```

or route a single request with:

```sml
val response = Server.routeRequest app request
```

`Router.find` reports `Found`, `NotFound`, or `MethodNotAllowed`. When routing a
request, `Server.routeRequest` dispatches `Found` to the handler, retries
`HEAD` with `GET` if no explicit `HEAD` route exists, and turns `NotFound` and
`MethodNotAllowed` into `404` and `405` responses. A `405` response includes an
`Allow` header listing the methods that match the path. A child router is
mounted at a path prefix and its routes are matched against the remaining path,
so parameters from both levels are available to the handler.

A router owns reusable capture buffers; use one router per concurrent
connection, or serialize lookups. The context returned by `Router.find` is
valid until the next lookup on the same router.

## Static files and middleware

`StaticFn` builds a static-file middleware from a server structure. The root
may be absolute or relative and is resolved once when the middleware is
created:

```sml
structure Server = ServerFn (Socket)
structure Static = StaticFn (Server)

val files = Static.middleware "public"
val state = Server.init socket
Server.handleConnectionWith state files handler
```

The middleware serves `GET` and `HEAD` requests that resolve to a regular file
below the root. Missing files, directories without an `index.html`, and other
methods are passed to the next handler. It only accepts origin-form targets
such as `/assets/app.js`, strips the query string, and sets `Content-Type`,
`Last-Modified`, and `X-Content-Type-Options: nosniff`.

Paths are decoded exactly once and validated segment by segment. Dot segments,
hidden files, encoded `/` or `\`, NUL bytes, and other control characters are
rejected with `403`; malformed percent escapes get a `400`. Symbolic links are
resolved and must still point inside the root, so a link cannot be used to read
outside the served directory. Directory entries are never listed.

Middleware is just a function of type:

```sml
type middleware = (request -> response) -> request -> response
```

The server structure provides helpers for composing it:

```sml
Server.applyMiddlewares [a, b] handler     (* a runs before b *)
Server.routeRequestWith files router       (* middleware before a router *)
Server.handleConnectionWith state files handler
Server.handleConnectionRouterWith state files router
```

## Request values

The handler passed to `handleConnection` receives a record of type
`Server.request`:

```sml
type request =
  { method: Method.t
  , target: string
  , version: Version.t
  , headers: (string * string) array
  , body: Word8Vector.vector
  }
```

- `method` is a `Method.t` such as `Method.GET`, `Method.POST`, or
  `Method.HEAD`.
- `target` is the request target as a string, for example `"/index.html"`.
- `version` is `Version.HTTP_1_0` or `Version.HTTP_1_1`.
- `headers` contains the request headers. Names are lower-case and use `-`
  rather than `_`, for example `("content-type", "application/json")`.
- `body` contains the already-decoded request body. It is empty when the
  request has no body. Both `Content-Length` and `Transfer-Encoding: chunked`
  are handled automatically.

A typical response might switch on the method and target:

```sml
fun handler (request: Server.request) =
  case (#method request, #target request) of
    (Method.GET, "/") =>
      Server.response200 (Byte.stringToBytes "home\n")
  | (Method.GET, "/health") =>
      Server.response200 (Byte.stringToBytes "ok\n")
  | (Method.GET, _) =>
      Server.response404 (Byte.stringToBytes "not found\n")
  | _ =>
      Server.response405 (Byte.stringToBytes "method not allowed\n")
```

## Response values and helpers

A response is created with one of the helpers below, or with
`makeResponse`:

```sml
val response200 : Word8Vector.vector -> response
val response201 : Word8Vector.vector -> response
val response204 : unit -> response
val response206 : Word8Vector.vector -> response
val response301 : Word8Vector.vector -> response
val response302 : Word8Vector.vector -> response
val response304 : unit -> response
val response400 : Word8Vector.vector -> response
val response401 : Word8Vector.vector -> response
val response403 : Word8Vector.vector -> response
val response404 : Word8Vector.vector -> response
val response405 : Word8Vector.vector -> response
val response408 : Word8Vector.vector -> response
val response411 : Word8Vector.vector -> response
val response412 : Word8Vector.vector -> response
val response413 : Word8Vector.vector -> response
val response414 : Word8Vector.vector -> response
val response416 : Word8Vector.vector -> response
val response417 : Word8Vector.vector -> response
val response500 : Word8Vector.vector -> response
val response501 : Word8Vector.vector -> response
val response503 : Word8Vector.vector -> response
val response505 : Word8Vector.vector -> response
```

Arbitrary responses can be built with:

```sml
val response = Server.makeResponse 418 "I'm a Teapot"
  (Byte.stringToBytes "short and stout\n")
```

Headers are added and modified with:

```sml
Server.addResponseHeader "Content-Type" "text/html" response
Server.setResponseHeader "Cache-Control" "no-store" response
Server.removeResponseHeader "Content-Length" response
```

`addResponseHeader` adds the header only if it is not already present.
`setResponseHeader` replaces an existing value or appends a new one.
`removeResponseHeader` removes the header entirely.

The body and status can also be changed:

```sml
Server.withBody newBody response
Server.setResponseStatus 202 "Accepted" response
```

The server adds `Date` and, when appropriate, `Content-Length`
automatically. `Server.handleConnection` also applies HTTP semantics that do
not need to be handled by the application:

- `HEAD` responses keep the correct `Content-Length` but send no body.
- Conditional requests (`If-Match`, `If-None-Match`, `If-Modified-Since`,
  `If-Unmodified-Since`) are evaluated against `ETag` and `Last-Modified`
  response headers.
- Single and multipart byte ranges are handled when the response has status
  `200`.
- `Expect: 100-continue` is handled automatically.
- HTTP/1.1 `Host` validation is performed before the handler is called.
- Persistent connections and `Connection: close` are handled by the
  connection loop.

To force a connection to close after a response, add the header:

```sml
Server.addResponseHeader "Connection" "close" response
```

## Errors

`handleConnection` catches malformed requests and sends the appropriate `4xx`
response where possible. If the application handler raises an exception, the
server sends a `500 Internal Server Error` response and keeps the connection
alive according to normal HTTP rules.

The following exceptions are part of the server interface:

```sml
exception ConnectionClosed
exception BadRequest of string
exception UnsupportedExpectation
```

`handleConnection` handles these internally. They are only relevant if you use
the lower-level parsing functions directly.

## Lower-level parsing

`handleConnection` is the normal entry point, but the individual parsing
operations are exported too. This can be useful for custom event loops or
protocol experiments:

```sml
val state = Server.init socket
val requestLine = Server.readRequestLine state
val status = Server.readAllHeaders state
val body = Server.readBody state
```

The state type also exposes header helpers such as:

```sml
Server.getHeader state Headers.Accept
Server.getHeaderString state Headers.Host
Server.getContentLength state
Server.getContentType state
Server.getAccept state
Server.getAcceptEncoding state
Server.getCookies state
Server.getRanges state
Server.getETag state
```

When using this level directly, you are responsible for validating the host,
answering `Expect: 100-continue`, rejecting unsupported framing, and deciding
when to close the connection. Prefer `handleConnection` unless you need that
control.

## Concurrency and resource management

The server is synchronous: one call to `handleConnection` serves one socket at
a time until the connection closes. A simple server can accept and serve
connections sequentially. For concurrent service, hand each accepted socket to
a separate thread or process before calling `Server.init`.

The caller owns the accepted socket. `handleConnection` does not close it, so
close it after the connection loop returns.

## Custom transports

The generic implementation is available as:

```sml
functor TransportServerFn (Transport: TRANSPORT)
```

A transport provides:

```sml
signature TRANSPORT =
sig
  type 'a sock

  val recvArr : 'a sock * Word8ArraySlice.slice -> int
  val sendVec : 'a sock * Word8VectorSlice.slice -> int
  val close : 'a sock -> unit
end
```

`SocketTransport` is the built-in transport for `Socket.sock`. `TlsTransport`
is the TLS transport described in [Using TLS](tls.md).
