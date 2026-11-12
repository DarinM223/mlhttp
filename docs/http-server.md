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
