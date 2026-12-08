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

fun handler (request: Server.request) (writer: Server.response_writer) =
  let
    val body = Byte.stringToBytes ("Hello from " ^ #target request ^ "\n")
  in
    Server.setHeader writer Headers.Content_Type "text/plain; charset=utf-8";
    Server.writeResponse writer body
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

val app : (Server.request, Server.response_writer -> unit) Router.t =
  Router.create ()
val users : (Server.request, Server.response_writer -> unit) Router.t =
  Router.create ()

val () = Router.addHandler users Method.GET "/:id/posts"
  (fn request => fn context => fn writer =>
     let
       val id = Option.getOpt (Router.param context "id", "")
       val age = Option.getOpt (Router.query context "age", "0")
       val body = Byte.stringToBytes ("user " ^ id ^ ", age " ^ age ^ "\n")
     in
       Server.writeResponse writer body
     end)

val () = Router.addChild app "/users" users

val () = Router.addHandler app Method.GET "/health"
  (fn _ => fn _ => fn writer =>
     Server.writeResponse writer (Byte.stringToBytes "ok\n"))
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
Server.routeRequest app request writer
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

`StaticFn` builds a static-file middleware. It takes the server structure and
the `BinIO` and `Posix` structures used to read and stat files. Passing those
explicitly allows for it to work with different Basis implementations like Concurrent ML's Basis.

```sml
structure Server = ServerFn (Socket)
structure Static =
  StaticFn (struct
    structure Server = Server
    structure BinIO = BinIO
    structure Posix = Posix
  end)

val files = Static.middleware "public"
val state = Server.init socket
Server.handleConnectionWith state files handler
```

The functor argument has signature `STATIC_STRUCTS`:

```sml
signature STATIC_STRUCTS =
sig
  structure Server: SERVER
  structure BinIO: BIN_IO
  structure Posix: POSIX
end
```

The middleware serves `GET` and `HEAD` requests that resolve to a regular file
below the root. Missing files, directories without an `index.html`, and other
methods are passed to the next handler. It only accepts origin-form targets
such as `/assets/app.js`, strips the query string, and sets `Content-Type`,
`Last-Modified`, and `X-Content-Type-Options: nosniff`.

Paths are decoded exactly once and validated segment by segment. Dot segments,
dot-prefixed files (except a top-level `.well-known` directory, whose entire
contents are publicly served for ACME HTTP-01 challenges), encoded `/` or `\`,
NUL bytes, and other control characters are rejected with `403`; malformed
percent escapes get a `400`.
Symbolic links are
resolved and must still point inside the root, so a link cannot be used to read
outside the served directory. Directory entries are never listed.

Middleware is just a function of type:

```sml
type handler = request -> response_writer -> unit
type middleware = handler -> handler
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
  , headers: (Headers.t * string) array
  , body: Word8Vector.vector
  }
```

- `method` is a `Method.t` such as `Method.GET`, `Method.POST`, or
  `Method.HEAD`.
- `target` is the request target as a string, for example `"/index.html"`.
- `version` is `Version.HTTP_1_0` or `Version.HTTP_1_1`.
- `headers` contains the request headers. The name is a `Headers.t` such as
  `Headers.Content_Type` or `Headers.Host`, which makes matching independent of
  the spelling on the wire. Unknown field names are represented as
  `Headers.Custom "<lower-case-name>"`; their value is the corresponding
  string.
- `body` contains the already-decoded request body. It is empty when the
  request has no body. Both `Content-Length` and `Transfer-Encoding: chunked`
  are handled automatically.

A typical response might switch on the method and target:

```sml
fun handler (request: Server.request) (writer: Server.response_writer) =
  case (#method request, #target request) of
    (Method.GET, "/") =>
      Server.writeResponse writer (Byte.stringToBytes "home\n")
  | (Method.GET, "/health") =>
      Server.writeResponse writer (Byte.stringToBytes "ok\n")
  | (Method.GET, _) =>
      ( Server.setStatus writer 404 "Not Found"
      ; Server.writeResponse writer (Byte.stringToBytes "not found\n")
      )
  | _ =>
      ( Server.setStatus writer 405 "Method Not Allowed"
      ; Server.writeResponse writer (Byte.stringToBytes "method not allowed\n")
      )
```

## Response writers

A handler writes directly to a `Server.response_writer`. The writer starts at
`200 OK` with no headers. Status and headers stay mutable until the headers are
sent:

```sml
val setStatus : response_writer -> int -> string -> unit
val setHeader : response_writer -> Headers.t -> string -> unit
val addHeader : response_writer -> Headers.t -> string -> unit
val removeHeader : response_writer -> Headers.t -> unit
```

`setHeader` adds the header if it is not present yet and otherwise replaces its
value, dropping any later duplicates. `addHeader` always appends, so it can emit
repeated headers such as multiple `Set-Cookie` fields. `removeHeader` removes
every value for the header. Use `Headers.Custom "X-Whatever"` for a
non-standard field name:

```sml
Server.setStatus writer 418 "I'm a Teapot"
Server.setHeader writer Headers.Content_Type "text/html"
Server.addHeader writer (Headers.Custom "X-Whatever") "value"
Server.removeHeader writer Headers.Content_Length
```

For an in-memory body, pass the complete vector to `writeResponse`:

```sml
val writeResponse : response_writer -> Word8Vector.vector -> unit
```

```sml
Server.writeResponse writer (Byte.stringToBytes "short and stout\n")
```

`writeResponse` marks the response as complete and sends it, adding
`Content-Length` from the body. The server adds `Date` automatically. After
`writeResponse`, later calls to `writeResponse`, `writeResponseBodyVec` or
`writeResponseBodyArr` are
ignored rather than appending bytes behind an already-declared body. After an
explicit `writeResponseHeaders` call, `writeResponseBodyVec` and `writeResponseBodyArr`
remain valid and is how a streaming handler sends its body.

Middleware can check whether an inner handler already responded before writing
a fallback:

```sml
val responseSent : response_writer -> bool
```

`responseSent` is true once the status line and headers have been written, which
happens on the first body write or on an explicit `writeResponseHeaders` call.

A streaming handler can ask whether the writer will drop its body, for example
because the request was a `HEAD` or a conditional request turned the response
into a `304`:

```sml
val bodySuppressed : response_writer -> bool
```

When it returns true, writing to the writer is harmless but the data is
discarded. Handlers that read from a file or generate data incrementally can
check it after `writeResponseHeaders` and skip that work entirely. It also
returns true after `writeResponse` has prepared the response or after
`finishResponse` has completed it.

`handleConnection` also applies HTTP semantics that do not need to be handled by
the application:

- `HEAD` responses keep the correct `Content-Length` but send no body.
- Conditional requests (`If-Match`, `If-None-Match`, `If-Modified-Since`,
  `If-Unmodified-Since`) are evaluated against `ETag` and `Last-Modified`
  response headers.
- Single and multipart byte ranges are handled when `writeResponse` is called
  with status `200`.
- `Expect: 100-continue` is handled automatically.
- HTTP/1.1 `Host` validation is performed before the handler is called.
- Persistent connections and `Connection: close` are handled by the
  connection loop.

To force a connection to close after a response, set the header before writing:

```sml
Server.setHeader writer Headers.Connection "close"
```

## Streaming responses

`writeResponse` needs the whole body up front. For large or generated bodies,
write to the writer in chunks instead:

```sml
val writeResponseHeaders : response_writer -> unit
val writeResponseBodyVec : response_writer -> Word8VectorSlice.slice -> unit
val writeResponseBodyArr : response_writer -> Word8ArraySlice.slice -> unit
```

Set the status and headers on the writer, then write the body in chunks:

```sml
fun handler (request: Server.request) (writer: Server.response_writer) =
  let
    val () = Server.setStatus writer 200 "OK"
    val () = Server.setHeader writer Headers.Content_Type
      "text/plain; charset=utf-8"
    val () = Server.writeResponseHeaders writer
    val () =
      List.app
        (fn line =>
           Server.writeResponseBodyVec writer
             (Word8VectorSlice.full (Byte.stringToBytes line)))
        ["one\n", "two\n", "three\n"]
  in
    ()
  end
```

`writeResponseHeaders` sends the status line and headers. Calling it after the
body has started does nothing. `writeResponseBodyVec` and `writeResponseBodyArr`
send the headers first if
they have not been sent yet, so an explicit `writeResponseHeaders` call is
optional.

If no `Content-Length` is set, an HTTP/1.1 response uses
`Transfer-Encoding: chunked`; an HTTP/1.0 response is closed after the body.
Statuses that must not carry a body, such as `204`, `304`, and `1xx`, suppress
streamed data even if `writeResponseBodyVec` or `writeResponseBodyArr`
is called. A `HEAD` response does not add message framing that is only needed to delimit a body.

When a handler declares `Content-Length`, the server counts the bytes written
and refuses to send more than the declared amount. If the response is finished
before that many bytes were written, the connection is closed afterwards so a
short body cannot be mistaken for the start of the next response.

When the handler returns, the connection loop finishes the response and sends
the terminating chunk if one is needed. This is also available as:

```sml
val finishResponse : response_writer -> bool
```

It reports whether the connection should be closed afterwards and is safe to
call more than once. `toOutstream` calls it when the stream is closed.

If a streamed body cannot be completed, mark the response as truncated:

```sml
val abortResponse : response_writer -> unit
```

`abortResponse` forces the connection to close and, for a chunked response,
omits the terminating zero chunk so the client can detect the incomplete body.

The streaming path cannot evaluate byte ranges because the complete body is not
available. Conditional requests are still applied when the headers are sent.
For a complete body where ranges should work, use `writeResponse`:

```sml
Server.writeResponse writer completeBody
```

For code that expects a `BinIO.outstream`, `ToOutstreamFn` adapts the writer:

```sml
structure ToOutstream = ToOutstreamFn(struct
  structure BinPrimIO = BinPrimIO
  structure BinIO = BinIO
  structure Server = Server
end)

ToOutstream.toOutstream : int -> response_writer -> BinIO.outstream
```

Bytes written to the returned stream are sent with `writeResponseBodyVec` or
`writeResponseBodyArr`, and closing the stream finishes the response.

`StaticFn` streams files in chunks without reading them into memory first.
Streamed files use `Content-Length` from the initial `stat` rather than
`Transfer-Encoding: chunked`. If the file grows during the request, only the
advertised number of bytes is sent; if it shrinks, the server aborts the
response and closes the connection so the client sees a truncated body instead
of a length mismatch on a reused connection. A `HEAD` request still reports the
size from the file's metadata without sending a body. Single, open-ended, and
suffix `Range` requests are streamed with `206 Partial Content`; a partial
response seeks to its first byte with `lseek` rather than reading the skipped
prefix. Multiple ranges and range requests that also carry conditional headers
fall back to reading the file so the server can build the multipart body or
apply the preconditions before streaming. A conditional request without a
`Range` is still streamed: a `304` or `412` suppresses the body before the file
is read.

Each handler returned by applying `Static.middleware` owns reusable path,
range, and read buffers. Applying the middleware per connection, as
`handleConnectionWith` does, keeps those buffers private to that connection;
do not share one returned handler between concurrent connections.

## Errors

`handleConnection` catches malformed requests and sends the appropriate `4xx`
response where possible. If the application handler raises an exception before
the response headers have been sent, the server sends a `500 Internal Server
Error` response and keeps the connection alive according to normal HTTP rules.
Any headers the failed handler had already set are discarded, so stale
`Content-Length`, `Set-Cookie`, or `Location` values cannot leak into the error
response.

If the handler raises after the headers have been sent, the response is already
committed and cannot be replaced by a `500`. The server closes the connection
and leaves the response truncated. For a chunked response it deliberately omits
the terminating zero chunk, so the client can detect that the body is
incomplete instead of treating the partial data as a successful response.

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
