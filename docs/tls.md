# Using TLS

TLS support uses OpenSSL through MLton's C FFI, Poly/ML's `Foreign` FFI, or
MLKit's native FFI. The shared OpenSSL API is described by `src/openssl.sig`,
with implementations in `src/openssl.mlton.sml`, `src/openssl.polyml.sml`, and
`src/openssl.mlkit.sml`. The TLS transport/server wrapper lives in
`src/tls.sml`.

The MLton and MLKit implementations provide a structure named `OpenSSL`. The
Poly/ML implementation is a functor named `OpenSSL` that takes the path to the
OpenSSL shared library. `TlsFn` is a functor over any of these implementations.
For MLton and MLKit:

```sml
structure TLS = TlsFn (OpenSSL)
open TLS
```

The non-TLS `mlhttp-portable.mlb` file can be used when OpenSSL/TLS support is
not needed.

## Linking OpenSSL

MLton programs must link `libssl` and `libcrypto`:

```sh
mlton -link-opt -lssl -link-opt -lcrypto -output tls-server docs/examples/tls-server.mlb
```

Poly/ML loads the shared library at run time, so no linker options are needed.
Instantiate the bindings with the library path:

```sml
structure OpenSSL =
  OpenSSLFn (val libraryPath = "/usr/lib/x86_64-linux-gnu/libssl.so.3")
structure TLS = TlsFn (OpenSSL)
open TLS
```

MLKit programs link OpenSSL through MLKit's `-libs` option:

```sh
mlkit -o tls-server -libs "m,ssl,crypto" your-program.mlb
```

The MLKit OpenSSL and TLS tests are built this way by `test_mlkit.sh`. Run
`build_mlkit_smlnjlib.sh` once before the first MLKit build; see the
[main documentation](README.md#building) for the full MLKit build steps.

Make sure the OpenSSL development files are installed. On Debian/Ubuntu:

```sh
apt install libssl-dev
```

## Certificates

For development and testing, a self-signed certificate can be generated with
the OpenSSL command-line tool:

```sh
openssl req -x509 -newkey rsa:2048 -nodes -days 365 \
  -keyout server.key \
  -out server.crt \
  -subj '/CN=localhost' \
  -addext 'subjectAltName=DNS:localhost,IP:127.0.0.1'
```

The bindings load PEM files. For production, use a certificate issued by a
trusted certificate authority and keep the private key protected.

## Creating a server context

A server context holds the certificate, private key, and verification policy.
It can be reused for many connections:

```sml
structure TLS = TlsFn (OpenSSL)
open TLS

val context = OpenSSL.newContext
  { method = OpenSSL.Server
  , certificate = SOME "server.crt"
  , privateKey = SOME "server.key"
  , caFile = NONE
  , verify = OpenSSL.NoVerify
  }
```

The `contextOptions` record has these fields:

| Field | Meaning |
| --- | --- |
| `method` | `OpenSSL.Server` for a server context, `OpenSSL.Client` for a client context. |
| `certificate` | Optional path to a PEM certificate (or certificate chain). |
| `privateKey` | Optional path to the matching PEM private key. |
| `caFile` | Optional path to a CA bundle used to verify the peer. |
| `verify` | `NoVerify`, `VerifyPeer`, or `VerifyPeerOrFail`. |

For a server:

- `NoVerify` does not request a client certificate.
- `VerifyPeer` requests a client certificate but still allows clients without
  one.
- `VerifyPeerOrFail` requires a valid client certificate.

For a client, `VerifyPeer` validates the server certificate against `caFile`.
For local testing against a self-signed certificate, `NoVerify` is convenient
but should not be used for production traffic.

## Running an HTTPS server

The normal sequence is:

1. Accept a TCP connection as usual.
2. Perform the TLS handshake with `Tls.accept`.
3. Initialize the HTTP server with `TlsServer.init`.
4. Serve requests with `TlsServer.handleConnection`.
5. Close the TLS connection and the underlying TCP socket.

```sml
val port = 8443
val address =
  INetSock.toAddr (Option.valOf (NetHostDB.fromString "0.0.0.0"), port)

val listener = INetSock.TCP.socket ()
val () = Socket.Ctl.setREUSEADDR (listener, true)
val () = Socket.bind (listener, address)
val () = Socket.listen (listener, 16)

structure TLS = TlsFn (OpenSSL)
open TLS

val context = OpenSSL.newContext
  { method = OpenSSL.Server
  , certificate = SOME "server.crt"
  , privateKey = SOME "server.key"
  , caFile = NONE
  , verify = OpenSSL.NoVerify
  }

fun handler (request: TlsServer.request)
  (writer: TlsServer.response_writer) =
  let
    val body = Byte.stringToBytes ("secure hello from " ^ #target request ^ "\n")
  in
    TlsServer.setHeader writer Headers.Content_Type
      "text/plain; charset=utf-8";
    TlsServer.writeResponse writer body
  end

fun serve () =
  let
    val (socket, _) = Socket.accept listener
    val ssl = Tls.accept (context, socket)
    val state = TlsServer.init ssl
  in
    ( TlsServer.handleConnection state handler
      handle e => print ("TLS connection error: " ^ General.exnMessage e ^ "\n")
    ; Tls.close (ssl, socket)
    ; serve ()
    )
  end

val () = serve ()
```

A runnable copy is in
[`examples/tls-server.sml`](examples/tls-server.sml).

Compile and run it:

```sh
mlton -link-opt -lssl -link-opt -lcrypto \
  -output tls-server docs/examples/tls-server.mlb

./tls-server
```

Then test it:

```sh
# Ignore certificate validation for a quick local test.
curl -k https://127.0.0.1:8443/hello

# Or trust the generated certificate explicitly.
curl --cacert server.crt https://localhost:8443/hello
```

`TlsServer.initTls (context, socket)` is a shorthand for
`TlsServer.init (Tls.accept (context, socket))`. The explicit form above is
useful when you need the `ssl` value for cleanup or for custom TLS operations.

`Tls.close (ssl, socket)` performs an OpenSSL shutdown, frees the SSL object,
and closes the underlying TCP socket. Call `OpenSSL.freeContext context` once
the server is finished with the context.

## TLS transport

`TlsServer` is built with the same `TransportServerFn` used by the plain HTTP
server:

```sml
structure TlsServer = TransportServerFn (TlsTransport)
```

`TlsTransport` implements the server's `TRANSPORT` signature using
`OpenSSL.read` and `OpenSSL.write`. This means all of the HTTP behavior
documented in [Using the HTTP server](http-server.md) applies unchanged over
TLS: keep-alive, `HEAD`, conditional requests, byte ranges, chunked request
bodies, and so on.

## Lower-level OpenSSL API

The `OpenSSL` structure can also be used directly:

```sml
val context = OpenSSL.newContext { ... }
val ssl = OpenSSL.newConnection context
val () = OpenSSL.setFd (ssl, fd)
val () = OpenSSL.accept ssl        (* or OpenSSL.connect for a client *)

val n = OpenSSL.read (ssl, Word8ArraySlice.full buffer)
val sent = OpenSSL.write (ssl, Word8VectorSlice.full bytes)

OpenSSL.shutdown ssl
OpenSSL.free ssl
OpenSSL.freeContext context
```

`Tls.accept` and `Tls.connect` obtain the file descriptor from an SML socket
and perform the corresponding handshake. They raise `OpenSSL.Error` when
OpenSSL reports a failure. `Tls.close` combines shutdown, `SSL_free`, and
`Socket.close`.

`OpenSSL.read` and `OpenSSL.write` use connection-local scratch buffers. They
copy through those buffers so the HTTP server can keep using its fixed
reusable read/write arrays.

## Client example

For a TLS client, create a client context and handshake with `Tls.connect`:

```sml
val context = OpenSSL.newContext
  { method = OpenSSL.Client
  , certificate = NONE
  , privateKey = NONE
  , caFile = SOME "server.crt"
  , verify = OpenSSL.VerifyPeer
  }

val socket = INetSock.TCP.socket ()
val () = Socket.connect
  (socket, INetSock.toAddr (Option.valOf (NetHostDB.fromString "127.0.0.1"), 8443))

val ssl = Tls.connect (context, socket)
val () = OpenSSL.write
  (ssl, Word8VectorSlice.full
     (Byte.stringToBytes "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"))

val buffer = Word8Array.array (4096, 0w0)
val received = OpenSSL.read (ssl, Word8ArraySlice.full buffer)
val response =
  Byte.bytesToString
    (Word8ArraySlice.vector
       (Word8ArraySlice.slice (buffer, 0, SOME received)))

Tls.close (ssl, socket)
OpenSSL.freeContext context
```

A real client should keep calling `OpenSSL.read` until it returns `0` or the
response has been fully consumed; a single read is not guaranteed to return the
whole response.

## Notes and limitations

- OpenSSL must be available at build time for MLton and MLKit and at run time
  for Poly/ML. Poly/ML programs load the library path passed to the `OpenSSL`
  functor. Use `mlhttp-portable.mlb` when building with MLton without TLS
  support; the MLKit build includes the OpenSSL bindings.
- Handshakes are blocking. Accept and handshake one connection at a time, or
  hand accepted sockets to threads/processes for concurrency.
- The bindings currently expose the core server/client operations only. There
  is no ALPN/SNI configuration API or session-resumption management.
- Certificates and keys are loaded from PEM files.
- `NoVerify` disables peer verification. Use `VerifyPeer` with `caFile` or
  `VerifyPeerOrFail` when peer authentication is required.
