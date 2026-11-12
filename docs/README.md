# mlhttp documentation

`mlhttp` is a small HTTP/1.1 server library for Standard ML. It is designed
around reusable buffers and spans rather than intermediate strings, and keeps
the normal request path allocation-light.

The server code is parameterized by a transport. The same HTTP implementation
can therefore run over:

- an ordinary TCP socket (`ServerFn` / `SocketTransport`)
- an OpenSSL connection (`TlsServer` / `TlsTransport`)

## Documentation

- [Using the HTTP server](http-server.md)
- [Using TLS](tls.md)
- [Examples](examples/)

## Requirements

The plain HTTP server needs MLton and the SML basis plus `smlnj-lib`.
TLS support additionally needs:

- MLton's C FFI
- OpenSSL development headers and libraries (`libssl`, `libcrypto`)

On Debian/Ubuntu systems the OpenSSL development package is usually installed
as `libssl-dev`.

TLS is MLton-only because the OpenSSL bindings use MLton's `_import` FFI.
`mlhttp-portable.mlb` contains the same server without the TLS modules for
other SML compilers.

## Building

The library is an MLB file:

```sh
mlton -stop f mlhttp.mlb
```

For a TLS-enabled program, link OpenSSL as well:

```sh
mlton -link-opt -lssl -link-opt -lcrypto your-program.mlb
```

The repository's `test.sh` uses these same linker options.

If you do not need TLS, use `mlhttp-portable.mlb` and omit the OpenSSL linker
options.
