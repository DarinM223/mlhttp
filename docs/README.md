# mlhttp documentation

`mlhttp` is a small HTTP/1.1 server library for Standard ML.

The server code is parameterized by a transport. The same HTTP implementation
can therefore run over:

- an ordinary TCP socket (`ServerFn` / `SocketTransport`)
- an OpenSSL connection (`TlsServer` / `TlsTransport`)

## Documentation

- [Using the HTTP server](http-server.md)
- [Using TLS](tls.md)
- [Examples](examples/)

## Requirements

The plain HTTP server needs an SML basis with `smlnj-lib` (the repository's
build files target MLton, and `build_polyml.sh` generates a Poly/ML script).
TLS support additionally needs:

- MLton's C FFI or Poly/ML's `Foreign` FFI
- OpenSSL development headers and libraries (`libssl`, `libcrypto`)

On Debian/Ubuntu systems the OpenSSL development package is usually installed
as `libssl-dev`.

The MLton bindings are available as the `OpenSSL` structure. The Poly/ML
bindings are an `OpenSSL` functor that takes the path to the OpenSSL shared
library. `TlsFn` is a functor over either implementation:

```sml
structure OpenSSL =
  OpenSSLFn (val libraryPath = "/usr/lib/x86_64-linux-gnu/libssl.so.3")
structure TLS = TlsFn (OpenSSL)
open TLS
```

`mlhttp-portable.mlb` contains the same server without the TLS modules.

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

For Poly/ML, `build_polyml.sh` generates `build.sml`, and `test_polyml.sh`
builds the library and runs the TLS tests against the system OpenSSL shared
library.

If you do not need TLS, use `mlhttp-portable.mlb` and omit the OpenSSL linker
options.

## AI Usage

Almost all of the server and static file handling was generated with LLM agents.
Some of the HTTP parsing was also generated with LLM agents. The parts that
were manually written used [httpz](https://github.com/avsm/httpz) (an LLM generated project) as a reference
and used web based LLMs like Gemini and GPT-6 Luna for referencing the HTTP
specification.