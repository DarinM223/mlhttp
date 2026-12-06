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

The plain HTTP server needs an SML basis with `smlnj-lib`. Build files are
provided for MLton (`mlhttp.mlb`), Poly/ML (`build_polyml.sh`), and MLKit
(`mlhttp.mlkit.mlb`). TLS support additionally needs:

- MLton's C FFI, Poly/ML's `Foreign` FFI, or MLKit's native FFI
- OpenSSL development headers and libraries (`libssl`, `libcrypto`)

On Debian/Ubuntu systems the OpenSSL development package is usually installed
as `libssl-dev`.

The MLton bindings are available as the `OpenSSL` structure. The Poly/ML
bindings are an `OpenSSL` functor that takes the path to the OpenSSL shared
library. The MLKit bindings are an `OpenSSL` structure in
`src/openssl.mlkit.sml` that calls OpenSSL through MLKit's native FFI. `TlsFn`
is a functor over any of these implementations. For MLton and MLKit:

```sml
structure TLS = TlsFn (OpenSSL)
open TLS
```

For Poly/ML, instantiate the bindings with the library path first:

```sml
structure OpenSSL =
  OpenSSLFn (val libraryPath = "/usr/lib/x86_64-linux-gnu/libssl.so.3")
structure TLS = TlsFn (OpenSSL)
open TLS
```

`mlhttp-portable.mlb` contains the same server without the TLS modules.

## Building

The MLton library is an MLB file:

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

For MLKit, generate the `smlnj-lib.mlb` file first. The generator uses MLton to
expand the installed `smlnj-lib` MLB file and adds the small MLKit shims from
`stubs.mlkit.sml`:

```sh
./build_mlkit_smlnjlib.sh
```

Then build with `build_mlkit.sh`:

```sh
./build_mlkit.sh
```

or invoke MLKit directly:

```sh
mlkit -o mlhttp -libs "m,ssl,crypto" mlhttp.mlkit.mlb
```

`mlhttp.mlkit.mlb` uses the same sources as the MLton build, including the
OpenSSL bindings in `src/openssl.mlkit.sml`. `redefine-socket.mlkit.sml`
supplies `Socket.recvArr`, which MLKit's basis does not provide. MLKit resolves
the OpenSSL calls through its native FFI, so the `-libs "m,ssl,crypto"` option
links `libm`, `libssl`, and `libcrypto` without a separate `-link-opt` flag.

Run the MLKit tests with:

```sh
./test_mlkit.sh
```

The script generates a temporary self-signed certificate, then builds and runs
both `tests/openssl.mlkit.mlb` and `tests/tls.mlkit.mlb`. `test.sh` runs the
MLKit tests automatically when `mlkit` is on `PATH`.

If you do not need TLS, use `mlhttp-portable.mlb` and omit the OpenSSL linker
options.

## AI Usage

Almost all of the server and static file handling was generated with LLM agents.
Some of the HTTP parsing was also generated with LLM agents. The parts that
were manually written used [httpz](https://github.com/avsm/httpz) (an LLM generated project) as a reference
and used web based LLMs like Gemini and GPT-6 Luna for referencing the HTTP
specification.