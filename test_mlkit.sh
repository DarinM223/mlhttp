#!/bin/bash
# Build and run the MLKit OpenSSL binding tests. MLKit calls OpenSSL through
# its native FFI, so the test executable is linked against libssl and
# libcrypto, just like build_mlkit.sh does for the server.
set -e

root=$(cd "$(dirname "$0")" && pwd)
cd "$root"

tmpdir=$(mktemp -d "${TMPDIR:-/tmp}/mlhttp-mlkit-tls.XXXXXX")
trap 'rm -rf "$tmpdir"' EXIT

openssl req -x509 -newkey rsa:2048 -nodes -days 3650 \
  -keyout "$tmpdir/server.key" -out "$tmpdir/server.crt" \
  -subj '/CN=localhost' \
  -addext 'subjectAltName=DNS:localhost,IP:127.0.0.1' \
  >/dev/null 2>&1

# A second, unrelated self-signed certificate is used to verify that the
# client rejects a server it does not trust.
openssl req -x509 -newkey rsa:2048 -nodes -days 3650 \
  -keyout "$tmpdir/other.key" -out "$tmpdir/other.crt" \
  -subj '/CN=other' \
  >/dev/null 2>&1

export MLHTTP_TLS_CERT="$tmpdir/server.crt"
export MLHTTP_TLS_KEY="$tmpdir/server.key"
export MLHTTP_TLS_OTHER_CERT="$tmpdir/other.crt"
export MLHTTP_TLS_OTHER_KEY="$tmpdir/other.key"

mlkit -o "$tmpdir/openssl-mlkit" -libs "m,ssl,crypto" tests/openssl.mlkit.mlb
"$tmpdir/openssl-mlkit"

# Exercise the full TLS server stack (TlsFn, TlsTransport, TransportServerFn and
# the setup from docs/tls.md) rather than only the OpenSSL bindings.
mlkit -o "$tmpdir/tls-mlkit" -libs "m,ssl,crypto" tests/tls.mlkit.mlb
"$tmpdir/tls-mlkit"
