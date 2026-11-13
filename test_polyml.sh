#!/bin/bash
# Build the library for Poly/ML and run the TLS tests against the system
# OpenSSL shared library.
set -e

root=$(cd "$(dirname "$0")" && pwd)
cd "$root"

bash ./build_polyml.sh

tmpdir=$(mktemp -d "${TMPDIR:-/tmp}/mlhttp-tls.XXXXXX")
trap 'rm -rf "$tmpdir"' EXIT

openssl req -x509 -newkey rsa:2048 -nodes -days 3650 \
  -keyout "$tmpdir/server.key" -out "$tmpdir/server.crt" \
  -subj '/CN=localhost' \
  -addext 'subjectAltName=DNS:localhost,IP:127.0.0.1' \
  >/dev/null 2>&1

export MLHTTP_SSL_LIBRARY="${MLHTTP_SSL_LIBRARY:-/usr/lib/x86_64-linux-gnu/libssl.so.3}"
export MLHTTP_TLS_CERT="$tmpdir/server.crt"
export MLHTTP_TLS_KEY="$tmpdir/server.key"

poly -q --error-exit --script tests/tls.polyml.sml
