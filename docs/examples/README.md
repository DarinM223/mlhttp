# Examples

## Plain HTTP server

```sh
mlton -output http-server docs/examples/http-server.mlb
./http-server
curl http://127.0.0.1:8080/
```

## HTTPS server

Generate a development certificate first:

```sh
openssl req -x509 -newkey rsa:2048 -nodes -days 365 \
  -keyout server.key -out server.crt \
  -subj '/CN=localhost' \
  -addext 'subjectAltName=DNS:localhost,IP:127.0.0.1'
```

Then compile and run:

```sh
mlton -link-opt -lssl -link-opt -lcrypto \
  -output tls-server docs/examples/tls-server.mlb

./tls-server
curl -k https://127.0.0.1:8443/
```

Both programs listen until interrupted. Run them from the directory containing
`server.crt` and `server.key` for the TLS example.
