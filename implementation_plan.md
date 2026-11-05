# Implement HTTP 1.1 Server in `server.sml`

## Background & Problem
The current `server.sml` provides an initial skeleton for socket buffering, request line parsing, and partial header parsing into a dynamic array. To make it a functional HTTP/1.1 server, it needs to:
1. Complete request parsing: parse the request line and all headers from the socket/buffer reliably.
2. Validate HTTP/1.1 requirements, in particular the mandatory `Host` header (RFC 7230 §5.4: missing, multiple, or malformed Host headers must receive a `400 Bad Request`).
3. Support HTTP/1.1 request bodies, including fixed-length (`Content-Length`) and chunked transfer encoding (`Transfer-Encoding: chunked`), taking into account buffered data and socket streaming.
4. Support HTTP/1.1 responses with standard status codes, reasons, response headers (`Content-Length`, `Content-Type`, `Connection`, `Date`), and body serialization.
5. Support persistent connections (HTTP/1.1 keep-alive by default, connection close when requested), draining unread body bytes, shifting remaining buffered data for pipelined/subsequent requests, and resetting state between requests.
6. Provide unit tests in `tests/server.sml` exercising these features while ensuring `./test.sh` continues to pass.

---

## User Review Required

> [!NOTE]
> All existing tests in `tests/server.sml` (`Reads request line`, `Reads headers`) and `tests/simple.sml` will be preserved and continue to pass. The existing `Server.t` fields and functions (`init`, `readChunk`, `readRequestLine`, `parseHeaders`, `request_status`, `shiftBuffer`) will be maintained with backward compatibility.

---

## Proposed Changes

### Core Server Implementation

#### [MODIFY] [server.sml](file:///home/d/Documents/mirrored/mlhttp/src/server.sml)

1. **State & Parsing Enhancements**:
   - Update `readRequestLine` to parse from existing buffered data first before reading more from socket.
   - Refine `parseHeaders` and add `readAllHeaders` to loop until headers are fully read (`Continue`), connection closed (`Close`), or error.
   - Add header lookup helpers:
     - `getHeader : 'a t -> Headers.t -> Span.t option`
     - `getHeaderString : 'a t -> Headers.t -> string option`
     - `getHeaders : 'a t -> Headers.t -> Span.t list`
     - `headerCount : 'a t -> Headers.t -> int`

2. **HTTP/1.1 Host Header Validation**:
   - Implement `validateHost : 'a t -> Version.t -> (string * Int32.int option) option result`
   - In HTTP/1.1:
     - Exactly 1 `Host` header must be present.
     - The host header must parse successfully via `Parser.parseHost`.
     - Missing, multiple, or malformed Host returns `400 Bad Request`.
   - In HTTP/1.0:
     - Host is optional.

3. **Request Body Handling**:
   - `readBody : 'a t -> Word8Vector.vector`:
     - Inspect `Transfer-Encoding` header: if chunked, parse hexadecimal chunk sizes and read chunk bodies until `0\r\n\r\n`.
     - Inspect `Content-Length` header: parse integer value via `Parser.ParseInt64` / `ParseInt32` and read exact number of bytes.
     - If neither is present, return empty body.
     - Utilize bytes already present in `readBuffer` after `parsePos`, and read additional chunks from socket as needed.
   - `drainBody : 'a t -> unit`:
     - Read and discard remaining request body bytes to ensure connection can be reused cleanly.

4. **Response Types and Serialization**:
   - Define response types:
     ```sml
     type response =
       { status: int
       , reason: string
       , headers: (string * string) list
       , body: Word8Vector.vector
       }
     ```
   - Standard response constructors: `response200`, `response400`, `response404`, `response500`, etc.
   - `sendResponse : 'a t -> response -> unit`:
     - Formats `HTTP/1.1 <status> <reason>\r\n`, adds headers (including `Content-Length`), `\r\n`, and sends body over the socket.

5. **Persistent Connections & Lifecycle**:
   - Connection keep-alive logic:
     - HTTP/1.1 connections default to keep-alive unless client header `Connection: close` is present or response indicates close.
     - HTTP/1.0 connections default to close unless `Connection: keep-alive` is present.
   - `reset : 'a t -> unit`:
     - After body is read/drained, shift unparsed pipelined bytes from `parsePos` to 0 using `shiftBuffer`.
     - Reset `parsePos` to 0, update `readLength` to remaining byte count, and clear `headers` dynarray.
   - `handleConnection : 'a t -> (request -> response) -> unit`:
     - High-level loop reading request, validating HTTP/1.1 requirements, executing user handler, sending response, and maintaining keep-alive loop.

---

### Tests

#### [MODIFY] [tests/server.sml](file:///home/d/Documents/mirrored/mlhttp/tests/server.sml)

Add new test cases:
1. **Host Header Validation**:
   - Valid host with port (`Host: localhost:8080`) succeeds in HTTP/1.1.
   - Missing Host header in HTTP/1.1 triggers 400 Bad Request.
   - Duplicate Host header in HTTP/1.1 triggers 400 Bad Request.
   - Malformed Host header triggers 400 Bad Request.
   - HTTP/1.0 request without Host header succeeds.
2. **Fixed-Length Body (`Content-Length`)**:
   - Correctly reads body matching Content-Length spanning multiple chunks or pre-buffered data.
3. **Chunked Body (`Transfer-Encoding: chunked`)**:
   - Correctly decodes multi-chunk request bodies ending with `0\r\n\r\n`.
4. **Response Serialization**:
   - Sends well-formed HTTP/1.1 response with status code, headers, and body.
5. **Persistent Connection (Keep-Alive)**:
   - Sends two consecutive requests over the same socket connection, verifying both receive correct responses.
6. **Connection Close**:
   - Sends request with `Connection: close` and verifies connection termination.

#### [MODIFY] [tests/generics.sml](file:///home/d/Documents/mirrored/mlhttp/tests/generics.sml)
- Add any required `Generic` instances for newly exposed datatypes if used in `thatEq` assertions.

---

## Verification Plan

### Automated Tests
- Execute `./test.sh` in the project root:
  - Compiles the tests with MLton (`mlton -const 'Exn.keepHistory true' tests/tests.mlb`).
  - Runs `./tests/tests` binary.
  - Expect 100% success across all existing (17) and newly added test cases.
