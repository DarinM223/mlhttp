structure HeaderArray =
  MonoArrayFn(type elem = {header: Headers.t, value: Span.t})
structure HeaderDynarray = DynamicArrayFn(HeaderArray)

structure Server =
struct
  val chunkSize = 1024
  val bufferSize = chunkSize * 4

  type 'a t =
    { socket: ('a, Socket.active Socket.stream) Socket.sock
    , readBuffer: Word8Array.array
    , writeBuffer: Word8Array.array
    , headers: HeaderDynarray.array
    , parsePos: int ref
    , readLength: int ref
    }

  fun init (socket: ('a, Socket.active Socket.stream) Socket.sock) : 'a t =
    { socket = socket
    , readBuffer = Unsafe.Word8Array.create bufferSize
    , writeBuffer = Unsafe.Word8Array.create bufferSize
    , headers = HeaderDynarray.array
        (32, {header = Headers.Other, value = {len = 0, offset = 0}})
    , parsePos = ref 0
    , readLength = ref 0
    }

  fun shiftBuffer buffer read n =
    let
      val i = ref 0
    in
      while !i < n do
        ( Unsafe.Word8Array.update (buffer, !i, Unsafe.Word8Array.sub
            (buffer, !read + !i))
        ; i := !i + 1
        );
      read := 0
    end

  fun readChunk ({socket, readBuffer, readLength, ...}: 'a t) =
    let
      val slice = Word8ArraySlice.slice (readBuffer, !readLength, NONE)
      val n = Socket.recvArr (socket, slice)
      val span = {offset = !readLength, len = n}
      val () = readLength := !readLength + n
    in
      span
    end

  datatype request_status = NeedMore | Continue | Close

  fun readRequestLine ({socket, readBuffer, readLength, parsePos, ...}: 'a t) =
    let
      val slice = Word8ArraySlice.slice (readBuffer, !readLength, NONE)
      val n = Socket.recvArr (socket, slice)
      val (requestLine, pos) =
        Parser.requestLine readBuffer (!parsePos)
        handle e => (readLength := !readLength + n; raise e)
    in
      parsePos := pos;
      readLength := !readLength + n;
      requestLine
    end

  fun parseHeaders
    (state as {socket, readBuffer, readLength, parsePos, headers, ...}: 'a t) =
    let
      exception Done
    in
      while !parsePos < !readLength do
        let
          val (header, pos) = Parser.header readBuffer (!parsePos)
        in
          parsePos := pos;
          HeaderDynarray.update
            (headers, HeaderDynarray.bound headers + 1, header);
          if
            !parsePos + 3 < !readLength
            andalso Parser.peekChar readBuffer ((!parsePos) + 2) = #"\r"
            andalso Parser.peekChar readBuffer ((!parsePos) + 3) = #"\n"
          then raise Done
          else ()
        end;
      NeedMore
    end
    handle Parser.Error Parser.Partial => NeedMore | Done => Continue

(* TODO: only shift buffer after request is fully parsed
  1. Server reads and parses request line
  2. Server reads as many headers as it can
     * If partial or complete, then stop there with buffer holding the header data
  3. When user requests header:
     * If it was partial, then parse all the headers it can and then shift buffer and read more
     * If header was single value header, then return it when its found, otherwise keep parsing
  4. When user requests body:
     * Parse rest of headers and then shift buffer if it hasn't already,
       then stream body
  5. After sending response to socket, drain the rest of the socket.
 *)
end
