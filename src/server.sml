structure HeaderArray =
  MonoArrayFn(type elem = {header: Headers.t, value: Span.t})
structure HeaderDynarray = DynamicArrayFn(HeaderArray)

structure ResponseHeaderArray = MonoArrayFn(type elem = string * string)
structure ResponseHeaderDynArray = DynamicArrayFn(ResponseHeaderArray)

structure Server =
struct
  val chunkSize = 1024
  val bufferSize = chunkSize * 4

  val cr = 0w13
  val lf = 0w10

  exception ConnectionClosed
  exception BadRequest of string

  type 'a t =
    { socket: ('a, Socket.active Socket.stream) Socket.sock
    , readBuffer: Word8Array.array
    , writeBuffer: Word8Array.array
    , headers: HeaderDynarray.array
    , parsePos: int ref
    , readLength: int ref
    , body: Word8Array.array
    , bodyLen: int ref
    }

  datatype 'a result = Ok of 'a | Err of string

  type response =
    { status: int
    , reason: string
    , headers: ResponseHeaderDynArray.array
    , body: Word8Vector.vector
    }

  type request =
    { method: Method.t
    , target: string
    , version: Version.t
    , headers: (string * string) array
    , body: Word8Vector.vector
    }

  fun init (socket: ('a, Socket.active Socket.stream) Socket.sock) : 'a t =
    { socket = socket
    , readBuffer = Unsafe.Word8Array.create bufferSize
    , writeBuffer = Unsafe.Word8Array.create bufferSize
    , headers = HeaderDynarray.array
        (32, {header = Headers.Other, value = {len = 0, offset = 0}})
    , parsePos = ref 0
    , readLength = ref 0
    , body = Unsafe.Word8Array.create chunkSize
    , bodyLen = ref 0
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

  (* Moves the unparsed part of the read buffer to the beginning. *)
  fun compact (state as {readBuffer, parsePos, readLength, ...}: 'a t) =
    let
      val remaining = !readLength - !parsePos
    in
      if !parsePos > 0 then
        ( if remaining > 0 then shiftBuffer readBuffer parsePos remaining
          else parsePos := 0
        ; readLength := remaining
        )
      else
        ()
    end

  (* Ensures that at least [n] unparsed bytes are available.  This is only
     useful for small values of [n]; larger bodies are read in pieces. *)
  fun fillAtLeast (state as {parsePos, readLength, ...}: 'a t) n =
    let
      fun loop () =
        if !readLength - !parsePos >= n then
          true
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then false else loop ()
          end
    in
      loop ()
    end

  fun hasCRLF ({readBuffer, parsePos, readLength, ...}: 'a t) =
    BufferUtils.findRegisteredNurse readBuffer (!parsePos) (!readLength) >= 0

  datatype request_status = NeedMore | Continue | Close

  (* Parses the request line from the current buffer.  If this is the first
     read (nothing buffered yet) exactly one socket read is performed.  When
     there already is buffered data we read until the line terminator has been
     received. *)
  fun readRequestLine (state as {readBuffer, parsePos, readLength, ...}: 'a t) =
    let
      val hadData = !parsePos < !readLength
      val () =
        if hadData then
          while
            not (hasCRLF state)
            andalso !readLength < Word8Array.length readBuffer
          do let
              val prevLength = !readLength
              val _ = readChunk state
            in
              if !readLength = prevLength then raise ConnectionClosed else ()
            end
        else
          ignore (readChunk state)
      val (requestLine, pos) = Parser.requestLine readBuffer (!parsePos)
      val () = parsePos := pos
    in
      requestLine
    end

  fun parseHeaders
    (state as {readBuffer, readLength, parsePos, headers, ...}: 'a t) =
    let
      fun isBlank () =
        !parsePos + 1 < !readLength
        andalso Unsafe.Word8Array.sub (readBuffer, !parsePos) = cr
        andalso Unsafe.Word8Array.sub (readBuffer, !parsePos + 1) = lf
      fun loop () =
        if
          !parsePos >= !readLength
        then
          NeedMore
        else if
          isBlank ()
        then
          (parsePos := !parsePos + 2; Continue)
        else if
          BufferUtils.findRegisteredNurse readBuffer (!parsePos) (!readLength)
          < 0
        then
          NeedMore
        else
          let
            val (header, pos) = Parser.header readBuffer (!parsePos)
          in
            parsePos := pos;
            HeaderDynarray.update
              (headers, HeaderDynarray.bound headers + 1, header);
            loop ()
          end
    in
      loop ()
      handle Parser.Error Parser.Partial => NeedMore
    end

  fun readAllHeaders (state as {readLength, ...}: 'a t) =
    case parseHeaders state of
      Continue => Continue
    | Close => Close
    | NeedMore =>
        let
          val prevLength = !readLength
          val _ = readChunk state
        in
          if !readLength = prevLength then Close else readAllHeaders state
        end

  fun headerCount ({headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i acc =
        if i > bound then
          acc
        else
          let val {header, value = _} = HeaderDynarray.sub (headers, i)
          in loop (i + 1) (if header = name then acc + 1 else acc)
          end
    in
      loop 0 0
    end

  fun getHeader (state as {headers, ...}: 'a t) (name: Headers.t) =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          NONE
        else
          let val {header, value} = HeaderDynarray.sub (headers, i)
          in if header = name then SOME value else loop (i + 1)
          end
    in
      loop 0
    end

  fun getHeaderString (state as {readBuffer, ...}: 'a t) name =
    Option.map (Span.toString readBuffer) (getHeader state name)

  fun wireHeaderName header =
    String.map (fn #"_" => #"-" | ch => Char.toLower ch) (Headers.show header)

  fun materializeHeaders ({readBuffer, headers, ...}: 'a t) =
    let
      val bound = HeaderDynarray.bound headers
    in
      Array.tabulate (bound + 1, fn i =>
        let val {header, value} = HeaderDynarray.sub (headers, i)
        in (wireHeaderName header, Span.toString readBuffer value)
        end)
    end

  fun trim str =
    let
      val ss = Substring.full str
      val ss = Substring.dropl Char.isSpace ss
      val ss = Substring.dropr Char.isSpace ss
    in
      Substring.string ss
    end

  fun normalize str =
    String.map Char.toLower (trim str)

  fun headerHasToken ({readBuffer, headers, ...}: 'a t) name token =
    let
      val bound = HeaderDynarray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val {header, value} = HeaderDynarray.sub (headers, i)
          in
            if
              header = name
              andalso
              List.exists (fn part => normalize part = token)
                (String.fields (fn ch => ch = #",")
                   (Span.toString readBuffer value))
            then true
            else loop (i + 1)
          end
    in
      loop 0
    end

  fun validateHost (state as {readBuffer, ...}: 'a t) (version: Version.t) =
    let
      fun parse span =
        let
          val endPos = #offset span + #len span
          val (host, pos) = Parser.parseHost readBuffer span
          val text = Span.toString readBuffer span
          val hasEmptyPort =
            String.size text > 0
            andalso String.sub (text, String.size text - 1) = #":"
          fun validPort port =
            case port of
              NONE => true
            | SOME port =>
                let val port = Int32.toInt port
                in port >= 0 andalso port <= 65535
                end
        in
          case host of
            SOME (hostName, port) =>
              if
                String.size hostName > 0 andalso pos = endPos
                andalso not hasEmptyPort andalso validPort port
              then Ok (SOME (hostName, port))
              else Err "malformed Host header"
          | NONE => Err "malformed Host header"
        end
    in
      case version of
        Version.HTTP_1_0 =>
          (case getHeader state Headers.Host of
             NONE => Ok NONE
           | SOME span => parse span)
      | Version.HTTP_1_1 =>
          (case headerCount state Headers.Host of
             0 => Err "missing Host header"
           | 1 =>
               (case getHeader state Headers.Host of
                  NONE => Err "missing Host header"
                | SOME span => parse span)
           | _ => Err "multiple Host headers")
    end

  (* Reads exactly [n] bytes from the buffer/socket. *)
  fun takeExact (state as {readBuffer, parsePos, readLength, ...}: 'a t) n =
    let
      fun loop remaining acc =
        if remaining <= 0 then
          List.rev acc
        else if !parsePos < !readLength then
          let
            val available = !readLength - !parsePos
            val take = Int.min (available, remaining)
            val vec = Word8ArraySlice.vector
              (Word8ArraySlice.slice (readBuffer, !parsePos, SOME take))
            val () = parsePos := !parsePos + take
          in
            loop (remaining - take) (vec :: acc)
          end
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then raise ConnectionClosed
            else loop remaining acc
          end
    in
      Word8Vector.concat (loop n [])
    end

  (* Returns a body buffer large enough to hold [needed] bytes.  The buffer is
     grown geometrically so that appending a body does not allocate once per
     socket chunk. *)
  fun ensureBodyCapacity current needed =
    let
      val capacity = Word8Array.length current
      fun grow capacity =
        if capacity >= needed then capacity else grow (capacity * 2)
    in
      if needed <= capacity then
        current
      else
        let
          val larger = Unsafe.Word8Array.create (grow capacity)
          val () = Word8Array.copy {src = current, dst = larger, di = 0}
        in
          larger
        end
    end

  (* Appends [n] bytes from the read buffer directly into the body buffer. *)
  fun appendToBody ({readBuffer, parsePos, bodyLen, ...}: 'a t) body n =
    let
      val body = ensureBodyCapacity body (!bodyLen + n)
      val () = Word8ArraySlice.copy
        { src = Word8ArraySlice.slice (readBuffer, !parsePos, SOME n)
        , dst = body
        , di = !bodyLen
        }
    in
      parsePos := !parsePos + n;
      bodyLen := !bodyLen + n;
      body
    end

  (* Reads exactly [n] body bytes into the body buffer. *)
  fun readBodyBytes (state as {parsePos, readLength, bodyLen, ...}: 'a t) body n =
    let
      fun loop body remaining =
        if remaining <= 0 then
          body
        else if !parsePos < !readLength then
          let
            val take = Int.min (!readLength - !parsePos, remaining)
            val body = appendToBody state body take
          in
            loop body (remaining - take)
          end
        else
          let
            val () = compact state
            val prevLength = !readLength
            val _ = readChunk state
          in
            if !readLength = prevLength then raise ConnectionClosed
            else loop body remaining
          end
    in
      loop (ensureBodyCapacity body (!bodyLen + n)) n
    end

  fun readLine (state as {readBuffer, parsePos, ...}: 'a t) =
    let
      val chars = ref []
      fun nextByte () =
        if fillAtLeast state 1 then
          let
            val byte = Unsafe.Word8Array.sub (readBuffer, !parsePos)
            val () = parsePos := !parsePos + 1
          in
            byte
          end
        else
          raise ConnectionClosed
      fun loop () =
        let
          val byte = nextByte ()
        in
          if byte = cr then
            let
              val byte = nextByte ()
            in
              if byte = lf then String.implode (List.rev (!chars))
              else raise (BadRequest "malformed line ending")
            end
          else if byte = lf then
            raise (BadRequest "malformed line ending")
          else
            (chars := Byte.byteToChar byte :: !chars; loop ())
        end
    in
      loop ()
    end

  fun parseChunkSize line =
    let
      val (size, _) =
        Substring.splitl (fn ch => ch <> #";") (Substring.full line)
      val size = trim (Substring.string size)
    in
      if size = "" then
        raise (BadRequest "empty chunk size")
      else
        case Int.scan StringCvt.HEX Substring.getc (Substring.full size) of
          SOME (n, rest) =>
            if Substring.isEmpty rest andalso n >= 0 then n
            else raise (BadRequest "invalid chunk size")
        | NONE => raise (BadRequest "invalid chunk size")
    end

  fun readTrailers state =
    let val line = readLine state
    in if line = "" then () else readTrailers state
    end

  fun readChunkedBody state body =
    let
      fun loop body =
        let
          val size = parseChunkSize (readLine state)
        in
          if size = 0 then
            (readTrailers state; body)
          else
            let
              val body = readBodyBytes state body size
              val terminator = Byte.bytesToString (takeExact state 2)
              val () =
                if terminator = "\r\n" then ()
                else raise (BadRequest "missing chunk terminator")
            in
              loop body
            end
        end
    in
      loop body
    end

  fun readContentLength (state as {readBuffer, ...}: 'a t) body span =
    let
      val endPos = #offset span + #len span
    in
      case
        Parser.ParseInt32.bounded readBuffer
          {startPos = #offset span, endPos = endPos}
      of
        (SOME n, pos) =>
          if pos = endPos andalso Int32.toInt n >= 0 then
            readBodyBytes state body (Int32.toInt n)
          else
            raise (Parser.Error Parser.Malformed)
      | (NONE, _) => raise (Parser.Error Parser.Malformed)
    end

  fun readBody (state as {body, bodyLen, ...}: 'a t) =
    let
      val () = bodyLen := 0
      val body =
        if headerHasToken state Headers.Transfer_Encoding "chunked" then
          readChunkedBody state body
        else
          case getHeader state Headers.Content_Length of
            NONE => body
          | SOME span => readContentLength state body span
      val len = !bodyLen
    in
      Word8ArraySlice.vector (Word8ArraySlice.slice (body, 0, SOME len))
    end

  fun drainBody state =
    ignore (readBody state)

  fun reset
    (state as {readBuffer, parsePos, readLength, headers, bodyLen, ...}: 'a t) =
    let
      val remaining = !readLength - !parsePos
    in
      if !parsePos > 0 then
        ( if remaining > 0 then shiftBuffer readBuffer parsePos remaining
          else parsePos := 0
        ; readLength := remaining
        )
      else
        readLength := remaining;
      parsePos := 0;
      HeaderDynarray.truncate (headers, 0);
      bodyLen := 0
    end


  fun httpDate () =
    Date.fmt "%a, %d %b %Y %H:%M:%S GMT" (Date.fromTimeUniv (Time.now ()))

  fun headerNameEquals name (headerName, _) =
    String.map Char.toLower headerName = String.map Char.toLower name

  fun responseHasHeader name ({headers, ...}: response) =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          headerNameEquals name (ResponseHeaderDynArray.sub (headers, i))
          orelse loop (i + 1)
    in
      loop 0
    end

  fun addResponseHeader name value (response as {headers, ...}: response) =
    if responseHasHeader name response then
      response
    else
      ( ResponseHeaderDynArray.update
          (headers, ResponseHeaderDynArray.bound headers + 1, (name, value))
      ; response
      )

  fun responseHasToken ({headers, ...}: response) name token =
    let
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          false
        else
          let
            val (headerName, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            (String.map Char.toLower headerName = String.map Char.toLower name
             andalso
             List.exists (fn part => normalize part = token)
               (String.fields (fn ch => ch = #",") value)) orelse loop (i + 1)
          end
    in
      loop 0
    end

  fun sendAll socket slice =
    let
      fun loop slice =
        if Word8VectorSlice.length slice = 0 then
          ()
        else
          let
            val sent = Socket.sendVec (socket, slice)
          in
            if sent <= 0 then raise ConnectionClosed
            else loop (Word8VectorSlice.subslice (slice, sent, NONE))
          end
    in
      loop slice
    end

  fun sendAll socket slice =
    let
      fun loop slice =
        if Word8VectorSlice.length slice = 0 then
          ()
        else
          let
            val sent = Socket.sendVec (socket, slice)
          in
            if sent <= 0 then raise ConnectionClosed
            else loop (Word8VectorSlice.subslice (slice, sent, NONE))
          end
    in
      loop slice
    end

  fun sendResponse (state as {socket, ...}: 'a t) (response: response) =
    let
      val {status, reason, headers, body} = response
      val () =
        if responseHasHeader "Date" response then
          ()
        else
          ResponseHeaderDynArray.update
            ( headers
            , ResponseHeaderDynArray.bound headers + 1
            , ("Date", httpDate ())
            )
      val () =
        if responseHasHeader "Content-Length" response then
          ()
        else
          ResponseHeaderDynArray.update
            ( headers
            , ResponseHeaderDynArray.bound headers + 1
            , ("Content-Length", Int.toString (Word8Vector.length body))
            )
      val bound = ResponseHeaderDynArray.bound headers
      fun loop i =
        if i > bound then
          ()
        else
          let
            val (name, value) = ResponseHeaderDynArray.sub (headers, i)
          in
            sendAll socket (Word8VectorSlice.full (Byte.stringToBytes
              (name ^ ": " ^ value ^ "\r\n")));
            loop (i + 1)
          end
    in
      sendAll socket (Word8VectorSlice.full (Byte.stringToBytes
        ("HTTP/1.1 " ^ Int.toString status ^ " " ^ reason ^ "\r\n")));
      loop 0;
      sendAll socket (Word8VectorSlice.full (Byte.stringToBytes "\r\n"));
      sendAll socket (Word8VectorSlice.full body)
    end

  fun makeResponse status reason body : response =
    { status = status
    , reason = reason
    , headers = ResponseHeaderDynArray.array (8, ("", ""))
    , body = body
    }

  fun response200 body =
    makeResponse 200 "OK" body
  fun response400 body =
    makeResponse 400 "Bad Request" body
  fun response404 body =
    makeResponse 404 "Not Found" body
  fun response500 body =
    makeResponse 500 "Internal Server Error" body

  fun shouldClose (state: 'a t) version (response: response) =
    let
      val requestClose = headerHasToken state Headers.Connection "close"
      val requestKeepAlive =
        headerHasToken state Headers.Connection "keep-alive"
      val responseClose = responseHasToken response "Connection" "close"
      val responseKeepAlive =
        responseHasToken response "Connection" "keep-alive"
    in
      if responseClose then
        true
      else
        case version of
          Version.HTTP_1_0 => not (requestKeepAlive orelse responseKeepAlive)
        | Version.HTTP_1_1 => requestClose
    end

  fun sendError state status reason =
    let val body = Byte.stringToBytes (reason ^ "\n")
    in (sendResponse state (makeResponse status reason body)) handle _ => ()
    end

  fun handleConnection (state as {readBuffer, parsePos, ...}: 'a t)
    (handler: request -> response) =
    let
      fun readRequestLineIO () =
        let
          fun loop () =
            if hasCRLF state then
              let
                val (requestLine, pos) =
                  Parser.requestLine readBuffer (!parsePos)
                val () = parsePos := pos
              in
                requestLine
              end
            else
              let
                val prevLength = !(#readLength state)
                val _ = readChunk state
              in
                if !(#readLength state) = prevLength then raise ConnectionClosed
                else loop ()
              end
        in
          loop ()
        end

      fun loop () =
        let
          val maybeRequest =
            (let
               val requestLine = readRequestLineIO ()
               val status = readAllHeaders state
               val () =
                 case status of
                   Close => raise ConnectionClosed
                 | _ => ()
               val () =
                 case validateHost state (#version requestLine) of
                   Ok _ => ()
                 | Err message => raise (BadRequest message)
               val headers = materializeHeaders state
               val body = readBody state
             in
               SOME
                 { method = #method requestLine
                 , target = Span.toString readBuffer (#target requestLine)
                 , version = #version requestLine
                 , headers = headers
                 , body = body
                 }
             end)
            handle
              ConnectionClosed => NONE
            | BadRequest _ => (sendError state 400 "Bad Request"; NONE)
            | Parser.Error _ => (sendError state 400 "Bad Request"; NONE)
        in
          case maybeRequest of
            NONE => ()
          | SOME request =>
              let
                val response =
                  handler request
                  handle _ =>
                    response500 (Byte.stringToBytes "Internal error\n")
                val close = shouldClose state (#version request) response
                val response =
                  if close then
                    addResponseHeader "Connection" "close" response
                  else
                    case #version request of
                      Version.HTTP_1_0 =>
                        addResponseHeader "Connection" "keep-alive" response
                    | Version.HTTP_1_1 => response
                val () = sendResponse state response
              in
                if close then () else (reset state; loop ())
              end
        end
    in
      loop ()
    end
end
