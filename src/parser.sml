signature LIMITS =
sig
  val maxContentLength: int
  val maxHeaderSize: int
  val maxHeaders: int
  val maxChunkSize: int
end

structure Parser =
struct
  type pos = int

  datatype status =
    Complete
  | Partial
  | Malformed
  | InvalidMethod
  | InvalidTarget
  exception Error of status

  fun atEnd buffer pos = pos >= Word8Array.length buffer
  fun remaining buffer pos = Word8Array.length buffer - pos

  fun guard condition status =
    if condition then () else raise (Error status)

  fun peekByte buffer pos : Word8.word =
    ( guard (not (atEnd buffer pos)) Partial
    ; Unsafe.Word8Array.sub (buffer, pos)
    )
  fun peekChar buffer pos =
    Byte.byteToChar (peekByte buffer pos)

  fun eatChar expected buffer pos =
    let
      val ch = peekChar buffer pos
      val () = guard (ch = expected) Malformed
    in
      pos + 1
    end
  fun eatString expected buffer pos =
    let
      val len = String.size expected
      val () = guard (remaining buffer pos >= len) Partial
      val i = ref 0
    in
      while !i < len do
        ( guard
            (Unsafe.CharVector.sub (expected, !i)
             = Byte.byteToChar (Unsafe.Word8Array.sub (buffer, pos + !i)))
            Malformed
        ; i := !i + 1
        );
      pos + len
    end
  fun eatCtrlf buffer pos =
    let val pos = eatChar #"\r" buffer pos
    in eatChar #"\n" buffer pos
    end

  fun takeWhile f buffer pos =
    let
      val p = ref pos
    in
      while
        not (atEnd buffer (!p)) andalso f (Unsafe.Word8Array.sub (buffer, !p))
      do p := !p + 1;
      ({offset = pos, len = !p - pos}, !p)
    end
  fun skipWhile f buffer pos =
    let
      val p = ref pos
    in
      while
        not (atEnd buffer (!p)) andalso f (Unsafe.Word8Array.sub (buffer, !p))
      do p := !p + 1;
      !p
    end

  fun httpVersion buffer pos : Version.t * pos =
    let
      val pos = eatString "HTTP/1." buffer pos
      val ch = peekChar buffer pos
      val pos = eatChar ch buffer pos
    in
      if ch = #"0" then (Version.HTTP_1_0, pos)
      else if ch = #"1" then (Version.HTTP_1_1, pos)
      else raise (Error Malformed)
    end
  fun httpMethod buffer pos : Method.t * pos =
    let
      val (span, pos) = takeWhile (Char.isAlpha o Byte.byteToChar) buffer pos
      val method =
        case #len span of
          3 =>
            if Span.equalString buffer span "GET" then Method.GET
            else if Span.equalString buffer span "PUT" then Method.PUT
            else raise (Error InvalidMethod)
        | 4 =>
            if Span.equalString buffer span "POST" then Method.POST
            else if Span.equalString buffer span "HEAD" then Method.HEAD
            else raise (Error InvalidMethod)
        | 5 =>
            if Span.equalString buffer span "PATCH" then Method.PATCH
            else if Span.equalString buffer span "TRACE" then Method.TRACE
            else raise (Error InvalidMethod)
        | 6 =>
            if Span.equalString buffer span "DELETE" then Method.DELETE
            else raise (Error InvalidMethod)
        | 7 =>
            if Span.equalString buffer span "OPTIONS" then Method.OPTIONS
            else if Span.equalString buffer span "CONNECT" then Method.CONNECT
            else raise (Error InvalidMethod)
        | _ => raise (Error InvalidMethod)
    in
      (method, pos)
    end
  fun httpTarget buffer pos : Span.t * pos =
    let
      fun isEnd ch = ch = #" " orelse ch = #"\r"
      val (target, pos) = takeWhile (not o isEnd o Byte.byteToChar) buffer pos
    in
      if #len target = 0 then raise (Error InvalidTarget) else (target, pos)
    end

  fun requestLine buffer pos :
    {method: Method.t, target: Span.t, version: Version.t} * pos =
    let
      val (method, pos) = httpMethod buffer pos
      val pos = eatChar #" " buffer pos
      val (target, pos) = httpTarget buffer pos
      val pos = eatChar #" " buffer pos
      val (version, pos) = httpVersion buffer pos
      val pos = eatCtrlf buffer pos
    in
      ({method = method, target = target, version = version}, pos)
    end
  fun header buffer pos : {header: Headers.t, value: Span.t} * pos =
    let
      val (name, pos) =
        takeWhile (BufferUtils.isToken o Byte.byteToChar) buffer pos
      val () = guard (#len name > 0) Malformed
      val pos = eatChar #":" buffer pos
      val valueStart =
        skipWhile (BufferUtils.isSpace o Byte.byteToChar) buffer pos
      val ctrlfPos =
        BufferUtils.findRegisteredNurse buffer valueStart
          (Word8Array.length buffer)
      val () = guard (ctrlfPos >= 0) Partial
      val valueEnd = ref ctrlfPos
    in
      while
        !valueEnd > valueStart
        andalso
        BufferUtils.isSpace (Byte.byteToChar (Unsafe.Word8Array.sub
          (buffer, !valueEnd - 1)))
      do valueEnd := !valueEnd - 1;
      Span.toLower buffer name;
      ( { header = Headers.fromSpan buffer name
        , value = {offset = valueStart, len = !valueEnd - valueStart}
        }
      , ctrlfPos + 2
      )
    end
  fun isHeadersEnd buffer pos : bool =
    remaining buffer pos >= 2
    andalso Byte.byteToChar (Unsafe.Word8Array.sub (buffer, pos)) = #"\r"
    andalso Byte.byteToChar (Unsafe.Word8Array.sub (buffer, pos + 1)) = #"\n"
end
