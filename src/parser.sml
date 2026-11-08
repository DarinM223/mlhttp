signature LIMITS =
sig
  val maxContentLength: int
  val maxHeaderSize: int
  val maxHeaders: int
  val maxChunkSize: int
end

functor ParseInt(IntN: INTEGER) =
struct
  val zero = Byte.charToByte #"0"
  val nine = Byte.charToByte #"9"

  fun bounded buffer {startPos: int, endPos: int} : IntN.int option * int =
    let
      val pos = ref startPos
      val acc: IntN.int ref = ref (IntN.fromInt 0)
      val valid = ref true
      val overflow = ref false
    in
      while !valid andalso !pos < endPos do
        let
          val d = Unsafe.Word8Array.sub (buffer, !pos)
        in
          if d >= zero andalso d <= nine then
            let
              val digit = IntN.fromInt (Word8.toInt (Word8.- (d, zero)))
              val acc' = let open IntN in !acc * IntN.fromInt 10 + digit end
            in
              if IntN.< (acc', !acc) then (overflow := true; valid := false)
              else (acc := acc'; pos := !pos + 1)
            end
          else
            valid := false
        end;
      if !overflow then (NONE, !pos)
      else if !pos > startPos then (SOME (!acc), !pos)
      else (NONE, !pos)
    end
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
  | RangeNotSatisfiable
  exception Error of status

  fun atEnd buffer pos = pos >= Word8Array.length buffer
  fun remaining buffer pos = Word8Array.length buffer - pos

  fun guard condition status =
    if condition then () else raise (Error status)

  fun peekByteUnsafe buffer pos : Word8.word =
    Unsafe.Word8Array.sub (buffer, pos)
  fun peekByte buffer pos : Word8.word =
    (guard (not (atEnd buffer pos)) Partial; peekByteUnsafe buffer pos)
  fun peekCharUnsafe buffer pos =
    Byte.byteToChar (peekByteUnsafe buffer pos)
  fun peekChar buffer pos =
    Byte.byteToChar (peekByte buffer pos)

  fun eatCharUnsafe expected buffer pos =
    let
      val ch = peekCharUnsafe buffer pos
      val () = guard (ch = expected) Malformed
    in
      pos + 1
    end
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
  fun skipWhileBounded f buffer {startPos: pos, endPos: pos} =
    let
      val p = ref startPos
    in
      while !p < endPos andalso f (Unsafe.Word8Array.sub (buffer, !p)) do
        p := !p + 1;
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

  (* TODO: parse Accept Range requests, parse host (required), parse Content Length,
     parse ETag *)

  val zero = Byte.charToByte #"0"
  val nine = Byte.charToByte #"9"

  datatype 'a result = Ok of 'a | Err of status

  structure ParseInt32 = ParseInt(Int32)
  structure ParseInt64 = ParseInt(Int64)

  (* TODO: validate if string in "[]"" is a valid IPv6 address *)
  fun parseHost buffer (span: Span.t) : (string * Int32.int option) option * pos =
    let
      val startPos = #offset span
      val endPos = startPos + #len span
      fun skipWs pos =
        skipWhileBounded (BufferUtils.isSpace o Byte.byteToChar) buffer
          {startPos = pos, endPos = endPos}
      val startPos = skipWs startPos
      val pos = ref startPos
      fun parseHost () =
        case peekCharUnsafe buffer (!pos) of
          #"[" =>
            let
              val () =
                while !pos < endPos andalso peekCharUnsafe buffer (!pos) <> #"]" do
                  pos := !pos + 1
            in
              if !pos >= endPos then
                NONE
              else
                SOME (Span.toString buffer
                  {offset = startPos + 1, len = !pos - startPos - 1})
                before pos := !pos + 1
            end
        | _ =>
            let
              fun endsChar ch = ch = #":" orelse Char.isSpace ch
              val () =
                while
                  !pos < endPos
                  andalso not (endsChar (peekCharUnsafe buffer (!pos)))
                do pos := !pos + 1
            in
              SOME (Span.toString buffer
                {offset = startPos, len = !pos - startPos})
            end
      fun parseOptionalPort pos =
        if pos < endPos andalso peekCharUnsafe buffer pos = #":" then
          (* If ':' character exists, port must be parsable
             otherwise the header is malformed *)
          (case ParseInt32.bounded buffer {startPos = pos + 1, endPos = endPos} of
             (SOME port, pos) => (SOME port, pos)
           | (NONE, _) => raise (Error Malformed))
        else
          (NONE, pos)
    in
      if !pos >= endPos then
        (NONE, !pos)
      else
        case parseHost () of
          SOME host =>
            let val (port, pos) = parseOptionalPort (!pos)
            in (SOME (host, port), pos)
            end
        | NONE => (NONE, !pos)
    end

  local
    fun parseSingleRange buffer {startPos: pos, endPos: pos} =
      let
        val pos =
          skipWhileBounded (BufferUtils.isSpace o Byte.byteToChar) buffer
            {startPos = startPos, endPos = endPos}
      in
        if pos >= endPos then
          (NONE, pos)
        else
          let
            val c = peekCharUnsafe buffer pos
          in
            if c = #"-" then
              case
                ParseInt64.bounded buffer {startPos = pos + 1, endPos = endPos}
              of
                (SOME 0, endPos) => (NONE, endPos)
              | (SOME suffix, endPos) => (SOME (~1, suffix), endPos)
              | (NONE, endPos) => (NONE, endPos)
            else
              case ParseInt64.bounded buffer {startPos = pos, endPos = endPos} of
                (SOME start, pos) =>
                  if pos >= endPos then
                    (NONE, pos)
                  else if peekCharUnsafe buffer pos <> #"-" then
                    (NONE, pos)
                  else
                    let
                      val pos = pos + 1
                      val isOpenRange =
                        pos >= endPos
                        orelse
                        let val c = peekCharUnsafe buffer pos
                        in c = #"," orelse Char.isSpace c
                        end
                    in
                      if isOpenRange then
                        (SOME (start, ~1), pos)
                      else
                        case
                          ParseInt64.bounded buffer
                            {startPos = pos, endPos = endPos}
                        of
                          (SOME endd, pos) =>
                            if endd < start then (NONE, pos)
                            else (SOME (start, endd), pos)
                        | (NONE, pos) => (NONE, pos)
                    end
              | (NONE, pos) => (NONE, pos)
          end
      end
  in
    fun parseRanges buffer (ranges: (Int64.int * Int64.int) array)
      (rangesCount: int) (span: Span.t) : bool * int =
      let
        val startPos = #offset span
        val endPos = startPos + #len span
        val pos = ref startPos
        val () =
          while !pos < endPos andalso peekCharUnsafe buffer (!pos) <> #"=" do
            pos := !pos + 1
        (* Check for "bytes" region *)
        val () =
          if !pos - startPos <> 5 then raise (Error InvalidTarget) else ()
        fun checkChar (i, ch) =
          Char.toLower (peekCharUnsafe buffer (startPos + i)) = ch
        val () =
          if
            checkChar (0, #"b") andalso checkChar (1, #"y")
            andalso checkChar (2, #"t") andalso checkChar (3, #"e")
            andalso checkChar (4, #"s")
          then ()
          else raise (Error InvalidTarget)
        val () = pos := !pos + 1
        val count = ref rangesCount
        val valid = ref true
        fun skipWs () =
          pos
          :=
          skipWhileBounded (BufferUtils.isSpace o Byte.byteToChar) buffer
            {startPos = !pos, endPos = endPos}
      in
        while !valid andalso !pos < endPos andalso !count < Array.length ranges do
          ( skipWs ()
          ; case parseSingleRange buffer {startPos = !pos, endPos = endPos} of
              (SOME range, pos') =>
                ( pos := pos'
                ; Unsafe.Array.update (ranges, !count, range)
                ; count := !count + 1
                ; skipWs ()
                ; if !pos < endPos then
                    (if peekCharUnsafe buffer (!pos) = #"," then pos := !pos + 1
                     else valid := false)
                  else
                    ()
                )
            | (NONE, pos') => (pos := pos'; valid := false)
          );
        (!valid, !count)
      end
  end

  fun parseETag buffer (span: Span.t) =
    if #len span < 2 then
      raise (Error InvalidTarget)
    else
      let
        val pos = #offset span
        val c1 = peekCharUnsafe buffer (pos + 1)
        val (weak, pos) =
          if
            peekCharUnsafe buffer pos = #"W"
            andalso peekCharUnsafe buffer (pos + 1) = #"/"
            andalso #len span >= 4
          then (true, pos + 2)
          else (false, pos)
      in
        if
          peekCharUnsafe buffer pos = #"\""
          andalso peekCharUnsafe buffer (#offset span + #len span - 1) = #"\""
        then (weak, {offset = pos + 1, len = #len span - pos - 2})
        else raise (Error InvalidTarget)
      end

  datatype match_cond = Any | Tags | Empty

  fun parseIfMatch buffer (tags: (bool * Span.t) array) (tagsCount: int)
    (span: Span.t) =
    let
      val endPos = #offset span + #len span
      val ows = fn pos =>
        skipWhileBounded (BufferUtils.isSpace o Byte.byteToChar) buffer
          {startPos = pos, endPos = endPos}
      val pos = ows (#offset span)
    in
      if pos >= endPos then
        (* No * or tags in header *)
        raise (Error InvalidTarget)
      else if peekCharUnsafe buffer pos = #"*" then
        (* Ok if all spaces after, otherwise malformed *)
        if ows pos >= endPos then (Any, 0) else raise (Error Malformed)
      else
        let
          fun spaceOrComma ch = BufferUtils.isSpace ch orelse ch = #","
          val skip = fn pos =>
            skipWhileBounded (spaceOrComma o Byte.byteToChar) buffer
              {startPos = pos, endPos = endPos}
          val pos = ref pos
          val count = ref tagsCount
        in
          while !pos < endPos do
            let
              val start = !pos
              val () =
                if
                  start + 1 < endPos andalso peekCharUnsafe buffer start = #"W"
                  andalso peekCharUnsafe buffer (start + 1) = #"/"
                then pos := start + 2
                else pos := start
              val quotes = ref false
              val () =
                if !pos < endPos andalso peekCharUnsafe buffer (!pos) = #"\"" then
                  (quotes := true; pos := !pos + 1)
                else
                  ()
              val () =
                while
                  !pos < endPos
                  andalso
                  (!quotes
                   orelse
                   (peekCharUnsafe buffer (!pos) <> #","
                    andalso peekCharUnsafe buffer (!pos) <> #" "))
                do ( if peekCharUnsafe buffer (!pos) = #"\"" then
                       if !quotes then quotes := false
                       else raise (Error Malformed)
                     else
                       ()
                   ; pos := !pos + 1
                   )
              (* make span for etag by looking for ',' after '\"' if quotes are on *)
              val span = {offset = start, len = !pos - start}
              val (weak, tag) = parseETag buffer span
            in
              pos := skip (!pos);
              Array.update (tags, !count, (weak, tag));
              count := !count + 1
            end;
          (Tags, !count)
        end
    end

  local
    fun parseDayname buffer pos =
      case
        ( peekCharUnsafe buffer pos
        , peekCharUnsafe buffer (pos + 1)
        , peekCharUnsafe buffer (pos + 2)
        )
      of
        (#"M", #"o", #"n") => 1
      | (#"T", #"u", #"e") => 2
      | (#"W", #"e", #"d") => 3
      | (#"T", #"h", #"u") => 4
      | (#"F", #"r", #"i") => 5
      | (#"S", #"a", #"t") => 6
      | (#"S", #"u", #"n") => 7
      | _ => raise (Error Malformed)

    fun parseTwoDigit buffer pos =
      let
        val d1 = peekByteUnsafe buffer pos
        val d2 = peekByteUnsafe buffer (pos + 1)
      in
        if d1 >= zero andalso d1 <= nine andalso d2 >= zero andalso d2 <= nine then
          (d1 - zero) * 0w10 + (d2 - zero)
        else
          raise (Error Malformed)
      end
    fun parseFourDigit buffer pos : Word16.word =
      let
        val d1 = peekByteUnsafe buffer pos
        val d2 = peekByteUnsafe buffer (pos + 1)
        val d3 = peekByteUnsafe buffer (pos + 2)
        val d4 = peekByteUnsafe buffer (pos + 3)
        val u16 = Word16.fromLarge o Word8.toLarge
      in
        if
          d1 >= zero andalso d1 <= nine andalso d2 >= zero andalso d2 <= nine
          andalso d3 >= zero andalso d3 <= nine andalso d4 >= zero
          andalso d4 <= nine
        then
          u16 (d1 - zero) * 0w1000 + u16 (d2 - zero) * 0w100
          + u16 (d3 - zero) * 0w10 + u16 (d4 - zero)
        else
          raise (Error Malformed)
      end

    fun parseMonth buffer pos =
      case
        ( peekCharUnsafe buffer pos
        , peekCharUnsafe buffer (pos + 1)
        , peekCharUnsafe buffer (pos + 2)
        )
      of
        (#"J", #"a", #"n") => Date.Jan
      | (#"F", #"e", #"b") => Date.Feb
      | (#"M", #"a", #"r") => Date.Mar
      | (#"A", #"p", #"r") => Date.Apr
      | (#"M", #"a", #"y") => Date.May
      | (#"J", #"u", #"n") => Date.Jun
      | (#"J", #"u", #"l") => Date.Jul
      | (#"A", #"u", #"g") => Date.Aug
      | (#"S", #"e", #"p") => Date.Sep
      | (#"O", #"c", #"t") => Date.Oct
      | (#"N", #"o", #"v") => Date.Nov
      | (#"D", #"e", #"c") => Date.Dec
      | _ => raise (Error Malformed)

    fun parseIMFFixdate buffer (span: Span.t) =
      if #len span < 29 then
        raise (Error InvalidTarget)
      else
        let
          val dayName = parseDayname buffer (#offset span)
          val pos = #offset span + 3
          val pos = eatCharUnsafe #"," buffer pos
          val pos = eatCharUnsafe #" " buffer pos
          val day = parseTwoDigit buffer pos
          val pos = eatCharUnsafe #" " buffer (pos + 2)
          val month = parseMonth buffer pos
          val pos = eatCharUnsafe #" " buffer (pos + 3)
          val year = parseFourDigit buffer pos
          val pos = eatCharUnsafe #" " buffer (pos + 4)
          val hour = parseTwoDigit buffer pos
          val pos = eatCharUnsafe #":" buffer (pos + 2)
          val min = parseTwoDigit buffer pos
          val pos = eatCharUnsafe #":" buffer (pos + 2)
          val sec = parseTwoDigit buffer pos
          val pos = eatCharUnsafe #" " buffer (pos + 2)
          val pos = eatCharUnsafe #"G" buffer pos
          val pos = eatCharUnsafe #"M" buffer pos
          val pos = eatCharUnsafe #"T" buffer pos
        in
          ( Date.date
              { year = Word16.toInt year
              , month = month
              , day = Word8.toInt day
              , hour = Word8.toInt hour
              , minute = Word8.toInt min
              , second = Word8.toInt sec
              , offset = SOME Time.zeroTime
              }
          , pos
          )
        end
    fun parseRFC850Date buffer (span: Span.t) =
      let
        (* Skip day of the week, not necessary for parsing *)
        val pos = ref (#offset span)
        val () =
          while
            !pos < #offset span + 10
            andalso not (peekCharUnsafe buffer (!pos) = #",")
          do pos := !pos + 1
        val pos =
          if
            !pos >= #offset span + #len span
            orelse peekCharUnsafe buffer (!pos) <> #","
          then raise (Error InvalidTarget)
          else eatCharUnsafe #"," buffer (!pos)
        val pos = eatCharUnsafe #" " buffer pos
        val day = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #"-" buffer (pos + 2)
        val month = parseMonth buffer pos
        val pos = eatCharUnsafe #"-" buffer (pos + 3)
        val year = Word8.toInt (parseTwoDigit buffer pos)
        val pos = eatCharUnsafe #" " buffer (pos + 2)
        val hour = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #":" buffer (pos + 2)
        val min = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #":" buffer (pos + 2)
        val sec = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #" " buffer (pos + 2)
        val pos = eatCharUnsafe #"G" buffer pos
        val pos = eatCharUnsafe #"M" buffer pos
        val pos = eatCharUnsafe #"T" buffer pos
      in
        ( Date.date
            { year = (if year >= 70 then 1900 + year else 2000 + year)
            , month = month
            , day = Word8.toInt day
            , hour = Word8.toInt hour
            , minute = Word8.toInt min
            , second = Word8.toInt sec
            , offset = SOME Time.zeroTime
            }
        , pos
        )
      end
    fun parseAsctimeDate buffer (span: Span.t) =
      let
        val dayName = parseDayname buffer (#offset span)
        val pos = #offset span + 3
        val pos = eatCharUnsafe #" " buffer pos
        val month = parseMonth buffer pos
        val pos = eatCharUnsafe #" " buffer (pos + 3)
        val day =
          if peekCharUnsafe buffer pos = #" " then
            let
              val ch = peekByteUnsafe buffer (pos + 1)
            in
              if ch >= zero andalso ch <= nine then ch - zero
              else raise (Error Malformed)
            end
          else
            parseTwoDigit buffer pos
        val pos = eatCharUnsafe #" " buffer (pos + 2)
        val hour = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #":" buffer (pos + 2)
        val min = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #":" buffer (pos + 2)
        val sec = parseTwoDigit buffer pos
        val pos = eatCharUnsafe #" " buffer (pos + 2)
        val year = parseFourDigit buffer pos
      in
        ( Date.date
            { year = Word16.toInt year
            , month = month
            , day = Word8.toInt day
            , hour = Word8.toInt hour
            , minute = Word8.toInt min
            , second = Word8.toInt sec
            , offset = SOME Time.zeroTime
            }
        , pos + 4
        )
      end
  in
    fun parseDate buffer (span: Span.t) =
      if #len span < 24 then
        raise (Error InvalidTarget)
      else
        case peekCharUnsafe buffer (#offset span + 3) of
          #"," => parseIMFFixdate buffer span
        | #" " => parseAsctimeDate buffer span
        | _ => parseRFC850Date buffer span
  end
(*#showBasis "parser_643.basis"*)
end
