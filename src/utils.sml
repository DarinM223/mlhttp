structure Span =
struct
  type t = {offset: int, len: int}
  val empty = {offset = 0, len = 0}
  fun toSlice buffer ({offset, len}: t) =
    Word8ArraySlice.slice (buffer, offset, SOME len)
  fun toString buffer =
    Byte.bytesToString o Word8ArraySlice.vector o toSlice buffer
  fun equal buffer (span1: t) (span2: t) =
    #len span1 = #len span2
    andalso
    (#offset span1 = #offset span2
     orelse
     let
       val i = ref 0
       val eq = ref true
     in
       while !eq andalso !i < #len span1 do
         if
           Unsafe.Word8Array.sub (buffer, #offset span1 + !i)
           = Unsafe.Word8Array.sub (buffer, #offset span2 + !i)
         then i := !i + 1
         else eq := false;
       !eq
     end)
  fun equalString buffer (span: t) str =
    #len span = String.size str
    andalso
    let
      val i = ref 0
      val eq = ref true
    in
      while !eq andalso !i < #len span do
        if
          Unsafe.Word8Array.sub (buffer, #offset span + !i)
          = Byte.charToByte (Unsafe.CharVector.sub (str, !i))
        then i := !i + 1
        else eq := false;
      !eq
    end

  fun equalStringIgnoreCase buffer (span: t) (s: string) =
    #len span = String.size s
    andalso
    let
      val i = ref 0
      val equal = ref true
    in
      while !equal andalso !i < #len span do
        (if
           Char.toLower (Byte.byteToChar (Unsafe.Word8Array.sub
             (buffer, #offset span + !i))) = Char.toLower (String.sub (s, !i))
         then i := !i + 1
         else equal := false);
      !equal
    end

  fun toLower buffer ({offset, len}: t) =
    let
      val i = ref 0
    in
      while !i < len do
        let
          val ch = Unsafe.Word8Array.sub (buffer, offset + !i)
          val ch = Byte.charToByte (Char.toLower (Byte.byteToChar ch))
        in
          Unsafe.Word8Array.update (buffer, offset + !i, ch);
          i := !i + 1
        end
    end

  fun endPos ({offset, len}: t) = offset + len

  fun trim buffer (span as {offset, len}: t) =
    let
      val stop = ref (offset + len)
      val start = ref offset
    in
      while
        !start < !stop
        andalso
        Char.isSpace (Byte.byteToChar (Unsafe.Word8Array.sub (buffer, !start)))
      do start := !start + 1;
      while
        !stop > !start
        andalso
        Char.isSpace (Byte.byteToChar (Unsafe.Word8Array.sub
          (buffer, !stop - 1)))
      do stop := !stop - 1;
      {offset = !start, len = !stop - !start}
    end

  fun isStar buffer (span: t) =
    #len span = 1
    andalso
    Byte.byteToChar (Unsafe.Word8Array.sub (buffer, #offset span)) = #"*"

  fun indexOf buffer (span: t) (byte: Word8.word) =
    let
      val endPos = endPos span
      val i = ref (#offset span)
    in
      while !i < endPos andalso Unsafe.Word8Array.sub (buffer, !i) <> byte do
        i := !i + 1;
      if !i < endPos then !i else ~1
    end

  (* Splits on [delim], ignoring delimiters inside quoted strings. *)
  fun splitTopLevelSpans (delim: char) buffer (span: t) =
    let
      val startPos = #offset span
      val endPos = startPos + #len span
      val result = ref []
      val start = ref startPos
      val inQuotes = ref false
      val escaped = ref false
      val i = ref startPos
    in
      while !i < endPos do
        let
          val c = Byte.byteToChar (Unsafe.Word8Array.sub (buffer, !i))
        in
          ( if !escaped then
              escaped := false
            else if !inQuotes andalso c = #"\\" then
              escaped := true
            else if c = #"\"" then
              inQuotes := not (!inQuotes)
            else if c = delim andalso not (!inQuotes) then
              ( result := {offset = !start, len = !i - !start} :: !result
              ; start := !i + 1
              )
            else
              ()
          ; i := !i + 1
          )
        end;
      result := {offset = !start, len = endPos - !start} :: !result;
      List.rev (!result)
    end

  fun unquote buffer (span as {offset, len}: t) =
    if
      len >= 2
      andalso Byte.byteToChar (Unsafe.Word8Array.sub (buffer, offset)) = #"\""
      andalso
      Byte.byteToChar (Unsafe.Word8Array.sub (buffer, offset + len - 1)) = #"\""
    then {offset = offset + 1, len = len - 2}
    else span

  fun nonEmptySpans delim buffer span =
    List.filter (fn part => #len (trim buffer part) > 0)
      (splitTopLevelSpans delim buffer span)

(*#showBasis "utils_95.basis"*)
end

structure BufferUtils =
struct
  fun findRegisteredNurse (buf: Word8Array.array) (pos: int) (len: int) =
    let
      val p = ref pos
      val found = ref false
    in
      while not (!found) andalso !p < len - 1 do
        let
          val a = Byte.byteToChar (Unsafe.Word8Array.sub (buf, !p))
          val b = Byte.byteToChar (Unsafe.Word8Array.sub (buf, !p + 1))
        in
          case (a, b) of
            (#"\r", #"\n") => found := true
          | _ => p := (!p) + 1
        end;
      if !found then !p else ~1
    end

  val tokenChars =
    [ #"!"
    , #"#"
    , #"$"
    , #"%"
    , #"&"
    , #"'"
    , #"*"
    , #"+"
    , #"-"
    , #"."
    , #"^"
    , #"_"
    , #"`"
    , #"|"
    , #"~"
    ]
  fun isToken (ch: char) =
    (ch >= #"a" andalso ch <= #"z") orelse (ch >= #"A" andalso ch <= #"Z")
    orelse List.exists (fn ch' => ch = ch') tokenChars
  fun isSpace ch = ch = #" " orelse ch = #"\t"
end
