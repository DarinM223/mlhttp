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
