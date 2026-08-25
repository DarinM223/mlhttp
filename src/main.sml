structure Span = struct type t = {offset: int, len: int} end

signature LIMITS =
sig
  val maxContentLength: int
  val maxHeaderSize: int
  val maxHeaders: int
  val maxChunkSize: int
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
end

structure Parser =
struct
  datatype status = Complete | Partial | Malformed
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

(*#showBasis "main_63.basis"*)
end

structure Reader =
struct
  val chunkSize = 1024
  val bufferSize = chunkSize * 4
  val buffer = Unsafe.Word8Array.create bufferSize
  type t = {buffer: Word8Array.array, read: int ref}

  fun readChunk ({buffer, read, ...}: t)
    (socket: ('a, Socket.active Socket.stream) Socket.sock) =
    let
      val slice = Word8ArraySlice.slice (buffer, !read, NONE)
      val n = Socket.recvArr (socket, slice)
      val () = read := (!read) + n
      val _ = Unsafe.Word8Array.sub (buffer, n)
    in
      ()
    end
end

(*#showBasis "main_42.basis"*)
