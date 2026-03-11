structure Span = struct type t = {offset: int, len: int} end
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
structure Parser = struct datatype status = Complete | Partial end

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
