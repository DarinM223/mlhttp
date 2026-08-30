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
      val span = {offset = !read, len = n}
      val () = read := !read + n
    in
      span
    end

  fun readRequestLine ({buffer, read}: t)
    (socket: ('a, Socket.active Socket.stream) Socket.sock) =
    let in raise Fail ""
    end
end

(*#showBasis "main_42.basis"*)
