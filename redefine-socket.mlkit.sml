signature SOCKET =
sig
  include SOCKET
  val recvArr: ('af, active stream) sock * Word8ArraySlice.slice -> int
end

structure Socket =
struct
  open Socket
  (* MLKit's basis does not provide Socket.recvArr, only Socket.recvVec.
     Receive into a vector and copy it into the caller's reusable slice. *)
  fun recvArr (socket, slice) =
    let
      val length = Word8ArraySlice.length slice
    in
      if length = 0 then
        0
      else
        let
          val chunk = Socket.recvVec (socket, length)
          val count = Word8Vector.length chunk
          val (dst, offset, _) = Word8ArraySlice.base slice
        in
          if count = 0 then
            0
          else
            ( Word8ArraySlice.copyVec
                {src = Word8VectorSlice.full chunk, dst = dst, di = offset}
            ; count
            )
        end
    end
end
