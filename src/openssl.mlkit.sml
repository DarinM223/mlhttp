structure OpenSSL: OPENSSL =
struct
  (* MLKit's auto conversion passes foreignptr as its ML representation
     (0xffffffffffffffff for the null pointer) rather than as a C pointer.
     Keep pointers in a base word type so they are passed and returned
     unchanged. *)
  type ptr = Word64.word
  type ctx = ptr

  type ssl =
    {raw: ptr, readScratch: Word8Array.array, writeScratch: Word8Array.array}

  exception Error of string

  val sslFiletypePem = 1
  val maxRecordSize = 16384

  (* SSL_get_error results. *)
  val errorNone = 0
  val errorSsl = 1
  val errorWantRead = 2
  val errorWantWrite = 3
  val errorSyscall = 5
  val errorZeroReturn = 6

  datatype method = Server | Client

  datatype verify = NoVerify | VerifyPeer | VerifyPeerOrFail

  type contextOptions =
    { method: method
    , certificate: string option
    , privateKey: string option
    , caFile: string option
    , verify: verify
    }

  val null: ptr = 0w0

  val OPENSSL_init_ssl: Word64.word * ptr -> int = fn (a, ptr) =>
    prim ("@OPENSSL_init_ssl", (a, ptr))
  val TLS_server_method: unit -> ptr = fn () => prim ("@TLS_server_method", ())
  val TLS_client_method: unit -> ptr = fn () => prim ("@TLS_client_method", ())
  val SSL_CTX_new: ptr -> ptr = fn ptr => prim ("@SSL_CTX_new", ptr)
  val SSL_CTX_free: ptr -> unit = fn ptr => prim ("@SSL_CTX_free", ptr)
  val SSL_CTX_use_certificate_file: ptr * string * int -> int =
    fn (ptr, str, i) => prim ("@SSL_CTX_use_certificate_file", (ptr, str, i))
  val SSL_CTX_use_PrivateKey_file: ptr * string * int -> int = fn (p, s, i) =>
    prim ("@SSL_CTX_use_PrivateKey_file", (p, s, i))
  val SSL_CTX_check_private_key: ptr -> int = fn p =>
    prim ("@SSL_CTX_check_private_key", p)
  val SSL_CTX_load_verify_locations: ptr * string * ptr -> int =
    fn (p, s, cb) => prim ("@SSL_CTX_load_verify_locations", (p, s, cb))
  val SSL_CTX_set_verify: ptr * int * ptr -> unit = fn (p, i, cb) =>
    prim ("@SSL_CTX_set_verify", (p, i, cb))
  val SSL_new: ptr -> ptr = fn p => prim ("@SSL_new", p)
  val SSL_free: ptr -> unit = fn p => prim ("@SSL_free", p)
  val SSL_set_fd: ptr * int -> int = fn (p, i) => prim ("@SSL_set_fd", (p, i))
  val SSL_accept: ptr -> int = fn p => prim ("@SSL_accept", p)
  val SSL_connect: ptr -> int = fn p => prim ("@SSL_connect", p)
  val SSL_read: ptr * Word8Array.array * int -> int = fn (p, a, i) =>
    prim ("@SSL_read", (p, a, i))
  val SSL_write: ptr * Word8Array.array * int -> int = fn (p, a, i) =>
    prim ("@SSL_write", (p, a, i))
  val SSL_get_error: ptr * int -> int = fn (p, i) =>
    prim ("@SSL_get_error", (p, i))
  val SSL_shutdown: ptr -> int = fn p => prim ("@SSL_shutdown", p)
  val ERR_get_error: unit -> Word64.word = fn () => prim ("@ERR_get_error", ())
  val ERR_error_string_n: Word64.word * Word8Array.array * Word64.word -> unit =
    fn (e, a, n) => prim ("@ERR_error_string_n", (e, a, n))
  val ERR_clear_error: unit -> unit = fn () => prim ("@ERR_clear_error", ())

  fun lastError () =
    let
      val code = ERR_get_error ()
    in
      if code = 0w0 then
        "unknown OpenSSL error"
      else
        let
          val buffer = Word8Array.array (256, 0w0)
          val () = ERR_error_string_n
            (code, buffer, Word64.fromInt (Word8Array.length buffer))
          val length = ref 0
          val () =
            while
              !length < Word8Array.length buffer
              andalso Unsafe.Word8Array.sub (buffer, !length) <> 0w0
            do length := !length + 1
        in
          Byte.bytesToString (Word8ArraySlice.vector (Word8ArraySlice.slice
            (buffer, 0, SOME (!length))))
        end
    end

  fun failure operation =
    Error (operation ^ ": " ^ lastError ())

  fun ensureInit () =
    ( ERR_clear_error ()
    ; if OPENSSL_init_ssl (0w0, null) = 1 then ()
      else raise failure "OPENSSL_init_ssl"
    )

  fun verifyFlags verify =
    case verify of
      NoVerify => 0
    | VerifyPeer => 1
    | VerifyPeerOrFail => 3

  fun newContext {method, certificate, privateKey, caFile, verify} =
    let
      val () = ensureInit ()
      val methodHandle =
        case method of
          Server => TLS_server_method ()
        | Client => TLS_client_method ()
      val context = SSL_CTX_new methodHandle
      fun cleanup () =
        if context = null then () else SSL_CTX_free context
      fun useFile operation f path =
        if f (context, path, sslFiletypePem) = 1 then ()
        else raise failure operation
      val () = if context = null then raise failure "SSL_CTX_new" else ()
      val () = SSL_CTX_set_verify (context, verifyFlags verify, null)
      val () =
        case caFile of
          NONE => ()
        | SOME path =>
            if SSL_CTX_load_verify_locations (context, path, null) = 1 then ()
            else raise failure "SSL_CTX_load_verify_locations"
      val () =
        case certificate of
          NONE => ()
        | SOME path =>
            useFile "SSL_CTX_use_certificate_file" SSL_CTX_use_certificate_file
              path
      val () =
        case privateKey of
          NONE => ()
        | SOME path =>
            useFile "SSL_CTX_use_PrivateKey_file" SSL_CTX_use_PrivateKey_file
              path
      val () =
        if
          Option.isSome certificate andalso Option.isSome privateKey
          andalso SSL_CTX_check_private_key context <> 1
        then raise failure "SSL_CTX_check_private_key"
        else ()
    in
      context
      handle e => (cleanup (); raise e)
    end

  fun freeContext context = SSL_CTX_free context

  fun newConnection context =
    let
      val () = ERR_clear_error ()
      val raw = SSL_new context
    in
      if raw = null then
        raise failure "SSL_new"
      else
        { raw = raw
        , readScratch = Unsafe.Word8Array.create maxRecordSize
        , writeScratch = Unsafe.Word8Array.create maxRecordSize
        }
    end

  fun setFd (ssl: ssl, fd) =
    ( ERR_clear_error ()
    ; if SSL_set_fd (#raw ssl, fd) = 1 then () else raise failure "SSL_set_fd"
    )

  fun handshake operation f (ssl: ssl) =
    let
      val raw = #raw ssl
      val () = ERR_clear_error ()
      fun loop () =
        let
          val result = f raw
          val error = SSL_get_error (raw, result)
        in
          if result = 1 then
            ()
          else if error = errorWantRead orelse error = errorWantWrite then
            loop ()
          else
            raise failure operation
        end
    in
      loop ()
    end

  fun accept ssl =
    handshake "SSL_accept" SSL_accept ssl
  fun connect ssl =
    handshake "SSL_connect" SSL_connect ssl

  fun read ((ssl: ssl), slice) =
    let
      val {raw, readScratch, ...} = ssl
      val length =
        Int.min (Word8ArraySlice.length slice, Word8Array.length readScratch)
      val () = ERR_clear_error ()
      fun loop () =
        let
          val result = SSL_read (raw, readScratch, length)
          val error = SSL_get_error (raw, result)
        in
          if
            result > 0
          then
            result
          else if
            error = errorWantRead orelse error = errorWantWrite
          then
            loop ()
          else if
            error = errorNone
          then
            0
          else if
            result = 0
            andalso (error = errorSyscall orelse error = errorZeroReturn)
          then
            0
          else
            raise failure "SSL_read"
        end
    in
      if length <= 0 then
        0
      else
        let
          val count = loop ()
          val (dst, offset, _) = Word8ArraySlice.base slice
          val () =
            if count <= 0 then
              ()
            else
              Word8ArraySlice.copy
                { src = Word8ArraySlice.slice (readScratch, 0, SOME count)
                , dst = dst
                , di = offset
                }
        in
          count
        end
    end

  fun writeArr ((ssl: ssl), slice) =
    let
      val {raw, writeScratch, ...} = ssl
      val length =
        Int.min (Word8ArraySlice.length slice, Word8Array.length writeScratch)
      val () = ERR_clear_error ()
    in
      if length <= 0 then
        0
      else
        let
          val () = Word8ArraySlice.copy
            { src = Word8ArraySlice.subslice (slice, 0, SOME length)
            , dst = writeScratch
            , di = 0
            }
          fun loop () =
            let
              val result = SSL_write (raw, writeScratch, length)
              val error = SSL_get_error (raw, result)
            in
              if
                result > 0
              then
                result
              else if
                error = errorWantRead orelse error = errorWantWrite
              then
                loop ()
              else if
                error = errorNone
              then
                0
              else if
                result = 0
                andalso (error = errorSyscall orelse error = errorZeroReturn)
              then
                0
              else
                raise failure "SSL_write"
            end
        in
          loop ()
        end
    end

  fun writeVec ((ssl: ssl), slice) =
    let
      val {raw, writeScratch, ...} = ssl
      val length =
        Int.min (Word8VectorSlice.length slice, Word8Array.length writeScratch)
      val () = ERR_clear_error ()
    in
      if length <= 0 then
        0
      else
        let
          val () = Word8ArraySlice.copyVec
            { src = Word8VectorSlice.subslice (slice, 0, SOME length)
            , dst = writeScratch
            , di = 0
            }
          fun loop () =
            let
              val result = SSL_write (raw, writeScratch, length)
              val error = SSL_get_error (raw, result)
            in
              if
                result > 0
              then
                result
              else if
                error = errorWantRead orelse error = errorWantWrite
              then
                loop ()
              else if
                error = errorNone
              then
                0
              else if
                result = 0
                andalso (error = errorSyscall orelse error = errorZeroReturn)
              then
                0
              else
                raise failure "SSL_write"
            end
        in
          loop ()
        end
    end

  fun shutdown (ssl: ssl) =
    ignore (SSL_shutdown (#raw ssl))

  fun free (ssl: ssl) =
    (SSL_free (#raw ssl); ERR_clear_error ())
end
