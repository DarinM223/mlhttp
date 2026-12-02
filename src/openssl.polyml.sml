(* Minimal OpenSSL bindings for Poly/ML's Foreign Function Interface.

   Poly/ML loads foreign functions from a dynamic library at run time, so the
   bindings are a functor parameterized by the path to libssl.  The C surface
   and the public API match openssl.mlton.sml; only the implementation of the
   imports differs.

   SSL_read/SSL_write operate on connection-local scratch buffers allocated in
   C.  Data is copied through those buffers so the rest of the server can keep
   using its fixed, reusable ML buffers. *)

functor OpenSSLFn (val libraryPath: string): OPENSSL =
struct
  structure F = Foreign
  structure M = F.Memory

  type ptr = M.voidStar
  type ctx = ptr

  type ssl = {raw: ptr, readScratch: ptr, writeScratch: ptr}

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

  val library = F.loadLibrary libraryPath
  fun symbol name = F.getSymbol library name

  val OPENSSL_init_ssl =
    F.buildCall2 (symbol "OPENSSL_init_ssl", (F.cUint64, F.cPointer), F.cInt);
  val TLS_server_method =
    F.buildCall0 (symbol "TLS_server_method", (), F.cPointer);
  val TLS_client_method =
    F.buildCall0 (symbol "TLS_client_method", (), F.cPointer);
  val SSL_CTX_new = F.buildCall1 (symbol "SSL_CTX_new", F.cPointer, F.cPointer);
  val SSL_CTX_free = F.buildCall1 (symbol "SSL_CTX_free", F.cPointer, F.cVoid);
  val SSL_CTX_use_certificate_file = F.buildCall3
    ( symbol "SSL_CTX_use_certificate_file"
    , (F.cPointer, F.cString, F.cInt)
    , F.cInt
    );
  val SSL_CTX_use_PrivateKey_file =
    F.buildCall3
      ( symbol "SSL_CTX_use_PrivateKey_file"
      , (F.cPointer, F.cString, F.cInt)
      , F.cInt
      );
  val SSL_CTX_check_private_key =
    F.buildCall1 (symbol "SSL_CTX_check_private_key", F.cPointer, F.cInt);
  val SSL_CTX_load_verify_locations = F.buildCall3
    ( symbol "SSL_CTX_load_verify_locations"
    , (F.cPointer, F.cString, F.cPointer)
    , F.cInt
    );
  val SSL_CTX_set_verify =
    F.buildCall3
      (symbol "SSL_CTX_set_verify", (F.cPointer, F.cInt, F.cPointer), F.cVoid);
  val SSL_new = F.buildCall1 (symbol "SSL_new", F.cPointer, F.cPointer);
  val SSL_free = F.buildCall1 (symbol "SSL_free", F.cPointer, F.cVoid);
  val SSL_set_fd =
    F.buildCall2 (symbol "SSL_set_fd", (F.cPointer, F.cInt), F.cInt);
  val SSL_accept = F.buildCall1 (symbol "SSL_accept", F.cPointer, F.cInt);
  val SSL_connect = F.buildCall1 (symbol "SSL_connect", F.cPointer, F.cInt);
  val SSL_read =
    F.buildCall3 (symbol "SSL_read", (F.cPointer, F.cPointer, F.cInt), F.cInt);
  val SSL_write =
    F.buildCall3 (symbol "SSL_write", (F.cPointer, F.cPointer, F.cInt), F.cInt);
  val SSL_get_error =
    F.buildCall2 (symbol "SSL_get_error", (F.cPointer, F.cInt), F.cInt);
  val SSL_shutdown = F.buildCall1 (symbol "SSL_shutdown", F.cPointer, F.cInt);
  val ERR_get_error = F.buildCall0 (symbol "ERR_get_error", (), F.cUlong);
  val ERR_error_string_n =
    F.buildCall3
      (symbol "ERR_error_string_n", (F.cUlong, F.cPointer, F.cSize), F.cVoid);
  val ERR_clear_error = F.buildCall0 (symbol "ERR_clear_error", (), F.cVoid);

  fun readCString (buffer, maxLength) =
    let
      fun loop (i, acc) =
        if i >= maxLength then
          String.implode (List.rev acc)
        else
          let
            val byte = M.get8 (buffer, Word.fromInt i)
          in
            if byte = 0w0 then String.implode (List.rev acc)
            else loop (i + 1, Char.chr (Word8.toInt byte) :: acc)
          end
    in
      loop (0, [])
    end

  fun lastError () =
    let
      val code = ERR_get_error ()
    in
      if code = 0 then
        "unknown OpenSSL error"
      else
        let
          val buffer = M.malloc 0w256
          val () = ERR_error_string_n (code, buffer, 256)
          val message = readCString (buffer, 256)
          val () = M.free buffer
        in
          message
        end
    end

  fun failure operation =
    Error (operation ^ ": " ^ lastError ())

  fun ensureInit () =
    if OPENSSL_init_ssl (0, M.null) = 1 then ()
    else raise failure "OPENSSL_init_ssl"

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
        if context = M.null then () else SSL_CTX_free context
      fun useFile operation f path =
        if f (context, path, sslFiletypePem) = 1 then ()
        else raise failure operation
      val () = if context = M.null then raise failure "SSL_CTX_new" else ()
      val () = SSL_CTX_set_verify (context, verifyFlags verify, M.null)
      val () =
        case caFile of
          NONE => ()
        | SOME path =>
            if SSL_CTX_load_verify_locations (context, path, M.null) = 1 then ()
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
      val raw = SSL_new context
    in
      if raw = M.null then
        raise failure "SSL_new"
      else
        let
          val readScratch = M.malloc (Word.fromInt maxRecordSize)
                            handle e => (SSL_free raw; raise e)
          val writeScratch =
            M.malloc (Word.fromInt maxRecordSize)
            handle e => (M.free readScratch; SSL_free raw; raise e)
        in
          {raw = raw, readScratch = readScratch, writeScratch = writeScratch}
        end
    end

  fun setFd (ssl: ssl, fd) =
    if SSL_set_fd (#raw ssl, fd) = 1 then () else raise failure "SSL_set_fd"

  fun handshake operation f (ssl: ssl) =
    let
      val raw = #raw ssl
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
      val length = Int.min (Word8ArraySlice.length slice, maxRecordSize)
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
          val i = ref 0
          val () =
            if count <= 0 then
              ()
            else
              while !i < count do
                ( Word8Array.update (dst, offset + !i, M.get8
                    (readScratch, Word.fromInt (!i)))
                ; i := !i + 1
                )
        in
          count
        end
    end

  fun writeArr ((ssl: ssl), slice) =
    let
      val {raw, writeScratch, ...} = ssl
      val length = Int.min (Word8ArraySlice.length slice, maxRecordSize)
    in
      if length <= 0 then
        0
      else
        let
          val (src, start, _) = Word8ArraySlice.base slice
          val i = ref 0
          val () =
            while !i < length do
              ( M.set8 (writeScratch, Word.fromInt (!i), Word8Array.sub
                  (src, start + !i))
              ; i := !i + 1
              )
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
      val length = Int.min (Word8VectorSlice.length slice, maxRecordSize)
    in
      if length <= 0 then
        0
      else
        let
          val (src, start, _) = Word8VectorSlice.base slice
          val i = ref 0
          val () =
            while !i < length do
              ( M.set8 (writeScratch, Word.fromInt (!i), Word8Vector.sub
                  (src, start + !i))
              ; i := !i + 1
              )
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
    ( M.free (#readScratch ssl)
    ; M.free (#writeScratch ssl)
    ; SSL_free (#raw ssl)
    ; ERR_clear_error ()
    )
end
