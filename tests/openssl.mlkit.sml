(* Tests for the MLKit OpenSSL bindings (src/openssl.mlkit.sml).
   A server and a client run in separate processes because MLKit's basis has
   no threads and both sides of a blocking TLS handshake must make progress.
   The test runner (test_mlkit.sh) generates the certificates and sets the
   MLHTTP_TLS_* environment variables. *)

fun env name default =
  case OS.Process.getEnv name of
    SOME value => value
  | NONE => default

val certificate = env "MLHTTP_TLS_CERT" "server.crt"
val privateKey = env "MLHTTP_TLS_KEY" "server.key"
val otherCertificate = env "MLHTTP_TLS_OTHER_CERT" "other.crt"
val otherPrivateKey = env "MLHTTP_TLS_OTHER_KEY" "other.key"

val failures = ref 0

fun check name condition =
  if condition then print ("ok - " ^ name ^ "\n")
  else (print ("not ok - " ^ name ^ "\n"); failures := !failures + 1)

fun checkRaisesOpenSSLContaining name thunk fragment =
  ( thunk ()
  ; print ("not ok - " ^ name ^ " (no exception)\n")
  ; failures := !failures + 1
  )
  handle
    OpenSSL.Error message =>
      if String.isSubstring fragment message then
        check name true
      else
        ( print ("not ok - " ^ name ^ " (" ^ message ^ ")\n")
        ; failures := !failures + 1
        )
  | e =>
      ( print ("not ok - " ^ name ^ " (" ^ General.exnMessage e ^ ")\n")
      ; failures := !failures + 1
      )

fun checkRaisesOpenSSL name thunk =
  checkRaisesOpenSSLContaining name thunk ""

fun intCheck name actual expected =
  if actual = expected then
    check name true
  else
    ( print
        ("not ok - " ^ name ^ " (expected " ^ Int.toString expected ^ ", got "
         ^ Int.toString actual ^ ")\n")
    ; failures := !failures + 1
    )

(* Same file-descriptor extraction as Tls.socketFd in src/tls.sml. *)
fun socketFd (socket: ('af, 'st) Socket.sock) =
  case Posix.FileSys.iodToFD (Socket.ioDesc socket) of
    SOME fileDescriptor =>
      SysWord.toIntX (Posix.FileSys.fdToWord fileDescriptor)
  | NONE => raise Fail "socketFd: socket has no file descriptor"

fun acceptTls (context, socket) =
  let
    val connection = OpenSSL.newConnection context
  in
    ( OpenSSL.setFd (connection, socketFd socket)
    ; OpenSSL.accept connection
    ; connection
    )
    handle e => (OpenSSL.free connection; raise e)
  end

fun connectTls (context, socket) =
  let
    val connection = OpenSSL.newConnection context
  in
    ( OpenSSL.setFd (connection, socketFd socket)
    ; OpenSSL.connect connection
    ; connection
    )
    handle e => (OpenSSL.free connection; raise e)
  end

fun closeTls (connection, socket) =
  (OpenSSL.shutdown connection; OpenSSL.free connection; Socket.close socket)

(* The binding constants are part of the public signature. *)
val () = intCheck "sslFiletypePem is PEM" OpenSSL.sslFiletypePem 1
val () = intCheck "maxRecordSize is 16384" OpenSSL.maxRecordSize 16384
val () = intCheck "errorNone matches OpenSSL" OpenSSL.errorNone 0
val () = intCheck "errorSsl matches OpenSSL" OpenSSL.errorSsl 1
val () = intCheck "errorWantRead matches OpenSSL" OpenSSL.errorWantRead 2
val () = intCheck "errorWantWrite matches OpenSSL" OpenSSL.errorWantWrite 3
val () = intCheck "errorSyscall matches OpenSSL" OpenSSL.errorSyscall 5
val () = intCheck "errorZeroReturn matches OpenSSL" OpenSSL.errorZeroReturn 6

val serverContext = OpenSSL.newContext
  { method = OpenSSL.Server
  , certificate = SOME certificate
  , privateKey = SOME privateKey
  , caFile = NONE
  , verify = OpenSSL.NoVerify
  }
val () = check "creates a server context" true

val clientContext = OpenSSL.newContext
  { method = OpenSSL.Client
  , certificate = NONE
  , privateKey = NONE
  , caFile = SOME certificate
  , verify = OpenSSL.VerifyPeer
  }
val () =
  check "creates a client context that trusts the server certificate" true

val untrustedContext = OpenSSL.newContext
  { method = OpenSSL.Client
  , certificate = NONE
  , privateKey = NONE
  , caFile = SOME otherCertificate
  , verify = OpenSSL.VerifyPeerOrFail
  }
val () = check "creates a client context with a different CA" true

val () =
  checkRaisesOpenSSLContaining
    "missing certificate error names the failing operation"
    (fn () =>
       ignore (OpenSSL.newContext
         { method = OpenSSL.Server
         , certificate = SOME "/nonexistent/mlhttp/server.crt"
         , privateKey = NONE
         , caFile = NONE
         , verify = OpenSSL.NoVerify
         })) "SSL_CTX_use_certificate_file"

val () = checkRaisesOpenSSL "missing CA file raises Error" (fn () =>
  ignore (OpenSSL.newContext
    { method = OpenSSL.Client
    , certificate = NONE
    , privateKey = NONE
    , caFile = SOME "/nonexistent/mlhttp/ca.pem"
    , verify = OpenSSL.VerifyPeer
    }))

val () =
  checkRaisesOpenSSLContaining "mismatched certificate and key raise Error"
    (fn () =>
       ignore (OpenSSL.newContext
         { method = OpenSSL.Server
         , certificate = SOME certificate
         , privateKey = SOME otherPrivateKey
         , caFile = NONE
         , verify = OpenSSL.NoVerify
         })) "SSL_CTX_use_PrivateKey_file"

val () = let val connection = OpenSSL.newConnection serverContext
         in OpenSSL.free connection; check "creates and frees a connection" true
         end

fun bytesEqual (left, right) =
  let
    val size = Word8Vector.length left
  in
    size = Word8Vector.length right
    andalso
    let
      fun loop index =
        index >= size
        orelse
        (Word8Vector.sub (left, index) = Word8Vector.sub (right, index)
         andalso loop (index + 1))
    in
      loop 0
    end
  end

fun pattern start count =
  Word8Vector.tabulate (count, fn index =>
    Word8.fromInt ((start + index) mod 256))

fun vectorSlice (array, offset, count) =
  Word8ArraySlice.vector (Word8ArraySlice.slice (array, offset, SOME count))

fun writeAllVecFrom (ssl, vector, start) =
  let
    val total = Word8Vector.length vector
    fun loop offset =
      if offset >= total then
        ()
      else
        let
          val count = OpenSSL.writeVec (ssl, Word8VectorSlice.slice
            (vector, offset, SOME (total - offset)))
        in
          if count <= 0 then
            raise Fail
              ("writeAllVec: connection closed after " ^ Int.toString offset
               ^ " of " ^ Int.toString total ^ " bytes")
          else
            loop (offset + count)
        end
  in
    loop start
  end

fun writeAllVec (ssl, vector) = writeAllVecFrom (ssl, vector, 0)

(* Sends [count] bytes starting at [offset] of [array] with writeArr. *)
fun writeAllArr (ssl, array, offset, count) =
  let
    fun loop sent =
      if sent >= count then
        ()
      else
        let
          val written = OpenSSL.writeArr (ssl, Word8ArraySlice.slice
            (array, offset + sent, SOME (count - sent)))
        in
          if written <= 0 then
            raise Fail
              ("writeAllArr: connection closed after " ^ Int.toString sent
               ^ " of " ^ Int.toString count ^ " bytes")
          else
            loop (sent + written)
        end
  in
    loop 0
  end

fun readExact (ssl, array, offset, count) =
  let
    fun loop received =
      if received >= count then
        ()
      else
        let
          val read = OpenSSL.read (ssl, Word8ArraySlice.slice
            (array, offset + received, SOME (count - received)))
        in
          if read <= 0 then
            raise Fail
              ("readExact: connection closed after " ^ Int.toString received
               ^ " of " ^ Int.toString count ^ " bytes")
          else
            loop (received + read)
        end
  in
    loop 0
  end

(* Runs [server] in a child process and [client] in this one. [server] raises
   on failure; a clean exit is reported as a passing check. *)
fun runWithServer name server client =
  let
    val listener: Socket.passive Socket.stream INetSock.sock =
      INetSock.TCP.socket ()
    val () = Socket.Ctl.setREUSEADDR (listener, true)
    val () = Socket.bind (listener, INetSock.toAddr
      (Option.valOf (NetHostDB.fromString "127.0.0.1"), 0))
    val () = Socket.listen (listener, 5)
    val address = Socket.Ctl.getSockName listener
    val () = TextIO.flushOut TextIO.stdOut
  in
    case Posix.Process.fork () of
      NONE =>
        let
          val _ = Posix.Process.alarm (Time.fromSeconds 30)
          val () =
            (server listener)
            handle e =>
              ( TextIO.output
                  ( TextIO.stdErr
                  , name ^ ": server failed: " ^ General.exnMessage e ^ "\n"
                  )
              ; TextIO.flushOut TextIO.stdErr
              ; Posix.Process.exit 0w1
              )
        in
          Posix.Process.exit 0w0
        end
    | SOME pid =>
        let
          val () = Socket.close listener
          val () =
            (client address)
            handle e =>
              ( print
                  ("not ok - " ^ name ^ ": client failed: "
                   ^ General.exnMessage e ^ "\n")
              ; failures := !failures + 1
              )
          val (_, status) =
            Posix.Process.waitpid (Posix.Process.W_CHILD pid, [])
          val () =
            case status of
              Posix.Process.W_EXITED => check (name ^ ": server finished") true
            | Posix.Process.W_EXITSTATUS code =>
                ( print
                    ("not ok - " ^ name ^ ": server exited with status "
                     ^ Word8.toString code ^ "\n")
                ; failures := !failures + 1
                )
            | Posix.Process.W_SIGNALED signal =>
                ( print
                    ("not ok - " ^ name ^ ": server was killed by signal "
                     ^ SysWord.toString (Posix.Signal.toWord signal) ^ "\n")
                ; failures := !failures + 1
                )
            | Posix.Process.W_STOPPED signal =>
                ( print
                    ("not ok - " ^ name ^ ": server was stopped by signal "
                     ^ SysWord.toString (Posix.Signal.toWord signal) ^ "\n")
                ; failures := !failures + 1
                )
        in
          ()
        end
  end

(* A small exchange exercises the handshake, both write variants, and the
   zero-return path after the peer shuts down. *)
val greeting = Byte.stringToBytes "hello from the client\n"
val reply = Byte.stringToBytes "hello from the server\n"

val () =
  runWithServer "TLS exchange"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val ssl = acceptTls (serverContext, socket)
         val request = Word8Array.array (Word8Vector.length greeting + 2, 0w0)
         val () = readExact (ssl, request, 1, Word8Vector.length greeting)
         val () =
           if
             bytesEqual
               ( Word8ArraySlice.vector (Word8ArraySlice.slice
                   (request, 1, SOME (Word8Vector.length greeting)))
               , greeting
               )
           then ()
           else raise Fail "server received the wrong greeting"
         val () = writeAllVec (ssl, reply)
       in
         closeTls (ssl, socket)
       end)
    (fn address =>
       let
         val socket: Socket.active Socket.stream INetSock.sock =
           INetSock.TCP.socket ()
         val () = Socket.connect (socket, address)
         val ssl = connectTls (clientContext, socket)
         val () = writeAllVec (ssl, greeting)
         val response = Word8Array.array (Word8Vector.length reply, 0w0)
         val () = readExact (ssl, response, 0, Word8Vector.length reply)
         val () = check "client receives the reply" (bytesEqual
           (Word8ArraySlice.vector (Word8ArraySlice.full response), reply))
         val () =
           intCheck "read reports end of stream after shutdown"
             (OpenSSL.read (ssl, Word8ArraySlice.full response)) 0
         val () =
           intCheck "read on an empty slice returns 0"
             (OpenSSL.read (ssl, Word8ArraySlice.slice (response, 0, SOME 0))) 0
         val () =
           intCheck "writeVec on an empty slice returns 0"
             (OpenSSL.writeVec
                (ssl, Word8VectorSlice.slice (greeting, 0, SOME 0))) 0
         val () =
           intCheck "writeArr on an empty slice returns 0"
             (OpenSSL.writeArr
                (ssl, Word8ArraySlice.slice (response, 0, SOME 0))) 0
       in
         closeTls (ssl, socket)
       end)

(* Payloads larger than maxRecordSize make the bindings take their partial
   write and partial read paths. Reading into slices with a non-zero base
   checks that data is copied at the slice offset. *)
val vectorPayload = pattern 17 20000
val arrayPayload = pattern 200 11

val () =
  runWithServer "raw TLS records"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val ssl = acceptTls (serverContext, socket)
         val request = Word8Array.array (20011 + 9, 0w0)
         val () = readExact (ssl, request, 3, 20011)
         val () =
           if bytesEqual (vectorSlice (request, 3, 20000), vectorPayload) then
             ()
           else
             raise Fail "server received the wrong vector payload"
         val () =
           if bytesEqual (vectorSlice (request, 20003, 11), arrayPayload) then
             ()
           else
             raise Fail "server received the wrong array payload"
         val () = writeAllVec (ssl, vectorPayload)
         val output = Word8Array.array (11 + 5, 0w0)
         val () =
           Word8ArraySlice.copyVec
             {src = Word8VectorSlice.full arrayPayload, dst = output, di = 2}
         val () = writeAllArr (ssl, output, 2, 11)
       in
         closeTls (ssl, socket)
       end)
    (fn address =>
       let
         val socket: Socket.active Socket.stream INetSock.sock =
           INetSock.TCP.socket ()
         val () = Socket.connect (socket, address)
         val ssl = connectTls (clientContext, socket)
         val first = OpenSSL.writeVec (ssl, Word8VectorSlice.full vectorPayload)
         val () =
           intCheck "writeVec limits one call to maxRecordSize" first
             OpenSSL.maxRecordSize
         val () = writeAllVecFrom (ssl, vectorPayload, first)
         val output = Word8Array.array (11 + 5, 0w0)
         val () =
           Word8ArraySlice.copyVec
             {src = Word8VectorSlice.full arrayPayload, dst = output, di = 2}
         val () =
           intCheck "writeArr accepts a slice with a non-zero base"
             (OpenSSL.writeArr (ssl, Word8ArraySlice.slice (output, 2, SOME 11)))
             11
         val response = Word8Array.array (20011 + 8, 0w99)
         val firstRead = OpenSSL.read
           (ssl, Word8ArraySlice.slice (response, 4, SOME 20011))
         val () = check "read returns no more than maxRecordSize"
           (firstRead > 0 andalso firstRead <= OpenSSL.maxRecordSize)
         val () = readExact (ssl, response, 4 + firstRead, 20011 - firstRead)
         val () = check "client received the vector payload" (bytesEqual
           (vectorSlice (response, 4, 20000), vectorPayload))
         val () = check "client received the array payload" (bytesEqual
           (vectorSlice (response, 20004, 11), arrayPayload))
         val () =
           check "read leaves bytes before the slice untouched" (bytesEqual
             ( vectorSlice (response, 0, 4)
             , Word8Vector.tabulate (4, fn _ => 0w99)
             ))
         val () =
           check "read leaves bytes after the slice untouched" (bytesEqual
             ( vectorSlice (response, 20015, 4)
             , Word8Vector.tabulate (4, fn _ => 0w99)
             ))
       in
         closeTls (ssl, socket)
       end)

(* A handshake fails when the client does not trust the server certificate. *)
val () =
  runWithServer "certificate verification"
    (fn listener =>
       (let
          val (socket, _) = Socket.accept listener
          val ssl = acceptTls (serverContext, socket)
        in
          closeTls (ssl, socket)
        end)
       handle _ => ())
    (fn address =>
       let
         val socket: Socket.active Socket.stream INetSock.sock =
           INetSock.TCP.socket ()
         val () = Socket.connect (socket, address)
         val outcome = (connectTls (untrustedContext, socket); NONE)
                       handle e => SOME e
         val () = Socket.close socket
       in
         check "client rejects a server certificate from another CA"
           (case outcome of
              SOME (OpenSSL.Error _) => true
            | _ => false)
       end)

val () = OpenSSL.freeContext serverContext
val () = OpenSSL.freeContext clientContext
val () = OpenSSL.freeContext untrustedContext

val () =
  if !failures = 0 then
    print "All MLKit OpenSSL tests succeeded.\n"
  else
    ( print
        ("MLKit OpenSSL tests failed: " ^ Int.toString (!failures)
         ^ " failure(s).\n")
    ; OS.Process.exit OS.Process.failure
    )
