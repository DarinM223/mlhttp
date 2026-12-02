(* Tests that the TLS stack described in docs/tls.md compiles and runs with
   MLKit: TlsFn, the TlsTransport it exposes, TransportServerFn applied to that
   transport, and the documented Tls.accept / TlsServer.init /
   TlsServer.handleConnection sequence.

   As in tests/openssl.mlkit.sml, the server runs in a child process because
   MLKit's basis has no threads and both sides of a blocking TLS handshake must
   make progress.  The test runner (test_mlkit.sh) generates the certificate
   and sets the MLHTTP_TLS_* environment variables. *)

fun env name default =
  case OS.Process.getEnv name of
    SOME value => value
  | NONE => default

val certificate = env "MLHTTP_TLS_CERT" "server.crt"
val privateKey = env "MLHTTP_TLS_KEY" "server.key"

val failures = ref 0

fun check name condition =
  if condition then print ("ok - " ^ name ^ "\n")
  else (print ("not ok - " ^ name ^ "\n"); failures := !failures + 1)

fun intCheck name actual expected =
  if actual = expected then
    check name true
  else
    ( print
        ("not ok - " ^ name ^ " (expected " ^ Int.toString expected ^ ", got "
         ^ Int.toString actual ^ ")\n")
    ; failures := !failures + 1
    )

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

fun vectorSlice (array, offset, count) =
  Word8ArraySlice.vector (Word8ArraySlice.slice (array, offset, SOME count))

(* Runs [server] in a child process and [client] in this one.  [server] raises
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

(* Reads exactly [count] bytes through [recv], copying them at [offset]. *)
fun readExactWith recv (ssl, array, offset, count) =
  let
    fun loop received =
      if received >= count then
        ()
      else
        let
          val read = recv (ssl, Word8ArraySlice.slice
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

val readExact = readExactWith OpenSSL.read

(* Sends [vector] completely with [send]. *)
fun sendAllWith send (ssl, vector) =
  let
    val total = Word8Vector.length vector
    fun loop offset =
      if offset >= total then
        ()
      else
        let
          val sent = send (ssl, Word8VectorSlice.slice
            (vector, offset, SOME (total - offset)))
        in
          if sent <= 0 then
            raise Fail
              ("sendAll: connection closed after " ^ Int.toString offset
               ^ " of " ^ Int.toString total ^ " bytes")
          else
            loop (offset + sent)
        end
  in
    loop 0
  end

val sendAll = sendAllWith OpenSSL.writeVec

(* Reads and accumulates response bytes until [suffix] has been received.
   This lets a test stop once the body is complete instead of depending on
   how the server shuts the connection down. *)
fun readUntilSuffix (ssl, suffix) =
  let
    val buffer = Word8Array.array (4096, 0w0)
    fun loop chunks =
      let
        val text = String.concat (List.rev chunks)
      in
        if String.isSuffix suffix text then
          text
        else
          let
            val count = OpenSSL.read (ssl, Word8ArraySlice.full buffer)
          in
            if count <= 0 then
              text
            else
              loop
                (Byte.bytesToString
                   (Word8ArraySlice.vector (Word8ArraySlice.slice
                      (buffer, 0, SOME count))) :: chunks)
          end
      end
  in
    loop []
  end

structure TLS = TlsFn (OpenSSL)
open TLS

(* This is the exact instantiation documented in docs/tls.md.  TlsServer
   already contains the same functor application; naming it again also checks
   that TransportServerFn and TlsTransport are exported with compatible
   signatures. *)
structure TransportServer = TransportServerFn (TlsTransport)

val serverContext = OpenSSL.newContext
  { method = OpenSSL.Server
  , certificate = SOME certificate
  , privateKey = SOME privateKey
  , caFile = NONE
  , verify = OpenSSL.NoVerify
  }

val clientContext = OpenSSL.newContext
  { method = OpenSSL.Client
  , certificate = NONE
  , privateKey = NONE
  , caFile = SOME certificate
  , verify = OpenSSL.VerifyPeer
  }

fun connectClient address =
  let
    val socket: Socket.active Socket.stream INetSock.sock = INetSock.TCP.socket ()
    val () = Socket.connect (socket, address)
    val ssl = Tls.connect (clientContext, socket)
  in
    (ssl, socket)
  end

(* TlsTransport is the transport wrapper used by TlsServer.  Exercise each of
   its functions directly against a real handshake so the test covers the
   methods that TransportServerFn calls internally. *)
val greeting = Byte.stringToBytes "hello through TlsTransport\n"
val reply = Byte.stringToBytes "reply through TlsTransport\n"

val () =
  runWithServer "TlsTransport"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val ssl = Tls.accept (serverContext, socket)
         val request = Word8Array.array (Word8Vector.length greeting + 2, 0w0)
         val () = readExactWith TlsTransport.recvArr
           (ssl, request, 1, Word8Vector.length greeting)
         val () =
           if
             bytesEqual
               ( vectorSlice (request, 1, Word8Vector.length greeting)
               , greeting
               )
           then
             ()
           else
             raise Fail "TlsTransport.recvArr returned the wrong greeting"
         val output = Word8Array.array (Word8Vector.length reply + 3, 0w0)
         val () =
           Word8ArraySlice.copyVec
             {src = Word8VectorSlice.full reply, dst = output, di = 2}
         val sent = TlsTransport.sendArr (ssl, Word8ArraySlice.slice
           (output, 2, SOME (Word8Vector.length reply)))
         val () =
           if sent = Word8Vector.length reply then
             ()
           else
             raise Fail "TlsTransport.sendArr did not send the whole reply"
       in
         TlsTransport.close ssl;
         OpenSSL.free ssl;
         Socket.close socket
       end)
    (fn address =>
       let
         val (ssl, socket) = connectClient address
         val sent = TlsTransport.sendVec (ssl, Word8VectorSlice.full greeting)
         val () =
           intCheck "TlsTransport.sendVec sends the whole vector" sent
             (Word8Vector.length greeting)
         val response = Word8Array.array (Word8Vector.length reply + 8, 0w99)
         val () = readExactWith TlsTransport.recvArr
           (ssl, response, 4, Word8Vector.length reply)
         val () =
           check "TlsTransport.recvArr copies into a slice with a non-zero base"
             (bytesEqual
                ( vectorSlice (response, 4, Word8Vector.length reply)
                , reply
                ))
         val () =
           check "TlsTransport.recvArr leaves bytes before the slice untouched"
             (bytesEqual
                ( vectorSlice (response, 0, 4)
                , Word8Vector.tabulate (4, fn _ => 0w99)
                ))
         val () =
           check "TlsTransport.recvArr leaves bytes after the slice untouched"
             (bytesEqual
                ( vectorSlice (response, 4 + Word8Vector.length reply, 4)
                , Word8Vector.tabulate (4, fn _ => 0w99)
                ))
         val () =
           intCheck "TlsTransport.recvArr reports end of stream after close"
             (TlsTransport.recvArr (ssl, Word8ArraySlice.full response)) 0
       in
         TlsTransport.close ssl;
         OpenSSL.free ssl;
         Socket.close socket
       end)

(* Use TransportServerFn directly with TlsTransport, as docs/tls.md shows. *)
val explicitRequest = Byte.stringToBytes
  "GET /explicit HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
val explicitBody = Byte.stringToBytes "explicit functor over TLS\n"

val () =
  runWithServer "TransportServerFn (TlsTransport)"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val ssl = Tls.accept (serverContext, socket)
         val state = TransportServer.init ssl
         fun handler (_: TransportServer.request)
           (writer: TransportServer.response_writer) =
           ( TransportServer.setHeader writer "X-Transport" "TransportServerFn"
           ; TransportServer.writeResponse writer explicitBody
           )
         val () = TransportServer.handleConnection state handler
       in
         Tls.close (ssl, socket)
       end)
    (fn address =>
       let
         val (ssl, socket) = connectClient address
         val () = sendAll (ssl, explicitRequest)
         val response = readUntilSuffix
           (ssl, Byte.bytesToString explicitBody)
       in
         check "TransportServerFn(TlsTransport) returns HTTP 200"
           (String.isPrefix "HTTP/1.1 200 OK\r\n" response);
         check "TransportServerFn(TlsTransport) runs the handler"
           (String.isSubstring "X-Transport: TransportServerFn\r\n" response);
         check "TransportServerFn(TlsTransport) sends the body"
           (String.isSuffix (Byte.bytesToString explicitBody) response);
         Tls.close (ssl, socket)
       end)

(* The complete sequence from docs/tls.md: accept a TCP connection, perform
   the handshake with Tls.accept, initialise the server with TlsServer.init,
   serve with handleConnection, and close with Tls.close. *)
val documentedRequest = Byte.stringToBytes
  "GET /hello HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
val documentedBody = "secure hello from /hello\n"

fun documentedHandler (request: TlsServer.request)
  (writer: TlsServer.response_writer) =
  let
    val body = Byte.stringToBytes ("secure hello from " ^ #target request ^ "\n")
  in
    TlsServer.setHeader writer "Content-Type" "text/plain; charset=utf-8";
    TlsServer.writeResponse writer body
  end

val () =
  runWithServer "docs/tls.md server"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val ssl = Tls.accept (serverContext, socket)
         val state = TlsServer.init ssl
       in
         TlsServer.handleConnection state documentedHandler;
         Tls.close (ssl, socket)
       end)
    (fn address =>
       let
         val (ssl, socket) = connectClient address
         val () = sendAll (ssl, documentedRequest)
         val response = readUntilSuffix (ssl, documentedBody)
       in
         check "documented TLS server returns HTTP 200"
           (String.isPrefix "HTTP/1.1 200 OK\r\n" response);
         check "documented TLS server sends the content type"
           (String.isSubstring
              "Content-Type: text/plain; charset=utf-8\r\n" response);
         check "documented TLS server passes the request target to the handler"
           (String.isSuffix documentedBody response);
         Tls.close (ssl, socket)
       end)

(* TlsServer.initTls is the documented shorthand for init o Tls.accept. *)
val shorthandRequest = Byte.stringToBytes
  "GET /shorthand HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
val shorthandBody = Byte.stringToBytes "initTls works\n"

fun shorthandHandler (_: TlsServer.request) (writer: TlsServer.response_writer) =
  TlsServer.writeResponse writer shorthandBody

val () =
  runWithServer "TlsServer.initTls"
    (fn listener =>
       let
         val (socket, _) = Socket.accept listener
         val state = TlsServer.initTls (serverContext, socket)
         val () = TlsServer.handleConnection state shorthandHandler
       in
         Socket.close socket
       end)
    (fn address =>
       let
         val (ssl, socket) = connectClient address
         val () = sendAll (ssl, shorthandRequest)
         val response = readUntilSuffix
           (ssl, Byte.bytesToString shorthandBody)
       in
         check "TlsServer.initTls returns an HTTP 200 response"
           (String.isPrefix "HTTP/1.1 200 OK\r\n" response);
         check "TlsServer.initTls sends the handler body"
           (String.isSuffix (Byte.bytesToString shorthandBody) response);
         Tls.close (ssl, socket)
       end)

val () = OpenSSL.freeContext serverContext
val () = OpenSSL.freeContext clientContext

val () =
  if !failures = 0 then
    print "All MLKit TLS server tests succeeded.\n"
  else
    ( print
        ("MLKit TLS server tests failed: " ^ Int.toString (!failures)
         ^ " failure(s).\n")
    ; OS.Process.exit OS.Process.failure
    )
