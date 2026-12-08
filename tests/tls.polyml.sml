use "build.sml";

(* Poly/ML loads OpenSSL from the shared library at run time, so the bindings
   are instantiated with its path. *)
val libraryPath =
  case OS.Process.getEnv "MLHTTP_SSL_LIBRARY" of
    SOME path => path
  | NONE => "/usr/lib/x86_64-linux-gnu/libssl.so.3"

structure OpenSSL = OpenSSLFn(val libraryPath = libraryPath)
structure TLS = TlsFn(OpenSSL)
open TLS

val certificate =
  case OS.Process.getEnv "MLHTTP_TLS_CERT" of
    SOME path => path
  | NONE => "server.crt"

val privateKey =
  case OS.Process.getEnv "MLHTTP_TLS_KEY" of
    SOME path => path
  | NONE => "server.key"

val failed = ref false
fun check name condition =
  if condition then print ("ok - " ^ name ^ "\n")
  else (print ("not ok - " ^ name ^ "\n"); failed := true)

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

val () = check "creates server and client contexts" true

val lock = Thread.Mutex.mutex ()
val finished = Thread.ConditionVar.conditionVar ()
val serverResult: string option ref = ref NONE
fun publish result =
  ( Thread.Mutex.lock lock
  ; serverResult := SOME result
  ; Thread.ConditionVar.broadcast finished
  ; Thread.Mutex.unlock lock
  )
fun awaitServer () =
  let
    fun wait () =
      case !serverResult of
        NONE => (Thread.ConditionVar.wait (finished, lock); wait ())
      | SOME _ => ()
    val () = Thread.Mutex.lock lock
    val () = wait ()
    val result = valOf (!serverResult)
    val () = Thread.Mutex.unlock lock
  in
    result
  end

val loopback = NetHostDB.fromString "127.0.0.1"
val listener: Socket.passive Socket.stream INetSock.sock =
  INetSock.TCP.socket ()
val () = Socket.Ctl.setREUSEADDR (listener, true)
val () = Socket.bind (listener, INetSock.toAddr (Option.valOf loopback, 0))
val () = Socket.listen (listener, 5)
val boundAddress = Socket.Ctl.getSockName listener

val serverThread = Thread.Thread.fork
  ( fn () =>
      (let
         val (socket, _) = Socket.accept listener
         val ssl = Tls.accept (serverContext, socket)
         val state = TlsServer.init ssl
         fun handler (_: TlsServer.request) writer =
           ( TlsServer.setHeader writer Headers.Content_Type "text/plain"
           ; TlsServer.writeResponse writer (Byte.stringToBytes "tls hello\n")
           )
         val () = TlsServer.handleConnection state handler
         val () = Tls.close (ssl, socket)
       in
         publish "ok"
       end)
      handle e => publish ("error: " ^ General.exnMessage e)
  , []
  )

val clientSocket: Socket.active Socket.stream INetSock.sock =
  INetSock.TCP.socket ()
val () = Socket.connect (clientSocket, boundAddress)
val clientSsl = Tls.connect (clientContext, clientSocket)
val request = Byte.stringToBytes
  "GET /tls HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
val () = ignore (OpenSSL.writeVec (clientSsl, Word8VectorSlice.full request))

val buffer = Word8Array.array (4096, 0w0)
fun receiveAll () =
  let
    fun loop acc =
      let
        val count = OpenSSL.read (clientSsl, Word8ArraySlice.full buffer)
      in
        if count <= 0 then
          acc
        else
          loop
            (acc
             ^
             Byte.bytesToString (Word8ArraySlice.vector
               (Word8ArraySlice.slice (buffer, 0, SOME count))))
      end
  in
    loop ""
  end

val response = receiveAll ()
val () = Tls.close (clientSsl, clientSocket)
val serverStatus = awaitServer ()

val () = check "TLS handshake and HTTP exchange succeed" (serverStatus = "ok")
val () = check "server returns an HTTP 200 response"
  (String.isPrefix "HTTP/1.1 200 OK" response)
val () = check "response body is transmitted over TLS"
  (String.isSuffix "tls hello\n" response)

val () = OpenSSL.freeContext serverContext
val () = OpenSSL.freeContext clientContext

val () =
  if !failed then
    (print "Poly/ML TLS tests failed.\n"; OS.Process.exit OS.Process.failure)
  else
    print "All Poly/ML TLS tests succeeded.\n"
