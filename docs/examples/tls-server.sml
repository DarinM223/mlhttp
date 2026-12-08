val port = 8443
val address = INetSock.toAddr
  (Option.valOf (NetHostDB.fromString "0.0.0.0"), port)

val listener = INetSock.TCP.socket ()
val () = Socket.Ctl.setREUSEADDR (listener, true)
val () = Socket.bind (listener, address)
val () = Socket.listen (listener, 16)

structure TLS = TlsFn(OpenSSL)
open TLS

val context = OpenSSL.newContext
  { method = OpenSSL.Server
  , certificate = SOME "server.crt"
  , privateKey = SOME "server.key"
  , caFile = NONE
  , verify = OpenSSL.NoVerify
  }

fun handler (request: TlsServer.request) (writer: TlsServer.response_writer) =
  let
    val body = Byte.stringToBytes
      ("secure hello from " ^ #target request ^ "\n")
  in
    TlsServer.setHeader writer Headers.Content_Type "text/plain; charset=utf-8";
    TlsServer.writeResponse writer body
  end

fun serve () =
  let
    val (socket, _) = Socket.accept listener
    val ssl = Tls.accept (context, socket)
              handle e => (Socket.close socket; raise e)
    val state = TlsServer.init ssl
                handle e => (OpenSSL.free ssl; Socket.close socket; raise e)
  in
    TlsServer.handleConnection state handler
    handle e => print ("TLS connection error: " ^ General.exnMessage e ^ "\n");
    Tls.close (ssl, socket);
    serve ()
  end

val () = print ("Listening on https://127.0.0.1:" ^ Int.toString port ^ "/\n")
val () = serve ()
