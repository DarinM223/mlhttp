structure Server = ServerFn(Socket)

val port = 8080
val address = INetSock.toAddr
  (Option.valOf (NetHostDB.fromString "0.0.0.0"), port)

val listener = INetSock.TCP.socket ()
val () = Socket.Ctl.setREUSEADDR (listener, true)
val () = Socket.bind (listener, address)
val () = Socket.listen (listener, 16)

fun handler (request: Server.request) (writer: Server.response_writer) =
  let
    val body = Byte.stringToBytes ("Hello from " ^ #target request ^ "\n")
  in
    Server.setHeader writer Headers.Content_Type "text/plain; charset=utf-8";
    Server.writeResponse writer body
  end

fun serve () =
  let
    val (socket, _) = Socket.accept listener
    val state = Server.init socket
  in
    Server.handleConnection state handler
    handle e => print ("connection error: " ^ General.exnMessage e ^ "\n");
    Socket.close socket;
    serve ()
  end

val () = print ("Listening on http://127.0.0.1:" ^ Int.toString port ^ "/\n")
val () = serve ()
