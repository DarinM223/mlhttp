open Generic UnitTest

fun sendBytes socket str =
  Socket.sendVec (socket, Word8VectorSlice.full (Byte.stringToBytes str))

fun setupSockets k =
  let
    val loopback = NetHostDB.fromString "127.0.0.1"
    val serverAddr = INetSock.toAddr (Option.valOf loopback, 9999)

    val serverSock = INetSock.TCP.socket ()
    val _ = Socket.Ctl.setREUSEADDR (serverSock, true)
    val _ = Socket.bind (serverSock, serverAddr)
    val _ = Socket.listen (serverSock, 5)
    val boundAddr = Socket.Ctl.getSockName serverSock

    val clientSock = INetSock.TCP.socket ()
    val _ = Socket.connect (clientSock, boundAddr)
    val (acceptedSock, clientAddr) = Socket.accept serverSock
    fun close () =
      ( Socket.close clientSock
      ; Socket.close acceptedSock
      ; Socket.close serverSock
      )
  in
    (k (clientSock, acceptedSock) before close ())
    handle e => (close (); raise e)
  end

val () =
  unitTests (* ----------------------------------------------- *)
    (title "Reads request line")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client "GET /foo "
           val () = thatFails (fn () => Server.readRequestLine state)
           val _ = sendBytes client "HTTP/1.0\r\n"
           val requestLine = Server.readRequestLine state
         in
           thatEq Method.t {expect = Method.GET, actual = #method requestLine};
           thatEq Version.t
             {expect = Version.HTTP_1_0, actual = #version requestLine}
         end))) (* ----------------------------------------------- *)
    (title "Reads headers")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val test1 =
             "Host: api.example.com\r\n\
             \User-Agent: Mozilla/5.0 (Windows NT 10.0; Win64; x64)\r\n\
             \Accept: text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8\r\n\
             \Accept-Language: en-US,en;q=0.5\r\n"
           val test2 =
             "Accept-Encoding: gzip, deflate, br\r\n\
             \Connection: keep-alive\r\n\
             \If-None-Match: \"W/foo-bar-123456\"\r\n\
             \\r\n"
           val state = Server.init accepted
           val _ = sendBytes client test1
           val _ = Server.readChunk state
           val status = Server.parseHeaders state
           val () =
             thatEq Server.request_status
               {expect = Server.NeedMore, actual = status}
           val _ = sendBytes client test2
           val _ = Server.readChunk state
           val status = Server.parseHeaders state
         in
           thatEq Server.request_status
             {expect = Server.Continue, actual = status};
           thatEq int
             {expect = 7, actual = HeaderDynarray.bound (#headers state) + 1}
         end))) $
(*#showBasis "server_9.basis"*)
