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

fun recvUntil socket doneFn =
  let
    fun loop acc =
      let
        val chunk = Byte.bytesToString (Socket.recvVec (socket, 4096))
      in
        if chunk = "" then
          String.concat (List.rev acc)
        else
          let
            val response = String.concat (List.rev (chunk :: acc))
          in
            if doneFn response then
              response
            else
              loop (chunk :: acc)
          end
      end
  in
    loop []
  end

fun contains needle haystack =
  let
    val needleSize = String.size needle
    val haystackSize = String.size haystack
    fun loop i =
      if i + needleSize > haystackSize then
        false
      else if String.substring (haystack, i, needleSize) = needle then
        true
      else
        loop (i + 1)
  in
    loop 0
  end

fun countOccurrences needle haystack =
  let
    val needleSize = String.size needle
    val haystackSize = String.size haystack
    fun loop (i, count) =
      if i + needleSize > haystackSize then
        count
      else if String.substring (haystack, i, needleSize) = needle then
        loop (i + needleSize, count + 1)
      else
        loop (i + 1, count)
  in
    loop (0, 0)
  end

fun withParsedRequest requestLine headerText k =
  setupSockets (fn (client, accepted) =>
    let
      val state = Server.init accepted
      val _ = sendBytes client requestLine
      val line = Server.readRequestLine state
      val _ = sendBytes client headerText
      val status = Server.readAllHeaders state
    in
      k (state, line, status)
    end)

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
         end))) (* ----------------------------------------------- *)
    (title "Accepts HTTP/1.1 Host header with port")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n"
         "Host: localhost:8080\r\n\r\n"
         (fn (state, line, status) =>
            let
              val result = Server.validateHost state (#version line)
              val actual =
                case result of
                  Server.Ok (SOME (host, SOME port)) =>
                    host ^ ":" ^ Int.toString (Int32.toInt port)
                | Server.Ok (SOME (host, NONE)) => host
                | Server.Ok NONE => "<none>"
                | Server.Err _ => "<error>"
            in
              thatEq Server.request_status
                {expect = Server.Continue, actual = status};
              thatEq string {expect = "localhost:8080", actual = actual}
            end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request without Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n" "\r\n"
         (fn (state, line, _) =>
            let
              val isError =
                case Server.validateHost state (#version line) of
                  Server.Err _ => true
                | _ => false
            in
              thatEq bool {expect = true, actual = isError}
            end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request with duplicate Host headers")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n"
         "Host: localhost\r\nHost: example.com\r\n\r\n"
         (fn (state, line, _) =>
            let
              val isError =
                case Server.validateHost state (#version line) of
                  Server.Err _ => true
                | _ => false
            in
              thatEq bool {expect = true, actual = isError}
            end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request with malformed Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n"
         "Host: localhost:not-a-port\r\n\r\n"
         (fn (state, line, _) =>
            let
              val isError =
                case Server.validateHost state (#version line) of
                  Server.Err _ => true
                | _ => false
            in
              thatEq bool {expect = true, actual = isError}
            end))) (* ----------------------------------------------- *)
    (title "Accepts HTTP/1.0 request without Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.0\r\n" "\r\n"
         (fn (state, line, _) =>
            let
              val result = Server.validateHost state (#version line)
              val isValid =
                case result of Server.Ok NONE => true | _ => false
            in
              thatEq bool {expect = true, actual = isValid}
            end))) (* ----------------------------------------------- *)
    (title "Reads Content-Length request body")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client "POST /upload HTTP/1.1\r\n"
           val line = Server.readRequestLine state
           val _ = sendBytes client
             "Host: localhost\r\nContent-Length: 11\r\n\r\n"
           val status = Server.readAllHeaders state
           val _ = sendBytes client "hello "
           val _ = sendBytes client "world"
           val body = Byte.bytesToString (Server.readBody state)
         in
           thatEq Server.request_status
             {expect = Server.Continue, actual = status};
           thatEq Version.t
             {expect = Version.HTTP_1_1, actual = #version line};
           thatEq string {expect = "hello world", actual = body}
         end))) (* ----------------------------------------------- *)
    (title "Reads chunked request body")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client "POST /upload HTTP/1.1\r\n"
           val line = Server.readRequestLine state
           val _ = sendBytes client
             "Host: localhost\r\nTransfer-Encoding: chunked\r\n\r\n"
           val status = Server.readAllHeaders state
           val _ = sendBytes client
             "4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n"
           val body = Byte.bytesToString (Server.readBody state)
         in
           thatEq Server.request_status
             {expect = Server.Continue, actual = status};
           thatEq Version.t
             {expect = Version.HTTP_1_1, actual = #version line};
           thatEq string {expect = "Wikipedia", actual = body}
         end))) (* ----------------------------------------------- *)
    (title "Serializes HTTP response")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val () =
             Server.sendResponse state
               (Server.response200 (Byte.stringToBytes "hello"))
           val response =
             recvUntil client
               (fn response =>
                  String.isPrefix "HTTP/1.1 200 OK\r\n" response
                  andalso contains "\r\n\r\nhello" response)
         in
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 200 OK\r\n" response
             };
           thatEq bool
             {expect = true, actual = contains "Content-Length: 5\r\n" response};
           thatEq bool
             {expect = true, actual = contains "Date: " response};
           thatEq bool
             {expect = true, actual = contains "\r\n\r\nhello" response}
         end))) (* ----------------------------------------------- *)
    (title "Handles two requests on a persistent connection")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val count = ref 0
           val _ = sendBytes client
             ("GET /one HTTP/1.1\r\nHost: localhost\r\n\r\n"
              ^ "GET /two HTTP/1.1\r\nHost: localhost\r\n\r\n")
           val () =
             Server.handleConnection state
               (fn request =>
                  let
                    val () = count := !count + 1
                    val response =
                      Server.response200
                        (Byte.stringToBytes (#target request))
                  in
                    if !count = 2 then
                      Server.addResponseHeader "Connection" "close" response
                    else
                      response
                  end)
           val response =
             recvUntil client
               (fn response =>
                  countOccurrences "HTTP/1.1 200 OK" response >= 2)
         in
           thatEq int {expect = 2, actual = !count};
           thatEq int
             { expect = 2
             , actual = countOccurrences "HTTP/1.1 200 OK" response
             };
           thatEq bool {expect = true, actual = contains "/one" response};
           thatEq bool {expect = true, actual = contains "/two" response}
         end))) (* ----------------------------------------------- *)
    (title "Closes connection when requested")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val called = ref false
           val _ = sendBytes client
             "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
           val () =
             Server.handleConnection state
               (fn _ =>
                  (called := true;
                   Server.response200 (Byte.stringToBytes "bye")))
           val response =
             recvUntil client (fn response => contains "bye" response)
         in
           thatEq bool {expect = true, actual = !called};
           thatEq bool
             {expect = true, actual = contains "Connection: close" response};
           thatEq bool {expect = true, actual = contains "bye" response}
         end))) (* ----------------------------------------------- *)
    (title "Sends 400 when Host header is missing")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val called = ref false
           val _ = sendBytes client "GET / HTTP/1.1\r\n\r\n"
           val () =
             Server.handleConnection state
               (fn _ =>
                  (called := true;
                   Server.response200 (Byte.stringToBytes "unexpected")))
           val response =
             recvUntil client
               (fn response =>
                  String.isPrefix "HTTP/1.1 400 Bad Request\r\n" response)
         in
           thatEq bool {expect = false, actual = !called};
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 400 Bad Request\r\n" response
             }
         end))) $
(*#showBasis "server_9.basis"*)
