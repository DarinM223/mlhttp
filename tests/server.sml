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
          let val response = String.concat (List.rev (chunk :: acc))
          in if doneFn response then response else loop (chunk :: acc)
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
      if i + needleSize > haystackSize then false
      else if String.substring (haystack, i, needleSize) = needle then true
      else loop (i + 1)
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

fun withHeaderText extra k =
  withParsedRequest "GET / HTTP/1.1\r\n"
    ("Host: localhost\r\n" ^ extra ^ "\r\n") k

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
             { expect = 7
             , actual =
                 List.foldl
                   (fn (name, count) => count + Server.headerCount state name) 0
                   [ Headers.Host
                   , Headers.User_Agent
                   , Headers.Accept
                   , Headers.Accept_Language
                   , Headers.Accept_Encoding
                   , Headers.Connection
                   , Headers.If_None_Match
                   ]
             }
         end))) (* ----------------------------------------------- *)
    (title "Accepts HTTP/1.1 Host header with port")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n" "Host: localhost:8080\r\n\r\n"
         (fn (state, line, status) =>
            let
              val result = Server.validateHost state (#version line)
              val actual =
                (case result of
                   SOME (host, SOME port) =>
                     host ^ ":" ^ Int.toString (Int32.toInt port)
                 | SOME (host, NONE) => host
                 | NONE => "<none>")
                handle _ => "<error>"
            in
              thatEq Server.request_status
                {expect = Server.Continue, actual = status};
              thatEq string {expect = "localhost:8080", actual = actual}
            end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request without Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n" "\r\n" (fn (state, line, _) =>
         let
           val isError = (Server.validateHost state (#version line); false)
                         handle _ => true
         in
           thatEq bool {expect = true, actual = isError}
         end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request with duplicate Host headers")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n"
         "Host: localhost\r\nHost: example.com\r\n\r\n"
         (fn (state, line, _) =>
            let
              val isError = (Server.validateHost state (#version line); false)
                            handle _ => true
            in
              thatEq bool {expect = true, actual = isError}
            end))) (* ----------------------------------------------- *)
    (title "Rejects HTTP/1.1 request with malformed Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.1\r\n"
         "Host: localhost:not-a-port\r\n\r\n"
         (fn (state, line, _) =>
            let
              val isError = (Server.validateHost state (#version line); false)
                            handle _ => true
            in
              thatEq bool {expect = true, actual = isError}
            end))) (* ----------------------------------------------- *)
    (title "Accepts HTTP/1.0 request without Host header")
    (test (fn () =>
       withParsedRequest "GET / HTTP/1.0\r\n" "\r\n" (fn (state, line, _) =>
         let
           val isValid =
             not (Option.isSome (Server.validateHost state (#version line)))
             handle _ => false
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
           thatEq Version.t {expect = Version.HTTP_1_1, actual = #version line};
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
           val _ = sendBytes client "4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n"
           val body = Byte.bytesToString (Server.readBody state)
         in
           thatEq Server.request_status
             {expect = Server.Continue, actual = status};
           thatEq Version.t {expect = Version.HTTP_1_1, actual = #version line};
           thatEq string {expect = "Wikipedia", actual = body}
         end))) (* ----------------------------------------------- *)
    (title "Serializes HTTP response")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val writer =
             Server.makeWriter
               (fn slice => ignore (Socket.sendVec (accepted, slice)))
               (fn slice => ignore (Socket.sendArr (accepted, slice)))
               Method.GET Version.HTTP_1_1
           val () = Server.writeResponse writer (Byte.stringToBytes "hello")
           val response = recvUntil client (fn response =>
             String.isPrefix "HTTP/1.1 200 OK\r\n" response
             andalso contains "\r\n\r\nhello" response)
         in
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 200 OK\r\n" response
             };
           thatEq bool
             {expect = true, actual = contains "Content-Length: 5\r\n" response};
           thatEq bool {expect = true, actual = contains "Date: " response};
           thatEq bool
             {expect = true, actual = contains "\r\n\r\nhello" response}
         end))) (* ----------------------------------------------- *)
    (title "Streams a chunked response body")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.Content_Type "text/plain"
               ; Server.writeResponseBodyVec writer
                   (Word8VectorSlice.full (Byte.stringToBytes "hello"))
               ; Server.writeResponseHeaders writer
               ; Server.writeResponseBodyVec writer
                   (Word8VectorSlice.full (Byte.stringToBytes " world"))
               ))
           val response = recvUntil client (fn response =>
             contains "0\r\n\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual = contains "Transfer-Encoding: chunked\r\n" response
             };
           thatEq bool
             { expect = true
             , actual =
                 contains "\r\n\r\n5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n"
                   response
             };
           thatEq int
             {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" response}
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
           val () = Server.handleConnection state (fn request =>
             fn writer =>
               let
                 val () = count := !count + 1
                 val () =
                   if !count = 2 then
                     Server.setHeader writer Headers.Connection "close"
                   else
                     ()
               in
                 Server.writeResponse writer
                   (Byte.stringToBytes (#target request))
               end)
           val response = recvUntil client (fn response =>
             countOccurrences "HTTP/1.1 200 OK" response >= 2)
         in
           thatEq int {expect = 2, actual = !count};
           thatEq int
             {expect = 2, actual = countOccurrences "HTTP/1.1 200 OK" response};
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
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( called := true
               ; Server.writeResponse writer (Byte.stringToBytes "bye")
               ))
           val response = recvUntil client (fn response =>
             contains "bye" response)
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
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( called := true
               ; Server.writeResponse writer (Byte.stringToBytes "unexpected")
               ))
           val response = recvUntil client (fn response =>
             String.isPrefix "HTTP/1.1 400 Bad Request\r\n" response)
         in
           thatEq bool {expect = false, actual = !called};
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 400 Bad Request\r\n" response
             }
         end))) (* ----------------------------------------------- *)
    (title "Parses Range header")
    (test (fn () =>
       withHeaderText "Range: bytes=0-499,500-,-200\r\n" (fn (state, _, _) =>
         let
           val actual =
             case Server.getRanges state of
               NONE => []
             | SOME ranges =>
                 List.map
                   (fn (first, last) => (Int64.toInt first, Int64.toInt last))
                   ranges
         in
           thatEq (list (tuple2 (int, int)))
             {expect = [(0, 499), (500, ~1), (~1, 200)], actual = actual}
         end))) (* ----------------------------------------------- *)
    (title "Rejects malformed Range header")
    (test (fn () =>
       withHeaderText "Range: bytes=not-a-range\r\n" (fn (state, _, _) =>
         thatEq bool
           {expect = false, actual = Option.isSome (Server.getRanges state)})))
    (* ----------------------------------------------- *)
    (title "Parses ETag header")
    (test (fn () =>
       withHeaderText "ETag: W/\"0815\"\r\n" (fn (state, _, _) =>
         case Server.getETag state of
           NONE => thatEq bool {expect = true, actual = false}
         | SOME (weak, tag) =>
             ( thatEq bool {expect = true, actual = weak}
             ; thatEq string {expect = "0815", actual = tag}
             )))) (* ----------------------------------------------- *)
    (title "Parses If-Match and If-None-Match headers")
    (test (fn () =>
       withHeaderText "If-Match: \"abc\", W/\"def\"\r\nIf-None-Match: *\r\n"
         (fn (state, _, _) =>
            let
              val (condition, tags) =
                case Server.getIfMatch state of
                  NONE => (Parser.Empty, [])
                | SOME result => result
              val (noneCondition, noneTags) =
                case Server.getIfNoneMatch state of
                  NONE => (Parser.Empty, [])
                | SOME result => result
            in
              thatEq Parser.match_cond
                {expect = Parser.Tags, actual = condition};
              thatEq (list (tuple2 (bool, string)))
                {expect = [(false, "abc"), (true, "def")], actual = tags};
              thatEq Parser.match_cond
                {expect = Parser.Any, actual = noneCondition};
              thatEq int {expect = 0, actual = List.length noneTags}
            end))) (* ----------------------------------------------- *)
    (title "Parses If-Range header as ETag and date")
    (test (fn () =>
       let
         val () = withHeaderText "If-Range: W/\"0815\"\r\n" (fn (state, _, _) =>
           case Server.getIfRange state of
             SOME (Parser.IfRangeETag (weak, tag)) =>
               ( thatEq bool {expect = true, actual = weak}
               ; thatEq string {expect = "0815", actual = tag}
               )
           | _ => thatEq bool {expect = true, actual = false})
       in
         withHeaderText "If-Range: Sun, 06 Nov 1994 08:49:37 GMT\r\n"
           (fn (state, _, _) =>
              case Server.getIfRange state of
                SOME (Parser.IfRangeDate date) =>
                  thatEq string
                    { expect = "Sun Nov 06 08:49:37 1994"
                    , actual = Date.toString date
                    }
              | _ => thatEq bool {expect = true, actual = false})
       end)) (* ----------------------------------------------- *)
    (title "Parses Last-Modified and conditional date headers")
    (test (fn () =>
       withHeaderText
         ("Last-Modified: Sun, 06 Nov 1994 08:49:37 GMT\r\n"
          ^ "If-Modified-Since: Sun, 06 Nov 1994 08:49:37 GMT\r\n"
          ^ "If-Unmodified-Since: Mon, 07 Nov 1994 08:49:37 GMT\r\n")
         (fn (state, _, _) =>
            let
              fun dateString value =
                case value of
                  NONE => "<none>"
                | SOME date => Date.toString date
            in
              thatEq string
                { expect = "Sun Nov 06 08:49:37 1994"
                , actual = dateString (Server.getLastModified state)
                };
              thatEq string
                { expect = "Sun Nov 06 08:49:37 1994"
                , actual = dateString (Server.getIfModifiedSince state)
                };
              thatEq string
                { expect = "Mon Nov 07 08:49:37 1994"
                , actual = dateString (Server.getIfUnmodifiedSince state)
                }
            end))) (* ----------------------------------------------- *)
    (title "Parses Content-Type header")
    (test (fn () =>
       withHeaderText
         "Content-Type: Text/HTML; Charset=UTF-8; boundary=\"a,b\"\r\n"
         (fn (state, _, _) =>
            case Server.getContentType state of
              NONE => thatEq bool {expect = true, actual = false}
            | SOME contentType =>
                ( thatEq string
                    { expect = "text/html"
                    , actual =
                        #mainType contentType ^ "/" ^ #subType contentType
                    }
                ; thatEq (list (tuple2 (string, string)))
                    { expect = [("Charset", "UTF-8"), ("boundary", "a,b")]
                    , actual = #parameters contentType
                    }
                )))) (* ----------------------------------------------- *)
    (title "Parses Content-Range and unsatisfied Content-Range")
    (test (fn () =>
       let
         val () =
           withHeaderText "Content-Range: bytes 0-499/1234\r\n"
             (fn (state, _, _) =>
                case Server.getContentRange state of
                  SOME (Parser.ContentRange range) =>
                    ( thatEq int
                        {expect = 0, actual = Int64.toInt (#first range)}
                    ; thatEq int
                        {expect = 499, actual = Int64.toInt (#last range)}
                    ; thatEq string
                        { expect = "1234"
                        , actual =
                            (case #total range of
                               NONE => "<none>"
                             | SOME total => Int64.toString total)
                        }
                    )
                | _ => thatEq bool {expect = true, actual = false})
       in
         withHeaderText "Content-Range: bytes */1234\r\n" (fn (state, _, _) =>
           case Server.getContentRange state of
             SOME (Parser.UnsatisfiedContentRange range) =>
               thatEq string
                 {expect = "1234", actual = Int64.toString (#total range)}
           | _ => thatEq bool {expect = true, actual = false})
       end)) (* ----------------------------------------------- *)
    (title "Parses Accept header with quality values")
    (test (fn () =>
       withHeaderText "Accept: text/html;q=0.8, application/json, */*\r\n"
         (fn (state, _, _) =>
            let
              val actual =
                List.map
                  (fn range =>
                     #mainType range ^ "/" ^ #subType range ^ ";"
                     ^ Int.toString (#quality range)) (Server.getAccept state)
            in
              thatEq (list string)
                { expect =
                    ["text/html;800", "application/json;1000", "*/*;1000"]
                , actual = actual
                }
            end))) (* ----------------------------------------------- *)
    (title "Parses Accept-Encoding weighted tokens")
    (test (fn () =>
       withHeaderText "Accept-Encoding: gzip;q=1.0, br;q=0.5, *;q=0\r\n"
         (fn (state, _, _) =>
            let
              val actual =
                List.map
                  (fn token =>
                     #token token ^ ";" ^ Int.toString (#quality token))
                  (Server.getAcceptEncoding state)
            in
              thatEq (list string)
                {expect = ["gzip;1000", "br;500", "*;0"], actual = actual}
            end))) (* ----------------------------------------------- *)
    (title "Parses Cache-Control directives")
    (test (fn () =>
       withHeaderText
         "Cache-Control: no-cache, max-age=3600, private=\"Set-Cookie\"\r\n"
         (fn (state, _, _) =>
            let
              fun directiveString directive =
                #name directive
                ^
                (case #value directive of
                   NONE => ""
                 | SOME value => "=" ^ value)
            in
              thatEq (list string)
                { expect = ["no-cache", "max-age=3600", "private=Set-Cookie"]
                , actual =
                    List.map directiveString (Server.getCacheControl state)
                }
            end))) (* ----------------------------------------------- *)
    (title "Parses Cookie header")
    (test (fn () =>
       withHeaderText "Cookie: foo=bar; baz=\"qux\"; empty=\r\n"
         (fn (state, _, _) =>
            let
              val actual =
                List.map (fn (name, value) => name ^ "=" ^ value)
                  (Server.getCookies state)
            in
              thatEq (list string)
                {expect = ["foo=bar", "baz=qux", "empty="], actual = actual}
            end))) (* ----------------------------------------------- *)
    (title "Parses Authorization header")
    (test (fn () =>
       withHeaderText "Authorization: Basic dXNlcjpwYXNz\r\n"
         (fn (state, _, _) =>
            case Server.getAuthorization state of
              NONE => thatEq bool {expect = true, actual = false}
            | SOME authorization =>
                thatEq string
                  { expect = "basic:dXNlcjpwYXNz"
                  , actual =
                      #scheme authorization ^ ":" ^ #credentials authorization
                  }))) (* ----------------------------------------------- *)
    (title "Parses Retry-After as seconds and date")
    (test (fn () =>
       let
         val () = withHeaderText "Retry-After: 120\r\n" (fn (state, _, _) =>
           case Server.getRetryAfter state of
             SOME (Parser.RetryAfterSeconds seconds) =>
               thatEq int {expect = 120, actual = seconds}
           | _ => thatEq bool {expect = true, actual = false})
       in
         withHeaderText "Retry-After: Sun, 06 Nov 1994 08:49:37 GMT\r\n"
           (fn (state, _, _) =>
              case Server.getRetryAfter state of
                SOME (Parser.RetryAfterDate date) =>
                  thatEq string
                    { expect = "Sun Nov 06 08:49:37 1994"
                    , actual = Date.toString date
                    }
              | _ => thatEq bool {expect = true, actual = false})
       end)) (* ----------------------------------------------- *)
    (title "Parses token based headers")
    (test (fn () =>
       withHeaderText
         ("Connection: keep-alive, Upgrade\r\n" ^ "Upgrade: h2c, websocket\r\n"
          ^ "Vary: Accept, Accept-Encoding\r\n" ^ "Accept-Ranges: bytes\r\n")
         (fn (state, _, _) =>
            ( thatEq (list string)
                { expect = ["keep-alive", "upgrade"]
                , actual = Server.getConnectionTokens state
                }
            ; thatEq (list string)
                { expect = ["h2c", "websocket"]
                , actual = Server.getUpgradeTokens state
                }
            ; thatEq (list string)
                { expect = ["accept", "accept-encoding"]
                , actual = Server.getVaryTokens state
                }
            ; thatEq bool
                {expect = true, actual = Server.acceptsByteRanges state}
            )))) (* ----------------------------------------------- *)
    (title "Parses Transfer-Encoding header")
    (test (fn () =>
       withHeaderText "Transfer-Encoding: gzip, chunked\r\n"
         (fn (state, _, _) =>
            let
              val actual = List.map #token (Server.getTransferEncodings state)
            in
              thatEq (list string)
                {expect = ["gzip", "chunked"], actual = actual}
            end))) (* ----------------------------------------------- *)
    (title "Parses Content-Length and rejects invalid values")
    (test (fn () =>
       let
         val () = withHeaderText "Content-Length: 42\r\n" (fn (state, _, _) =>
           thatEq (option int)
             {expect = SOME 42, actual = Server.getContentLength state})
       in
         withHeaderText "Content-Length: nope\r\n" (fn (state, _, _) =>
           thatEq bool
             { expect = false
             , actual = Option.isSome (Server.getContentLength state)
             })
       end)) (* ----------------------------------------------- *)
    (title "Recognizes Expect: 100-continue")
    (test (fn () =>
       withHeaderText "Expect: 100-continue\r\n" (fn (state, _, _) =>
         thatEq bool {expect = true, actual = Server.expectsContinue state})))
    (* ----------------------------------------------- *)
    (title "Resolves byte ranges against a body length")
    (test (fn () =>
       let
         fun selectionString selection =
           case selection of
             Server.NoRanges => "none"
           | Server.UnsatisfiableRange => "unsatisfiable"
           | Server.Ranges ranges =>
               String.concatWith ","
                 (List.map
                    (fn range =>
                       Int.toString (#first range) ^ "-"
                       ^ Int.toString (#last range)) ranges)
       in
         thatEq string
           { expect = "0-9,90-99,90-99"
           , actual = selectionString
               (Server.resolveRanges 100 [(0, 9), (90, 200), (~1, 10)])
           };
         thatEq string
           { expect = "unsatisfiable"
           , actual = selectionString (Server.resolveRanges 100 [(100, 200)])
           }
       end)) (* ----------------------------------------------- *)
    (title "Evaluates ETag and date preconditions")
    (test (fn () =>
       let
         val () =
           withHeaderText "If-None-Match: \"abc\"\r\n" (fn (state, _, _) =>
             let
               val result = Server.evaluatePreconditions state
                 {etag = SOME {weak = false, tag = "abc"}, lastModified = NONE}
             in
               thatEq bool
                 { expect = true
                 , actual =
                     (case result of
                        Server.NotModified => true
                      | _ => false)
                 }
             end)
         val () = withHeaderText "If-Match: \"other\"\r\n" (fn (state, _, _) =>
           let
             val result = Server.evaluatePreconditions state
               {etag = SOME {weak = false, tag = "abc"}, lastModified = NONE}
           in
             thatEq bool
               { expect = true
               , actual =
                   (case result of
                      Server.PreconditionFailed => true
                    | _ => false)
               }
           end)
       in
         withHeaderText "If-Modified-Since: Sun, 06 Nov 1994 08:49:37 GMT\r\n"
           (fn (state, _, _) =>
              let
                val date = Option.valOf (Server.getIfModifiedSince state)
                val result =
                  Server.evaluatePreconditions state
                    {etag = NONE, lastModified = SOME date}
              in
                thatEq bool
                  { expect = true
                  , actual =
                      (case result of
                         Server.NotModified => true
                       | _ => false)
                  }
              end)
       end)) (* ----------------------------------------------- *)
    (title "Returns 304 for a matching If-None-Match")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-None-Match: \"abc\"\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.ETag "\"abc\""
               ; Server.writeResponse writer (Byte.stringToBytes "hello")
               ))
           val response = recvUntil client (fn response =>
             contains "\r\n\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 304 Not Modified\r\n" response
             };
           thatEq bool {expect = false, actual = contains "hello" response}
         end))) (* ----------------------------------------------- *)
    (title "Returns 206 for a single byte range")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=0-4\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               Server.writeResponse writer (Byte.stringToBytes "hello world"))
           val response = recvUntil client (fn response =>
             contains "hello" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 206 Partial Content\r\n" response
             };
           thatEq bool
             { expect = true
             , actual = contains "Content-Range: bytes 0-4/11\r\n" response
             };
           thatEq bool
             {expect = true, actual = contains "\r\n\r\nhello" response}
         end))) (* ----------------------------------------------- *)
    (title "Returns 416 for an unsatisfiable range")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=100-200\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               Server.writeResponse writer (Byte.stringToBytes "hello world"))
           val response = recvUntil client (fn response =>
             contains "Content-Range: bytes */11\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 416 Range Not Satisfiable\r\n"
                   response
             };
           thatEq bool
             { expect = true
             , actual = contains "Content-Range: bytes */11\r\n" response
             }
         end))) (* ----------------------------------------------- *)
    (title "Ignores Range when If-Range does not match")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=0-4\r\nIf-Range: \"other\"\r\n"
              ^ "Connection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.ETag "\"abc\""
               ; Server.writeResponse writer (Byte.stringToBytes "hello world")
               ))
           val response = recvUntil client (fn response =>
             contains "hello world" response)
         in
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 200 OK\r\n" response
             };
           thatEq bool {expect = true, actual = contains "hello world" response}
         end))) (* ----------------------------------------------- *)
    (title "Applies Range when If-Range matches")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=6-10\r\nIf-Range: \"abc\"\r\n"
              ^ "Connection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.ETag "\"abc\""
               ; Server.writeResponse writer (Byte.stringToBytes "hello world")
               ))
           val response = recvUntil client (fn response =>
             contains "world" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 206 Partial Content\r\n" response
             };
           thatEq bool
             { expect = true
             , actual = contains "Content-Range: bytes 6-10/11\r\n" response
             };
           thatEq bool
             {expect = true, actual = contains "\r\n\r\nworld" response}
         end))) (* ----------------------------------------------- *)
    (title "Returns 417 for an unsupported Expect header")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val called = ref false
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Expect: something-else\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( called := true
               ; Server.writeResponse writer (Byte.stringToBytes "x")
               ))
           val response = recvUntil client (fn response =>
             contains "417 Expectation Failed" response)
         in
           thatEq bool {expect = false, actual = !called};
           thatEq bool
             { expect = true
             , actual = contains "417 Expectation Failed" response
             }
         end))) (* ----------------------------------------------- *)
    (title "Returns 412 for a failing If-Match")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-Match: \"other\"\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.ETag "\"abc\""
               ; Server.writeResponse writer (Byte.stringToBytes "hello")
               ))
           val response = recvUntil client (fn response =>
             contains "\r\n\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 412 Precondition Failed\r\n" response
             };
           thatEq bool {expect = false, actual = contains "hello" response}
         end))) (* ----------------------------------------------- *)
    (title
       "Streaming 412 removes chunked framing and keeps the connection usable")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET /one HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-Match: \"other\"\r\n\r\n"
              ^ "GET /two HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Connection: close\r\n\r\n")
           val () = Server.handleConnection state (fn request =>
             fn writer =>
               if #target request = "/one" then
                 ( Server.setHeader writer Headers.ETag "\"abc\""
                 ; Server.setHeader writer Headers.Transfer_Encoding "chunked"
                 ; Server.writeResponseHeaders writer
                 ; Server.writeResponseBodyVec writer
                     (Word8VectorSlice.full (Byte.stringToBytes "hidden"))
                 )
               else
                 Server.writeResponse writer (Byte.stringToBytes "two"))
           val response = recvUntil client (fn response =>
             contains "two" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 412 Precondition Failed\r\n" response
             };
           thatEq int
             { expect = 1
             , actual =
                 countOccurrences "HTTP/1.1 412 Precondition Failed" response
             };
           thatEq int
             {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" response};
           thatEq int
             { expect = 1
             , actual = countOccurrences "Content-Length: 0" response
             };
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool {expect = false, actual = contains "hidden" response};
           thatEq bool
             { expect = true
             , actual = contains "\r\n\r\nHTTP/1.1 200 OK" response
             };
           thatEq bool {expect = true, actual = contains "two" response}
         end))) (* ----------------------------------------------- *)
    (title "Streaming 304 sends no body and no message framing")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "If-None-Match: \"abc\"\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.setHeader writer Headers.ETag "\"abc\""
               ; Server.setHeader writer Headers.Transfer_Encoding "chunked"
               ; Server.writeResponseHeaders writer
               ; Server.writeResponseBodyVec writer
                   (Word8VectorSlice.full (Byte.stringToBytes "hidden"))
               ))
           val response = recvUntil client (fn response =>
             contains "HTTP/1.1 304 Not Modified" response
             andalso String.isSuffix "\r\n\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual = String.isPrefix "HTTP/1.1 304 Not Modified\r\n" response
             };
           thatEq bool {expect = false, actual = contains "hidden" response};
           thatEq bool
             { expect = false
             , actual = contains "Transfer-Encoding: chunked" response
             };
           thatEq bool
             {expect = false, actual = contains "Content-Length:" response}
         end))) (* ----------------------------------------------- *)
    (title "bodySuppressed reports suppressed and bodiless responses")
    (test (fn () =>
       let
         fun suppressed method status =
           let
             val writer =
               Server.makeWriter (fn _ => ()) (fn _ => ()) method
                 Version.HTTP_1_1
             val () = Server.setStatus writer status "Status"
             val () = Server.writeResponseHeaders writer
           in
             Server.bodySuppressed writer
           end
       in
         thatEq bool {expect = false, actual = suppressed Method.GET 200};
         thatEq bool {expect = true, actual = suppressed Method.HEAD 200};
         thatEq bool {expect = true, actual = suppressed Method.GET 204};
         thatEq bool {expect = true, actual = suppressed Method.GET 304};
         thatEq bool
           { expect = true
           , actual =
               let
                 val writer =
                   Server.makeWriter (fn _ => ()) (fn _ => ()) Method.GET
                     Version.HTTP_1_1
                 val () = Server.writeResponse writer (Byte.stringToBytes "ok")
               in
                 Server.bodySuppressed writer
               end
           }
       end)) (* ----------------------------------------------- *)
    (title "Returns multipart body for multiple byte ranges")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET / HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Range: bytes=0-4,6-10\r\nConnection: close\r\n\r\n")
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               Server.writeResponse writer (Byte.stringToBytes "hello world"))
           val response = recvUntil client (fn response =>
             contains "Content-Range: bytes 6-10/11" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 206 Partial Content\r\n" response
             };
           thatEq bool
             { expect = true
             , actual =
                 contains
                   ("multipart/byteranges; boundary=mlhttp-byteranges-boundary")
                   response
             };
           thatEq bool
             {expect = true, actual = contains "\r\n\r\nhello\r\n" response}
         end))) (* ----------------------------------------------- *)
    (title "Suppresses response body for HEAD requests")
    (test (fn () =>
       let
         val response =
           TestHttp.captureResponse Method.HEAD Version.HTTP_1_1 (fn writer =>
             Server.writeResponse writer (Byte.stringToBytes "hello"))
       in
         thatEq string {expect = "", actual = #body response};
         thatEq (option string)
           { expect = SOME "5"
           , actual = TestHttp.header "Content-Length" response
           }
       end)) (* ----------------------------------------------- *)
    (title "HEAD streaming does not add body framing")
    (test (fn () =>
       let
         val response =
           TestHttp.captureResponse Method.HEAD Version.HTTP_1_1 (fn writer =>
             Server.writeResponseBodyVec writer
               (Word8VectorSlice.full (Byte.stringToBytes "hello")))
       in
         thatEq string {expect = "", actual = #body response};
         thatEq (option string)
           {expect = NONE, actual = TestHttp.header "Content-Length" response};
         thatEq (option string)
           { expect = NONE
           , actual = TestHttp.header "Transfer-Encoding" response
           }
       end)) (* ----------------------------------------------- *)
    (title "addHeader appends while setHeader replaces")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           ( Server.addHeader writer Headers.Set_Cookie "a=1"
           ; Server.addHeader writer Headers.Set_Cookie "b=2"
           ; Server.setHeader writer (Headers.Custom "X-Test") "old"
           ; Server.setHeader writer (Headers.Custom "X-Test") "new"
           ; Server.writeResponse writer (Byte.stringToBytes "ok")
           ))
       in
         thatEq int {expect = 2, actual = countOccurrences "Set-Cookie: " raw};
         thatEq bool {expect = true, actual = contains "Set-Cookie: a=1" raw};
         thatEq bool {expect = true, actual = contains "Set-Cookie: b=2" raw};
         thatEq int {expect = 1, actual = countOccurrences "X-Test: " raw};
         thatEq bool {expect = true, actual = contains "X-Test: new" raw};
         thatEq bool {expect = false, actual = contains "X-Test: old" raw}
       end)) (* ----------------------------------------------- *)
    (title "setHeader drops duplicate headers added earlier")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           ( Server.addHeader writer Headers.Set_Cookie "a=1"
           ; Server.addHeader writer Headers.Set_Cookie "b=2"
           ; Server.setHeader writer Headers.Set_Cookie "c=3"
           ; Server.writeResponse writer (Byte.stringToBytes "ok")
           ))
       in
         thatEq int {expect = 1, actual = countOccurrences "Set-Cookie: " raw};
         thatEq bool {expect = true, actual = contains "Set-Cookie: c=3" raw};
         thatEq bool {expect = false, actual = contains "Set-Cookie: a=1" raw};
         thatEq bool {expect = false, actual = contains "Set-Cookie: b=2" raw}
       end)) (* ----------------------------------------------- *)
    (title "Aborted chunked response omits the terminating chunk")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
           val () = Server.handleConnection state (fn _ =>
             fn writer =>
               ( Server.writeResponseBodyVec writer
                   (Word8VectorSlice.full (Byte.stringToBytes "partial"))
               ; raise Fail "handler failed after headers"
               ))
           val response = recvUntil client (fn response =>
             contains "partial\r\n" response)
         in
           thatEq bool
             { expect = true
             , actual = contains "\r\n\r\n7\r\npartial\r\n" response
             };
           thatEq bool {expect = false, actual = contains "0\r\n\r\n" response}
         end))) (* ----------------------------------------------- *)
    (title "500 fallback discards headers set by the failed handler")
    (test (fn () =>
       setupSockets (fn (client, accepted) =>
         let
           val state = Server.init accepted
           val _ = sendBytes client
             ("GET /fail HTTP/1.1\r\nHost: localhost\r\n\r\n"
              ^ "GET /ok HTTP/1.1\r\nHost: localhost\r\n"
              ^ "Connection: close\r\n\r\n")
           val () = Server.handleConnection state (fn request =>
             fn writer =>
               if #target request = "/fail" then
                 ( Server.setHeader writer Headers.Content_Length "1000"
                 ; Server.setHeader writer (Headers.Custom "X-Stale")
                     "should-not-appear"
                 ; raise Fail "handler failed"
                 )
               else
                 Server.writeResponse writer (Byte.stringToBytes "ok"))
           val response = recvUntil client (fn response =>
             contains "HTTP/1.1 200 OK" response)
         in
           thatEq bool
             { expect = true
             , actual =
                 String.isPrefix "HTTP/1.1 500 Internal Server Error\r\n"
                   response
             };
           thatEq bool {expect = false, actual = contains "X-Stale" response};
           thatEq bool {expect = false, actual = contains "1000" response};
           thatEq bool
             {expect = true, actual = contains "Content-Length: 15" response};
           thatEq bool
             {expect = true, actual = contains "Internal error\n" response};
           thatEq int
             {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" response};
           thatEq bool
             { expect = true
             , actual = contains "Internal error\nHTTP/1.1 200 OK" response
             }
         end))) (* ----------------------------------------------- *)
    (title "Streaming suppresses bodies for statuses without a body")
    (test (fn () =>
       List.app
         (fn (status, reason) =>
            let
              val response =
                TestHttp.captureResponse Method.GET Version.HTTP_1_1
                  (fn writer =>
                     ( Server.setStatus writer status reason
                     ; Server.writeResponseBodyVec writer
                         (Word8VectorSlice.full (Byte.stringToBytes "leak"))
                     ))
            in
              thatEq int {expect = status, actual = #status response};
              thatEq string {expect = "", actual = #body response};
              thatEq (option string)
                { expect = NONE
                , actual = TestHttp.header "Content-Length" response
                };
              thatEq (option string)
                { expect = NONE
                , actual = TestHttp.header "Transfer-Encoding" response
                }
            end)
         [ (204, "No Content")
         , (304, "Not Modified")
         , (100, "Continue")
         , (199, "Informational")
         ])) (* ----------------------------------------------- *)
    (title "Writes after writeResponse are ignored")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           ( Server.writeResponse writer (Byte.stringToBytes "abc")
           ; Server.writeResponseBodyVec writer
               (Word8VectorSlice.full (Byte.stringToBytes "def"))
           ; Server.writeResponse writer (Byte.stringToBytes "ghi")
           ))
         val response = TestHttp.parse raw
       in
         thatEq string {expect = "abc", actual = #body response};
         thatEq (option string)
           { expect = SOME "3"
           , actual = TestHttp.header "Content-Length" response
           };
         thatEq bool {expect = false, actual = contains "def" raw};
         thatEq bool {expect = false, actual = contains "ghi" raw};
         thatEq int
           {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" raw}
       end)) (* ----------------------------------------------- *)
    (title "Second writeResponse is ignored")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           ( Server.writeResponse writer (Byte.stringToBytes "first")
           ; Server.writeResponse writer (Byte.stringToBytes "second")
           ))
         val response = TestHttp.parse raw
       in
         thatEq string {expect = "first", actual = #body response};
         thatEq bool {expect = false, actual = contains "second" raw};
         thatEq int
           {expect = 1, actual = countOccurrences "HTTP/1.1 200 OK" raw}
       end)) (* ----------------------------------------------- *)
    (title "responseSent reports whether the response is committed")
    (test (fn () =>
       let
         val beforeSent = ref true
         val afterStatus = ref true
         val afterHeaders = ref false
         val afterBody = ref false
         val _ = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           ( beforeSent := Server.responseSent writer
           ; Server.setStatus writer 201 "Created"
           ; Server.setHeader writer Headers.Content_Type "text/plain"
           ; afterStatus := Server.responseSent writer
           ; Server.writeResponseHeaders writer
           ; afterHeaders := Server.responseSent writer
           ; Server.writeResponseBodyVec writer
               (Word8VectorSlice.full (Byte.stringToBytes "x"))
           ; afterBody := Server.responseSent writer
           ))
       in
         thatEq bool {expect = false, actual = !beforeSent};
         thatEq bool {expect = false, actual = !afterStatus};
         thatEq bool {expect = true, actual = !afterHeaders};
         thatEq bool {expect = true, actual = !afterBody}
       end)) (* ----------------------------------------------- *)
    (title "Middleware can avoid a fallback after an inner response")
    (test (fn () =>
       let
         val request: Server.request =
           { method = Method.GET
           , target = "/"
           , version = Version.HTTP_1_1
           , headers = Array.fromList []
           , body = Byte.stringToBytes ""
           }
         fun fallback next request writer =
           ( next request writer
           ; if Server.responseSent writer then
               ()
             else
               ( Server.setStatus writer 404 "Not Found"
               ; Server.writeResponse writer (Byte.stringToBytes "fallback")
               )
           )
         val responded = TestHttp.captureResponse Method.GET Version.HTTP_1_1
           ((fallback (fn _ =>
               fn writer =>
                 Server.writeResponse writer (Byte.stringToBytes "inner")))
              request)
         val empty = TestHttp.captureResponse Method.GET Version.HTTP_1_1
           ((fallback (fn _ => fn _ => ())) request)
       in
         thatEq int {expect = 200, actual = #status responded};
         thatEq string {expect = "inner", actual = #body responded};
         thatEq int {expect = 404, actual = #status empty};
         thatEq string {expect = "fallback", actual = #body empty}
       end)) (* ----------------------------------------------- *)
    (title "Finishing an empty handler sends Content-Length zero")
    (test (fn () =>
       let
         val response =
           TestHttp.captureResponse Method.GET Version.HTTP_1_1 (fn _ => ())
       in
         thatEq int {expect = 200, actual = #status response};
         thatEq string {expect = "", actual = #body response};
         thatEq (option string)
           { expect = SOME "0"
           , actual = TestHttp.header "Content-Length" response
           };
         thatEq (option string)
           { expect = NONE
           , actual = TestHttp.header "Transfer-Encoding" response
           }
       end)) (* ----------------------------------------------- *)
    (title "Finishing a streamed response sends the terminating chunk")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_1 (fn writer =>
           Server.writeResponseBodyVec writer
             (Word8VectorSlice.full (Byte.stringToBytes "hello")))
         val response = TestHttp.parse raw
       in
         thatEq (option string)
           { expect = SOME "chunked"
           , actual = TestHttp.header "Transfer-Encoding" response
           };
         thatEq bool
           { expect = true
           , actual = contains "\r\n\r\n5\r\nhello\r\n0\r\n\r\n" raw
           };
         thatEq int {expect = 1, actual = countOccurrences "0\r\n\r\n" raw}
       end)) (* ----------------------------------------------- *)
    (title "HTTP/1.0 streaming without a length closes the connection")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_0 (fn writer =>
           Server.writeResponseBodyVec writer
             (Word8VectorSlice.full (Byte.stringToBytes "hello")))
         val response = TestHttp.parse raw
       in
         thatEq string {expect = "hello", actual = #body response};
         thatEq (option string)
           { expect = SOME "close"
           , actual = TestHttp.header "Connection" response
           };
         thatEq (option string)
           {expect = NONE, actual = TestHttp.header "Content-Length" response};
         thatEq (option string)
           { expect = NONE
           , actual = TestHttp.header "Transfer-Encoding" response
           }
       end)) (* ----------------------------------------------- *)
    (title "HTTP/1.0 streaming with Content-Length sends no chunks")
    (test (fn () =>
       let
         val raw = TestHttp.capture Method.GET Version.HTTP_1_0 (fn writer =>
           ( Server.setHeader writer Headers.Content_Length "6"
           ; Server.writeResponseHeaders writer
           ; Server.writeResponseBodyVec writer
               (Word8VectorSlice.full (Byte.stringToBytes "one"))
           ; Server.writeResponseBodyVec writer
               (Word8VectorSlice.full (Byte.stringToBytes "two"))
           ))
         val response = TestHttp.parse raw
       in
         thatEq int {expect = 200, actual = #status response};
         thatEq string {expect = "onetwo", actual = #body response};
         thatEq (option string)
           { expect = SOME "6"
           , actual = TestHttp.header "Content-Length" response
           };
         thatEq (option string)
           { expect = NONE
           , actual = TestHttp.header "Transfer-Encoding" response
           };
         thatEq bool {expect = false, actual = contains "\r\n3\r\n" raw};
         thatEq bool
           {expect = true, actual = String.isSuffix "\r\n\r\nonetwo" raw}
       end)) (* ----------------------------------------------- *)
    (title "Finishing under a declared Content-Length closes the connection")
    (test (fn () =>
       let
         val chunks = ref []
         val writer =
           Server.makeWriter
             (fn slice => chunks := Word8VectorSlice.vector slice :: !chunks)
             (fn slice => chunks := Word8ArraySlice.vector slice :: !chunks)
             Method.GET Version.HTTP_1_1
         val () = Server.setHeader writer Headers.Content_Length "5"
         val () = Server.writeResponseBodyVec writer
           (Word8VectorSlice.full (Byte.stringToBytes "abc"))
         val close = Server.finishResponse writer
         val raw = Byte.bytesToString (Word8Vector.concat (List.rev (!chunks)))
         val response = TestHttp.parse raw
       in
         thatEq bool {expect = true, actual = close};
         thatEq string {expect = "abc", actual = #body response};
         thatEq (option string)
           { expect = SOME "5"
           , actual = TestHttp.header "Content-Length" response
           }
       end)) (* ----------------------------------------------- *)
    (title "Writes past a declared Content-Length are refused")
    (test (fn () =>
       let
         val chunks = ref []
         val writer =
           Server.makeWriter
             (fn slice => chunks := Word8VectorSlice.vector slice :: !chunks)
             (fn slice => chunks := Word8ArraySlice.vector slice :: !chunks)
             Method.GET Version.HTTP_1_1
         val () = Server.setHeader writer Headers.Content_Length "3"
         val () = Server.writeResponseBodyVec writer
           (Word8VectorSlice.full (Byte.stringToBytes "hello"))
         val close = Server.finishResponse writer
         val raw = Byte.bytesToString (Word8Vector.concat (List.rev (!chunks)))
         val response = TestHttp.parse raw
       in
         thatEq bool {expect = true, actual = close};
         thatEq string {expect = "hel", actual = #body response};
         thatEq bool {expect = false, actual = contains "lo" raw};
         thatEq (option string)
           { expect = SOME "3"
           , actual = TestHttp.header "Content-Length" response
           }
       end)) (* ----------------------------------------------- *)
    (title "toOutstream writes a chunked body and finishes on close")
    (test (fn () =>
       let
         val chunks = ref []
         val writer =
           Server.makeWriter
             (fn slice => chunks := Word8VectorSlice.vector slice :: !chunks)
             (fn slice => chunks := Word8ArraySlice.vector slice :: !chunks)
             Method.GET Version.HTTP_1_1
         val stream = ToOutstream.toOutstream 1024 writer
         val () = BinIO.output (stream, Byte.stringToBytes "hello")
         val () = BinIO.closeOut stream
         val raw = Byte.bytesToString (Word8Vector.concat (List.rev (!chunks)))
         val response = TestHttp.parse raw
       in
         thatEq int {expect = 200, actual = #status response};
         thatEq (option string)
           { expect = SOME "chunked"
           , actual = TestHttp.header "Transfer-Encoding" response
           };
         thatEq bool
           { expect = true
           , actual = contains "\r\n\r\n5\r\nhello\r\n0\r\n\r\n" raw
           };
         thatEq int {expect = 1, actual = countOccurrences "0\r\n\r\n" raw}
       end)) $
